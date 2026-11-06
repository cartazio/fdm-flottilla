{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- Provisional bounded register operations over an embedding exchange service.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Driver.TMC2209
    ( Driver, run, Problem (..), Verified, verifiedChopper, configureEdges ) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except qualified as Except
import Control.Monad.Trans.Reader qualified as Reader
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Word (Word8, Word32)
import Fleetholm.Driver.TMC2209 qualified as Chip

data Problem transport = Transport !transport | InvalidRead !Chip.Register !Chip.Problem
    | UnexpectedWriteResponse !ByteString | InvalidCounter !Word32
    | WriteNotObserved | CounterInterference !Word8 !Word8
    | ReadbackMismatch !Word32 !Word32 deriving (Eq,Show)

-- An observation of this register operation, not a persistent motion permit.
newtype Verified = Verified Word32 deriving (Eq,Show)
verifiedChopper :: Verified -> Word32
verifiedChopper (Verified value) = value

data Port transport m = Port !Chip.Address (Chip.Request -> m (Either transport ByteString))
newtype Driver transport m a = Driver (Reader.ReaderT (Port transport m) (Except.ExceptT (Problem transport) m) a)
    deriving newtype (Functor,Applicative,Monad)

-- The callback completes a whole UART exchange, not merely an MCU frame ACK.
-- It must bound its wait, return decoded UART bytes (eight for reads, empty for
-- writes), and prevent stale replies from satisfying a later request. Hold
-- exclusive access to this node's registers throughout run; shared bus/mux
-- arbitration and actual I/O are the embedding runtime's responsibility.
run :: Monad m => Chip.Address -> (Chip.Request -> m (Either transport ByteString))
    -> Driver transport m a -> m (Either (Problem transport) a)
run slave send (Driver action) = Except.runExceptT (Reader.runReaderT action (Port slave send))

raise :: Monad m => Problem transport -> Driver transport m a
raise = Driver . lift . Except.throwE

exchange :: Monad m => (Chip.Address -> Chip.Request) -> Driver transport m ByteString
exchange request = Driver $ do
    Port slave send <- Reader.ask
    outcome <- lift (lift (send (request slave)))
    either (lift . Except.throwE . Transport) pure outcome

readRegister :: Monad m => Chip.Register -> Driver transport m Word32
readRegister register = attempt (5 :: Int)
  where
    attempt remaining = do
        bytes <- exchange (`Chip.Read` register)
        case Chip.decodeRead register bytes of
            Right value -> pure value
            Left problem | remaining > 1 -> attempt (remaining-1)
                         | otherwise -> raise (InvalidRead register problem)

readCounter :: Monad m => Driver transport m Word8
readCounter = do
    value <- readRegister Chip.InterfaceCounter
    if value <= 255 then pure (fromIntegral value) else raise (InvalidCounter value)

-- Read/modify/write only DEDGE, preserving every other observed CHOPCONF bit.
-- Run while the step source is quiescent; this operation does not stop motion.
-- Each retry repeats an idempotent assignment. IFCNT distinguishes a missing
-- write from a valid UART transfer; readback checks the actual register value.
-- A counter delta other than 0 or 1 violates the exclusive-access assumption.
configureEdges :: Monad m => Chip.StepMode -> Driver transport m Verified
configureEdges mode = do
    previous <- readRegister Chip.ChopperConfiguration
    let desired = Chip.withStepMode mode previous
    counter <- readCounter
    write desired counter (5 :: Int)
    observed <- readRegister Chip.ChopperConfiguration
    if observed == desired then pure (Verified observed) else raise (ReadbackMismatch desired observed)
  where
    write desired before remaining = do
        completion <- exchange (`Chip.WriteChopper` desired)
        if B.null completion then pure () else raise (UnexpectedWriteResponse completion)
        after <- readCounter
        case after-before of
            1 -> pure ()
            0 | remaining > 1 -> write desired after (remaining-1)
              | otherwise -> raise WriteNotObserved
            _ -> raise (CounterInterference before after)
