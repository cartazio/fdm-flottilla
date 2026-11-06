-- Offline stepper interpreter with an explicit initial epoch for integration tests.
-- Author: Carter Schonwald
module Firmware (pulses, execute, executeFrom) where

import Control.Monad (unless)
import Data.ByteString qualified as B
import Data.List.NonEmpty qualified as NE
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as Wire
import Fleetholm.Clock qualified as C
import Fleetholm.Host qualified as Host
import Fleetholm.Motion.Compression qualified as K
import Fleetholm.Motion.Steps qualified as S

-- Decode the actual instruction sequence, then interpret it without using
-- compiler chunk anchors or directions. This fixture requires one initial
-- reset to zero and no source barriers. It models commands, not transport.
pulses :: Command.Tags device -> Command.ObjectId actuator device
    -> [Host.Instruction actuator device] -> IO [(S.Direction,C.Tick device)]
pulses tags oid instructions = do
    commands <- traverse decode instructions
    execute commands
  where
    decode (Host.WaitUntil _) = fail "joint channel invented a source barrier"
    decode (Host.Device command) = do
        (decoded,rest) <- either (fail . show) pure
            (Command.decode tags oid (Command.encode Wire.NativeBits tags oid command))
        unless (decoded == command && B.null rest) (fail "host instruction failed firmware round trip")
        pure decoded

execute :: [Command.Command actuator device] -> IO [(S.Direction,C.Tick device)]
execute = executeFrom (C.tick 0)

-- The embedding fixture supplies the full epoch; the wire reset must agree.
executeFrom :: C.Tick device -> [Command.Command actuator device] -> IO [(S.Direction,C.Tick device)]
executeFrom initial commands = case commands of
    Command.ResetClock epoch:rest | epoch == C.lowWord initial -> go Nothing initial rest
    _ -> fail "host did not initialize the joint clock"
  where
    go _ _ [] = pure []
    go _ anchor (Command.SetDirection direction:rest) = go (Just direction) anchor rest
    go (Just direction) anchor (Command.QueueSteps queue:rest) = do
        let ticks = K.expand anchor queue
        more <- go (Just direction) (NE.last ticks) rest
        pure (map (direction,) (NE.toList ticks) ++ more)
    go Nothing _ (Command.QueueSteps _:_) = fail "queue emitted before direction"
    go _ _ (Command.ResetClock _:_) = fail "host reset clock inside joint motion"
