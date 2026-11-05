{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- Two embedding interfaces sharing one provisional interpretation stage.
-- Author: Carter Schonwald
-- This experiment uses the existing four-axis IR unchanged. It establishes
-- neither a universal position space nor a planner/runtime submission API.
--
-- Review question: does an embedding return a whole fragment, or compute in
-- the compiler while emitting it? Both interfaces below share the same cursor
-- denotation and transaction boundary. They differ in where intermediate
-- position bookkeeping and output construction occur.
--
-- Fragment: simple value boundary; inspect a complete output before attaching
-- it. Its author threads position internally and materializes the fragment.
-- Frontend: ordinary host control flow can read the cursor after each emission;
-- state/output coherence belongs to Compile, but this binds the implementation
-- to that computation interface. Local state is passed and returned explicitly.
--
-- Neither interface is a live streaming submission API. Output is tentative
-- until run succeeds. Fragment construction does not create an inner commit.
-- Separate successful runs expose accepted prefixes on later failure; a single
-- run does not. Warnings survive either failure. No external effect is undone.
--
-- Tests use a relative-path input frontend, independent of G-code. They compare
-- the interfaces on ordered requested movement and diagnostics, including local
-- state separation. They do not establish a full-host composition law, a
-- physical execution equivalence or a performance result.
module Fleetholm.Reference.Composition
    ( Compile, run, position, emit, emitProgram, check
    , Fragment, expand
    , Frontend, withFrontend, local, putLocal, liftCompile
    ) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.State.Strict (StateT, get, put, runStateT)
import Control.Monad.Trans.Writer.Strict (Writer, runWriter, tell)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Data.Void (Void, absurd)
import Fleetholm.Diagnostic
import Fleetholm.IR qualified as IR

-- One owner for the cursor at this interpretation stage and its emitted IR.
-- Updating one without the other is not exposed by this interface.
data Output = Output !IR.Position !(Seq (Located (IR.Node Void)))

newtype Compile a = Compile
    (StateT Output (ExceptT (NonEmpty Diagnostic) (Writer (Seq Diagnostic))) a)
    deriving newtype (Functor, Applicative, Monad)

run :: IR.Position -> Compile a -> Report (a, IR.Position, IR.Program Void)
run start (Compile action) =
    let (result, warnings) = runWriter (runExceptT (runStateT action (Output start Seq.empty)))
        unpack (value, Output end nodes) = (value, end, IR.Program (toList nodes))
    in Report (toList warnings) (unpack <$> result)

position :: Compile IR.Position
position = Compile $ do
    Output pos _ <- get
    pure pos

emit :: Located (IR.Node Void) -> Compile ()
emit node = Compile $ do
    Output pos nodes <- get
    let next = case locatedValue node of
            IR.Move motion -> IR.target motion
            IR.Dwell _ -> pos
            IR.Barrier -> pos
            IR.Embedded impossible -> absurd impossible
    put (Output next (nodes |> node))

emitProgram :: IR.Program Void -> Compile ()
emitProgram (IR.Program nodes) = mapM_ emit nodes

consume :: Report a -> Compile a
consume (Report warnings result) = Compile $ do
    lift (lift (tell (Seq.fromList warnings)))
    either (lift . throwE) pure result

check :: Validate a -> Compile a
check = consume . runValidation

-- A: a frontend returns data. It can inspect its entry position, but computing
-- intermediate positions within a fragment is the frontend's responsibility.
-- The compiler derives the exit cursor from the returned IR, not an independent
-- exit-position claim. There is no new transaction boundary inside expand.
type Fragment state input =
    IR.Position -> state -> input -> Report (state, IR.Program Void)

expand :: Fragment state input -> state -> input -> Compile state
expand frontend state input = do
    start <- position
    (next, program) <- consume (frontend start state input)
    emitProgram program
    pure next

-- B: a frontend computes within the compiler, keeping only dialect-local state.
-- This is a Haskell implementation monad, with no syntax for its operations.
newtype Frontend state a = Frontend (StateT state Compile a)
    deriving newtype (Functor, Applicative, Monad)

withFrontend :: state -> Frontend state a -> Compile (a, state)
withFrontend state (Frontend action) = runStateT action state

local :: Frontend state state
local = Frontend get

putLocal :: state -> Frontend state ()
putLocal = Frontend . put

liftCompile :: Compile a -> Frontend state a
liftCompile = Frontend . lift
