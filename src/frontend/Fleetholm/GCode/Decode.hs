{-# LANGUAGE OverloadedStrings #-}
-- State-independent preparation for the provisional Klipper frontend.
-- Author: Carter Schonwald
module Fleetholm.GCode.Decode
    ( Mode (..), Instruction (..), Reposition (..), OffsetChange (..)
    , PreparedBlock (..), prepareBlock, decode, finite
    ) where

import Data.Text (Text)
import Fleetholm.Diagnostic
import Fleetholm.GCode.Number (decimal, integer)
import Fleetholm.GCode.Syntax
import Fleetholm.IR qualified as IR

data Mode = Absolute | Relative deriving (Eq, Show)

-- These constructors describe the consumed language's commands. They do not
-- reify Haskell control flow or runtime operations into a free language.
data Instruction
    = Linear !(IR.XYZE (Maybe Double)) !(Maybe Double)
    | Origin !(IR.XYZE (Maybe Double))
    | CoordinateMode !Mode | AllowAbsoluteExtrusion !Bool
    | FeedOverride !Double | ExtrusionOverride !Double
    | SaveState !Text | RestoreState !Text !Reposition
    | Offset !(IR.XYZE OffsetChange) !Reposition
    | Millimeters | Pause !Double | Synchronize

data Reposition = Stay | Reposition !(Maybe Double)
data OffsetChange = KeepOffset | SetOffset !Double | AdjustOffset !Double

-- Private constructor: public clients obtain prepared blocks through validation.
-- Diagnostics belong to preparation and are not replayed on each execution.
newtype PreparedBlock = PreparedBlock [Located Instruction]

prepareBlock :: Block -> Report PreparedBlock
prepareBlock (Block commands) = runValidation $
    PreparedBlock <$> traverse (\command -> Located (commandSpan command) <$> decode command) commands

decode :: Command -> Validate Instruction
decode command = case commandName command of
    "G0" -> moving
    "G1" -> moving
    "G90" -> checked [] (pure (CoordinateMode Absolute))
    "G91" -> checked [] (pure (CoordinateMode Relative))
    "M82" -> checked [] (pure (AllowAbsoluteExtrusion True))
    "M83" -> checked [] (pure (AllowAbsoluteExtrusion False))
    "G92" -> checked ["X","Y","Z","E"] (Origin <$> axes)
    "G20" -> failure span' "unsupported-units" "the Klipper dialect rejects inch mode (G20)"
    "G21" -> checked [] (pure Millimeters)
    "M220" -> checked ["S"] (FeedOverride <$> withDefault 100 "S" positive)
    "M221" -> checked ["S"] (ExtrusionOverride <$> withDefault 100 "S" positive)
    "SAVE_GCODE_STATE" -> checked ["NAME"] (pure (SaveState stateName))
    "RESTORE_GCODE_STATE" -> checked ["NAME","MOVE","MOVE_SPEED"]
        (RestoreState stateName <$> reposition)
    "SET_GCODE_OFFSET" -> checked
        ["X","Y","Z","E","X_ADJUST","Y_ADJUST","Z_ADJUST","E_ADJUST","MOVE","MOVE_SPEED"]
        (Offset <$> (IR.XYZE <$> offset "X" <*> offset "Y" <*> offset "Z" <*> offset "E") <*> reposition)
    "G4" -> checked ["P"] (Pause <$> withDefault 0 "P" nonnegative)
    "M400" -> checked [] (pure Synchronize)
    name -> failure span' "unsupported-command" (name <> " is outside this Klipper-dialect slice")
  where
    span' = commandSpan command
    positive = (> 0)
    nonnegative = (>= 0)
    moving = checked ["X","Y","Z","E","F"] (Linear <$> axes <*> number "F" positive)
    axes = IR.XYZE <$> number "X" (const True) <*> number "Y" (const True)
        <*> number "Z" (const True) <*> number "E" (const True)
    stateName = maybe "default" parameterValue (findParameter "NAME")
    offset name = case findParameter name of
        Just _ -> maybe KeepOffset SetOffset <$> number name (const True)
        Nothing -> maybe KeepOffset AdjustOffset <$> number (name <> "_ADJUST") (const True)
    reposition = case findParameter "MOVE" of
        Nothing -> pure Stay
        Just p -> case integer (parameterValue p) of
            Just 0 -> pure Stay
            Just _ -> Reposition <$> number "MOVE_SPEED" positive
            Nothing -> failure (parameterSpan p) "invalid-integer" "MOVE requires an integer"
    findParameter name = case reverse [p | p <- parameters command, parameterName p == name] of
        p : _ -> Just p
        [] -> Nothing
    withDefault fallback name predicate = maybe fallback id <$> number name predicate
    number name predicate = case findParameter name of
        Nothing -> pure Nothing
        Just p -> case decimal (parameterValue p) of
            Just value | finite value && predicate value -> pure (Just value)
            _ -> failure (parameterSpan p) "invalid-number"
                (name <> " has an invalid numeric value or range")
    checked allowed action = unused allowed *> action
    unused allowed = foldr (*>) (pure ())
        [warning (parameterSpan p) "unused-word" (parameterName p <> " is ignored by this command")
        | p <- parameters command, parameterName p `notElem` allowed]

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)
