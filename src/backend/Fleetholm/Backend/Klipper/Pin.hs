{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
-- Firmware pin identity shared by object families; not a GPIO capability proof.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Pin (Pin, Polarity (..), resolve, number, fromNumber) where

import Data.Text (Text)
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D

data Polarity = ActiveHigh | ActiveLow deriving (Eq,Show)

type role Pin nominal
newtype Pin device = Pin Word32 deriving (Eq,Show)
resolve :: D.Dictionary -> Text -> Either D.Problem (Pin device)
resolve dictionary name = Pin <$> D.enumerationValue "pin" name dictionary
number :: Pin device -> Word32
number (Pin value) = value
-- Low-level wire decoding retains the numeric identity without claiming that
-- the selected dictionary exports a name for it.
fromNumber :: Word32 -> Pin device
fromNumber = Pin
