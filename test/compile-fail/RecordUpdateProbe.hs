{-# LANGUAGE CPP #-}
-- External-client probe. The harness selects an exported accessor with CPP.
-- Author: Carter Schonwald
module RecordUpdateProbe where

import PROBE_MODULE qualified as Subject

probe x = x { Subject.PROBE_FIELD = Subject.PROBE_FIELD x }
