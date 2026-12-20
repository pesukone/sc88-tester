module MidiPort (MidiPort (..)) where

import Data.Int (Int64)

-- TODO: better name?
class MidiPort a where
  sendMessage :: a -> [Int64] -> IO ()
  sendSysex :: a -> [Int64] -> IO ()
