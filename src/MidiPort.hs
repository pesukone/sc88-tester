module MidiPort (MidiPort (..)) where

-- TODO: better name?
class MidiPort a where
  sendMessage :: a -> [Int] -> IO ()
  sendSysex :: a -> [Int] -> IO ()
