module Midi
  ( MidiCommand (..),
    DeviceCommand (..),
    MidiChannel,
    MidiInstrument (..),
  )
where

import Data.Bits ((.|.))
import Data.List (intercalate)
import Numeric (showHex)

type MidiChannel = Int

data MidiCommand = Message [Int] | SysEx [Int]

printByte :: (Integral a) => Int -> a -> String
printByte pad b = do
  let raw = showHex b ""
  "0x" ++ (take (pad - length raw) $ repeat '0') ++ raw

instance Show MidiCommand where
  show (Message command) = intercalate ", " $ map (printByte 2) command
  show (SysEx command) = intercalate ", " $ map (printByte 2) command

class DeviceCommand a where
  toMidi :: a -> [MidiCommand]

class MidiInstrument a where
  instrumentNumber :: a -> Int

  toChangeCommands :: MidiChannel -> a -> [MidiCommand]
  toChangeCommands channel instrument =
    [ Message [0xC0 .|. channel, instrumentNumber instrument - 1]
    ]
