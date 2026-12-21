{-# LANGUAGE GHC2024 #-}

module GMDevice (GMDevice (..), GMDeviceCommand (..)) where

import Data.Bits ((.|.))
import Data.List (intercalate)
import MidiPort (MidiPort (..))
import Numeric (showHex)

type NoteNumber = Int

type NoteVelocity = Int

type Channel = Int

type ControllerValue = Int

data MidiCommand = Message [Int] | SysEx [Int]

printByte :: (Integral a) => Int -> a -> String
printByte pad b = do
  let raw = showHex b ""
  "0x" ++ (take (pad - length raw) $ repeat '0') ++ raw

instance Show MidiCommand where
  show (Message c) = intercalate ", " $ map (printByte 2) c
  show (SysEx c) = intercalate ", " $ map (printByte 2) c

data GMDeviceCommand
  = GMOn
  | GMOff
  | NoteOn Channel NoteNumber NoteVelocity
  | NoteOff Channel NoteNumber NoteVelocity
  | SetModulation Channel ControllerValue

class DeviceCommand a where
  toMidi :: a -> [MidiCommand]

instance DeviceCommand GMDeviceCommand where
  toMidi command = case command of
    GMOn -> [SysEx [0xF0, 0x7E, 0x7F, 0x09, 0x01, 0xF7]]
    GMOff -> [SysEx [0xF0, 0x7E, 0x7F, 0x09, 0x02, 0xF7]]
    NoteOn c n v -> [Message [0x90 .|. c, n, v]]
    NoteOff c n v -> [Message [0x80 .|. c, n, v]]
    SetModulation c v -> [Message [0xB0 .|. c, 0x01, v]]

class (MidiPort d) => GMDevice d where
  sendCommand :: d -> GMDeviceCommand -> IO ()
  sendCommand gmDevice commands = do
    print $ toMidi commands
    mapM_
      ( \command -> case command of
          Message c -> sendMessage gmDevice c
          SysEx c -> sendSysex gmDevice c
      )
      (toMidi commands)

data GMInstrument = GMPiano | GMChromaticPercussion

data GMPiano
  = AcousticGrandPiano
  | BrightAcousticPiano
  | ElectricGrandPiano
  | HonkytonkPiano
  | ElectricPiano1
  | ElectricPiano2
  | HarpsiChord
  | Clavi

data GMChromaticPercussion
  = Celesta
  | Glockenspiel
  | MusicBox
  | Vibraphone
  | Marimba
  | Xylophone
  | TubularBells
  | Dulcimer
