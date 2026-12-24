{-# LANGUAGE GHC2024 #-}

module GMDevice (GMDevice (..), GMDeviceCommand (..)) where

import Data.Bits ((.|.))
import GMInstrument (GMInstrument)
import Midi
  ( DeviceCommand (..),
    MidiChannel,
    MidiCommand (..),
    MidiInstrument (..),
  )
import MidiPort (MidiPort (..))

type NoteNumber = Int

type NoteVelocity = Int

type ControllerValue = Int

data GMDeviceCommand
  = GMOn
  | GMOff
  | forall instrument. (GMInstrument instrument) => ProgramChange MidiChannel instrument
  | NoteOn MidiChannel NoteNumber NoteVelocity
  | NoteOff MidiChannel NoteNumber NoteVelocity
  | SetModulation MidiChannel ControllerValue
  | SetVolume MidiChannel ControllerValue
  | SetPan MidiChannel ControllerValue
  | SetExpression MidiChannel ControllerValue
  | SetSustain MidiChannel Bool
  | ResetControllers MidiChannel
  | AllNotesOff MidiChannel

instance DeviceCommand GMDeviceCommand where
  toMidi command = case command of
    GMOn -> [SysEx [0xF0, 0x7E, 0x7F, 0x09, 0x01, 0xF7]]
    GMOff -> [SysEx [0xF0, 0x7E, 0x7F, 0x09, 0x02, 0xF7]]
    ProgramChange c i -> toChangeCommands c i
    NoteOn c n v -> [Message [0x90 .|. c, n, v]]
    NoteOff c n v -> [Message [0x80 .|. c, n, v]]
    SetModulation c v -> [Message [0xB0 .|. c, 0x01, v]]
    SetVolume c v -> [Message [0xB0 .|. c, 0x07, v]]
    SetPan c v -> [Message [0xB0 .|. c, 0x0A, v]]
    SetExpression c v -> [Message [0xB0 .|. c, 0x0B, v]]
    SetSustain c v -> [Message [0xB0 .|. c, 0x40, if v then 0xFF else 0x00]]
    ResetControllers c -> [Message [0xB0 .|. c, 0x79, 0x00]]
    AllNotesOff c -> [Message [0xB0 .|. c, 0x7B, 0x00]]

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
