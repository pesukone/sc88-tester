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
  | SetVolume Channel ControllerValue
  | SetPan Channel ControllerValue
  | SetExpression Channel ControllerValue
  | SetSustain Channel Bool
  | ResetControllers Channel
  | AllNotesOff Channel
  | ProgramChange Channel GMInstrument

class DeviceCommand a where
  toMidi :: a -> [MidiCommand]

instance DeviceCommand GMDeviceCommand where
  toMidi command = case command of
    GMOn -> [SysEx [0xF0, 0x7E, 0x7F, 0x09, 0x01, 0xF7]]
    GMOff -> [SysEx [0xF0, 0x7E, 0x7F, 0x09, 0x02, 0xF7]]
    NoteOn c n v -> [Message [0x90 .|. c, n, v]]
    NoteOff c n v -> [Message [0x80 .|. c, n, v]]
    SetModulation c v -> [Message [0xB0 .|. c, 0x01, v]]
    SetVolume c v -> [Message [0xB0 .|. c, 0x07, v]]
    SetPan c v -> [Message [0xB0 .|. c, 0x0A, v]]
    SetExpression c v -> [Message [0xB0 .|. c, 0x0B, v]]
    SetSustain c v -> [Message [0xB0 .|. c, 0x40, if v then 0xFF else 0x00]]
    ResetControllers c -> [Message [0xB0 .|. c, 0x79, 0x00]]
    AllNotesOff c -> [Message [0xB0 .|. c, 0x7B, 0x00]]
    ProgramChange c i -> toChangeCommands c i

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

class MidiInstrument a where
  instrumentNumber :: a -> Int

  toChangeCommands :: Channel -> a -> [MidiCommand]
  toChangeCommands channel instrument =
    [ Message [0xC0 .|. channel, instrumentNumber instrument - 1]
    ]

data GMPiano
  = AcousticGrandPiano
  | BrightAcousticPiano
  | ElectricGrandPiano
  | HonkytonkPiano
  | ElectricPiano1
  | ElectricPiano2
  | HarpsiChord
  | Clavi

instance MidiInstrument GMPiano where
  instrumentNumber instrument = case instrument of
    AcousticGrandPiano -> 1
    BrightAcousticPiano -> 2
    ElectricGrandPiano -> 3
    HonkytonkPiano -> 4
    ElectricPiano1 -> 5
    ElectricPiano2 -> 6
    HarpsiChord -> 7
    Clavi -> 8

data GMChromaticPercussion
  = Celesta
  | Glockenspiel
  | MusicBox
  | Vibraphone
  | Marimba
  | Xylophone
  | TubularBells
  | Dulcimer

instance MidiInstrument GMChromaticPercussion where
  instrumentNumber instrument = case instrument of
    Celesta -> 9
    Glockenspiel -> 10
    MusicBox -> 11
    Vibraphone -> 12
    Marimba -> 13
    Xylophone -> 14
    TubularBells -> 15
    Dulcimer -> 16

data GMOrgan
  = DrawbarOrgan
  | PercussiveOrgan
  | RockOrgan
  | ChurchOrgan
  | ReedOrgan
  | Accordion
  | Harmonica
  | TangoAccordion

data GMGuitar
  = AcousticGuitarNylon
  | AcousticGuitarSteel
  | ElectricGuitarJazz
  | ElectricGuitarClean
  | ElectricGuitarMuted
  | OverdrivenGuitar
  | DistortionGuitar
  | GuitarHarmonics

data GMBass
  = AcousticBass
  | ElectricBass
  | FretlessBass
  | SlapBass1
  | SlapBass2
  | SynthBass1
  | SynthBass2
