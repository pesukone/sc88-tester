{-# LANGUAGE GHC2024 #-}

module GMDevice (GMDevice (..)) where

import MidiPort (MidiPort (..))

type NoteNumber = Int

type NoteVelocity = Int

type Channel = Int

type ControllerValue = Int

class (MidiPort p) => GMDevice p where
  gmOn :: p -> IO ()
  gmOn midiPort = sendSysex midiPort [0xF0, 0x7E, 0x7F, 0x09, 0x01, 0xF7]

{-
gmOff :: a

noteOn :: Channel -> NoteNumber -> NoteVelocity -> a
noteOff :: Channel -> NoteNumber -> NoteVelocity -> a
setModulation :: Channel -> ControllerValue -> a
-}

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
