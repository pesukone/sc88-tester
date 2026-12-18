module Lib
  ( someFunc,
    GMDevice (..),
  )
where

someFunc :: IO ()
someFunc = putStrLn "someFunc"

-- class MidiDevice a where
-- sendMessage ::

type NoteNumber = Int

type NoteVelocity = Int

type Channel = Int

type ControllerValue = Int

class GMDevice a where
  gmOn :: a
  gmOff :: a

-- noteOn :: Channel -> NoteNumber -> NoteVelocity -> a
-- noteOff :: Channel -> NoteNumber -> NoteVelocity -> a
-- setModulation :: Channel -> ControllerValue -> a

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
