module GMInstrument
  ( GMInstrument,
    GMPiano (..),
    GMChromaticPercussion (..),
    GMOrgan (..),
    GMGuitar (..),
    GMBass (..),
  )
where

import Midi (MidiInstrument (..))

class (MidiInstrument a) => GMInstrument a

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

instance GMInstrument GMPiano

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

instance GMInstrument GMChromaticPercussion

data GMOrgan
  = DrawbarOrgan
  | PercussiveOrgan
  | RockOrgan
  | ChurchOrgan
  | ReedOrgan
  | Accordion
  | Harmonica
  | TangoAccordion

instance MidiInstrument GMOrgan where
  instrumentNumber instrument = case instrument of
    DrawbarOrgan -> 17
    PercussiveOrgan -> 18
    RockOrgan -> 19
    ChurchOrgan -> 20
    ReedOrgan -> 21
    Accordion -> 22
    Harmonica -> 23
    TangoAccordion -> 24

instance GMInstrument GMOrgan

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
