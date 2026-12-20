{-# LANGUAGE OverloadedRecordDot #-}

module SC88Pro (SC88Pro (..), getPmSc88ProDevice) where

import GMDevice (GMDevice (..))
import MidiPort (MidiPort (..))
import PMDevice (MidiStream (..), getPmStreams)

data SC88Pro = PMSC88Pro {streams :: [MidiStream]}

getPmSc88ProDevice :: [Int] -> IO (SC88Pro)
getPmSc88ProDevice ports = do
  pmStreams <- getPmStreams ports
  return PMSC88Pro {streams = pmStreams}

instance MidiPort SC88Pro where
  sendMessage sc88Pro msg = sendMessage (head sc88Pro.streams) msg
  sendSysex sc88Pro msg = sendSysex (head sc88Pro.streams) msg

instance GMDevice SC88Pro
