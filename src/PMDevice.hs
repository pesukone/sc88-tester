{-# LANGUAGE OverloadedRecordDot #-}

module PMDevice
  ( PMDeviceMapping (..),
    listPmDevices,
    getPmStreams,
    DeviceListFilter (..),
    toHexLiteral,
    MidiStream (..),
  )
where

import Control.Monad (forM_, void)
import Data.Bits (shiftL, (.|.))
import Data.Char
import Data.Int (Int64)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Foreign.C.Types (CLong (..), CULong (..))
import MidiDevice (MidiDevice)
import MidiPort (MidiPort (..))
import Sound.PortMidi
  ( DeviceID,
    DeviceInfo (..),
    PMEvent (..),
    PMStream,
    countDevices,
    getDeviceInfo,
    openOutput,
    writeEvents,
    writeSysEx,
  )

data DeviceListFilter = Inputs | Outputs | All

listPmDevices :: DeviceListFilter -> IO ()
listPmDevices listFilter = do
  n <- countDevices

  -- Map device ids to device info objects
  let deviceIds = [0 .. n - 1] :: [DeviceID]
  deviceInfos <-
    mapM
      ( \deviceId -> do
          deviceInfo <- getDeviceInfo deviceId
          return (deviceId, deviceInfo)
      )
      deviceIds

  -- Filter inputs
  let filteredDevices = case listFilter of
        Outputs ->
          filter
            (\(_, deviceInfo) -> deviceInfo.output)
            deviceInfos
        Inputs ->
          filter
            (\(_, deviceInfo) -> deviceInfo.input)
            deviceInfos
        All -> deviceInfos

  forM_ filteredDevices print

data MidiStream = MidiStream
  { deviceId :: DeviceID,
    info :: DeviceInfo,
    stream :: PMStream
  }

instance Show MidiStream where
  show midiStream =
    "Port "
      ++ show midiStream.deviceId
      ++ ": "
      ++ show midiStream.info

data PMDeviceMapping = DeviceMapping
  { device :: MidiDevice,
    streams :: [MidiStream]
  }
  deriving (Show)

getPmStreams :: [DeviceID] -> IO ([MidiStream])
getPmStreams devicePorts = mapM openPmStream devicePorts

openPmStream :: DeviceID -> IO (MidiStream)
openPmStream deviceId = do
  deviceInfo <- getDeviceInfo deviceId
  openRes <- openOutput deviceId 0
  pmStream <- case openRes of
    Left _ -> error "rip"
    Right s -> pure s

  return
    MidiStream
      { deviceId = deviceId,
        info = deviceInfo,
        stream = pmStream
      }

getTimeStamp :: IO (Integer)
getTimeStamp = do
  timeStamp <- getPOSIXTime
  return $ round (1000 * timeStamp)

-- Used for PortMidi sysex
toCharList :: [Int64] -> [Char]
toCharList command = map (chr . fromIntegral) command

-- Used for PortMidi messages
toHexLiteral :: [Int64] -> Int64
toHexLiteral chars =
  foldl (.|.) 0 $ map shiftChar indexedChars
  where
    shiftChar = \(i, char) -> shiftL char (8 * i)
    indexedChars = zip [0 ..] (reverse chars)

createMidiEvent :: CLong -> IO (PMEvent)
createMidiEvent command = do
  timeStamp <- getTimeStamp
  return $ PMEvent command (fromIntegral timeStamp :: CULong)

instance MidiPort MidiStream where
  sendMessage midiStream msg = do
    midiEvent <- createMidiEvent $ CLong (toHexLiteral msg)
    writeRes <- writeEvents midiStream.stream [midiEvent]

    case writeRes of
      Left e -> putStrLn $ show e
      Right s -> putStrLn $ show s

  sendSysex midiStream msg =
    void $
      writeSysEx midiStream.stream 0 $ -- 0 is the timestamp
        toCharList msg
