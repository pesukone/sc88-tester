{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralisedNewtypeDeriving #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE NoFieldSelectors #-}

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad
import Data.Char
import Data.GI.Base (AttrOp (..), new, on)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text, pack)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Foreign.C.Types (CLong (..), CULong (..))
import GI.Adw qualified as Adw
import GI.Gio qualified as Gio
import GI.Gtk qualified as Gtk
import GMDevice (GMDevice (..), GMDeviceCommand (..))
import GMInstrument (GMChromaticPercussion (..), GMOrgan (..), GMPiano (..))
import PMDevice (listPmDevices)
import SC88Pro (getPmSc88ProDevice)
import Sound.PortMidi
  ( PMEvent (..),
    PMStream,
    initialize,
    openOutput,
    terminate,
    writeEvents,
    writeSysEx,
  )

{-
activate :: Adw.Application -> IO ()
activate app = do
  header <- new Adw.HeaderBar []
  toolbar <- new Adw.ToolbarView []
  Adw.toolbarViewAddTopBar toolbar header
  window <-
    new
      Adw.ApplicationWindow
      [ #application := app,
        #title := pack "Todos",
        #defaultWidth := 480,
        #defaultHeight := 640,
        #content := toolbar
      ]
  Gtk.windowPresent window

newtype TodoId = TodoId Word
  deriving stock (Show)
  deriving newtype (Eq, Ord)

data Todo = Todo
  { id :: TodoId,
    title :: Text,
    done :: Bool
  }
  deriving stock (Eq, Show)

data Model = Model
  { todos :: Map TodoId Todo,
    nextId :: TodoId
  }
  deriving stock (Eq, Show)

data Effect = Save [Todo]
  deriving stock (Eq, Show)

init :: Model
init =
  Model
    { todos = Map.empty,
      nextId = TodoId 0
    }

data Message
  = Add Text
  | SetDoneStatus TodoId Bool
  deriving stock (Eq, Ord)

update :: Message -> Model -> (Model, [Effect])
update message model = case message of
  Add raw ->
    let text = Text.strip raw
         todoId@(TodoId n) = model.nextId
	 todo = Todo{ id = todoId, title = text, done = False }
    in if Text.null text
    then (model, [])
    else
      withTodos
        (Map.insert todo.id todo)
	model{ nextId = TodoId (n + 1)}
  SetDoneStatus todoId value ->
    withTodos (Map.adjust (\todo -> todo { done = value }) todoId) model
where
  withTodos f changed =
    let result = changed {todos = f changed.todos}
    in if result.todos == model.todos
        then (result, [])
	else (result, [Save (Map.elems result.todos)])
-}

main :: IO ()
main = do
  -- app <- new Adw.Application [#applicationId := pack "gt.rotta.Todo"]
  -- _ <- on app #activate (activate app)

  -- _ <- Gio.applicationRun app Nothing

  void initialize
  -- listPmDevices Outputs

  sc88Pro <- getPmSc88ProDevice [10]
  sendCommand sc88Pro GMOn

  threadDelay 1000000

  sendCommand sc88Pro $ NoteOn 12 0x64 0x7F
  threadDelay 500000
  sendCommand sc88Pro $ NoteOff 12 0x64 0x32

  threadDelay 500000
  sendCommand sc88Pro $ ProgramChange 12 Accordion
  threadDelay 500000

  sendCommand sc88Pro $ NoteOn 12 0x64 0x7F
  threadDelay 500000
  sendCommand sc88Pro $ NoteOff 12 0x64 0x32
  -- print sc88Pro

  void terminate

  putStrLn "asdasd"
