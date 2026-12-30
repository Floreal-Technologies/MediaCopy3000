module MediaCopy.Gtk.Widgets.PlanSheet
  ( PlanSheet
  , newPlanSheet
  , renderPlanSheet
  ) where

import Data.GI.Base
import Data.Vector qualified as V
import Floreal.Commons.Gtk.Bind (bind, checkRadio, closing, dialog, pair, switchRow)
import Floreal.Commons.Gtk.Common (Cell, newCell, paddedBox, renderCell)
import GI.Adw qualified as Adw
import GI.GLib qualified as GLib
import GI.Gtk qualified as Gtk

import MediaCopy.Domain.Offload qualified as Offload
import MediaCopy.Gtk.Widgets.Common
import MediaCopy.Interface.Model
import MediaCopy.Interface.View.PlanSheet (BodyView (..), PhaseView (..), SealView (..), SheetPage (..), phaseView, sealChoice)
import MediaCopy.Interface.View.Row (RowView)

data PlanSheet = PlanSheet
  { phaseCell :: Cell (Maybe PhaseView)
  , paintOpen :: Bool -> IO ()
  }

newPlanSheet :: Adw.ApplicationWindow -> (UiMessage -> IO ()) -> IO PlanSheet
newPlanSheet window dispatch = do
  seal <- newSealGroup dispatch
  body <- newReadyBody seal
  (stack, errorPage) <- newStackPages body.scroll
  saveBtn <- new Gtk.Button [#label := "Save _Plan…", #useUnderline := True, #sensitive := False, On #clicked (dispatch SavePlan)]
  shell <-
    newDialogShell
      [#title := "Plan", #contentWidth := 560, #contentHeight := 640]
      ShellButtons
        { leading = ShellButton {label = "_Back", clicked = dispatch DiscardPlan}
        , primary = ShellButton {label = "_Start", clicked = dispatch ConfirmPlan}
        }
      [saveBtn]
      stack
  let sheet = Sheet {dialog = shell.dialog, startBtn = shell.primaryButton, saveBtn, stack, errorPage, body}
  phaseCell <- newCell (renderPhase sheet)
  openControl <- dialog shell.dialog window (pure ())
  paintOpen <- bind openControl (closing (dispatch DiscardPlan))
  pure PlanSheet {phaseCell, paintOpen}

data Sheet = Sheet
  { dialog :: Adw.Dialog
  , startBtn :: Gtk.Button
  , saveBtn :: Gtk.Button
  , stack :: Gtk.Stack
  , errorPage :: Adw.StatusPage
  , body :: ReadyBody
  }

newStackPages :: Gtk.ScrolledWindow -> IO (Gtk.Stack, Adw.StatusPage)
newStackPages ready = do
  stack <- new Gtk.Stack []
  planningPage <- new Adw.StatusPage [#title := "Reading the Folder…", #description := "No file has been changed"]
  spinner <-
    new
      Gtk.Spinner
      [ #spinning := True
      , #widthRequest := 32
      , #heightRequest := 32
      , #halign := Gtk.AlignCenter
      , #accessibleRole := Gtk.AccessibleRolePresentation
      ]
  Adw.statusPageSetChild planningPage (Just spinner)
  errorPage <- new Adw.StatusPage [#title := "The Plan Could Not Be Made"]
  void (Gtk.stackAddNamed stack planningPage (Just "planning"))
  void (Gtk.stackAddNamed stack ready (Just "ready"))
  void (Gtk.stackAddNamed stack errorPage (Just "error"))
  pure (stack, errorPage)

renderPhase :: Sheet -> Maybe PhaseView -> IO ()
renderPhase sheet mPhaseView = forM_ mPhaseView $ \view -> do
  forM_ view.title (\title -> set sheet.dialog [#title := title])
  forM_ view.body (renderReadyBody sheet.body)
  escaped <- GLib.markupEscapeText view.problem (-1)
  set sheet.errorPage [#description := escaped]
  set sheet.startBtn [#sensitive := view.startEnabled]
  set sheet.saveBtn [#sensitive := view.saveEnabled]
  Gtk.stackSetVisibleChildName sheet.stack (sheetPageName view.page)

sheetPageName :: SheetPage -> Text
sheetPageName = \case
  PlanningPage -> "planning"
  ReadyPage -> "ready"
  ErrorPage -> "error"

data ReadyBody = ReadyBody
  { scroll :: Gtk.ScrolledWindow
  , summaryGroup :: Adw.PreferencesGroup
  , summaryRows :: IORef (Vector Adw.ActionRow)
  , targetGroup :: Adw.PreferencesGroup
  , targetRows :: IORef (Vector Adw.ActionRow)
  , findingGroup :: Adw.PreferencesGroup
  , findingRows :: IORef (Vector Adw.ActionRow)
  , scriptExpander :: Adw.ExpanderRow
  , scriptRows :: IORef (Vector Adw.ActionRow)
  , seal :: SealControls
  }

newReadyBody :: SealControls -> IO ReadyBody
newReadyBody seal = do
  readyBox <- paddedBox Gtk.OrientationVertical 18 18
  summaryGroup <- new Adw.PreferencesGroup [#title := "This Job"]
  targetGroup <- new Adw.PreferencesGroup [#title := "Destinations"]
  findingGroup <- new Adw.PreferencesGroup [#title := "Findings"]
  Gtk.boxAppend readyBox summaryGroup
  Gtk.boxAppend readyBox seal.group
  Gtk.boxAppend readyBox targetGroup
  Gtk.boxAppend readyBox findingGroup
  scriptGroup <- new Adw.PreferencesGroup [#title := "Details"]
  scriptExpander <- new Adw.ExpanderRow [#title := "Steps", #expanded := False]
  Adw.preferencesGroupAdd scriptGroup scriptExpander
  Gtk.boxAppend readyBox scriptGroup
  scroll <- new Gtk.ScrolledWindow [#child := readyBox, #hscrollbarPolicy := Gtk.PolicyTypeNever, #vexpand := True]
  summaryRows <- newIORef V.empty
  targetRows <- newIORef V.empty
  findingRows <- newIORef V.empty
  scriptRows <- newIORef V.empty
  pure
    ReadyBody
      { scroll
      , summaryGroup
      , summaryRows
      , targetGroup
      , targetRows
      , findingGroup
      , findingRows
      , scriptExpander
      , scriptRows
      , seal
      }

renderReadyBody :: ReadyBody -> BodyView -> IO ()
renderReadyBody body view = do
  renderRows body.summaryGroup body.summaryRows view.summary
  renderRows body.targetGroup body.targetRows view.targets
  renderRows body.findingGroup body.findingRows view.findings
  renderActionRows body.scriptRows (InExpander body.scriptExpander) (V.map newRow view.script)
  renderSealChoice body.seal view.seal

data SealControls = SealControls
  { group :: Adw.PreferencesGroup
  , sealSwitch :: Adw.SwitchRow
  , sealAnywaySwitch :: Adw.SwitchRow
  , existingRow :: Adw.ActionRow
  , paintChoice :: (Bool, Bool) -> IO ()
  , paintExisting :: Maybe Offload.ExistingCopy -> IO ()
  }

newSealGroup :: (UiMessage -> IO ()) -> IO SealControls
newSealGroup dispatch = do
  group <- new Adw.PreferencesGroup [#title := "Before Copying"]
  sealSwitch <- new Adw.SwitchRow [#title := "Seal the media source first"]
  sealAnywaySwitch <- new Adw.SwitchRow [#title := "Copy anyway if the seal finds a problem", #active := False]
  resumeButton <- new Gtk.CheckButton [#label := "Resume", #valign := Gtk.AlignCenter]
  replaceButton <- new Gtk.CheckButton [#label := "Replace", #valign := Gtk.AlignCenter]
  Gtk.checkButtonSetGroup replaceButton (Just resumeButton)
  existingRow <- new Adw.ActionRow [#title := "Existing copy", #subtitle := "a destination already holds part of this media source"]
  Adw.actionRowAddSuffix existingRow resumeButton
  Adw.actionRowAddSuffix existingRow replaceButton
  Adw.preferencesGroupAdd group existingRow
  Adw.preferencesGroupAdd group sealSwitch
  Adw.preferencesGroupAdd group sealAnywaySwitch
  paintChoice <-
    bind
      (pair (switchRow sealSwitch) (switchRow sealAnywaySwitch))
      (\(sealing, anyway) -> dispatch (SetSealFirst (sealChoice sealing anyway)))
  paintExisting <-
    bind
      (checkRadio [(Offload.Resume, resumeButton), (Offload.Replace, replaceButton)])
      (mapM_ (dispatch . SetExistingCopy))
  pure SealControls {group, sealSwitch, sealAnywaySwitch, existingRow, paintChoice, paintExisting}

renderSealChoice :: SealControls -> SealView -> IO ()
renderSealChoice seal view = do
  set seal.sealSwitch [#subtitle := view.subtitle, #sensitive := view.sealable]
  set seal.sealAnywaySwitch [#visible := view.policyShown]
  seal.paintChoice (view.sealing, view.anyway)
  seal.paintExisting view.existing
  Gtk.widgetSetVisible seal.existingRow view.existingShown
  Gtk.widgetSetVisible seal.group view.shown

renderPlanSheet :: PlanSheet -> Model -> IO ()
renderPlanSheet widgets current = do
  renderCell widgets.phaseCell (phaseView current.wording current.planPhase)
  widgets.paintOpen (current.planPhase /= Idle)

renderRows :: Adw.PreferencesGroup -> IORef (Vector Adw.ActionRow) -> Vector RowView -> IO ()
renderRows group rowsRef wanted = do
  renderActionRows rowsRef (InGroup group) (V.map newRow wanted)
  Gtk.widgetSetVisible group (not (V.null wanted))
