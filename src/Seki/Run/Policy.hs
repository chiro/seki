{-# LANGUAGE LambdaCase #-}

{- | The runtime policy that owns 'CoreState' and executes action intents.

River callbacks and key-binding presses append core events to one queue, so
their arrival order is kept across kinds. The startup hook joins the queue
once per process, right after the first output's event, so it sees an
attached state and outlives later detach and reattach. A restarted process
runs it again; 'Seki.Internal.Core.Action.spawnOnce' is what keeps its
launches from repeating. Each @manage_start@ drains the
queue into the core state, giving each new window the properties the
inventory holds by then, launches spawned commands, and sends close
requests in the manage sequence. Queued events read the inventory, the
boxes the last render showed, and the op river runs on each seat when the
drain begins, so a pointer press starts from what is on screen and input
for an op river no longer runs is dropped. While an output is attached, every manage
sequence then marks the current screen's output as the layer-shell default.
The request is idempotent, and river forgets the default when that output's
layer-shell object is destroyed, so it is sent every time rather than on
change.
-}
module Seki.Run.Policy (
  PolicyConfig (..),
  PolicyError (..),
  parseResizeEdges,
  Policy,
  newPolicy,
  ExternalInput (..),
  policyIngress,
  configureBuild,
  configureBuildFailure,
  configureStartupBuild,
  recordPolicyRecoveryFailure,
  policyBuildStatus,
  policyValidatedTarget,
  policyCanBuild,
  observePolicy,
  closePolicy,
  policyTagsOf,
  policyScratchpadNames,
  policyRuntimeHandlers,
  readPolicyState,
  readRestoreState,
  liveInventoryOf,
  launchDetached,
  newDetachedLauncher,
)
where

import Control.Concurrent (forkIO, forkIOWithUnmask, threadDelay)
import Control.Concurrent.STM (TMVar, atomically, check, modifyTVar', newTVarIO, readTVar, tryPutTMVar)
import Control.Exception (IOException, finally, mask_, onException, try)
import Control.Monad (unless, void, when)
import Data.Aeson (Value, encode)
import Data.Bits (complement, (.&.))
import Data.Bool (bool)
import Data.ByteString.Lazy.Char8 qualified as Lazy
import Data.Foldable (find)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word32)
import Seki.Internal.Core.Action (Action, Intent (..))
import Seki.Internal.Core.Event (CoreEvent (..), drainCoreWithScratchpads)
import Seki.Internal.Core.Geometry (OutputRect (..), Point (..), Rect, mkRect, mkSize, rectX, rectY, translate)
import Seki.Internal.Core.Layout (LayoutClass)
import Seki.Internal.Core.ManageHook (DimensionsHint (..), ManageHook, WindowProps (..), noWindowProps)
import Seki.Internal.Core.PointerOp (HEdge (..), OpId, OpInput (..), OpKind (..), OpOrigin (..), OpRequest (..), ResizeEdges (..), SeatId (..), SizeBounds (..), VEdge (..), noSizeBounds)
import Seki.Internal.Core.Restore (LiveInventory (..), OutputKey (..), RestoreState, WindowKey (..), describeRestoreNote, restoreCore, saveCore)
import Seki.Internal.Core.Scene (BorderColor (..), DesiredScene (..), OutputArea (..), SceneStyle (..), planScene)
import Seki.Internal.Core.Scratchpad.Types (Scratchpad (..), validateScratchpads)
import Seki.Internal.Core.StackSet (FloatGeom (..), OutputId (..), Screen (..), StackSet (..), WindowId (..), Workspace (..), integrate')
import Seki.Internal.Core.State (CoreState (..), WorkspaceTag, WorkspaceTagError, Workspaces (..), newCoreState)
import Seki.Internal.Input (InputRule (..), SettingError, validateInputSetting)
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Protocol.RiverXkbBindingsV1 qualified as Xkb
import Seki.Run.BuildSession
import Seki.Run.ConfigBuild (BuildContext, BuildOutput (..), ValidatedTarget)
import Seki.Run.External
import Seki.Run.InputSnapshot (inputStatusValue)
import Seki.Run.Inventory (RiverDimensionsHint (..), RiverInventory, RiverOutputState (..), RiverPoint (..), RiverRectangle (..), RiverWindowState (..), lookupRiverOutput, lookupRiverOutputByShellSurface, lookupRiverWindow, riverInventoryOutputs, riverInventoryWindows, riverOutputRectangle)
import Seki.Run.Log (writeLogLine)
import Seki.Run.Phase (ManageM, RenderM, closeWindow)
import Seki.Run.Pointer (RiverPointerBinding (..))
import Seki.Run.Reconcile (ReconcileState, emptyReconcileState, reconcileManage, reconcileRender, reconciledBoxes, reconciledOps)
import Seki.Run.Restart (RestartRefusal, RestartTarget (..), describeRefusal)
import Seki.Run.River (RiverWindowManagerHandlers (..))
import Seki.Run.Runtime (ManageOutcome (..), PointerBindingEvent (..), RenderOutcome (..), RiverRuntimeHandlers (..), RiverRuntimeSnapshot (..))
import Seki.Run.Xkb (RiverKeyBinding (..))
import Seki.Wire.Connection.ObjectTable (Object, objectId)
import Seki.Wire.Types (mkObjectId, objectIdValue)
import System.Exit (ExitCode)
import System.Process (CreateProcess (..), StdStream (NoStream), createProcess, getProcessExitCode, proc)
import System.Timeout (timeout)

data PolicyConfig i l = PolicyConfig
  { policyScratchpads :: [Scratchpad]
  , policyInputRules :: [InputRule]
  , policyLayout :: l
  , policyTags :: [i]
  , policyBindings :: [(RiverKeyBinding, Action i l ())]
  , policySceneStyle :: SceneStyle
  , policyLaunch :: String -> IO ()
  -- ^ Runs while a manage sequence is prepared, so it must not block; see 'launchDetached'.
  , policyManageHook :: ManageHook i l
  , policyStartupHook :: Action i l ()
  -- ^ Queued once per process, right after the first output arrives.
  , policyPointerBindings :: [(RiverPointerBinding, OpKind)]
  , policyRestore :: Maybe (RestoreState i)
  -- ^ Applied once, at the first manage sequence, when the inventory first holds every identifier.
  , policyCheckRestart :: RestartTarget -> IO (Either RestartRefusal ())
  -- ^ Preflight the selected target before considering stop; accepted ingress must also drain.
  , policyLog :: String -> IO ()
  }

data PolicyError i
  = PolicyInvalidScratchpads String
  | PolicyInvalidInputSetting SettingError
  | PolicyInvalidSceneStyle SceneStyle
  | PolicyTagError (WorkspaceTagError i)
  | PolicyBindingConflict RiverKeyBinding
  | PolicyInvalidModifiers RiverKeyBinding
  | PolicyPointerBindingConflict RiverPointerBinding
  | PolicyInvalidPointerModifiers RiverPointerBinding
  deriving (Eq, Show)

-- | What a queued event reads when the drain begins.
data DrainView = DrainView
  { drainInventory :: RiverInventory
  , drainShownBox :: WindowId -> Maybe OutputRect
  {- ^ The content box the last render showed, relative to the output that
  shows the window's workspace before the drain.
  -}
  , drainRiverOp :: SeatId -> Maybe OpId
  -- ^ The op river runs, not the op the core wants.
  }

data ExternalInput i l = ExternalInput (Action i l ()) (Maybe (TMVar Integer))

closePolicy :: Policy i l -> IO ()
closePolicy policy = do
  closeIngress (ingressHandle (policyIngress policy))
  readIORef (policyBuild policy) >>= mapM_ closeBuildSession

policyScratchpadNames :: Policy i l -> [String]
policyScratchpadNames = map scratchpadName . policyScratchpads . policyConfig

policyTagsOf :: Policy i l -> [i]
policyTagsOf = policyTags . policyConfig

observePolicy :: Policy i l -> (Integer -> CoreState i l -> RiverRuntimeSnapshot -> IO ()) -> IO ()
observePolicy policy = writeIORef (policyObserver policy)

configureBuild :: Policy i l -> BuildContext -> IO ()
configureBuild policy context = newBuildSessionWith (policyBuildOutput policy) (signalExternal (policyIngress policy)) context >>= writeIORef (policyBuild policy) . Just

configureBuildFailure :: Policy i l -> String -> IO ()
configureBuildFailure policy message = newUnavailableBuildSessionWith (policyBuildOutput policy) (signalExternal (policyIngress policy)) message >>= writeIORef (policyBuild policy) . Just

policyBuildOutput :: Policy i l -> BuildOutput
policyBuildOutput policy = BuildOutput emit (mapM_ emit . lines . Text.unpack . decodeUtf8With lenientDecode)
 where
  emit line = policyLog (policyConfig policy) (fromMaybe line (stripPrefix "seki: " line))

-- | Trigger one build automatically on the first manage sequence.
configureStartupBuild :: Policy i l -> IO ()
configureStartupBuild policy = writeIORef (policyStartupBuild policy) True

recordPolicyRecoveryFailure :: Policy i l -> String -> IO ()
recordPolicyRecoveryFailure policy message = readIORef (policyBuild policy) >>= mapM_ (`recordRecoveryFailure` message)

policyCanBuild :: Policy i l -> IO Bool
policyCanBuild policy = isJust <$> readIORef (policyBuild policy)

policyBuildStatus :: Policy i l -> IO (Maybe Value)
policyBuildStatus policy = readIORef (policyBuild policy) >>= traverse buildStatus

policyValidatedTarget :: Policy i l -> IO (Maybe ValidatedTarget)
policyValidatedTarget policy = readIORef (policyBuild policy) >>= maybe (pure Nothing) readyTarget

data Policy i l = Policy
  { policyConfig :: PolicyConfig i l
  , policyState :: IORef (PolicyState i l)
  , policyIngress :: ExternalIngress (ExternalInput i l)
  , policyBuild :: IORef (Maybe BuildSession)
  , policyStartupBuild :: IORef Bool
  , policyObserver :: IORef (Integer -> CoreState i l -> RiverRuntimeSnapshot -> IO ())
  }

data PolicyState i l = PolicyState
  { stateCore :: CoreState i l
  , stateReconcile :: ReconcileState
  , stateLifecycle :: PolicyLifecycle i
  , stateQueue :: [DrainView -> Maybe (CoreEvent i l)]
  -- ^ Newest first.
  , statePendingStartup :: Maybe (Action i l ())
  -- ^ The startup hook until an output arrives.
  , stateDrainedInventory :: LiveInventory
  {- ^ The keys the last drain saw. River closes every window when it
  processes stop, so the inventory at the session's end has none.
  -}
  , stateLastInputStatus :: Maybe Value
  }

-- | Whether a manage sequence has planned a scene yet.
data PolicyLifecycle i
  = -- | Holds the saved state that the first manage sequence restores.
    AwaitingFirstManage (Maybe (RestoreState i))
  | -- | The number of manage sequences so far, the scene the last one planned, and any restart in progress.
    ActiveSession !Integer DesiredScene HandoverGoal

data HandoverGoal
  = KeepRunning
  | -- | Stop for the recorded target once every accepted external input has been applied.
    DrainForRecordedRestart

-- | Validate tags, binding identities and modifiers, border width, and premultiplied colors before connecting.
newPolicy :: (WorkspaceTag i) => PolicyConfig i l -> IO (Either (PolicyError i) (Policy i l))
newPolicy config = traverse cells (initialPolicyState config)
 where
  cells st = Policy config <$> newIORef st <*> newExternalIngress <*> newIORef Nothing <*> newIORef False <*> newIORef (\_ _ _ -> pure ())

initialPolicyState :: (WorkspaceTag i) => PolicyConfig i l -> Either (PolicyError i) (PolicyState i l)
initialPolicyState config
  | Left message <- validateScratchpads (policyScratchpads config) = Left (PolicyInvalidScratchpads message)
  | Left e <- mapM_ validateInputSetting (concatMap ruleSettings (policyInputRules config)) = Left (PolicyInvalidInputSetting e)
  | not validStyle = Left (PolicyInvalidSceneStyle style)
  | binding : _ <- filter invalidModifiers (map fst (policyBindings config)) = Left (PolicyInvalidModifiers binding)
  | binding : _ <- filter (invalidBits . riverPointerModifiers) (map fst (policyPointerBindings config)) = Left (PolicyInvalidPointerModifiers binding)
  | Just binding <- firstRepeat [] (map fst (policyPointerBindings config)) = Left (PolicyPointerBindingConflict binding)
  | otherwise = case newCoreState (policyLayout config) (policyTags config) of
      Left e -> Left (PolicyTagError e)
      Right st -> case firstRepeat [] (map fst (policyBindings config)) of
        Just binding -> Left (PolicyBindingConflict binding)
        Nothing ->
          Right
            PolicyState
              { stateCore = st{coreScratchpadDefinitions = Map.fromList [(scratchpadName p, (scratchpadCommand p, FloatAt (scratchpadGeometry p))) | p <- policyScratchpads config]}
              , stateReconcile = emptyReconcileState
              , stateLifecycle = AwaitingFirstManage (policyRestore config)
              , stateQueue = []
              , statePendingStartup = Just (policyStartupHook config)
              , stateDrainedInventory = LiveInventory Map.empty Map.empty
              , stateLastInputStatus = Nothing
              }
 where
  -- River excludes capslock and numlock bits from its modifier enum.
  invalidModifiers = invalidBits . riverKeyBindingModifiers
  invalidBits modifiers = River.riverSeatV1ModifiersFlagsValue modifiers .&. complement 0xed /= 0
  style = policySceneStyle config
  validStyle = sceneBorderWidth style >= 0 && validColor (sceneFocusedColor style) && validColor (sceneUnfocusedColor style)
  validColor (BorderColor r g b a) = all (<= a) [r, g, b]

firstRepeat :: (Eq a) => [a] -> [a] -> Maybe a
firstRepeat _ [] = Nothing
firstRepeat seen (x : xs)
  | x `elem` seen = Just x
  | otherwise = firstRepeat (x : seen) xs

policyRuntimeHandlers :: (Eq i, Show i, LayoutClass l) => Policy i l -> RiverRuntimeHandlers
policyRuntimeHandlers policy =
  RiverRuntimeHandlers
    { riverInputRules = policyInputRules (policyConfig policy)
    , riverExternalIngress = Just (ingressHandle (policyIngress policy))
    , riverProtocolHandlers =
        RiverWindowManagerHandlers
          { handleRiverWindowManagerEvent = \_ _ -> pure ()
          , handleRiverWindowCreated = \window -> enqueueWith (WindowCreated (windowIdOf window) . windowProps window . drainInventory)
          , handleRiverWindowEvent = \window -> \case
              River.RiverWindowV1Closed -> enqueue (WindowClosed (windowIdOf window))
              River.RiverWindowV1FullscreenRequested _ -> enqueue (FullscreenRequested (windowIdOf window))
              River.RiverWindowV1ExitFullscreenRequested -> enqueue (ExitFullscreenRequested (windowIdOf window))
              River.RiverWindowV1PointerMoveRequested seat -> enqueueWith (startOp FromClient Move (SeatId (objectIdValue seat)) (windowIdOf window))
              River.RiverWindowV1PointerResizeRequested seat edges
                | Just parsed <- parseResizeEdges edges -> enqueueWith (startOp FromClient (Resize parsed) (SeatId (objectIdValue seat)) (windowIdOf window))
              _ -> pure ()
          , handleRiverOutputCreated = update . outputArrived . outputIdOf
          , handleRiverOutputEvent = \output -> \case
              River.RiverOutputV1Removed -> enqueue (OutputRemoved (outputIdOf output))
              _ -> pure ()
          , handleRiverSeatCreated = \_ -> pure ()
          , handleRiverSeatEvent = \seat -> \case
              River.RiverSeatV1WindowInteraction window -> enqueue (WindowInteraction (WindowId (objectIdValue window)))
              River.RiverSeatV1ShellSurfaceInteraction shellSurface ->
                enqueueMaybe (fmap (OutputInteraction . outputIdOf . riverOutputObject) . lookupRiverOutputByShellSurface shellSurface . drainInventory)
              River.RiverSeatV1OpDelta dx dy -> enqueueWith (opInput seat (OpMoved dx dy))
              River.RiverSeatV1OpRelease -> enqueueWith (opInput seat OpReleased)
              River.RiverSeatV1Removed -> enqueue (SeatRemoved (seatIdOf seat))
              _ -> pure ()
          }
    , riverKeyBindings = map fst bindings
    , handleRiverKeyBindingEvent = \definition _ event ->
        case (event, lookup definition bindings) of
          (Xkb.RiverXkbBindingV1Pressed, Just action) -> enqueue (RunAction action)
          _ -> pure ()
    , riverPointerBindings = map fst pointerBindings
    , handleRiverPointerBindingEvent = \definition seat event ->
        case (event, lookup definition pointerBindings) of
          (PointerPressed (Just window), Just kind) -> enqueueWith (startOp FromBinding kind (seatIdOf seat) (windowIdOf window))
          (PointerReleased, Just _) -> enqueueWith (opInput seat OpReleased)
          _ -> pure ()
    , riverSequenceRecorder = Nothing
    , prepareRiverManagePlan = prepareManagePlan policy
    , prepareRiverRenderPlan = prepareRenderPlan policy
    }
 where
  bindings = policyBindings (policyConfig policy)
  pointerBindings = policyPointerBindings (policyConfig policy)
  startOp origin kind seat window view =
    StartOp (OpRequest seat window kind origin (drainShownBox view window) (sizeBounds window (drainInventory view)))
  opInput seat input view = OpInput (seatIdOf seat) (drainRiverOp view (seatIdOf seat)) input
  update f = atomicModifyIORef' (policyState policy) (\st -> (f st, ()))
  enqueueMaybe = update . queueEvent
  enqueueWith f = enqueueMaybe (Just . f)
  enqueue = enqueueWith . const

queueEvent :: (DrainView -> Maybe (CoreEvent i l)) -> PolicyState i l -> PolicyState i l
queueEvent event st = st{stateQueue = event : stateQueue st}

outputArrived :: OutputId -> PolicyState i l -> PolicyState i l
outputArrived o st = case statePendingStartup st of
  Nothing -> arrived
  Just hook -> (queueEvent (const (Just (RunAction hook))) arrived){statePendingStartup = Nothing}
 where
  arrived = queueEvent (const (Just (OutputCreated o))) st

prepareManagePlan :: (Eq i, Show i, LayoutClass l) => Policy i l -> RiverRuntimeSnapshot -> IO (ManageM ManageOutcome)
prepareManagePlan policy snapshot = do
  external <- drainExternal (policyIngress policy)
  build <- readIORef (policyBuild policy)
  (next, step) <- atomicModifyIORef' (policyState policy) $ \stored ->
    let result@(next, _) = stepManage config (isJust build) snapshot [action | ExternalInput action _ <- external] stored in (next, result)
  let revision = stepRevision step
  mapM_ (runEffect build) (stepEffects step)
  observer <- readIORef (policyObserver policy)
  observer revision (stateCore next) snapshot
  mapM_ (\cell -> atomically (tryPutTMVar cell revision)) [cell | ExternalInput _ (Just cell) <- external]
  outcome <- case stepFollowUp step of
    NoFollowUp -> pure KeepManaging
    EndRiverSession -> pure EndSession
    CheckRecordedTarget -> checkRestart (const abandonRestart) RecordedTarget
    CheckReadyTarget -> policyValidatedTarget policy >>= maybe (pure KeepManaging) (checkRestart (\refusal -> mapM_ (`refuseTarget` refusal) build) . CheckedTarget)
  when (outcome == KeepManaging) $ do
    owed <- atomicModifyIORef' (policyStartupBuild policy) (False,)
    when owed $ unless (RequestBuild `elem` stepEffects step) (mapM_ requestBuild build)
  pure (outcome <$ stepPlan step)
 where
  config = policyConfig policy
  runEffect build = \case
    LogLine line -> policyLog config line
    RequestBuild -> mapM_ requestBuild build
    LaunchCommand command -> policyLaunch config command
  abandonRestart = atomicModifyIORef' (policyState policy) $ \st -> case stateLifecycle st of
    AwaitingFirstManage _ -> (st, ())
    ActiveSession revision scene _ -> (st{stateLifecycle = ActiveSession revision scene KeepRunning}, ())
  checkRestart refused target =
    policyCheckRestart config target >>= \case
      Left refusal -> KeepManaging <$ (policyLog config ("restart refused: " <> describeRefusal refusal) >> refused (describeRefusal refusal))
      Right () -> bool KeepManaging StopManaging <$> sealExternal (policyIngress policy)

data ManageStep = ManageStep
  { stepRevision :: Integer
  , stepEffects :: [ManageEffect]
  , stepFollowUp :: ManageFollowUp
  , stepPlan :: ManageM ()
  }

data ManageEffect = LogLine String | RequestBuild | LaunchCommand String deriving (Eq)

-- | What the policy does once a manage plan is ready.
data ManageFollowUp
  = NoFollowUp
  | CheckReadyTarget
  | CheckRecordedTarget
  | -- | Ending the session makes a restart moot, so no target is checked or built.
    EndRiverSession

stepManage ::
  (Eq i, Show i, LayoutClass l) =>
  PolicyConfig i l ->
  Bool ->
  RiverRuntimeSnapshot ->
  [Action i l ()] ->
  PolicyState i l ->
  (PolicyState i l, ManageStep)
stepManage config canBuild snapshot external stored = (next, ManageStep revision effects followUp (mapM_ closeWindow (mapMaybe liveWindow (planClose intents)) >> plan))
 where
  inventory = riverRuntimeInventory snapshot
  inputStatus = inputStatusValue (riverRuntimeInput snapshot)
  (pending, revision, goal) = case stateLifecycle stored of
    AwaitingFirstManage saved -> (saved, 1, KeepRunning)
    ActiveSession completed _ current -> (Nothing, completed + 1, current)
  previous = stateReconcile stored
  (unordered, notes) = maybe (stateCore stored, []) (\saved -> restoreCore (liveInventoryOf inventory) saved (stateCore stored)) pending
  restored = unordered{coreScreenOrder = screenOrder inventory}
  view = DrainView inventory (shownBox restored previous) (`Map.lookup` reconciledOps previous)
  events = reverse (mapMaybe ($ view) (stateQueue stored))
  (st, raised) = drainCoreWithScratchpads (policyScratchpads config) (policyManageHook config) (events <> map RunAction external) restored
  intents = interpretIntents raised
  scene =
    planScene
      (policySceneStyle config)
      st
      (Map.fromList [(outputIdOf (riverOutputObject o), OutputArea bounds area) | o <- riverInventoryOutputs inventory, Just bounds <- [outputRect o], Just area <- [riverOutputUsableArea o]])
      (Map.fromList [(windowIdOf (riverWindowObject w), WindowId . objectIdValue <$> riverWindowParent w) | w <- riverInventoryWindows inventory])
  reclaim = planReclaim intents || any isInteraction events || isJust pending
  (reconciled, plan) = reconcileManage reclaim scene snapshot previous
  next =
    stored
      { stateCore = st
      , stateReconcile = reconciled
      , stateLifecycle = ActiveSession revision scene handover
      , stateQueue = []
      , stateDrainedInventory = liveInventoryOf inventory
      , stateLastInputStatus = Just inputStatus
      }
  effects =
    [LogLine ("input: " <> Lazy.unpack (encode inputStatus)) | not (null (policyInputRules config)), stateLastInputStatus stored /= Just inputStatus]
      <> map (LogLine . ("restore: " <>) . describeRestoreNote) notes
      <> buildRequest
      <> map LaunchCommand (planLaunch intents)
      <> map LogLine (planNotices intents)
      <> [LaunchCommand command | (_, _, command) <- planPads intents]
  handover
    | planExit intents = KeepRunning
    | not canBuild && planRestart intents = DrainForRecordedRestart
    | otherwise = goal
  (buildRequest, followUp)
    | planExit intents = ([], EndRiverSession)
    | canBuild = if planRestart intents then ([RequestBuild], NoFollowUp) else ([], CheckReadyTarget)
    | otherwise = case handover of
        DrainForRecordedRestart -> ([], CheckRecordedTarget)
        KeepRunning -> ([], NoFollowUp)
  liveWindow (WindowId w) =
    riverWindowObject <$> (mkObjectId w >>= (`lookupRiverWindow` inventory))
  isInteraction WindowInteraction{} = True
  isInteraction OutputInteraction{} = True
  isInteraction (StartOp request) = reqOrigin request == FromBinding
  isInteraction _ = False
  shownBox core reconciledState w = do
    rect <- Map.lookup w (reconciledBoxes reconciledState)
    OutputId o <- workspaceOutput core w
    origin <- mkObjectId o >>= (`lookupRiverOutput` inventory) >>= outputRect
    either (const Nothing) (Just . OutputRect) (translate (negate (rectX origin)) (negate (rectY origin)) rect)

-- | Every intent's effect on a manage sequence, in order.
data IntentPlan = IntentPlan
  { planPads :: [(String, Integer, String)]
  , planNotices :: [String]
  , planLaunch :: [String]
  , planClose :: [WindowId]
  , planReclaim :: Bool
  , planRestart :: Bool
  , planExit :: Bool
  }

-- | A case over every 'Intent', so a new one cannot be silently ignored.
interpretIntents :: [Intent] -> IntentPlan
interpretIntents = foldr add (IntentPlan [] [] [] [] False False False)
 where
  add intent plan = case intent of
    LaunchScratchpad name generation command -> plan{planPads = (name, generation, command) : planPads plan}
    ScratchpadNotice message -> plan{planNotices = message : planNotices plan}
    Spawn cmd -> plan{planLaunch = cmd : planLaunch plan}
    CloseWindow w -> plan{planClose = w : planClose plan}
    ReclaimFocus -> plan{planReclaim = True}
    Restart -> plan{planRestart = True}
    ExitSession -> plan{planExit = True}

-- | The output that shows the window's workspace.
workspaceOutput :: CoreState i l -> WindowId -> Maybe OutputId
workspaceOutput st w = case coreWorkspaces st of
  AttachedState ss _ -> output <$> find ((w `elem`) . integrate' . stack . workspace) (current ss : visible ss)
  HeadlessState _ -> Nothing

-- | The window's dimensions hint now, which can differ from the one it was created with.
sizeBounds :: WindowId -> RiverInventory -> SizeBounds
sizeBounds (WindowId w) inventory = case mkObjectId w >>= (`lookupRiverWindow` inventory) >>= riverWindowDimensionsHint of
  Just (RiverDimensionsHint minW minH maxW maxH) -> SizeBounds minW minH maxW maxH
  Nothing -> noSizeBounds

{- | River's resize edges, or 'Nothing' for none, unknown bits, or both
opposite edges, which river never sends.
-}
parseResizeEdges :: River.RiverWindowV1EdgesFlags -> Maybe ResizeEdges
parseResizeEdges (River.RiverWindowV1EdgesFlags bits)
  | bits .&. complement 15 /= 0 = Nothing
  | otherwise = case (side 4 8 LeftEdge RightEdge, side 1 2 TopEdge BottomEdge) of
      (Right (Just h), Right (Just v)) -> Just (Corner h v)
      (Right (Just h), Right Nothing) -> Just (Horizontal h)
      (Right Nothing, Right (Just v)) -> Just (Vertical v)
      _ -> Nothing
 where
  side :: Word32 -> Word32 -> e -> e -> Either () (Maybe e)
  side near far nearEdge farEdge = case (bits .&. near /= 0, bits .&. far /= 0) of
    (True, True) -> Left ()
    (True, False) -> Right (Just nearEdge)
    (False, True) -> Right (Just farEdge)
    (False, False) -> Right Nothing

{- | Before the first manage sequence no scene exists to render, so the plan
leaves every window as river has it and asks for that manage sequence.
-}
prepareRenderPlan :: Policy i l -> RiverRuntimeSnapshot -> IO (RenderM RenderOutcome)
prepareRenderPlan policy snapshot = do
  atomicModifyIORef' (policyState policy) $ \stored -> case stateLifecycle stored of
    AwaitingFirstManage _ -> (stored, pure (RenderOutcome True))
    ActiveSession _ scene _ ->
      let (next, plan) = reconcileRender (policySceneStyle (policyConfig policy)) scene snapshot (stateReconcile stored)
       in (stored{stateReconcile = next}, plan)

readPolicyState :: Policy i l -> IO (CoreState i l)
readPolicyState policy = stateCore <$> readIORef (policyState policy)

{- | The state to carry over, keyed by the inventory of the last drain: the
core holds exactly the windows that drain knew, while later events stay
queued.
-}
readRestoreState :: (Show l) => Policy i l -> IO (RestoreState i)
readRestoreState policy = (\stored -> saveCore (stateDrainedInventory stored) (stateCore stored)) <$> readIORef (policyState policy)

{- | The windows that have an identifier and the outputs that have a
@wl_output@ name. An identifier two windows share names neither, so both
are placed as new windows.
-}
liveInventoryOf :: RiverInventory -> LiveInventory
liveInventoryOf inventory =
  LiveInventory
    (Map.mapMaybe unique (Map.fromListWith (<>) [(WindowKey t, [windowIdOf (riverWindowObject w)]) | w <- riverInventoryWindows inventory, Just t <- [riverWindowIdentifier w]]))
    (Map.fromList [(OutputKey n, outputIdOf (riverOutputObject o)) | o <- riverInventoryOutputs inventory, Just n <- [riverOutputWlOutputName o]])
 where
  unique = \case
    [w] -> Just w
    _ -> Nothing

{- | Run a command through @/bin/sh -c@ without waiting for it. An outer
@/bin/sh@ starts the inner @/bin/sh@ in a new session with closed extra
descriptors and @/dev/null@ on stdin, then exits at once so the command
belongs to init or a subreaper rather than to seki: a restart's exec would
otherwise leave it a zombie, since the new image never reaps it. A forked
thread reaps the outer shell and reports on stderr when it cannot start; the
command's own exit status is not observed.
-}
launchDetached :: String -> IO ()
launchDetached = void . forkIO . runDetached

{- | Create a detached launcher paired with a bounded drain action. Each call
registers before returning so a restart can wait briefly for in-flight outer
shells to spawn and be reaped before @execve@.
-}
newDetachedLauncher :: IO (String -> IO (), Int -> IO ())
newDetachedLauncher = do
  inFlight <- newTVarIO (0 :: Int)
  let launch cmd = mask_ $ do
        atomically (modifyTVar' inFlight (+ 1))
        void (forkIOWithUnmask (\unmask -> unmask (runDetached cmd) `finally` atomically (modifyTVar' inFlight (subtract 1))))
          `onException` atomically (modifyTVar' inFlight (subtract 1))
      drain timeoutMicros =
        void . timeout timeoutMicros . atomically $ do
          pending <- readTVar inFlight
          check (pending == 0)
  pure (launch, drain)

runDetached :: String -> IO ()
runDetached cmd = do
  started <- try (createProcess detachedCommand)
  case started of
    Left e -> void (try @IOException (writeLogLine ("seki: launch failed: " <> show (e :: IOException))))
    Right (_, _, _, handle) -> reap (getProcessExitCode handle) 1000
 where
  detachedCommand =
    (proc "/bin/sh" ["-c", "/bin/sh -c \"$0\" </dev/null &", cmd])
      { std_in = NoStream
      , new_session = True
      , close_fds = True
      }
  -- waitForProcess would block every Haskell thread under the non-threaded
  -- RTS, so poll instead, backing off to once a second.
  reap :: IO (Maybe ExitCode) -> Int -> IO ()
  reap checkExit delay =
    checkExit >>= \case
      Just _ -> pure ()
      Nothing -> threadDelay delay >> reap checkExit (min 1000000 (delay * 2))

-- | A window closed before the drain has left the inventory and reports nothing.
windowProps :: Object River.RiverWindowV1 -> RiverInventory -> WindowProps
windowProps window inventory = maybe noWindowProps props (lookupRiverWindow (objectId window) inventory)
 where
  props w =
    WindowProps
      { propAppId = riverWindowAppId w
      , propTitle = riverWindowTitle w
      , propParent = WindowId . objectIdValue <$> riverWindowParent w
      , propDimensionsHint = hint <$> riverWindowDimensionsHint w
      }
  hint (RiverDimensionsHint minW minH maxW maxH) = DimensionsHint minW minH maxW maxH

seatIdOf :: Object River.RiverSeatV1 -> SeatId
seatIdOf = SeatId . rawId

windowIdOf :: Object River.RiverWindowV1 -> WindowId
windowIdOf = WindowId . rawId

{- | The outputs from left to right, then top to bottom, as
'Seki.Internal.Core.Action.screenWorkspace' counts them. An output river has
not placed yet is left out.
-}
screenOrder :: RiverInventory -> [OutputId]
screenOrder inventory = map snd (sort [((x, y), outputIdOf (riverOutputObject o)) | o <- riverInventoryOutputs inventory, Just (RiverPoint x y) <- [riverOutputPosition o]])

outputIdOf :: Object River.RiverOutputV1 -> OutputId
outputIdOf = OutputId . rawId

rawId :: Object interface -> Word32
rawId = objectIdValue . objectId

outputRect :: RiverOutputState -> Maybe Rect
outputRect output = do
  RiverRectangle x y width height <- riverOutputRectangle output
  either (const Nothing) Just (mkSize width height >>= mkRect (Point x y))
