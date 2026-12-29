{-# LANGUAGE LambdaCase #-}

-- | Owned river runtime startup and continuous Wayland event dispatch.
module Seki.Run.Runtime (
  RiverSession,
  riverWaylandSession,
  riverWindowManager,
  riverXkbBindings,
  riverLayerShell,
  readRiverInventory,
  readRiverSequencePhase,
  RiverKeyBindingState (..),
  RiverPointerBindingState (..),
  PointerBindingEvent (..),
  RiverSeatBindings (..),
  RiverLayerFocus (..),
  RiverRuntimeSnapshot (..),
  readRiverInputSnapshot,
  RiverInputSnapshot (..),
  readRiverSeatBindings,
  RiverRuntimeHandlers (..),
  RenderOutcome (..),
  ManageOutcome (..),
  RiverExit (..),
  RiverRuntimeError (..),
  openRiverSessionAt,
  runRiverSession,
  closeRiverSession,
)
where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Concurrent.STM (newEmptyTMVarIO)
import Control.Exception (finally, mask, onException)
import Control.Monad (void, when, (<=<))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE, withExceptT)
import Data.Either (fromRight)
import Data.Foldable (for_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import GHC.Clock (getMonotonicTimeNSec)
import Seki.Internal.Input (InputRule (..))
import Seki.Protocol.RiverLayerShellV1 qualified as LayerShell
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Protocol.RiverXkbBindingsV1 qualified as Xkb
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Run.Backdrop (BackdropGlobals (..), SeatCursor, bindBackdropGlobals, bindSeatCursor, createOutputBackdrop, destroyOutputBackdrop, destroySeatCursor)
import Seki.Run.External (IngressHandle, closeIngress, ingressWake)
import Seki.Run.Input (InputInventory, InputSession, bindInputNotify, closeInputSession, drainInputCompletions, inputSessionAvailable, openInputSession, readInputInventory, refreshInputOutputs)
import Seki.Run.Inventory (
  RiverInventory,
  RiverInventoryError (..),
  RiverOutputState (..),
  RiverWindowState (..),
  addRiverOutput,
  addRiverWindow,
  applyRiverLayerShellOutputEvent,
  applyRiverOutputEvent,
  applyRiverWindowEvent,
  applyWlOutputEvent,
  attachRiverOutputBackdrop,
  attachRiverOutputLayerShell,
  attachRiverOutputWlOutput,
  attachRiverWindowNode,
  emptyRiverInventory,
  lookupRiverOutput,
  lookupRiverWindow,
  riverInventoryOutputs,
 )
import Seki.Run.Latency
import Seki.Run.LayerShell (
  RiverLayerShellBootstrapError,
  bindRiverLayerShell,
  createRiverLayerShellOutput,
  createRiverLayerShellSeat,
  selectRiverLayerShellGlobal,
 )
import Seki.Run.ManageWake
import Seki.Run.Phase (
  ManageM,
  RenderM,
  enableKeyBinding,
  enablePointerBinding,
  runManageM,
  runRenderM,
  setKeyBindingLayoutOverride,
 )
import Seki.Run.Pointer (RiverPointerBinding, createRiverPointerBinding)
import Seki.Run.River (
  RiverBootstrapError,
  RiverWindowManagerHandlers (..),
  bindRiverWindowManager,
  selectRiverWindowManagerGlobal,
 )
import Seki.Run.Sequence (
  RiverSequenceCompletion (..),
  RiverSequenceError,
  RiverSequencePhase,
  RiverSequenceState,
  completeRiverSequence,
  initialRiverSequenceState,
  riverSequencePhase,
  startManageSequence,
  startRenderSequence,
 )
import Seki.Run.Startup (
  WaylandSession,
  WaylandStartupError,
  closeWaylandSession,
  openWaylandSessionAt,
  readWaylandGlobalCatalog,
  waylandConnection,
  waylandRegistry,
 )
import Seki.Run.Xkb (
  RiverKeyBinding (..),
  RiverXkbBootstrapError,
  bindRiverXkbBindings,
  createRiverKeyBinding,
  selectRiverXkbBindingsGlobal,
 )
import Seki.Wire.Binding (Interface, RequestEncoder, requestSince)
import Seki.Wire.Connection (
  Connection,
  ConnectionError,
  DispatchResult (..),
  dispatchNextEvent,
  eventRoute,
  submitInheritedObjectRequest,
  submitRequest,
 )
import Seki.Wire.Connection.ObjectTable (Object, ObjectLimit, objectId, objectVersion)
import Seki.Wire.Connection.Registry (RegistryError, bindGlobalWithRoute, globalNameFromWord, globalVersion, selectGlobal)
import Seki.Wire.Transport (ConnectionTarget, OwnedFd)
import Seki.Wire.Types (ObjectId)

-- | A synchronized Wayland session with its required river globals bound.
data RiverSession = RiverSession
  { riverWaylandSession :: WaylandSession
  , riverWindowManager :: Object River.RiverWindowManagerV1
  , riverXkbBindings :: Object Xkb.RiverXkbBindingsV1
  , riverLayerShell :: Object LayerShell.RiverLayerShellV1
  , riverEventLoopClaim :: MVar Bool
  , riverSequenceStatus :: IORef (Either RiverRuntimeError RiverSequenceState)
  , riverInventoryState :: IORef RiverInventory
  , riverSeatBindingsState :: IORef (Map ObjectId RiverSeatBindings)
  , riverSessionIngress :: Maybe IngressHandle
  , riverInputPolicy :: [InputRule]
  , riverInputSession :: IORef (Maybe InputSession)
  , riverLifecycle :: IORef Lifecycle
  , riverManageWake :: ManageWake
  }

{- | Where the manager object is in river's stop handshake: @stop@ is sent at
most once, and @finished@ ends the session after @destroy@, remembering
whether seki asked for it.
-}
data Lifecycle = Managing | Stopping | Finished Bool
  deriving (Eq)

{- | What the runtime sends after a manage sequence's @manage_finish@.
'EndSession' sends nothing to a manager older than version 4, which lacks
@exit_session@.
-}
data ManageOutcome = KeepManaging | StopManaging | EndSession
  deriving (Eq, Show)

-- | How a session ended without an error.
data RiverExit
  = -- | River closed the connection, or sent a @finished@ seki did not ask for.
    RiverEnded
  | -- | @finished@ answered seki's @stop@; @destroy@ was sent before the connection closed.
    RiverStopped
  deriving (Eq, Show)

data RiverKeyBindingState = RiverKeyBindingState
  { riverKeyBindingDefinition :: RiverKeyBinding
  , riverKeyBindingObject :: Object Xkb.RiverXkbBindingV1
  , riverKeyBindingInitialized :: Bool
  }
  deriving (Eq, Show)

data RiverPointerBindingState = RiverPointerBindingState
  { riverPointerBindingDefinition :: RiverPointerBinding
  , riverPointerBindingObject :: Object River.RiverPointerBindingV1
  , riverPointerBindingInitialized :: Bool
  }
  deriving (Eq, Show)

data RiverSeatBindings = RiverSeatBindings
  { riverBindingsSeat :: Object River.RiverSeatV1
  , riverSeatLayerShell :: Object LayerShell.RiverLayerShellSeatV1
  , riverSeatFocusRevision :: Integer
  -- ^ Advances whenever river may have moved the seat's keyboard focus on its own, so the reconciler stops trusting the focus it last sent.
  , riverSeatLayerFocus :: RiverLayerFocus
  , riverSeatKeyBindings :: [RiverKeyBindingState]
  , riverSeatPointerBindings :: [RiverPointerBindingState]
  , riverSeatPointerWindow :: Maybe (Object River.RiverWindowV1)
  -- ^ The window river last said the seat's pointer entered, until it leaves or closes.
  }
  deriving (Eq, Show)

-- | A pointer binding event, with the window under the seat's pointer at a press.
data PointerBindingEvent = PointerPressed (Maybe (Object River.RiverWindowV1)) | PointerReleased
  deriving (Eq, Show)

{- | Which kind of layer surface river last said owns the seat's keyboard.

The runtime only records river's latest @focus_exclusive@,
@focus_non_exclusive@, or @focus_none@. The WP6 reconciler applies the
M1-D01 rules from it, since focus requests and borders are generated there.
-}
data RiverLayerFocus
  = RiverLayerFocusNone
  | RiverLayerFocusExclusive
  | RiverLayerFocusNonExclusive
  deriving (Eq, Show)

-- | The runtime requests another manage sequence only after render_finish succeeds.
newtype RenderOutcome = RenderOutcome {renderNeedsManage :: Bool} deriving (Eq, Show)

-- | Pure inputs available to runtime manage and render planning.
data RiverRuntimeSnapshot = RiverRuntimeSnapshot
  { riverRuntimeInventory :: RiverInventory
  , riverRuntimeInput :: RiverInputSnapshot
  , riverRuntimeSeatBindings :: [RiverSeatBindings]
  }
  deriving (Eq, Show)

data RiverRuntimeHandlers = RiverRuntimeHandlers
  { riverInputRules :: [InputRule]
  , riverExternalIngress :: Maybe IngressHandle
  , riverProtocolHandlers :: RiverWindowManagerHandlers
  , riverKeyBindings :: [RiverKeyBinding]
  , handleRiverKeyBindingEvent :: RiverKeyBinding -> Object Xkb.RiverXkbBindingV1 -> Xkb.RiverXkbBindingV1Event OwnedFd -> IO ()
  , riverPointerBindings :: [RiverPointerBinding]
  , handleRiverPointerBindingEvent :: RiverPointerBinding -> Object River.RiverSeatV1 -> PointerBindingEvent -> IO ()
  , riverSequenceRecorder :: Maybe Recorder
  , prepareRiverManagePlan :: RiverRuntimeSnapshot -> IO (ManageM ManageOutcome)
  , prepareRiverRenderPlan :: RiverRuntimeSnapshot -> IO (RenderM RenderOutcome)
  }

data RiverRuntimeError
  = RiverRuntimeStartupError WaylandStartupError
  | RiverRuntimeBootstrapError RiverBootstrapError
  | RiverRuntimeXkbBootstrapError RiverXkbBootstrapError
  | RiverRuntimeLayerShellBootstrapError RiverLayerShellBootstrapError
  | RiverRuntimeConnectionError ConnectionError
  | RiverRuntimeRegistryError RegistryError
  | RiverRuntimeInventoryError RiverInventoryError
  | RiverRuntimeSeatAlreadyTracked ObjectId
  | RiverRuntimeSeatNotTracked ObjectId
  | RiverRuntimeSeatHandleMismatch ObjectId
  | RiverRuntimeXkbGlobalUnavailable
  | RiverRuntimeLayerShellGlobalUnavailable
  | RiverRuntimeSequenceError RiverSequenceError
  | RiverRuntimeEventLoopAlreadyOwned
  | RiverRuntimeWindowManagerUnavailable
  deriving (Eq, Show)

-- | Open an explicit Wayland target and bind required river globals.
openRiverSessionAt ::
  ConnectionTarget ->
  ObjectLimit ->
  RiverRuntimeHandlers ->
  IO (Either RiverRuntimeError RiverSession)
openRiverSessionAt target limit =
  openRiverSessionWith (openWaylandSessionAt target limit)

openRiverSessionWith ::
  IO (Either WaylandStartupError WaylandSession) ->
  RiverRuntimeHandlers ->
  IO (Either RiverRuntimeError RiverSession)
openRiverSessionWith openWayland runtimeHandlers =
  mask $ \restore -> do
    restore openWayland >>= \case
      Left errorValue -> pure (Left (RiverRuntimeStartupError errorValue))
      Right wayland -> do
        sequenceStatus <- newIORef (Right initialRiverSequenceState)
        inventoryState <- newIORef emptyRiverInventory
        managerState <- newIORef Nothing
        xkbGlobalState <- newIORef Nothing
        layerShellGlobalState <- newIORef Nothing
        backdropGlobalsState <- newIORef Nothing
        seatBindingsState <- newIORef Map.empty
        seatCursorState <- newIORef Map.empty
        lifecycle <- newIORef Managing
        inputSession <- newIORef Nothing
        manageWake <- newIORef Nothing
        let checkedHandlers =
              sequenceCheckedHandlers
                wayland
                sequenceStatus
                inventoryState
                managerState
                xkbGlobalState
                layerShellGlobalState
                backdropGlobalsState
                seatBindingsState
                seatCursorState
                lifecycle
                inputSession
                manageWake
                runtimeHandlers
        discovered <- restore (openInputSession (riverInputRules runtimeHandlers) wayland (recordRuntimeError sequenceStatus . RiverRuntimeConnectionError)) `onException` closeWaylandSession wayland
        writeIORef inputSession (fromRight Nothing discovered)
        let closeInput = readIORef inputSession >>= mapM_ closeInputSession
        result <- restore (case discovered of Left e -> pure (Left (RiverRuntimeConnectionError e)); Right _ -> bindRuntimeGlobals wayland checkedHandlers) `onException` (closeInput >> closeWaylandSession wayland)
        case result of
          Left errorValue -> closeInput >> closeWaylandSession wayland >> pure (Left errorValue)
          Right (manager, xkbBindings, layerShell, backdropGlobals) -> do
            let ingress = riverExternalIngress runtimeHandlers
                closeAdmission = mapM_ closeIngress ingress
                disableInput = readIORef inputSession >>= mapM_ (\session -> bindInputNotify session (pure ()))
                failWake errorValue = closeAdmission >> recordRuntimeError sequenceStatus (RiverRuntimeConnectionError errorValue)
            pending <- maybe newEmptyTMVarIO (pure . ingressWake) ingress
            wake <- newManageWake pending (submitRequest (waylandConnection wayland) River.riverWindowManagerV1Interface manager River.encodeRiverWindowManagerV1ManageDirty) failWake
            writeIORef manageWake (Just wake)
            let abort = do
                  closeAdmission
                  disableInput
                  abortManageWake wake
                  closeInput
                  closeWaylandSession wayland
            flip onException abort $ do
              writeIORef managerState (Just manager)
              writeIORef xkbGlobalState (Just xkbBindings)
              writeIORef layerShellGlobalState (Just layerShell)
              writeIORef backdropGlobalsState backdropGlobals
              readIORef inputSession >>= mapM_ (\session -> bindInputNotify session (void (signalManageWake wake)))
              eventLoopClaim <- newMVar False
              let session =
                    RiverSession
                      wayland
                      manager
                      xkbBindings
                      layerShell
                      eventLoopClaim
                      sequenceStatus
                      inventoryState
                      seatBindingsState
                      ingress
                      (riverInputRules runtimeHandlers)
                      inputSession
                      lifecycle
                      wake
              startManageWake wake
              pure (Right session)

bindRuntimeGlobals ::
  WaylandSession ->
  RiverWindowManagerHandlers ->
  IO
    ( Either
        RiverRuntimeError
        ( Object River.RiverWindowManagerV1
        , Object Xkb.RiverXkbBindingsV1
        , Object LayerShell.RiverLayerShellV1
        , Maybe BackdropGlobals
        )
    )
bindRuntimeGlobals wayland handlers =
  runExceptT $ do
    catalog <- withExceptT RiverRuntimeRegistryError (ExceptT (readWaylandGlobalCatalog wayland))
    -- Every required global is checked before the first bind.
    _ <- withExceptT RiverRuntimeBootstrapError (except (selectRiverWindowManagerGlobal catalog))
    _ <- withExceptT RiverRuntimeXkbBootstrapError (except (selectRiverXkbBindingsGlobal catalog))
    _ <- withExceptT RiverRuntimeLayerShellBootstrapError (except (selectRiverLayerShellGlobal catalog))
    manager <- withExceptT RiverRuntimeBootstrapError (ExceptT (bindRiverWindowManager connection registry catalog handlers))
    xkbBindings <- withExceptT RiverRuntimeXkbBootstrapError (ExceptT (bindRiverXkbBindings connection registry catalog))
    layerShell <- withExceptT RiverRuntimeLayerShellBootstrapError (ExceptT (bindRiverLayerShell connection registry catalog))
    backdropGlobals <- connectionStep (bindBackdropGlobals connection registry catalog)
    pure (manager, xkbBindings, layerShell, backdropGlobals)
 where
  connection = waylandConnection wayland
  registry = waylandRegistry wayland

{- | Own the event loop until clean EOF, @finished@, or failure, then close the
session. The close happens on the loop's own thread, which the non-threaded
runtime requires.

Handler exceptions are rethrown after the underlying connection has been
closed by the connection and runtime layers.
-}
runRiverSession :: RiverSession -> IO (Either RiverRuntimeError RiverExit)
runRiverSession session = do
  claimed <-
    modifyMVar (riverEventLoopClaim session) $ \alreadyClaimed ->
      pure (True, not alreadyClaimed)
  if claimed
    then runExceptT eventLoop `finally` closeRiverSession session
    else pure (Left RiverRuntimeEventLoopAlreadyOwned)
 where
  wayland = riverWaylandSession session
  eventLoop =
    connectionStep (dispatchNextEvent (waylandConnection wayland)) >>= \case
      DispatchFinished -> pure RiverEnded
      EventDispatched _ -> do
        _ <- ExceptT (readIORef (riverSequenceStatus session))
        lift (readIORef (riverLifecycle session)) >>= \case
          Finished requested -> pure (if requested then RiverStopped else RiverEnded)
          _ -> do
            _ <- withExceptT RiverRuntimeRegistryError (ExceptT (readWaylandGlobalCatalog wayland))
            eventLoop

-- | Close a runtime without running it. Repeated calls are safe.
closeRiverSession :: RiverSession -> IO ()
closeRiverSession session = do
  mapM_ closeIngress (riverSessionIngress session)
  readIORef (riverInputSession session) >>= mapM_ (\input -> bindInputNotify input (pure ()))
  abortManageWake (riverManageWake session)
  readIORef (riverInputSession session) >>= mapM_ closeInputSession
  closeWaylandSession (riverWaylandSession session)

-- | Read the latest window/output snapshot accumulated by event dispatch.
readRiverInventory :: RiverSession -> IO RiverInventory
readRiverInventory = readIORef . riverInventoryState

readRiverSequencePhase :: RiverSession -> IO (Either RiverRuntimeError RiverSequencePhase)
readRiverSequencePhase session = fmap riverSequencePhase <$> readIORef (riverSequenceStatus session)

-- | Read the live seats and their initially configured key binding objects.
readRiverSeatBindings :: RiverSession -> IO [RiverSeatBindings]
readRiverSeatBindings session =
  Map.elems <$> readIORef (riverSeatBindingsState session)

sequenceCheckedHandlers ::
  WaylandSession ->
  IORef (Either RiverRuntimeError RiverSequenceState) ->
  IORef RiverInventory ->
  IORef (Maybe (Object River.RiverWindowManagerV1)) ->
  IORef (Maybe (Object Xkb.RiverXkbBindingsV1)) ->
  IORef (Maybe (Object LayerShell.RiverLayerShellV1)) ->
  IORef (Maybe BackdropGlobals) ->
  IORef (Map ObjectId RiverSeatBindings) ->
  IORef (Map ObjectId SeatCursor) ->
  IORef Lifecycle ->
  IORef (Maybe InputSession) ->
  IORef (Maybe ManageWake) ->
  RiverRuntimeHandlers ->
  RiverWindowManagerHandlers
sequenceCheckedHandlers wayland sequenceStatus inventoryState managerState xkbGlobalState layerShellGlobalState backdropGlobalsState seatBindingsState seatCursorState lifecycle inputSession manageWake runtimeHandlers =
  handlers
    { handleRiverWindowManagerEvent = handleManagerEvent
    , handleRiverWindowCreated = handleWindowCreated
    , handleRiverWindowEvent = handleWindowEvent
    , handleRiverOutputCreated = handleOutputCreated
    , handleRiverOutputEvent = handleOutputEvent
    , handleRiverSeatCreated = handleSeatCreated
    , handleRiverSeatEvent = handleSeatEvent
    }
 where
  quiesceWakes = do
    mapM_ closeIngress (riverExternalIngress runtimeHandlers)
    readIORef inputSession >>= mapM_ (\session -> bindInputNotify session (pure ()))
    readIORef manageWake >>= mapM_ quiesceManageWake
  handleManagerEvent manager event = case event of
    River.RiverWindowManagerV1ManageStart ->
      runSequence
        (riverSequenceRecorder runtimeHandlers)
        ManageSequence
        (waylandConnection wayland)
        sequenceStatus
        handlers
        manager
        event
        startManageSequence
        runManagePlans
        ( \case
            KeepManaging -> pure ()
            EndSession ->
              when (objectVersion manager >= requestSince River.encodeRiverWindowManagerV1ExitSession) $
                submitManagerRequest manager River.encodeRiverWindowManagerV1ExitSession
            StopManaging -> do
              quiesceWakes
              readIORef lifecycle >>= \case
                Managing -> submitManagerRequest manager River.encodeRiverWindowManagerV1Stop >> writeIORef lifecycle Stopping
                _ -> pure ()
        )
    River.RiverWindowManagerV1RenderStart ->
      runSequence
        (riverSequenceRecorder runtimeHandlers)
        RenderSequence
        (waylandConnection wayland)
        sequenceStatus
        handlers
        manager
        event
        startRenderSequence
        (readRuntimeSnapshot >>= prepareRiverRenderPlan runtimeHandlers >>= runRenderM connection)
        ( \outcome -> when (renderNeedsManage outcome) $ do
            state <- readIORef lifecycle
            when (state == Managing) (submitManagerRequest manager River.encodeRiverWindowManagerV1ManageDirty)
        )
    River.RiverWindowManagerV1Unavailable -> recordRuntimeError sequenceStatus RiverRuntimeWindowManagerUnavailable
    River.RiverWindowManagerV1Finished -> do
      quiesceWakes
      submitManagerRequest manager River.encodeRiverWindowManagerV1Destroy
      atomicModifyIORef' lifecycle (\state -> (Finished (state == Stopping), ()))
    River.RiverWindowManagerV1SessionUnlocked -> do
      -- River clears every seat's focus when it unlocks the session.
      atomicModifyIORef' seatBindingsState (\seats -> (fmap (\seat -> seat{riverSeatFocusRevision = riverSeatFocusRevision seat + 1}) seats, ()))
      handleRiverWindowManagerEvent handlers manager event
    _ -> handleRiverWindowManagerEvent handlers manager event
  handleWindowCreated window =
    runSteps $ do
      updateInventory inventoryState (addRiverWindow window)
      node <-
        connectionStep $
          submitInheritedObjectRequest
            connection
            River.riverWindowV1Interface
            window
            River.riverNodeV1Interface
            (River.encodeRiverWindowV1GetNode . objectId)
      updateInventory inventoryState (attachRiverWindowNode window node)
      lift (handleRiverWindowCreated handlers window)
  handleWindowEvent window event =
    runSteps $ do
      previous <- lift (lookupRiverWindow (objectId window) <$> readIORef inventoryState)
      updateInventory inventoryState (applyRiverWindowEvent window event)
      lift (handleRiverWindowEvent handlers window event)
      case event of
        River.RiverWindowV1Closed -> do
          lift (atomicModifyIORef' seatBindingsState (\seats -> (fmap (unhover window) seats, ())))
          for_ previous destroyWindow
        _ -> pure ()
  handleOutputCreated output =
    runSteps $ do
      updateInventory inventoryState (addRiverOutput output)
      layerShell <- requireGlobal RiverRuntimeLayerShellGlobalUnavailable layerShellGlobalState
      layerShellOutput <- connectionStep (createRiverLayerShellOutput connection layerShell output (handleLayerShellOutputEvent output))
      updateInventory inventoryState (attachRiverOutputLayerShell output layerShellOutput)
      attachBackdrop output
      lift (handleRiverOutputCreated handlers output)
  attachBackdrop output =
    lift ((,) <$> readIORef backdropGlobalsState <*> readIORef managerState) >>= \case
      (Just globals, Just manager) -> do
        backdrop <- connectionStep (createOutputBackdrop connection globals manager)
        updateInventory inventoryState (attachRiverOutputBackdrop output backdrop)
      _ -> pure ()
  handleLayerShellOutputEvent output event =
    runSteps (updateInventory inventoryState (applyRiverLayerShellOutputEvent output event))
  handleOutputEvent output event =
    runSteps $ do
      previous <- lift (lookupRiverOutput (objectId output) <$> readIORef inventoryState)
      updateInventory inventoryState (applyRiverOutputEvent output event)
      lift (handleRiverOutputEvent handlers output event)
      case event of
        River.RiverOutputV1WlOutput name -> lift (bindOutputName output name)
        River.RiverOutputV1Removed -> do
          lift refreshInputs
          -- A failed release is recorded, and the river objects are still destroyed.
          for_ (previous >>= riverOutputWlOutput) $ \obj ->
            lift (runSteps (request Wayland.wlOutputInterface obj Wayland.encodeWlOutputRelease))
          for_ (previous >>= riverOutputBackdrop) (connectionStep . destroyOutputBackdrop connection)
          for_ (previous >>= riverOutputLayerShell) $ \layerShellOutput ->
            request LayerShell.riverLayerShellOutputV1Interface layerShellOutput LayerShell.encodeRiverLayerShellOutputV1Destroy
          request River.riverOutputV1Interface output River.encodeRiverOutputV1Destroy
        _ -> pure ()
  refreshInputs = do
    inventory <- readIORef inventoryState
    let outputs = Map.fromList [(name, objectId obj) | output <- riverInventoryOutputs inventory, Just name <- [riverOutputName output], Just obj <- [riverOutputWlOutput output]]
    readIORef inputSession >>= mapM_ (`refreshInputOutputs` outputs)
  bindOutputName output name = do
    catalog <- readWaylandGlobalCatalog wayland
    case catalog >>= selectGlobal Wayland.wlOutputInterface 4 (globalNameFromWord name) of
      Left _ -> pure ()
      Right global | globalVersion global < 3 -> pure ()
      Right global -> runSteps $ do
        obj <-
          connectionStep $
            bindGlobalWithRoute
              connection
              (waylandRegistry wayland)
              global
              ( eventRoute
                  Wayland.decodeWlOutputEvent
                  ( \_ event -> do
                      runSteps (updateInventory inventoryState (applyWlOutputEvent output event))
                      case event of
                        Wayland.WlOutputName _ -> refreshInputs
                        Wayland.WlOutputDone -> do
                          state <- readIORef lifecycle
                          when (state == Managing) $ readIORef managerState >>= mapM_ (`submitManagerRequest` River.encodeRiverWindowManagerV1ManageDirty)
                        _ -> pure ()
                  )
              )
        updateInventory inventoryState (attachRiverOutputWlOutput output obj)
  handleSeatCreated seat =
    runSteps $ do
      requireSeatUntracked seat
      layerShell <- requireGlobal RiverRuntimeLayerShellGlobalUnavailable layerShellGlobalState
      layerShellSeat <- connectionStep (createRiverLayerShellSeat connection layerShell seat (handleLayerShellSeatEvent seat))
      reserveSeat seat layerShellSeat
      xkbBindings <- requireGlobal RiverRuntimeXkbGlobalUnavailable xkbGlobalState
      for_ (riverKeyBindings runtimeHandlers) (createKeyBinding xkbBindings seat)
      for_ (riverPointerBindings runtimeHandlers) (createPointerBinding seat)
      lift (handleRiverSeatCreated handlers seat)
  handleLayerShellSeatEvent seat event = do
    let focus = case event of
          LayerShell.RiverLayerShellSeatV1FocusExclusive -> RiverLayerFocusExclusive
          LayerShell.RiverLayerShellSeatV1FocusNonExclusive -> RiverLayerFocusNonExclusive
          LayerShell.RiverLayerShellSeatV1FocusNone -> RiverLayerFocusNone
    runSteps . ExceptT $
      atomicModifyIORef' seatBindingsState $ \seats ->
        case Map.lookup (objectId seat) seats of
          Nothing -> (seats, Left (RiverRuntimeSeatNotTracked (objectId seat)))
          Just state ->
            (Map.insert (objectId seat) state{riverSeatLayerFocus = focus, riverSeatFocusRevision = riverSeatFocusRevision state + 1} seats, Right ())
  handleSeatEvent seat event =
    runSteps $ do
      requireSeat seat
      previous <- lift (Map.lookup (objectId seat) <$> readIORef seatBindingsState)
      case event of
        River.RiverSeatV1WindowInteraction identifier -> do
          window <- lift (lookupRiverWindow identifier <$> readIORef inventoryState)
          when (isNothing window) $
            throwE (RiverRuntimeInventoryError (RiverInventoryWindowNotTracked identifier))
        River.RiverSeatV1WlSeat name -> lift (bindSeatCursorFor seat name)
        River.RiverSeatV1PointerEnter identifier ->
          lift (hover seat . fmap riverWindowObject . lookupRiverWindow identifier =<< readIORef inventoryState)
        River.RiverSeatV1PointerLeave -> lift (hover seat Nothing)
        River.RiverSeatV1Removed -> removeSeat seat
        _ -> pure ()
      lift (handleRiverSeatEvent handlers seat event)
      case event of
        River.RiverSeatV1Removed -> do
          cursor <- lift (atomicModifyIORef' seatCursorState (\cursors -> (Map.delete (objectId seat) cursors, Map.lookup (objectId seat) cursors)))
          -- A failed cursor teardown is recorded, and the seat's river objects are still destroyed.
          for_ cursor (lift . runSteps . connectionStep . destroySeatCursor connection)
          for_ previous destroySeat
        _ -> pure ()
  bindSeatCursorFor seat name = do
    globals <- readIORef backdropGlobalsState
    catalog <- readWaylandGlobalCatalog wayland
    case (globals >>= backdropCursorShapeManager, catalog) of
      (Just cursorShapeManager, Right announced) -> runSteps $ do
        cursor <- connectionStep (bindSeatCursor connection (waylandRegistry wayland) announced cursorShapeManager name (recordRuntimeError sequenceStatus . RiverRuntimeConnectionError))
        for_ cursor $ \bound ->
          lift (atomicModifyIORef' seatCursorState (\cursors -> (Map.insert (objectId seat) bound cursors, ())))
      _ -> pure ()
  hover seat window =
    atomicModifyIORef' seatBindingsState (\seats -> (Map.adjust (\state -> state{riverSeatPointerWindow = window}) (objectId seat) seats, ()))
  requireSeatUntracked seat = do
    seats <- lift (readIORef seatBindingsState)
    when (Map.member (objectId seat) seats) $
      throwE (RiverRuntimeSeatAlreadyTracked (objectId seat))
  reserveSeat seat layerShellSeat =
    ExceptT $
      atomicModifyIORef' seatBindingsState $ \seats ->
        if Map.member (objectId seat) seats
          then (seats, Left (RiverRuntimeSeatAlreadyTracked (objectId seat)))
          else
            ( Map.insert
                (objectId seat)
                (RiverSeatBindings seat layerShellSeat 0 RiverLayerFocusNone [] [] Nothing)
                seats
            , Right ()
            )
  requireSeat seat = do
    seats <- lift (readIORef seatBindingsState)
    except (trackedSeat seat seats)
  removeSeat seat =
    ExceptT $
      atomicModifyIORef' seatBindingsState $ \seats ->
        case trackedSeat seat seats of
          Left errorValue -> (seats, Left errorValue)
          Right () -> (Map.delete (objectId seat) seats, Right ())
  trackedSeat seat seats = case Map.lookup (objectId seat) seats of
    Nothing -> Left (RiverRuntimeSeatNotTracked (objectId seat))
    Just state
      | riverBindingsSeat state /= seat -> Left (RiverRuntimeSeatHandleMismatch (objectId seat))
      | otherwise -> Right ()
  createKeyBinding xkbBindings seat definition = do
    binding <- connectionStep (createRiverKeyBinding connection xkbBindings seat definition (handleBindingEvent definition))
    adjustSeat seat $ \state ->
      state{riverSeatKeyBindings = riverSeatKeyBindings state <> [RiverKeyBindingState definition binding False]}
  createPointerBinding seat definition = do
    binding <- connectionStep (createRiverPointerBinding connection seat definition (\_ event -> handlePointerBindingEvent seat definition event))
    adjustSeat seat $ \state ->
      state{riverSeatPointerBindings = riverSeatPointerBindings state <> [RiverPointerBindingState definition binding False]}
  adjustSeat seat update =
    lift (atomicModifyIORef' seatBindingsState (\seats -> (Map.adjust update (objectId seat) seats, ())))
  handleBindingEvent = handleRiverKeyBindingEvent runtimeHandlers
  handlePointerBindingEvent seat definition event = do
    hovered <- (riverSeatPointerWindow <=< Map.lookup (objectId seat)) <$> readIORef seatBindingsState
    handleRiverPointerBindingEvent runtimeHandlers definition seat $ case event of
      River.RiverPointerBindingV1Pressed -> PointerPressed hovered
      River.RiverPointerBindingV1Released -> PointerReleased
  runManagePlans = do
    readIORef inputSession >>= mapM_ drainInputCompletions
    snapshot <- readRuntimeSnapshot
    policyPlan <- prepareRiverManagePlan runtimeHandlers snapshot
    let pending =
          [ bindingState
          | seatState <- riverRuntimeSeatBindings snapshot
          , bindingState <- riverSeatKeyBindings seatState
          , not (riverKeyBindingInitialized bindingState)
          ]
        pendingPointer =
          [ riverPointerBindingObject bindingState
          | seatState <- riverRuntimeSeatBindings snapshot
          , bindingState <- riverSeatPointerBindings seatState
          , not (riverPointerBindingInitialized bindingState)
          ]
        plan = do
          mapM_ prepareKeyBinding pending
          mapM_ enablePointerBinding pendingPointer
          policyPlan
    runManageM connection plan >>= \case
      Left errorValue -> pure (Left errorValue)
      Right outcome -> do
        markKeyBindingsInitialized
        pure (Right outcome)
  readRuntimeSnapshot = do
    inventory <- readIORef inventoryState
    seats <- Map.elems <$> readIORef seatBindingsState
    input <- readIORef inputSession >>= maybe (pure (InputUnavailable (riverInputRules runtimeHandlers))) (snapshotInput (riverInputRules runtimeHandlers))
    pure (RiverRuntimeSnapshot inventory input seats)
  prepareKeyBinding bindingState = do
    let definition = riverKeyBindingDefinition bindingState
        binding = riverKeyBindingObject bindingState
    for_ (riverKeyBindingLayoutOverride definition) (setKeyBindingLayoutOverride binding)
    enableKeyBinding binding
  markKeyBindingsInitialized =
    atomicModifyIORef' seatBindingsState $ \seats ->
      ( fmap
          ( \seatState ->
              seatState
                { riverSeatKeyBindings =
                    map
                      (\bindingState -> bindingState{riverKeyBindingInitialized = True})
                      (riverSeatKeyBindings seatState)
                , riverSeatPointerBindings =
                    map
                      (\bindingState -> bindingState{riverPointerBindingInitialized = True})
                      (riverSeatPointerBindings seatState)
                }
          )
          seats
      , ()
      )
  destroySeat state = do
    for_ (riverSeatKeyBindings state) $ \binding ->
      request Xkb.riverXkbBindingV1Interface (riverKeyBindingObject binding) Xkb.encodeRiverXkbBindingV1Destroy
    for_ (riverSeatPointerBindings state) $ \binding ->
      request River.riverPointerBindingV1Interface (riverPointerBindingObject binding) River.encodeRiverPointerBindingV1Destroy
    request LayerShell.riverLayerShellSeatV1Interface (riverSeatLayerShell state) LayerShell.encodeRiverLayerShellSeatV1Destroy
    request River.riverSeatV1Interface (riverBindingsSeat state) River.encodeRiverSeatV1Destroy
  destroyWindow state = do
    for_ (riverWindowNode state) $ \node ->
      request River.riverNodeV1Interface node River.encodeRiverNodeV1Destroy
    request River.riverWindowV1Interface (riverWindowObject state) River.encodeRiverWindowV1Destroy
  requireGlobal unavailable state =
    lift (readIORef state) >>= maybe (throwE unavailable) pure
  request :: Interface interface -> Object interface -> RequestEncoder OwnedFd -> ExceptT RiverRuntimeError IO ()
  request interface object = connectionStep . submitRequest connection interface object
  -- The first failure skips the remaining steps and ends the session.
  runSteps steps =
    runExceptT steps >>= either (recordRuntimeError sequenceStatus) pure
  submitManagerRequest manager encoder =
    runSteps (request River.riverWindowManagerV1Interface manager encoder)
  handlers = riverProtocolHandlers runtimeHandlers
  connection = waylandConnection wayland

unhover :: Object River.RiverWindowV1 -> RiverSeatBindings -> RiverSeatBindings
unhover window state
  | riverSeatPointerWindow state == Just window = state{riverSeatPointerWindow = Nothing}
  | otherwise = state

updateInventory ::
  IORef RiverInventory ->
  (RiverInventory -> Either RiverInventoryError RiverInventory) ->
  ExceptT RiverRuntimeError IO ()
updateInventory inventoryState transition =
  withExceptT RiverRuntimeInventoryError . ExceptT $
    atomicModifyIORef' inventoryState $ \inventory -> case transition inventory of
      Left errorValue -> (inventory, Left errorValue)
      Right next -> (next, Right ())

connectionStep :: IO (Either ConnectionError value) -> ExceptT RiverRuntimeError IO value
connectionStep = withExceptT RiverRuntimeConnectionError . ExceptT

recordRuntimeError ::
  IORef (Either RiverRuntimeError RiverSequenceState) ->
  RiverRuntimeError ->
  IO ()
recordRuntimeError runtimeStatus newError =
  atomicModifyIORef' runtimeStatus $ \current ->
    case current of
      Left _ -> (current, ())
      Right _ -> (Left newError, ())

runSequence ::
  Maybe Recorder ->
  SequenceKind ->
  Connection ->
  IORef (Either RiverRuntimeError RiverSequenceState) ->
  RiverWindowManagerHandlers ->
  Object River.RiverWindowManagerV1 ->
  River.RiverWindowManagerV1Event OwnedFd ->
  (RiverSequenceState -> Either RiverSequenceError RiverSequenceState) ->
  IO (Either ConnectionError outcome) ->
  (outcome -> IO ()) ->
  IO ()
runSequence recorder kind connection sequenceStatus handlers manager event startSequence runPlan afterFinish = do
  result <- case recorder of
    Nothing -> submit
    Just recording -> do
      started <- getMonotonicTimeNSec
      completed <- submit `onException` recordFailure recording
      case completed of
        Nothing -> recordFailure recording
        Just _ -> do
          ended <- getMonotonicTimeNSec
          recordSuccess recording kind started ended
      pure completed
  case result of
    Nothing -> pure ()
    Just (next, outcome) -> do
      writeIORef sequenceStatus (Right next)
      afterFinish outcome
 where
  submit = do
    started <-
      atomicModifyIORef' sequenceStatus $ \current -> case current of
        Left errorValue -> (current, Left errorValue)
        Right state -> case startSequence state of
          Left errorValue ->
            let runtimeError = RiverRuntimeSequenceError errorValue
             in (Left runtimeError, Left runtimeError)
          Right active -> (Right active, Right active)
    case started of
      Left _ -> pure Nothing
      Right active -> runExceptT (runActive active) >>= either failed (pure . Just)
  runActive active = do
    lift (handleRiverWindowManagerEvent handlers manager event)
    outcome <- connectionStep runPlan
    (completion, next) <- withExceptT RiverRuntimeSequenceError (except (completeRiverSequence active))
    connectionStep (submitSequenceCompletion connection manager completion)
    pure (next, outcome)
  failed errorValue = writeIORef sequenceStatus (Left errorValue) >> pure Nothing

submitSequenceCompletion ::
  Connection ->
  Object River.RiverWindowManagerV1 ->
  RiverSequenceCompletion ->
  IO (Either ConnectionError ())
submitSequenceCompletion connection manager completion =
  submitRequest
    connection
    River.riverWindowManagerV1Interface
    manager
    ( case completion of
        SendManageFinish -> River.encodeRiverWindowManagerV1ManageFinish
        SendRenderFinish -> River.encodeRiverWindowManagerV1RenderFinish
    )

data RiverInputSnapshot = InputUnavailable [InputRule] | InputAvailable InputInventory deriving (Eq, Show)

readRiverInputSnapshot :: RiverSession -> IO RiverInputSnapshot
readRiverInputSnapshot session =
  readIORef (riverInputSession session) >>= \case
    Nothing -> pure (InputUnavailable (riverInputPolicy session))
    Just input -> snapshotInput (riverInputPolicy session) input

snapshotInput :: [InputRule] -> InputSession -> IO RiverInputSnapshot
snapshotInput rules input = do
  available <- readIORef (inputSessionAvailable input)
  if available then InputAvailable <$> readInputInventory input else pure (InputUnavailable rules)
