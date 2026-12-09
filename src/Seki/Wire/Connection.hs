{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeApplications #-}

{- | Serialized request submission and typed event dispatch for one Wayland
connection.

Outgoing requests are serialized by a dedicated send lock without holding the
connection state lock across blocking socket I\/O. Transport and protocol
failures are terminal because the peer and client may otherwise disagree about
stream or object state.
-}
module Seki.Wire.Connection (
  Connection,
  ConnectionError (..),
  EventRoute,
  eventRoute,
  ServerObjectRoute,
  serverObjectRoute,
  eventRouteWithServerObjects,
  wlDisplayEventRoute,
  DispatchedEvent (..),
  DispatchResult (..),
  newConnection,
  closeConnection,
  registerEventRoute,
  dispatchNextEvent,
  submitRequest,
  submitNewObjectRequest,
  submitNewObjectRequestWithRoute,
  submitInheritedObjectRequest,
  submitInheritedObjectRequestWithRoute,
)
where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar, withMVar)
import Control.Exception (IOException, SomeException, displayException, fromException, mask, mask_, onException, throwIO, try)
import Control.Monad (foldM, void)
import Data.Bifunctor (first)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Word (Word32)
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Wire.Arguments (ArgumentDecoder)
import Seki.Wire.Binding (EventDecoder, Interface (..), NewObject, RequestEncoder, newObjectId)
import Seki.Wire.Connection.Buffer (
  ArgumentPoll (..),
  FramePoll (..),
  ReceiveBuffer,
  ReceiveBufferError,
  appendReceivedChunk,
  closeReceiveBuffer,
  decodePendingArgumentsWithFds,
  defaultBufferLimits,
  discardPendingArguments,
  markReceiveEof,
  newReceiveBuffer,
  pollFrame,
 )
import Seki.Wire.Connection.Event (
  EventPreparationError (..),
  PreparedEvent,
  finalizeDecodedEvent,
  finalizeDeleteIdEvent,
  prepareDroppedEvent,
  prepareEvent,
  preparedEventArguments,
  preparedEventInterface,
  preparedEventName,
  preparedEventNewIds,
  preparedEventOpcode,
  preparedEventSender,
  preparedEventVersion,
 )
import Seki.Wire.Connection.ObjectTable (
  Object,
  ObjectInfo (..),
  ObjectLifecycle (..),
  ObjectLimit,
  ObjectTable,
  ObjectTableError (..),
  lookupObjectInfo,
  newObjectTable,
  objectId,
  objectVersion,
  registerServerObject,
  validateObject,
  validateObjectHandle,
 )
import Seki.Wire.Connection.Request (
  PreparedRequest (..),
  RequestPreparationError,
  prepareNewObjectRequest,
  prepareRequest,
 )
import Seki.Wire.Transport (OwnedFd, ReceivedChunk (..), Transport, TransportError (..), closeOwnedFd, closeTransport, receiveChunkMasked, sendMessage)
import Seki.Wire.Types (ObjectId, Opcode, RawFrame (..), objectIdValue)

data Connection = Connection
  { connectionTransport :: Transport
  , connectionState :: MVar ConnectionState
  , connectionReceiveBuffer :: ReceiveBuffer
  , connectionReceiveLock :: MVar ()
  , connectionSendLock :: MVar ()
  }

data ConnectionData = ConnectionData
  { connectionObjects :: ObjectTable
  , connectionEventRoutes :: Map Word32 RegisteredEventRoute
  }

data ConnectionState
  = ConnectionOpen ConnectionData
  | ConnectionFailed ConnectionError
  | ConnectionFinished
  | ConnectionClosedState

-- | A generated decoder and typed handler for one protocol object.
data EventRoute interface
  = forall event.
    EventRoute
      (Opcode -> Maybe (EventDecoder OwnedFd event))
      (Interface interface -> PreparedEvent interface OwnedFd event -> event -> ObjectTable -> Either ConnectionError EventTransition)
      (Object interface -> event -> IO ())

-- | A typed route and creation callback for an object introduced by an event.
data ServerObjectRoute
  = forall interface.
    ServerObjectRoute
      (NewObject interface)
      (Interface interface)
      (EventRoute interface)
      (Object interface -> IO ())

data EventTransition = EventTransition
  { transitionObjects :: ObjectTable
  , transitionRoutes :: [RegisteredEventRoute]
  , transitionCallbacks :: [IO ()]
  }

data RegisteredEventRoute
  = forall interface event.
    RegisteredEventRoute
      (Interface interface)
      (Object interface)
      (Opcode -> Maybe (EventDecoder OwnedFd event))
      (Interface interface -> PreparedEvent interface OwnedFd event -> event -> ObjectTable -> Either ConnectionError EventTransition)
      (Object interface -> event -> IO ())
  | forall interface event.
    RetiredEventRoute
      (Interface interface)
      (Object interface)
      (Opcode -> Maybe (EventDecoder OwnedFd event))

-- | Metadata for an event whose typed handler completed successfully.
data DispatchedEvent = DispatchedEvent
  { dispatchedEventSender :: ObjectId
  , dispatchedEventInterface :: Text
  , dispatchedEventName :: Text
  , dispatchedEventOpcode :: Opcode
  }
  deriving (Eq, Show)

data DispatchResult
  = EventDispatched DispatchedEvent
  | DispatchFinished
  deriving (Eq, Show)

-- | Failure to initialize, prepare, submit, receive, or dispatch.
data ConnectionError
  = ConnectionObjectTableError ObjectTableError
  | ConnectionRequestError RequestPreparationError
  | ConnectionEventError EventPreparationError
  | ConnectionReceiveBufferError ReceiveBufferError
  | ConnectionTransportError TransportError
  | ConnectionEventRouteMissing ObjectId
  | ConnectionEventRouteAlreadyRegistered ObjectId
  | ConnectionServerObjectRoutesMismatch [ObjectId] [ObjectId]
  | ConnectionDisplayError ObjectId Word32 (Maybe Text) Text
  | ConnectionUnexpectedError String
  | ConnectionClosed
  deriving (Eq, Show)

-- | Build a route whose only automatic lifecycle effect is sender destruction.
eventRoute ::
  (Opcode -> Maybe (EventDecoder OwnedFd event)) ->
  (Object interface -> event -> IO ()) ->
  EventRoute interface
eventRoute decoder =
  EventRoute decoder $ \interface prepared event table -> do
    requireServerObjectRoutes prepared event []
    nextTable <- first ConnectionEventError (finalizeDecodedEvent interface prepared table)
    pure (EventTransition nextTable [] [])

-- | Describe the route to install for one statically typed server-created ID.
serverObjectRoute ::
  NewObject interface ->
  Interface interface ->
  EventRoute interface ->
  (Object interface -> IO ()) ->
  ServerObjectRoute
serverObjectRoute = ServerObjectRoute

{- | Build a route that atomically registers and routes every @new_id@ carried
by an event. Creation callbacks run before the parent event handler.
-}
eventRouteWithServerObjects ::
  (Opcode -> Maybe (EventDecoder OwnedFd event)) ->
  (event -> [ServerObjectRoute]) ->
  (Object interface -> event -> IO ()) ->
  EventRoute interface
eventRouteWithServerObjects decoder selectRoutes =
  EventRoute decoder finalize
 where
  finalize interface prepared event table = do
    let selectedRoutes = selectRoutes event
    requireServerObjectRoutes prepared event selectedRoutes
    finalized <- first ConnectionEventError (finalizeDecodedEvent interface prepared table)
    (nextTable, routes, callbacks) <-
      foldM
        (registerServerObjectRoute (preparedEventVersion prepared))
        (finalized, [], [])
        selectedRoutes
    pure (EventTransition nextTable (reverse routes) (reverse callbacks))

{- | Build the core display route, including automatic @delete_id@ handling.

A @wl_display.error@ becomes a terminal 'ConnectionDisplayError'; ordinary
display events are delivered to the typed handler.
-}
wlDisplayEventRoute ::
  (Object Wayland.WlDisplay -> Wayland.WlDisplayEvent OwnedFd -> IO ()) ->
  EventRoute Wayland.WlDisplay
wlDisplayEventRoute = EventRoute Wayland.decodeWlDisplayEvent finalizeDisplay
 where
  finalizeDisplay interface prepared event table = case event of
    Wayland.WlDisplayDeleteId deletedId ->
      makeTransition <$> first ConnectionEventError (finalizeDeleteIdEvent interface prepared deletedId table)
    Wayland.WlDisplayError referencedObject code message ->
      Left
        ( ConnectionDisplayError
            referencedObject
            code
            (objectInfoInterfaceName <$> lookupObjectInfo referencedObject table)
            message
        )

  makeTransition nextTable = EventTransition nextTable [] []

{- | Attach connection state to an open transport and install object ID 1.

The caller retains ownership of the transport when initialization fails.
-}
newConnection ::
  Transport ->
  ObjectLimit ->
  Interface display ->
  IO (Either ConnectionError (Connection, Object display))
newConnection transport limit displayInterface =
  case newObjectTable limit displayInterface of
    Left errorValue -> pure (Left (ConnectionObjectTableError errorValue))
    Right (table, display) -> do
      state <- newMVar (ConnectionOpen (ConnectionData table Map.empty))
      receiveBuffer <- newReceiveBuffer defaultBufferLimits
      receiveLock <- newMVar ()
      sendLock <- newMVar ()
      pure (Right (Connection transport state receiveBuffer receiveLock sendLock, display))

-- | Close the transport and receive buffer, rejecting future operations.
closeConnection :: Connection -> IO ()
closeConnection connection =
  mask_ $ do
    modifyMVar (connectionState connection) $ \case
      ConnectionClosedState -> pure (ConnectionClosedState, ())
      _ -> do
        closeConnectionResources connection
        pure (ConnectionClosedState, ())

-- | Register exactly one typed event route for an active object.
registerEventRoute ::
  Connection ->
  Interface interface ->
  Object interface ->
  EventRoute interface ->
  IO (Either ConnectionError ())
registerEventRoute connection interface object (EventRoute decoder finalize handler) =
  modifyMVar (connectionState connection) $ \case
    ConnectionClosedState -> pure (ConnectionClosedState, Left ConnectionClosed)
    ConnectionFinished -> pure (ConnectionFinished, Left ConnectionClosed)
    failed@(ConnectionFailed errorValue) -> pure (failed, Left errorValue)
    open@(ConnectionOpen connectionData) ->
      case validateObject interface object (connectionObjects connectionData) of
        Left errorValue -> pure (open, Left (ConnectionObjectTableError errorValue))
        Right _
          | Map.member rawId (connectionEventRoutes connectionData) ->
              pure (open, Left (ConnectionEventRouteAlreadyRegistered (objectId object)))
          | otherwise ->
              let registered = RegisteredEventRoute interface object decoder finalize handler
                  nextData =
                    connectionData
                      { connectionEventRoutes = Map.insert rawId registered (connectionEventRoutes connectionData)
                      }
               in pure (ConnectionOpen nextData, Right ())
 where
  rawId = objectIdValue (objectId object)

registerRoute :: Interface interface -> Object interface -> EventRoute interface -> RegisteredEventRoute
registerRoute interface object (EventRoute decoder finalize handler) =
  RegisteredEventRoute interface object decoder finalize handler

installRoute :: Map Word32 RegisteredEventRoute -> RegisteredEventRoute -> Map Word32 RegisteredEventRoute
installRoute routes registered =
  Map.insert (registeredRouteId registered) registered routes

registeredRouteId :: RegisteredEventRoute -> Word32
registeredRouteId route = case route of
  RegisteredEventRoute _ object _ _ _ -> objectIdValue (objectId object)
  RetiredEventRoute _ object _ -> objectIdValue (objectId object)

requireServerObjectRoutes ::
  PreparedEvent interface fd event ->
  event ->
  [ServerObjectRoute] ->
  Either ConnectionError ()
requireServerObjectRoutes prepared event routes
  | expectedIds == selectedIds = Right ()
  | otherwise = Left (ConnectionServerObjectRoutesMismatch expectedIds selectedIds)
 where
  expectedIds = normalizeObjectIds (preparedEventNewIds prepared event)
  selectedIds = normalizeObjectIds (map serverObjectRouteId routes)

normalizeObjectIds :: [ObjectId] -> [ObjectId]
normalizeObjectIds = sortOn objectIdValue

serverObjectRouteId :: ServerObjectRoute -> ObjectId
serverObjectRouteId (ServerObjectRoute newObject _ _ _) = newObjectId newObject

registerServerObjectRoute ::
  Word32 ->
  (ObjectTable, [RegisteredEventRoute], [IO ()]) ->
  ServerObjectRoute ->
  Either ConnectionError (ObjectTable, [RegisteredEventRoute], [IO ()])
registerServerObjectRoute parentVersion (table, routes, callbacks) (ServerObjectRoute newObject interface route callback) = do
  let childVersion = min parentVersion (interfaceMaximumVersion interface)
  (nextTable, object) <-
    first ConnectionObjectTableError $
      registerServerObject (newObjectId newObject) interface childVersion table
  pure
    ( nextTable
    , registerRoute interface object route : routes
    , callback object : callbacks
    )

{- | Receive, decode, finalize, and handle the next event in stream order.

Events addressed to an object destroyed by request but still awaiting
@delete_id@ are decoded, their descriptors closed, and skipped: the
compositor may have sent them before it read the destructor.
-}
dispatchNextEvent :: Connection -> IO (Either ConnectionError DispatchResult)
dispatchNextEvent connection =
  withMVar (connectionReceiveLock connection) $ \() -> do
    readMVar (connectionState connection) >>= \case
      ConnectionClosedState -> pure (Left ConnectionClosed)
      ConnectionFinished -> pure (Right DispatchFinished)
      ConnectionFailed errorValue -> pure (Left errorValue)
      ConnectionOpen _ -> dispatchNextFrame
 where
  dispatchNextFrame =
    receiveNextFrameGuarded connection >>= \case
      Left errorValue -> pure (Left errorValue)
      Right Nothing -> finishConnection connection
      Right (Just frame) -> dispatchFrame connection frame >>= maybe dispatchNextFrame pure

-- | Prepare and submit one request while holding the connection ordering lock.
submitRequest ::
  Connection ->
  Interface interface ->
  Object interface ->
  RequestEncoder OwnedFd ->
  IO (Either ConnectionError ())
submitRequest connection interface sender request =
  submitPrepared connection $ \table -> do
    (nextTable, prepared) <- prepareRequest interface sender request table
    pure (nextTable, prepared, [], ())

{- | Allocate a client object and publish it only after its creating request
has been sent successfully.
-}
submitNewObjectRequest ::
  Connection ->
  Interface parent ->
  Object parent ->
  Interface child ->
  Word32 ->
  (Object child -> RequestEncoder OwnedFd) ->
  IO (Either ConnectionError (Object child))
submitNewObjectRequest connection parentInterface parent childInterface childVersion makeRequest =
  submitNewObjectRequestInternal connection parentInterface parent childInterface childVersion makeRequest Nothing

{- | Allocate a client object and install its event route in the same
successful-send transaction.
-}
submitNewObjectRequestWithRoute ::
  Connection ->
  Interface parent ->
  Object parent ->
  Interface child ->
  Word32 ->
  (Object child -> RequestEncoder OwnedFd) ->
  EventRoute child ->
  IO (Either ConnectionError (Object child))
submitNewObjectRequestWithRoute connection parentInterface parent childInterface childVersion makeRequest route =
  submitNewObjectRequestInternal connection parentInterface parent childInterface childVersion makeRequest (Just route)

submitNewObjectRequestInternal ::
  Connection ->
  Interface parent ->
  Object parent ->
  Interface child ->
  Word32 ->
  (Object child -> RequestEncoder OwnedFd) ->
  Maybe (EventRoute child) ->
  IO (Either ConnectionError (Object child))
submitNewObjectRequestInternal connection parentInterface parent childInterface childVersion makeRequest route =
  submitPrepared connection $ \table -> do
    (nextTable, child, prepared) <-
      prepareNewObjectRequest parentInterface parent childInterface childVersion makeRequest table
    pure (nextTable, prepared, maybe [] (pure . registerRoute childInterface child) route, child)

-- | Submit an object-creating request with the parent-inherited child version.
submitInheritedObjectRequest ::
  Connection ->
  Interface parent ->
  Object parent ->
  Interface child ->
  (Object child -> RequestEncoder OwnedFd) ->
  IO (Either ConnectionError (Object child))
submitInheritedObjectRequest connection parentInterface parent childInterface makeRequest =
  submitNewObjectRequestInternal connection parentInterface parent childInterface (inheritedVersion parent childInterface) makeRequest Nothing

{- | Submit an inherited-version object-creating request and atomically install
the child's event route.
-}
submitInheritedObjectRequestWithRoute ::
  Connection ->
  Interface parent ->
  Object parent ->
  Interface child ->
  (Object child -> RequestEncoder OwnedFd) ->
  EventRoute child ->
  IO (Either ConnectionError (Object child))
submitInheritedObjectRequestWithRoute connection parentInterface parent childInterface makeRequest route =
  submitNewObjectRequestInternal connection parentInterface parent childInterface (inheritedVersion parent childInterface) makeRequest (Just route)

-- | A child inherits its parent's version, capped at its generated maximum.
inheritedVersion :: Object parent -> Interface child -> Word32
inheritedVersion parent childInterface = min (objectVersion parent) (interfaceMaximumVersion childInterface)

submitPrepared ::
  Connection ->
  (ObjectTable -> Either RequestPreparationError (ObjectTable, PreparedRequest OwnedFd, [RegisteredEventRoute], value)) ->
  IO (Either ConnectionError value)
submitPrepared connection prepare =
  withMVar (connectionSendLock connection) $ \() ->
    mask $ \restore -> do
      preparedOutcome <-
        modifyMVar (connectionState connection) $ \case
          ConnectionClosedState -> pure (ConnectionClosedState, PrepareReturned (Left ConnectionClosed))
          ConnectionFinished -> pure (ConnectionFinished, PrepareReturned (Left ConnectionClosed))
          failed@(ConnectionFailed errorValue) -> pure (failed, PrepareReturned (Left errorValue))
          open@(ConnectionOpen connectionData) -> case prepare (connectionObjects connectionData) of
            Left errorValue ->
              pure (open, PrepareReturned (Left (ConnectionRequestError errorValue)))
            Right (nextTable, prepared, newRoutes, value) ->
              let published =
                    connectionData
                      { connectionObjects = nextTable
                      , connectionEventRoutes =
                          foldl
                            installRoute
                            (pruneRoutes nextTable (connectionEventRoutes connectionData))
                            newRoutes
                      }
               in pure (ConnectionOpen published, PrepareReady prepared value)
      case preparedOutcome of
        PrepareReturned result -> pure result
        PrepareReady prepared value -> do
          attempted <-
            try @SomeException
              ( restore
                  ( sendMessage
                      (connectionTransport connection)
                      (preparedRequestBytes prepared)
                      (preparedRequestFds prepared)
                  )
              )
          case attempted of
            -- The peer is gone and will never read this request, but its
            -- last events may still be queued for us. Keep receiving so
            -- the stream ends at EOF, as when a reset drops our requests.
            Right (Left TransportPeerClosed) ->
              pure (Right value)
            Left exception -> do
              closeOwnedDescriptors (preparedRequestFds prepared)
              handleConnectionException connection exception
            Right (Left errorValue) ->
              failConnection connection (ConnectionTransportError errorValue)
            Right (Right ()) ->
              pure (Right value)

receiveNextFrameGuarded :: Connection -> IO (Either ConnectionError (Maybe RawFrame))
receiveNextFrameGuarded connection =
  mask $ \restore -> do
    attempted <- try @SomeException (receiveNextFrame restore connection)
    case attempted of
      Left exception -> handleConnectionException connection exception
      Right (Left errorValue) -> failConnection connection errorValue
      Right (Right frame) -> pure (Right frame)

receiveNextFrame ::
  (forall value. IO value -> IO value) ->
  Connection ->
  IO (Either ConnectionError (Maybe RawFrame))
receiveNextFrame restore connection =
  pollFrame (connectionReceiveBuffer connection) >>= \case
    Left errorValue -> pure (Left (ConnectionReceiveBufferError errorValue))
    Right (FrameReady frame) -> pure (Right (Just frame))
    Right ReceiveStreamFinished -> pure (Right Nothing)
    Right (AwaitingFrameBytes _) ->
      receiveIntoBuffer restore connection >>= \case
        Left errorValue -> pure (Left errorValue)
        Right () -> receiveNextFrame restore connection

receiveIntoBuffer ::
  (forall value. IO value -> IO value) ->
  Connection ->
  IO (Either ConnectionError ())
receiveIntoBuffer restore connection =
  receiveChunkMasked restore (connectionTransport connection) receiveChunkSize >>= \case
    Left errorValue -> pure (Left (ConnectionTransportError errorValue))
    Right Nothing ->
      firstConnectionBufferError <$> markReceiveEof (connectionReceiveBuffer connection)
    Right (Just chunk) ->
      firstConnectionBufferError
        <$> ( appendReceivedChunk (connectionReceiveBuffer connection) chunk
                `onException` closeOwnedDescriptors (receivedFds chunk)
            )

decodePreparedEvent ::
  (forall value. IO value -> IO value) ->
  Connection ->
  PreparedEvent interface OwnedFd event ->
  IO (Either ConnectionError (event, [OwnedFd]))
decodePreparedEvent restore connection prepared =
  receivePendingArguments restore connection decodePendingArgumentsWithFds (preparedEventArguments prepared)

-- | Decode a dropped event, close its descriptors, and return its @new_id@s.
discardPreparedEvent ::
  (forall value. IO value -> IO value) ->
  Connection ->
  PreparedEvent interface OwnedFd event ->
  IO (Either ConnectionError [ObjectId])
discardPreparedEvent restore connection prepared =
  receivePendingArguments restore connection discardPendingArguments (preparedEventNewIds prepared <$> preparedEventArguments prepared)

receivePendingArguments ::
  (forall a. IO a -> IO a) ->
  Connection ->
  (ReceiveBuffer -> ArgumentDecoder OwnedFd decoded -> IO (Either ReceiveBufferError (ArgumentPoll result))) ->
  ArgumentDecoder OwnedFd decoded ->
  IO (Either ConnectionError result)
receivePendingArguments restore connection consume decoder =
  consume (connectionReceiveBuffer connection) decoder >>= \case
    Left errorValue -> pure (Left (ConnectionReceiveBufferError errorValue))
    Right (ArgumentsReady value) -> pure (Right value)
    Right (AwaitingArgumentFds _) ->
      receiveIntoBuffer restore connection >>= \case
        Left errorValue -> pure (Left errorValue)
        Right () -> receivePendingArguments restore connection consume decoder

-- | 'Nothing' means the frame was dropped.
dispatchFrame :: Connection -> RawFrame -> IO (Maybe (Either ConnectionError DispatchResult))
dispatchFrame connection frame =
  mask $ \restore -> do
    preparedDispatch <-
      modifyMVar (connectionState connection) $ \case
        ConnectionClosedState -> pure (ConnectionClosedState, DispatchImmediate (Left ConnectionClosed))
        ConnectionFinished -> pure (ConnectionFinished, DispatchImmediate (Right DispatchFinished))
        failed@(ConnectionFailed errorValue) -> pure (failed, DispatchImmediate (Left errorValue))
        open@(ConnectionOpen connectionData) ->
          case Map.lookup (objectIdValue (rawFrameSender frame)) (connectionEventRoutes connectionData) of
            Nothing ->
              let errorValue = case lookupObjectInfo (rawFrameSender frame) (connectionObjects connectionData) of
                    Just info
                      | objectInfoLifecycle info == ObjectDestroyedByEvent ->
                          ConnectionEventError (EventObjectError (ObjectNotActive (rawFrameSender frame)))
                    _ -> ConnectionEventRouteMissing (rawFrameSender frame)
               in pure (ConnectionFailed errorValue, DispatchFailImmediate errorValue)
            Just (RetiredEventRoute interface object decoder) ->
              case prepareDroppedEvent interface object decoder frame (connectionObjects connectionData) of
                Left eventError ->
                  let errorValue = ConnectionEventError eventError
                   in pure (ConnectionFailed errorValue, DispatchFailImmediate errorValue)
                Right prepared ->
                  pure (open, DispatchDecodeDropped prepared)
            Just (RegisteredEventRoute interface object decoder finalize handler)
              | Right info <- validateObjectHandle interface object (connectionObjects connectionData)
              , objectInfoLifecycle info == ObjectRetired ->
                  case prepareDroppedEvent interface object decoder frame (connectionObjects connectionData) of
                    Left eventError ->
                      let errorValue = ConnectionEventError eventError
                       in pure (ConnectionFailed errorValue, DispatchFailImmediate errorValue)
                    Right prepared ->
                      pure (open, DispatchDecodeDropped prepared)
              | otherwise ->
                  case prepareEvent interface object decoder frame (connectionObjects connectionData) of
                    Left eventError ->
                      let errorValue = ConnectionEventError eventError
                       in pure (ConnectionFailed errorValue, DispatchFailImmediate errorValue)
                    Right prepared ->
                      pure (open, DispatchDecodeEvent interface object finalize handler prepared)
    case preparedDispatch of
      DispatchImmediate result -> pure (Just result)
      DispatchFailImmediate errorValue -> closeConnectionResources connection >> pure (Just (Left errorValue))
      DispatchDecodeDropped prepared -> do
        discarded <- try @SomeException (discardPreparedEvent restore connection prepared)
        case discarded of
          Left exception -> Just <$> handleConnectionException connection exception
          Right (Left errorValue) -> Just <$> failConnection connection errorValue
          Right (Right []) ->
            readMVar (connectionState connection) >>= \case
              ConnectionOpen _ -> pure Nothing
              ConnectionClosedState -> pure (Just (Left ConnectionClosed))
              ConnectionFinished -> pure (Just (Right DispatchFinished))
              ConnectionFailed errorValue -> pure (Just (Left errorValue))
          Right (Right newIds) ->
            let errorValue = ConnectionServerObjectRoutesMismatch (normalizeObjectIds newIds) []
             in Just <$> failConnection connection errorValue
      DispatchDecodeEvent interface object finalize handler prepared -> do
        decoded <- try @SomeException (decodePreparedEvent restore connection prepared)
        case decoded of
          Left exception -> Just <$> handleConnectionException connection exception
          Right (Left errorValue) -> Just <$> failConnection connection errorValue
          Right (Right (event, consumedFds)) -> do
            outcome <-
              ( modifyMVar (connectionState connection) $ \case
                  ConnectionClosedState -> do
                    closeOwnedDescriptors consumedFds
                    pure (ConnectionClosedState, DispatchReturned (Left ConnectionClosed))
                  ConnectionFinished -> do
                    closeOwnedDescriptors consumedFds
                    pure (ConnectionFinished, DispatchReturned (Right DispatchFinished))
                  failed@(ConnectionFailed errorValue) -> do
                    closeOwnedDescriptors consumedFds
                    pure (failed, DispatchReturned (Left errorValue))
                  open@(ConnectionOpen connectionData)
                    -- A concurrent destructor request may have retired the sender
                    -- while we waited for ancillary descriptors. Drop the event
                    -- and close its descriptors unless it introduced server IDs.
                    | Right info <- validateObjectHandle interface object (connectionObjects connectionData)
                    , objectInfoLifecycle info == ObjectRetired -> do
                        closeOwnedDescriptors consumedFds
                        case preparedEventNewIds prepared event of
                          [] -> pure (open, DispatchDropped)
                          newIds ->
                            let errorValue = ConnectionServerObjectRoutesMismatch (normalizeObjectIds newIds) []
                             in pure (ConnectionFailed errorValue, DispatchFailed errorValue)
                    | otherwise ->
                        case finalize interface prepared event (connectionObjects connectionData) of
                          Left errorValue -> do
                            closeOwnedDescriptors consumedFds
                            pure (ConnectionFailed errorValue, DispatchFailed errorValue)
                          Right transition ->
                            let result =
                                  EventDispatched
                                    DispatchedEvent
                                      { dispatchedEventSender = preparedEventSender prepared
                                      , dispatchedEventInterface = preparedEventInterface prepared
                                      , dispatchedEventName = preparedEventName prepared
                                      , dispatchedEventOpcode = preparedEventOpcode prepared
                                      }
                                nextData =
                                  connectionData
                                    { connectionObjects = transitionObjects transition
                                    , connectionEventRoutes =
                                        foldl
                                          installRoute
                                          (pruneRoutes (transitionObjects transition) (connectionEventRoutes connectionData))
                                          (transitionRoutes transition)
                                    }
                                invocation =
                                  EventInvocation
                                    result
                                    (sequence_ (transitionCallbacks transition) >> handler object event)
                             in pure (ConnectionOpen nextData, DispatchInvoke invocation)
              )
                `onException` closeOwnedDescriptors consumedFds
            case outcome of
              DispatchReturned result -> pure (Just result)
              DispatchFailed errorValue -> closeConnectionResources connection >> pure (Just (Left errorValue))
              DispatchInvoke invocation -> Just <$> runEventInvocation restore connection consumedFds invocation
              DispatchDropped -> pure Nothing

data EventInvocation = EventInvocation DispatchResult (IO ())

runEventInvocation ::
  (forall value. IO value -> IO value) ->
  Connection ->
  [OwnedFd] ->
  EventInvocation ->
  IO (Either ConnectionError DispatchResult)
runEventInvocation restore connection consumedFds (EventInvocation result action) = do
  attempted <- try @SomeException (restore action)
  case attempted of
    Right () -> pure (Right result)
    Left exception -> do
      closeOwnedDescriptors consumedFds
      handleConnectionException connection exception

data PrepareOutcome value
  = PrepareReturned (Either ConnectionError value)
  | PrepareReady (PreparedRequest OwnedFd) value

data PreparedDispatch
  = DispatchImmediate (Either ConnectionError DispatchResult)
  | DispatchFailImmediate ConnectionError
  | forall interface event.
    DispatchDecodeDropped
      (PreparedEvent interface OwnedFd event)
  | forall interface event.
    DispatchDecodeEvent
      (Interface interface)
      (Object interface)
      (Interface interface -> PreparedEvent interface OwnedFd event -> event -> ObjectTable -> Either ConnectionError EventTransition)
      (Object interface -> event -> IO ())
      (PreparedEvent interface OwnedFd event)

data DispatchOutcome
  = DispatchReturned (Either ConnectionError DispatchResult)
  | DispatchFailed ConnectionError
  | DispatchInvoke EventInvocation
  | DispatchDropped

finishConnection :: Connection -> IO (Either ConnectionError DispatchResult)
finishConnection connection = mask_ $ do
  result <-
    modifyMVar (connectionState connection) $ \case
      ConnectionOpen _ -> pure (ConnectionFinished, Right DispatchFinished)
      ConnectionFinished -> pure (ConnectionFinished, Right DispatchFinished)
      failed@(ConnectionFailed errorValue) -> pure (failed, Left errorValue)
      ConnectionClosedState -> pure (ConnectionClosedState, Left ConnectionClosed)
  closeConnectionResources connection
  pure result

failConnection :: Connection -> ConnectionError -> IO (Either ConnectionError value)
failConnection connection errorValue = mask_ $ do
  recordedError <- markConnectionFailed connection errorValue
  closeConnectionResources connection
  pure (Left recordedError)

markConnectionFailed :: Connection -> ConnectionError -> IO ConnectionError
markConnectionFailed connection errorValue =
  modifyMVar (connectionState connection) $ \case
    ConnectionOpen _ -> pure (ConnectionFailed errorValue, errorValue)
    failed@(ConnectionFailed existing) -> pure (failed, existing)
    ConnectionClosedState -> pure (ConnectionClosedState, ConnectionClosed)
    ConnectionFinished -> pure (ConnectionFinished, ConnectionClosed)

handleConnectionException :: Connection -> SomeException -> IO (Either ConnectionError value)
handleConnectionException connection exception = mask_ $ do
  let errorValue = ConnectionUnexpectedError (displayException exception)
  recordedError <- markConnectionFailed connection errorValue
  closeConnectionResources connection
  rethrowOrReturn recordedError exception

{- | Keep a request-retired object's decoder (dropping its handler closure) so
late in-flight events can be decoded and discarded, and drop routes for
server-destroyed or evicted objects immediately.
-}
pruneRoutes :: ObjectTable -> Map Word32 RegisteredEventRoute -> Map Word32 RegisteredEventRoute
pruneRoutes table = Map.mapMaybe retainRoute
 where
  retainRoute route = case route of
    RegisteredEventRoute interface object decoder _ _ ->
      case validateObjectHandle interface object table of
        Left _ -> Nothing
        Right info -> case objectInfoLifecycle info of
          ObjectActive -> Just route
          ObjectRetired -> Just (RetiredEventRoute interface object decoder)
          ObjectDestroyedByEvent -> Nothing
    RetiredEventRoute interface object _ ->
      case validateObjectHandle interface object table of
        Right info | objectInfoLifecycle info == ObjectRetired -> Just route
        _ -> Nothing

firstConnectionBufferError :: Either ReceiveBufferError value -> Either ConnectionError value
firstConnectionBufferError = either (Left . ConnectionReceiveBufferError) Right

rethrowOrReturn :: ConnectionError -> SomeException -> IO (Either ConnectionError value)
rethrowOrReturn recordedError exception
  | Just (_ :: IOException) <- fromException exception = pure (Left recordedError)
  | otherwise = throwIO exception

closeOwnedDescriptors :: [OwnedFd] -> IO ()
closeOwnedDescriptors = mapM_ (try @IOException . closeOwnedFd)

closeConnectionResources :: Connection -> IO ()
closeConnectionResources connection = do
  closeReceiveBuffer (connectionReceiveBuffer connection)
  closeTransportQuietly (connectionTransport connection)

closeTransportQuietly :: Transport -> IO ()
closeTransportQuietly transport = void (try @IOException (closeTransport transport))

receiveChunkSize :: Int
receiveChunkSize = 64 * 1024
