{-# LANGUAGE LambdaCase #-}

module Seki.Run.Input (
  InputGeneration (..),
  DeviceLifecycle (..),
  InputDevice (..),
  InputInventory (..),
  emptyInputInventory,
  discoverInput,
  updateInput,
  finishDiscovery,
  discoveryCohort,
  InputSession,
  openInputSession,
  readInputInventory,
  inputSessionAvailable,
  bindInputNotify,
  refreshInputOutputs,
  drainInputCompletions,
  closeInputSession,
  SettingOutcome (..),
  SettingResult (..),
  GenericRequest (..),
  planInput,
  readyXkbDependents,
  acknowledgeLibinput,
  finishFacetDiscovery,
) where

import Control.Exception (bracket, mask, onException)
import Control.Monad (join, unless, void, when)
import Data.IORef
import Data.Int (Int32)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Seki.Internal.Input
import Seki.Protocol.RiverInputManagementV1 qualified as Input
import Seki.Protocol.RiverLibinputConfigV1 qualified as L
import Seki.Protocol.RiverXkbConfigV1 qualified as X
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Run.Keymap
import Seki.Run.Libinput
import Seki.Run.Startup
import Seki.Run.XkbConfig
import Seki.Wire.Arguments (fixedFromRaw)
import Seki.Wire.Binding (Interface, RequestEncoder)
import Seki.Wire.Connection
import Seki.Wire.Connection.ObjectTable (Object, objectId, objectVersion)
import Seki.Wire.Connection.Registry
import Seki.Wire.Transport (OwnedFd, closeOwnedFd)
import Seki.Wire.Types (ObjectId)

newtype InputGeneration = InputGeneration Integer deriving (Eq, Ord, Show)
data DeviceLifecycle = Discovering | Ready | Removed deriving (Eq, Show)
data InputDevice = InputDevice
  { inputGeneration :: InputGeneration
  , inputObject :: Object Input.RiverInputDeviceV1
  , inputLifecycle :: DeviceLifecycle
  , inputName :: Maybe Text
  , inputType :: Maybe DeviceType
  , inputDefaults :: Map SettingKey InputSetting
  , inputCurrent :: Map SettingKey InputSetting
  , inputXkb :: XkbFacet
  , inputLibinput :: LibinputFacet
  , inputResults :: Map SettingKey SettingResult
  }
  deriving (Eq, Show)
data InputInventory = InputInventory
  { inputNextGeneration :: Integer
  , inputDevices :: Map InputGeneration InputDevice
  }
  deriving (Eq, Show)

emptyInputInventory :: InputInventory
emptyInputInventory = InputInventory 0 Map.empty

discoverInput :: Object Input.RiverInputDeviceV1 -> InputInventory -> InputInventory
discoverInput object inventory =
  inventory
    { inputNextGeneration = next + 1
    , inputDevices = Map.insert generation (InputDevice generation object Discovering Nothing Nothing Map.empty Map.empty (emptyXkbFacet FacetUnavailable) (emptyFacet FacetUnavailable) Map.empty) (inputDevices inventory)
    }
 where
  next = inputNextGeneration inventory
  generation = InputGeneration next

adjustDevice :: InputGeneration -> (InputDevice -> InputDevice) -> InputInventory -> InputInventory
adjustDevice generation = adjustDevices [generation]

adjustDevices :: [InputGeneration] -> (InputDevice -> InputDevice) -> InputInventory -> InputInventory
adjustDevices generations update inventory = inventory{inputDevices = foldr (Map.adjust update) (inputDevices inventory) generations}

mapDevices :: (InputDevice -> InputDevice) -> InputInventory -> InputInventory
mapDevices update inventory = inventory{inputDevices = fmap update (inputDevices inventory)}

setOutcome :: SettingKey -> SettingOutcome -> InputDevice -> InputDevice
setOutcome key outcome device = device{inputResults = Map.adjust (\result -> result{settingOutcome = outcome}) key (inputResults device)}

-- | Capture identities, never reusable wire IDs, for a particular sync request.
discoveryCohort :: InputInventory -> [InputGeneration]
discoveryCohort = Map.keys . Map.filter (\d -> inputLifecycle d == Discovering && objectVersion (inputObject d) == 1) . inputDevices

finishDiscovery :: [InputGeneration] -> InputInventory -> InputInventory
finishDiscovery cohort = adjustDevices cohort ready
 where
  ready d
    | inputLifecycle d == Discovering, Just _ <- inputName d, Just _ <- inputType d = d{inputLifecycle = Ready}
    | otherwise = d

updateInput :: InputGeneration -> Input.RiverInputDeviceV1Event fd -> InputInventory -> InputInventory
updateInput generation event = adjustDevice generation update
 where
  update d | inputLifecycle d == Removed = d
  update d = case event of
    Input.RiverInputDeviceV1Removed -> d{inputLifecycle = Removed, inputXkb = emptyXkbFacet FacetRemoved, inputLibinput = emptyFacet FacetRemoved, inputResults = fmap (\r -> r{settingOutcome = SettingRemoved}) (inputResults d)}
    Input.RiverInputDeviceV1Name name -> d{inputName = Just name}
    Input.RiverInputDeviceV1Type kind -> d{inputType = deviceType kind}
    Input.RiverInputDeviceV1Done -> case (inputName d, inputType d) of
      (Just _, Just _) -> d{inputLifecycle = Ready}
      _ -> d
  deviceType = \case
    Input.RiverInputDeviceV1TypeEnumKeyboard -> Just Keyboard
    Input.RiverInputDeviceV1TypeEnumPointer -> Just Pointer
    Input.RiverInputDeviceV1TypeEnumTouch -> Just Touch
    Input.RiverInputDeviceV1TypeEnumTablet -> Just Tablet
    _ -> Nothing

data SettingOutcome = SettingPending | SettingInFlight | SettingApplied | SettingRejectedInvalid | SettingSent | SettingObserved | SettingUnavailable | SettingUnsupported | SettingRemoved deriving (Eq, Show)
data SettingResult = SettingResult
  { settingDesired :: InputSetting
  , settingRevision :: Integer
  , settingFacet :: Maybe FacetGeneration
  , settingTarget :: Maybe ObjectId
  , settingOutcome :: SettingOutcome
  }
  deriving (Eq, Show)
data GenericRequest
  = GenericRepeat InputGeneration Int32 Int32
  | GenericScroll InputGeneration Int32
  | GenericMapOutput InputGeneration (Maybe ObjectId)
  | GenericMapRectangle InputGeneration InputRectangle
  deriving (Eq, Show)

{- | Sent means encoded and queued, never compositor application. Generic input
management has no current/default events or result objects.
-}
planInput :: [InputRule] -> Map Text ObjectId -> InputInventory -> (InputInventory, [GenericRequest])
planInput rules outputs inventory =
  let (requests, devices) = Map.mapAccumWithKey planDevice [] (inputDevices inventory)
   in (inventory{inputDevices = devices}, requests)
 where
  planDevice requests generation device
    | inputLifecycle device /= Ready = (requests, device)
    | Just name <- inputName device
    , Just kind <- inputType device =
        let desired = resolveInputRules rules name kind
            results = Map.mapWithKey preserveSent (Map.map (classifyDevice device kind) desired)
            preserveSent key new = case Map.lookup key (inputResults device) of
              Just old | settingDesired old == settingDesired new, settingTarget old == settingTarget new, settingFacet old == settingFacet new, settingOutcome new == SettingPending, settingOutcome old /= SettingRemoved -> old
              Just old | settingDesired old == settingDesired new, settingTarget old == settingTarget new, settingFacet old == settingFacet new, settingOutcome old == settingOutcome new -> old
              Just old -> new{settingRevision = settingRevision old + 1}
              _ -> new
            changed = Map.differenceWith (\new old -> if new == old then Nothing else Just new) results (inputResults device)
            sends = concatMap (requestFor generation) [r | r <- Map.elems changed, settingOutcome r == SettingPending]
         in (requests <> sends, device{inputResults = results})
    | otherwise = (requests, device)
  requestFor generation r = case settingDesired r of
    RepeatInfo rate delay -> [GenericRepeat generation rate delay]
    ScrollFactor factor -> [GenericScroll generation (round (factor * 256))]
    MapOutput _ -> [GenericMapOutput generation (settingTarget r)]
    MapRectangle rectangle -> [GenericMapRectangle generation (fromMaybe (InputRectangle 0 0 0 0) rectangle)]
    _ -> []
  classifyDevice device kind setting
    | xkbKey (settingKey setting) =
        let facet = inputXkb device
         in SettingResult setting 0 (xkbGeneration facet) (objectId <$> xkbObject facet) $ case xkbLifecycle facet of
              FacetUnavailable -> SettingUnavailable
              FacetRemoved -> SettingUnavailable
              FacetDiscovering -> SettingPending
              FacetReady | ScrollLock _ <- setting, maybe True ((< 3) . objectVersion) (xkbObject facet) -> SettingUnsupported
              FacetReady -> SettingPending
    | libinputKey (settingKey setting) = SettingResult setting 0 (facetGeneration (inputLibinput device)) (objectId <$> facetObject (inputLibinput device)) $ case facetLifecycle (inputLibinput device) of
        FacetUnavailable -> SettingUnavailable
        FacetRemoved -> SettingUnavailable
        FacetDiscovering -> SettingPending
        FacetReady -> case supportsSetting (inputLibinput device) setting of
          Just False -> SettingUnsupported
          -- River settles unknown support with the request's result.
          _ -> SettingPending
    | otherwise = classify kind setting
  classify kind setting = case setting of
    RepeatInfo _ _ -> result (kind == Keyboard)
    ScrollFactor _ -> result (kind == Pointer)
    MapRectangle _ -> result (kind /= Keyboard)
    MapOutput target
      | kind == Keyboard -> result False
      | Just name <- target -> case Map.lookup name outputs of
          Nothing -> SettingResult setting 0 Nothing Nothing SettingUnavailable
          Just output -> SettingResult setting 0 Nothing (Just output) SettingPending
      | otherwise -> result True
    _ -> SettingResult setting 0 Nothing Nothing SettingUnavailable
   where
    result supported = SettingResult setting 0 Nothing Nothing (if supported then SettingPending else SettingUnsupported)

-- | One session's input state, and what its event handlers share.
data InputSession = InputSession
  { inputSessionAvailable :: IORef Bool
  , inputState :: IORef InputInventory
  , inputNotify :: IORef (IO ())
  , inputPublished :: IORef (Bool, InputInventory)
  -- ^ What 'inputNotify' last reported.
  , inputOutputs :: IORef (Map Text ObjectId)
  , inputLibinputEnabled :: IORef Bool
  , inputLibinputManager :: IORef (Maybe (Object L.RiverLibinputConfigV1))
  , inputXkbEnabled :: IORef Bool
  , inputXkbManager :: IORef (Maybe (Object X.RiverXkbConfigV1))
  , inputKeymaps :: KeymapLoads KeymapToken
  , inputKeymapObjects :: IORef (Map ObjectId (Object X.RiverXkbKeymapV1))
  , inputKeymapOutstanding :: IORef Int
  -- ^ Keymaps that are loading or that river has not answered yet.
  , inputWayland :: WaylandSession
  , inputRules :: [InputRule]
  , inputFailed :: ConnectionError -> IO ()
  }

-- | The keyboard and the exact setting a keymap was loaded for.
type KeymapToken = (InputGeneration, Object X.RiverXkbKeyboardV1, SettingResult)

newInputSession :: [InputRule] -> WaylandSession -> (ConnectionError -> IO ()) -> IO InputSession
newInputSession rules wayland failed = do
  available <- newIORef True
  state <- newIORef emptyInputInventory
  notify <- newIORef (pure ())
  published <- newIORef (True, emptyInputInventory)
  outputs <- newIORef Map.empty
  libinputEnabled <- newIORef False
  libinputManager <- newIORef Nothing
  xkbEnabled <- newIORef False
  xkbManager <- newIORef Nothing
  keymaps <- newKeymapLoads
  keymapObjects <- newIORef Map.empty
  keymapOutstanding <- newIORef 0
  pure
    InputSession
      { inputSessionAvailable = available
      , inputState = state
      , inputNotify = notify
      , inputPublished = published
      , inputOutputs = outputs
      , inputLibinputEnabled = libinputEnabled
      , inputLibinputManager = libinputManager
      , inputXkbEnabled = xkbEnabled
      , inputXkbManager = xkbManager
      , inputKeymaps = keymaps
      , inputKeymapObjects = keymapObjects
      , inputKeymapOutstanding = keymapOutstanding
      , inputWayland = wayland
      , inputRules = rules
      , inputFailed = failed
      }

bindInputNotify :: InputSession -> IO () -> IO ()
bindInputNotify session = writeIORef (inputNotify session)

closeInputSession :: InputSession -> IO ()
closeInputSession session = writeIORef (inputNotify session) (pure ()) >> closeKeymapLoads (inputKeymaps session)

refreshInputOutputs :: InputSession -> Map Text ObjectId -> IO ()
refreshInputOutputs session outputs = writeIORef (inputOutputs session) outputs >> applyInput session

readInputInventory :: InputSession -> IO InputInventory
readInputInventory = readIORef . inputState

modifyInventory :: InputSession -> (InputInventory -> InputInventory) -> IO ()
modifyInventory session = modifyIORef' (inputState session)

inputConnection :: InputSession -> Connection
inputConnection = waylandConnection . inputWayland

request :: InputSession -> Interface interface -> Object interface -> RequestEncoder OwnedFd -> IO ()
request session interface object encoder = submitRequest (inputConnection session) interface object encoder >>= either (inputFailed session) pure

-- | Send one setting, and record that it was sent.
sendSetting :: InputSession -> Interface interface -> Object interface -> RequestEncoder OwnedFd -> InputGeneration -> SettingKey -> IO ()
sendSetting session interface object encoder generation key =
  submitRequest (inputConnection session) interface object encoder >>= \case
    Left e -> inputFailed session e
    Right () -> modifyInventory session (adjustDevice generation (setOutcome key SettingSent))

-- | Run the action once river has handled every request sent so far.
syncInput :: InputSession -> IO () -> IO ()
syncInput session action =
  submitNewObjectRequestWithRoute
    (inputConnection session)
    Wayland.wlDisplayInterface
    (waylandDisplay (inputWayland session))
    Wayland.wlCallbackInterface
    1
    (Wayland.encodeWlDisplaySync . objectId)
    (eventRoute Wayland.decodeWlCallbackEvent (\_ _ -> action))
    >>= either (inputFailed session) (const (pure ()))

-- | Optional discovery; absence is distinct from an empty device inventory.
openInputSession :: [InputRule] -> WaylandSession -> (ConnectionError -> IO ()) -> IO (Either ConnectionError (Maybe InputSession))
openInputSession rules wayland failed = do
  catalog <- readWaylandGlobalCatalog wayland
  case catalog of
    Left _ -> pure (Right Nothing)
    Right globals -> case selectGlobals Input.riverInputManagerV1Interface 2 globals of
      Left _ -> pure (Right Nothing)
      Right [] -> pure (Right Nothing)
      Right (global : _) -> mask $ \restore -> do
        session <- newInputSession rules wayland failed
        restore
          ( bindGlobalWithRoute (waylandConnection wayland) (waylandRegistry wayland) global (inputManagerRoute session) >>= \case
              Left e -> closeKeymapLoads (inputKeymaps session) >> pure (Left e)
              Right _ -> do
                bindLibinput session globals
                bindXkb session globals
                pure (Right (Just session))
          )
          `onException` closeKeymapLoads (inputKeymaps session)

inputManagerRoute :: InputSession -> EventRoute Input.RiverInputManagerV1
inputManagerRoute session =
  eventRouteWithServerObjects
    Input.decodeRiverInputManagerV1Event
    ( \case
        Input.RiverInputManagerV1InputDevice new -> [serverObjectRoute new Input.riverInputDeviceV1Interface (eventRoute Input.decodeRiverInputDeviceV1Event (handleDeviceEvent session)) (handleDeviceCreated session)]
        _ -> []
    )
    ( \manager -> \case
        Input.RiverInputManagerV1Finished -> do
          writeIORef (inputSessionAvailable session) False
          inventory <- readInputInventory session
          mapM_ retireDevice (Map.elems (inputDevices inventory))
          request session Input.riverInputManagerV1Interface manager Input.encodeRiverInputManagerV1Destroy
          applyInput session
        _ -> pure ()
    )
 where
  retireDevice device = when (inputLifecycle device /= Removed) $ do
    modifyInventory session (updateInput (inputGeneration device) Input.RiverInputDeviceV1Removed)
    mapM_ (destroyKeyboard session) (xkbObject (inputXkb device))
    retireFacet session (inputLibinput device)
    request session Input.riverInputDeviceV1Interface (inputObject device) Input.encodeRiverInputDeviceV1Destroy

handleDeviceCreated :: InputSession -> Object Input.RiverInputDeviceV1 -> IO ()
handleDeviceCreated session object = do
  libinputEnabled <- readIORef (inputLibinputEnabled session)
  xkbEnabled <- readIORef (inputXkbEnabled session)
  generation <- InputGeneration . inputNextGeneration <$> readInputInventory session
  let discovering enabled = if enabled then FacetDiscovering else FacetUnavailable
      settle update = syncInput session (modifyInventory session (adjustDevice generation update) >> applyInput session)
  modifyInventory session $
    adjustDevice generation (\d -> d{inputXkb = emptyXkbFacet (discovering xkbEnabled), inputLibinput = emptyFacet (discovering libinputEnabled)})
      . discoverInput object
  when xkbEnabled $
    settle (\d -> if isNothing (xkbObject (inputXkb d)) then d{inputXkb = emptyXkbFacet FacetUnavailable} else d)
  when libinputEnabled $
    settle (\d -> if isNothing (facetObject (inputLibinput d)) then d{inputLibinput = emptyFacet FacetUnavailable} else d)
  when (objectVersion object == 1) $ do
    cohort <- discoveryCohort <$> readInputInventory session
    syncInput session (modifyInventory session (finishDiscovery cohort) >> applyInput session)

handleDeviceEvent :: InputSession -> Object Input.RiverInputDeviceV1 -> Input.RiverInputDeviceV1Event OwnedFd -> IO ()
handleDeviceEvent session object event = do
  inventory <- readInputInventory session
  let matching = Map.filter (\d -> inputObject d == object && inputLifecycle d /= Removed) (inputDevices inventory)
  mapM_ (\generation -> modifyInventory session (updateInput generation event)) (Map.keys matching)
  applyInput session
  case event of
    Input.RiverInputDeviceV1Removed -> do
      mapM_ (retireFacet session . inputLibinput) matching
      request session Input.riverInputDeviceV1Interface object Input.encodeRiverInputDeviceV1Destroy
      modifyInventory session (\i -> i{inputDevices = inputDevices i `Map.withoutKeys` Map.keysSet matching})
      applyInput session
    _ -> pure ()

-- | Send what the rules now ask for, and notify the owner when the visible state changed.
applyInput :: InputSession -> IO ()
applyInput session = do
  inventory <- readInputInventory session
  outputs <- readIORef (inputOutputs session)
  let (next, requests) = planInput (inputRules session) outputs inventory
      devices = Map.elems (inputDevices next)
  writeIORef (inputState session) next
  mapM_ (sendGeneric session) requests
  mapM_ (sendXkb session) devices
  mapM_ (sendLibinput session) devices
  latest <- readInputInventory session
  live <- readIORef (inputSessionAvailable session)
  previous <- readIORef (inputPublished session)
  when ((live, latest) /= previous) $ do
    writeIORef (inputPublished session) (live, latest)
    join (readIORef (inputNotify session))

sendGeneric :: InputSession -> GenericRequest -> IO ()
sendGeneric session command = do
  inventory <- readInputInventory session
  case Map.lookup generation (inputDevices inventory) of
    Just device | inputLifecycle device == Ready -> sendSetting session Input.riverInputDeviceV1Interface (inputObject device) encoder generation key
    _ -> pure ()
 where
  (generation, key, encoder) = case command of
    GenericRepeat gen rate delay -> (gen, RepeatInfoKey, Input.encodeRiverInputDeviceV1SetRepeatInfo rate delay)
    GenericScroll gen raw -> (gen, ScrollFactorKey, Input.encodeRiverInputDeviceV1SetScrollFactor (fixedFromRaw raw))
    GenericMapOutput gen target -> (gen, MapOutputKey, Input.encodeRiverInputDeviceV1MapToOutput target)
    GenericMapRectangle gen (InputRectangle x y width height) -> (gen, MapRectangleKey, Input.encodeRiverInputDeviceV1MapToRectangle x y width height)

sendXkb :: InputSession -> InputDevice -> IO ()
sendXkb session device = case (inputLifecycle device, xkbLifecycle (inputXkb device), xkbObject (inputXkb device)) of
  (Ready, FacetReady, Just keyboard) -> do
    case Map.lookup KeymapKey (inputResults device) of
      Just desired
        | settingOutcome desired == SettingPending
        , Keymap path <- settingDesired desired ->
            loadKeyboardKeymap session (inputGeneration device, keyboard, desired) path
      _ -> pure ()
    mapM_ (sendDependent keyboard) (readyXkbDependents device)
  _ -> pure ()
 where
  sendDependent keyboard (key, desired) =
    mapM_ (\encoder -> sendSetting session X.riverXkbKeyboardV1Interface keyboard encoder (inputGeneration device) key) (xkbRequest (settingDesired desired))

loadKeyboardKeymap :: InputSession -> KeymapToken -> FilePath -> IO ()
loadKeyboardKeymap session token path = do
  count <- readIORef (inputKeymapOutstanding session)
  when (count < 32) $ do
    startKeymapLoad (inputKeymaps session) (join (readIORef (inputNotify session))) token path
    modifyIORef' (inputKeymapOutstanding session) (+ 1)
    setKeymapOutcome session token SettingInFlight

-- | Whether the device still wants this keymap on this keyboard.
matchesToken :: KeymapToken -> InputDevice -> Bool
matchesToken (generation, keyboard, desired) device =
  inputGeneration device == generation
    && inputLifecycle device == Ready
    && xkbObject (inputXkb device) == Just keyboard
    && xkbGeneration (inputXkb device) == settingFacet desired
    && maybe False (\r -> settingRevision r == settingRevision desired && settingDesired r == settingDesired desired) (Map.lookup KeymapKey (inputResults device))

keymapIsCurrent :: InputSession -> KeymapToken -> IO Bool
keymapIsCurrent session token = any (matchesToken token) . inputDevices <$> readInputInventory session

adjustTokenDevice :: InputSession -> KeymapToken -> (InputDevice -> InputDevice) -> IO ()
adjustTokenDevice session token update = modifyInventory session (mapDevices (\d -> if matchesToken token d then update d else d))

setKeymapOutcome :: InputSession -> KeymapToken -> SettingOutcome -> IO ()
setKeymapOutcome session token outcome = adjustTokenDevice session token (setOutcome KeymapKey outcome)

-- | One fewer keymap to wait for.
settleKeymap :: InputSession -> IO ()
settleKeymap session = modifyIORef' (inputKeymapOutstanding session) (subtract 1)

-- | Send river the keymaps that finished loading.
drainInputCompletions :: InputSession -> IO ()
drainInputCompletions session =
  bracket
    (drainKeymaps (inputKeymaps session))
    (mapM_ (mapM_ closeOwnedFd . snd))
    (mapM_ (uncurry (sendLoadedKeymap session)))
    >> applyInput session

sendLoadedKeymap :: InputSession -> KeymapToken -> Maybe OwnedFd -> IO ()
sendLoadedKeymap session token snapshot = do
  current <- keymapIsCurrent session token
  case (current, snapshot) of
    (False, _) -> settleKeymap session >> mapM_ closeOwnedFd snapshot
    (True, Nothing) -> settleKeymap session >> setKeymapOutcome session token SettingUnavailable
    (True, Just fd) ->
      readIORef (inputXkbManager session) >>= \case
        Nothing -> settleKeymap session >> void (closeOwnedFd fd) >> setKeymapOutcome session token SettingUnavailable
        Just manager -> createKeymap session token manager fd

createKeymap :: InputSession -> KeymapToken -> Object X.RiverXkbConfigV1 -> OwnedFd -> IO ()
createKeymap session token manager fd = do
  created <-
    submitInheritedObjectRequestWithRoute
      (inputConnection session)
      X.riverXkbConfigV1Interface
      manager
      X.riverXkbKeymapV1Interface
      (\keymap -> X.encodeRiverXkbConfigV1CreateKeymap (objectId keymap) fd X.RiverXkbConfigV1KeymapFormatEnumTextV1)
      (eventRoute X.decodeRiverXkbKeymapV1Event (handleKeymapEvent session token))
      `onException` void (closeOwnedFd fd)
  case created of
    Left e -> settleKeymap session >> void (closeOwnedFd fd) >> setKeymapOutcome session token SettingUnavailable >> inputFailed session e
    Right keymap -> modifyIORef' (inputKeymapObjects session) (Map.insert (objectId keymap) keymap)

handleKeymapEvent :: InputSession -> KeymapToken -> Object X.RiverXkbKeymapV1 -> X.RiverXkbKeymapV1Event OwnedFd -> IO ()
handleKeymapEvent session token@(_, keyboard, _) keymap event = do
  settleKeymap session
  current <- keymapIsCurrent session token
  when current $ case event of
    X.RiverXkbKeymapV1Success ->
      submitRequest (inputConnection session) X.riverXkbKeyboardV1Interface keyboard (X.encodeRiverXkbKeyboardV1SetKeymap (objectId keymap))
        >>= either (inputFailed session) (const (setKeymapOutcome session token SettingSent))
    X.RiverXkbKeymapV1Failure message -> do
      setKeymapOutcome session token SettingRejectedInvalid
      adjustTokenDevice session token (\d -> d{inputXkb = (inputXkb d){xkbDiagnostics = take 16 (Text.take 1024 message : xkbDiagnostics (inputXkb d))}})
  retireKeymap session keymap
  applyInput session

retireKeymap :: InputSession -> Object X.RiverXkbKeymapV1 -> IO ()
retireKeymap session keymap = do
  modifyIORef' (inputKeymapObjects session) (Map.delete (objectId keymap))
  request session X.riverXkbKeymapV1Interface keymap X.encodeRiverXkbKeymapV1Destroy

retireKeymaps :: InputSession -> IO ()
retireKeymaps session = do
  objects <- atomicModifyIORef' (inputKeymapObjects session) (\old -> (Map.empty, Map.elems old))
  mapM_ (retireKeymap session) objects

retireFacet :: InputSession -> LibinputFacet -> IO ()
retireFacet session facet = mapM_ (destroyLibinputDevice session) (facetObject facet)

destroyLibinputDevice :: InputSession -> Object L.RiverLibinputDeviceV1 -> IO ()
destroyLibinputDevice session object = request session L.riverLibinputDeviceV1Interface object L.encodeRiverLibinputDeviceV1Destroy

destroyKeyboard :: InputSession -> Object X.RiverXkbKeyboardV1 -> IO ()
destroyKeyboard session keyboard = request session X.riverXkbKeyboardV1Interface keyboard X.encodeRiverXkbKeyboardV1Destroy

-- | The live device that uses this wire ID now.
liveGeneration :: ObjectId -> InputInventory -> Maybe InputGeneration
liveGeneration object inventory = fst <$> Map.lookupMin (Map.filter (\d -> objectId (inputObject d) == object && inputLifecycle d /= Removed) (inputDevices inventory))

bindLibinput :: InputSession -> GlobalCatalog -> IO ()
bindLibinput session globals =
  case selectGlobals L.riverLibinputConfigV1Interface 2 globals of
    Right (global : _) -> do
      writeIORef (inputLibinputEnabled session) True
      serial <- newIORef (0 :: Integer)
      unassociated <- newIORef Map.empty
      let route =
            eventRouteWithServerObjects
              L.decodeRiverLibinputConfigV1Event
              ( \case
                  L.RiverLibinputConfigV1LibinputDevice new ->
                    [serverObjectRoute new L.riverLibinputDeviceV1Interface (eventRoute L.decodeRiverLibinputDeviceV1Event handle) created]
                  _ -> []
              )
              ( \manager -> \case
                  L.RiverLibinputConfigV1Finished -> do
                    writeIORef (inputLibinputManager session) Nothing
                    writeIORef (inputLibinputEnabled session) False
                    inventory <- readInputInventory session
                    mapM_ (retireFacet session . inputLibinput) (inputDevices inventory)
                    modifyInventory session (mapDevices (\d -> publishFacet d (emptyFacet FacetUnavailable)))
                    request session L.riverLibinputConfigV1Interface manager L.encodeRiverLibinputConfigV1Destroy
                    applyInput session
                  _ -> pure ()
              )
          created object = do
            token <- atomicModifyIORef' serial (\n -> (n + 1, FacetGeneration n))
            modifyIORef' unassociated (Map.insert (objectId object) token)
            when (objectVersion object == 1) $ syncInput session $ do
              modifyInventory session (finishFacetDiscovery object token)
              applyInput session
          handle object event = do
            inventory <- readInputInventory session
            case event of
              L.RiverLibinputDeviceV1InputDevice generic -> do
                token <- atomicModifyIORef' unassociated (\pending -> (Map.delete (objectId object) pending, Map.lookup (objectId object) pending))
                case liveGeneration generic inventory of
                  Nothing -> destroyLibinputDevice session object
                  Just generation -> modifyInventory session (adjustDevice generation (\d -> d{inputLibinput = (emptyFacet FacetDiscovering){facetObject = Just object, facetGeneration = token}}))
              _ -> do
                let matching = Map.keys (Map.filter ((== Just object) . facetObject . inputLibinput) (inputDevices inventory))
                modifyInventory session (adjustDevices matching (updateLibinput object event))
                case event of
                  L.RiverLibinputDeviceV1Removed | not (null matching) -> destroyLibinputDevice session object
                  _ -> pure ()
            applyInput session
      bindGlobalWithRoute (inputConnection session) (waylandRegistry (inputWayland session)) global route
        >>= either (inputFailed session) (writeIORef (inputLibinputManager session) . Just)
    _ -> pure ()

-- | Version 1 has no done event, so there each later event publishes at once.
updateLibinput :: Object L.RiverLibinputDeviceV1 -> L.RiverLibinputDeviceV1Event fd -> InputDevice -> InputDevice
updateLibinput object event device = case event of
  L.RiverLibinputDeviceV1Done -> publishFacet device facet
  L.RiverLibinputDeviceV1Removed -> (publishFacet device (emptyFacet FacetRemoved)){inputResults = Map.mapWithKey (\key r -> if libinputKey key then r{settingOutcome = SettingUnavailable} else r) (inputResults device)}
  _
    | objectVersion object == 1 && facetLifecycle facet == FacetReady -> publishFacet device facet
    | otherwise -> device{inputLibinput = facet}
 where
  facet = updateFacet event (inputLibinput device)

publishFacet :: InputDevice -> LibinputFacet -> InputDevice
publishFacet device facet = device{inputLibinput = facet, inputDefaults = facetDefaults facet, inputCurrent = Map.union (xkbValues (xkbCurrent (inputXkb device))) (facetCurrent facet)}

awaitingLibinput :: InputInventory -> Int
awaitingLibinput inventory =
  length
    [ ()
    | device <- Map.elems (inputDevices inventory)
    , inputLifecycle device == Ready
    , facetLifecycle (inputLibinput device) == FacetReady
    , (key, setting) <- Map.toList (inputResults device)
    , libinputKey key
    , settingOutcome setting == SettingInFlight
    ]

sendLibinput :: InputSession -> InputDevice -> IO ()
sendLibinput session device = case (facetLifecycle (inputLibinput device), facetObject (inputLibinput device)) of
  (FacetReady, Just object) | inputLifecycle device == Ready -> mapM_ (sendLibinputSetting session (inputGeneration device) object) (inputResults device)
  _ -> pure ()

sendLibinputSetting :: InputSession -> InputGeneration -> Object L.RiverLibinputDeviceV1 -> SettingResult -> IO ()
sendLibinputSetting session generation object desired =
  when (libinputKey key && settingOutcome desired == SettingPending) $ do
    count <- awaitingLibinput <$> readInputInventory session
    when (count < 256) $ do
      modifyInventory session (adjustDevice generation (setOutcome key SettingInFlight))
      case settingDesired desired of
        Acceleration (AccelerationCurves curves) ->
          readIORef (inputLibinputManager session) >>= maybe (complete SettingUnavailable) (\manager -> sendCurves session manager object curves stillCurrent complete)
        setting ->
          maybe (complete SettingUnavailable) (\encoder -> requestResult session L.riverLibinputDeviceV1Interface object encoder complete) (settingRequest setting)
 where
  key = settingKey (settingDesired desired)
  complete outcome = modifyInventory session (acknowledgeLibinput generation object desired outcome)
  stillCurrent = do
    inventory <- readInputInventory session
    pure $ case Map.lookup generation (inputDevices inventory) of
      Just current -> facetObject (inputLibinput current) == Just object && Map.lookup key (inputResults current) == Just desired{settingOutcome = SettingInFlight}
      Nothing -> False

-- | Send a request that river answers with a result object.
requestResult :: InputSession -> Interface parent -> Object parent -> (ObjectId -> RequestEncoder OwnedFd) -> (SettingOutcome -> IO ()) -> IO ()
requestResult session interface parent encoder callback =
  submitNewObjectRequestWithRoute
    (inputConnection session)
    interface
    parent
    L.riverLibinputResultV1Interface
    1
    (encoder . objectId)
    (eventRoute L.decodeRiverLibinputResultV1Event (\_ event -> callback (acknowledged event) >> applyInput session))
    >>= \case
      Left e -> callback SettingUnavailable >> inputFailed session e
      Right _ -> pure ()
 where
  acknowledged = \case
    L.RiverLibinputResultV1Success -> SettingApplied
    L.RiverLibinputResultV1Unsupported -> SettingUnsupported
    L.RiverLibinputResultV1Invalid -> SettingRejectedInvalid

{- | Build a custom acceleration config one curve at a time, then apply it. The
config is destroyed once, whether it is applied, rejected, or abandoned.
-}
sendCurves :: InputSession -> Object L.RiverLibinputConfigV1 -> Object L.RiverLibinputDeviceV1 -> [AccelCurve] -> IO Bool -> (SettingOutcome -> IO ()) -> IO ()
sendCurves session manager object curves stillCurrent complete = do
  allocated <-
    submitNewObjectRequest
      (inputConnection session)
      L.riverLibinputConfigV1Interface
      manager
      L.riverLibinputAccelConfigV1Interface
      1
      (\config -> L.encodeRiverLibinputConfigV1CreateAccelConfig (objectId config) L.RiverLibinputDeviceV1AccelProfileEnumCustom)
  case allocated of
    Left e -> complete SettingUnavailable >> inputFailed session e
    Right config -> do
      retired <- newIORef False
      let destroy = do
            previous <- atomicModifyIORef' retired (True,)
            unless previous $ request session L.riverLibinputAccelConfigV1Interface config L.encodeRiverLibinputAccelConfigV1Destroy
          points remaining = do
            live <- stillCurrent
            case remaining of
              _ | not live -> destroy
              [] -> requestResult session L.riverLibinputDeviceV1Interface object (\result -> L.encodeRiverLibinputDeviceV1ApplyAccelConfig result (objectId config)) complete >> destroy
              AccelCurve kind step values : rest ->
                requestResult
                  session
                  L.riverLibinputAccelConfigV1Interface
                  config
                  (\result -> L.encodeRiverLibinputAccelConfigV1SetPoints result (curveType kind) (encodeDoubles [step]) (encodeDoubles values))
                  (\outcome -> (if outcome == SettingApplied then points rest else complete outcome >> destroy) `onException` destroy)
      points curves `onException` destroy
 where
  curveType = \case
    CurveFallback -> L.RiverLibinputAccelConfigV1AccelTypeEnumFallback
    CurveMotion -> L.RiverLibinputAccelConfigV1AccelTypeEnumMotion
    CurveScroll -> L.RiverLibinputAccelConfigV1AccelTypeEnumScroll

acknowledgeLibinput :: InputGeneration -> Object L.RiverLibinputDeviceV1 -> SettingResult -> SettingOutcome -> InputInventory -> InputInventory
acknowledgeLibinput generation object desired outcome = adjustDevice generation update
 where
  update device
    | inputLifecycle device == Removed || facetGeneration (inputLibinput device) /= settingFacet desired || facetObject (inputLibinput device) /= Just object = device
    | otherwise = device{inputResults = Map.adjust record (settingKey (settingDesired desired)) (inputResults device)}
  record current
    | settingFacet current == settingFacet desired && settingRevision current == settingRevision desired && settingDesired current == settingDesired desired && settingOutcome current == SettingInFlight = current{settingOutcome = outcome}
    | otherwise = current

finishFacetDiscovery :: Object L.RiverLibinputDeviceV1 -> FacetGeneration -> InputInventory -> InputInventory
finishFacetDiscovery object token = mapDevices ready
 where
  ready device
    | facetObject facet == Just object && facetGeneration facet == Just token && facetLifecycle facet == FacetDiscovering = publishFacet device facet{facetLifecycle = FacetReady}
    | otherwise = device
   where
    facet = inputLibinput device

finishXkbDiscovery :: Object X.RiverXkbKeyboardV1 -> FacetGeneration -> InputInventory -> InputInventory
finishXkbDiscovery keyboard token = mapDevices ready
 where
  ready device
    | inputLifecycle device /= Removed && xkbObject facet == Just keyboard && xkbGeneration facet == Just token && xkbLifecycle facet == FacetDiscovering = publishXkb device (commitXkb facet)
    | otherwise = device
   where
    facet = inputXkb device

bindXkb :: InputSession -> GlobalCatalog -> IO ()
bindXkb session globals = case selectGlobals X.riverXkbConfigV1Interface 3 globals of
  Right (global : _) -> do
    writeIORef (inputXkbEnabled session) True
    serial <- newIORef (0 :: Integer)
    unassociated <- newIORef Map.empty
    let created keyboard = do
          token <- atomicModifyIORef' serial (\n -> (n + 1, FacetGeneration n))
          modifyIORef' unassociated (Map.insert (objectId keyboard) token)
          when (objectVersion keyboard == 1) $ syncInput session $ do
            modifyInventory session (finishXkbDiscovery keyboard token)
            applyInput session
        handle keyboard event = do
          inventory <- readInputInventory session
          case event of
            X.RiverXkbKeyboardV1InputDevice generic -> do
              token <- atomicModifyIORef' unassociated (\pending -> (Map.delete (objectId keyboard) pending, Map.lookup (objectId keyboard) pending))
              case liveGeneration generic inventory of
                Nothing -> destroyKeyboard session keyboard
                Just generation -> modifyInventory session (adjustDevice generation (\d -> d{inputXkb = (emptyXkbFacet FacetDiscovering){xkbObject = Just keyboard, xkbGeneration = token}}))
            _ -> do
              let matching = Map.keys (Map.filter ((== Just keyboard) . xkbObject . inputXkb) (inputDevices inventory))
              modifyInventory session (adjustDevices matching (updateXkb keyboard event))
              case event of
                X.RiverXkbKeyboardV1Removed -> destroyKeyboard session keyboard
                _ -> pure ()
          applyInput session
        route =
          eventRouteWithServerObjects
            X.decodeRiverXkbConfigV1Event
            ( \case
                X.RiverXkbConfigV1XkbKeyboard new ->
                  [serverObjectRoute new X.riverXkbKeyboardV1Interface (eventRoute X.decodeRiverXkbKeyboardV1Event handle) created]
                _ -> []
            )
            ( \manager -> \case
                X.RiverXkbConfigV1Finished -> do
                  writeIORef (inputXkbEnabled session) False
                  writeIORef (inputXkbManager session) Nothing
                  retireKeymaps session
                  inventory <- readInputInventory session
                  mapM_ (mapM_ (destroyKeyboard session) . xkbObject . inputXkb) (inputDevices inventory)
                  modifyInventory session (mapDevices (\d -> publishXkb d (emptyXkbFacet FacetUnavailable)))
                  request session X.riverXkbConfigV1Interface manager X.encodeRiverXkbConfigV1Destroy
                  applyInput session
                _ -> pure ()
            )
    bindGlobalWithRoute (inputConnection session) (waylandRegistry (inputWayland session)) global route
      >>= either (inputFailed session) (writeIORef (inputXkbManager session) . Just)
  _ -> pure ()

-- | Version 1 has no done event, so there each later event publishes at once.
updateXkb :: Object X.RiverXkbKeyboardV1 -> X.RiverXkbKeyboardV1Event fd -> InputDevice -> InputDevice
updateXkb keyboard event device = case event of
  X.RiverXkbKeyboardV1Removed -> publishXkb device (emptyXkbFacet FacetRemoved)
  X.RiverXkbKeyboardV1Done -> publishXkb device (commitXkb facet)
  _
    | objectVersion keyboard == 1 && xkbLifecycle facet == FacetReady -> publishXkb device (commitXkb facet)
    | otherwise -> device{inputXkb = facet}
 where
  facet = stageXkb event (inputXkb device)

-- | Store the facet, and mark the sent settings that it now shows as observed.
publishXkb :: InputDevice -> XkbFacet -> InputDevice
publishXkb device facet =
  device
    { inputXkb = facet
    , inputResults = fmap observe (inputResults device)
    , inputCurrent = Map.union (xkbValues current) (Map.filterWithKey (\key _ -> not (xkbKey key)) (inputCurrent device))
    }
 where
  current = xkbCurrent facet
  observe result
    | settingOutcome result == SettingSent && matches (settingDesired result) = result{settingOutcome = SettingObserved}
    | otherwise = result
  matches setting = case setting of
    ActiveLayout (LayoutByIndex n) -> maybe False ((== toInteger n) . toInteger . fst) (xkbLayout current)
    ActiveLayout (LayoutByName n) -> maybe False ((== Just n) . snd) (xkbLayout current)
    _ -> Map.lookup (settingKey setting) (xkbValues current) == Just setting

readyXkbDependents :: InputDevice -> [(SettingKey, SettingResult)]
readyXkbDependents device = case (inputLifecycle device, xkbLifecycle (inputXkb device), xkbObject (inputXkb device)) of
  (Ready, FacetReady, Just _)
    | maybe True ((== SettingSent) . settingOutcome) (Map.lookup KeymapKey (inputResults device)) ->
        [ (key, desired)
        | (key, desired) <- Map.toList (inputResults device)
        , settingOutcome desired == SettingPending
        , Just _ <- [xkbRequest (settingDesired desired)]
        ]
  _ -> []
