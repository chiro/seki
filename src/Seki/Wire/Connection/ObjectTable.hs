-- | Typed Wayland object IDs, allocation, and lifecycle bookkeeping.
module Seki.Wire.Connection.ObjectTable (
  ObjectLimit,
  makeObjectLimit,
  defaultObjectLimit,
  clientObjectIdMaximum,
  serverObjectIdMinimum,
  Object,
  objectId,
  objectVersion,
  ObjectOrigin (..),
  ObjectLifecycle (..),
  ObjectInfo (..),
  ObjectTable,
  ObjectTableError (..),
  newObjectTable,
  allocateClientObject,
  registerServerObject,
  lookupObjectInfo,
  requireActiveObject,
  validateObject,
  validateObjectHandle,
  destroyObjectByRequest,
  destroyObjectByEvent,
  acknowledgeDeleteId,
  objectCount,
  retiredObjectCount,
  closeObjectTable,
)
where

import Control.Monad (when)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Word (Word32, Word64)
import Seki.Wire.Binding (Interface (..))
import Seki.Wire.Types (ObjectId, mkObjectId, objectIdValue)

-- | Maximum number of live objects and unreleased client-ID tombstones.
newtype ObjectLimit = ObjectLimit Int
  deriving (Eq, Show)

makeObjectLimit :: Int -> Either ObjectTableError ObjectLimit
makeObjectLimit limit
  | limit <= 0 = Left (InvalidObjectLimit limit)
  | otherwise = Right (ObjectLimit limit)

-- | Conservative object-table limit for one connection.
defaultObjectLimit :: ObjectLimit
defaultObjectLimit = ObjectLimit 65536

-- | Last ID in the client-allocated namespace.
clientObjectIdMaximum :: Word32
clientObjectIdMaximum = 0xfeffffff

-- | First ID in the server-allocated namespace.
serverObjectIdMinimum :: Word32
serverObjectIdMinimum = 0xff000000

-- | A typed reference to a protocol object.
data Object interface = Object
  { objectId :: ObjectId
  , objectVersion :: Word32
  , objectInterfaceName :: Text
  , objectGeneration :: Word64
  }
  deriving (Eq, Show)

data ObjectOrigin
  = DisplayObject
  | ClientCreatedObject
  | ServerCreatedObject
  deriving (Eq, Show)

data ObjectLifecycle
  = ObjectActive
  | ObjectRetired
  | ObjectDestroyedByEvent
  deriving (Eq, Show)

data ObjectInfo = ObjectInfo
  { objectInfoId :: ObjectId
  , objectInfoInterfaceName :: Text
  , objectInfoInterfaceMaximumVersion :: Word32
  , objectInfoVersion :: Word32
  , objectInfoOrigin :: ObjectOrigin
  , objectInfoLifecycle :: ObjectLifecycle
  }
  deriving (Eq, Show)

data ObjectEntry = ObjectEntry
  { entryInfo :: ObjectInfo
  , entryGeneration :: Word64
  , entryRetirementSeq :: Maybe Word64
  }
  deriving (Eq, Show)

data ObjectTable = ObjectTable
  { tableLimit :: ObjectLimit
  , tableEntries :: Map Word32 ObjectEntry
  , tableReusableClientIds :: Set Word32
  , tableRetiredServerQueue :: Map Word64 Word32
  , tableNextClientId :: Word32
  , tableNextGeneration :: Word64
  , tableNextRetirement :: Word64
  , tableClosed :: Bool
  }
  deriving (Eq, Show)

data ObjectTableError
  = InvalidObjectLimit Int
  | InvalidObjectVersion Text Word32 Word32
  | ObjectLimitExceeded Int
  | ClientObjectIdSpaceExhausted
  | ServerObjectIdOutOfRange Word32
  | ObjectIdAlreadyRegistered ObjectId
  | UnknownObject ObjectId
  | ObjectNotActive ObjectId
  | ObjectInterfaceMismatch ObjectId Text Text
  | StaleObjectHandle ObjectId
  | DisplayObjectCannotBeDestroyed
  | InvalidDeleteId Word32
  | DeleteIdForDisplay
  | DeleteIdForServerObject ObjectId
  | ObjectTableClosed
  deriving (Eq, Show)

-- | Install the implicit object ID 1 using its generated display descriptor.
newObjectTable :: ObjectLimit -> Interface display -> Either ObjectTableError (ObjectTable, Object display)
newObjectTable limit displayInterface = do
  validateVersion displayInterface (interfaceMaximumVersion displayInterface)
  displayId <- maybe (Left (InvalidDeleteId 1)) Right (mkObjectId 1)
  let generation = 1
      displayObject = makeObject displayId displayInterface (interfaceMaximumVersion displayInterface) generation
      displayInfo = makeObjectInfo displayId displayInterface (interfaceMaximumVersion displayInterface) DisplayObject ObjectActive
      table =
        ObjectTable
          { tableLimit = limit
          , tableEntries = Map.singleton 1 (ObjectEntry displayInfo generation Nothing)
          , tableReusableClientIds = Set.empty
          , tableRetiredServerQueue = Map.empty
          , tableNextClientId = 2
          , tableNextGeneration = 2
          , tableNextRetirement = 1
          , tableClosed = False
          }
  pure (table, displayObject)

-- | Allocate the lowest reusable client ID or the next dense client ID.
allocateClientObject ::
  Interface interface ->
  Word32 ->
  ObjectTable ->
  Either ObjectTableError (ObjectTable, Object interface)
allocateClientObject interface version table = do
  requireOpen table
  ensureCapacity table
  validateVersion interface version
  (allocatedId, nextTable) <- allocateClientId table
  let generation = tableNextGeneration nextTable
      object = makeObject allocatedId interface version generation
      info = makeObjectInfo allocatedId interface version ClientCreatedObject ObjectActive
      entry = ObjectEntry info generation Nothing
      updated =
        nextTable
          { tableEntries = Map.insert (objectIdValue allocatedId) entry (tableEntries nextTable)
          , tableNextGeneration = generation + 1
          }
  pure (updated, object)

-- | Register an object whose ID was allocated by the compositor.
registerServerObject ::
  ObjectId ->
  Interface interface ->
  Word32 ->
  ObjectTable ->
  Either ObjectTableError (ObjectTable, Object interface)
registerServerObject allocatedId interface version table = do
  requireOpen table
  let rawId = objectIdValue allocatedId
  when (rawId < serverObjectIdMinimum) $
    Left (ServerObjectIdOutOfRange rawId)
  nextRetiredQueue <- case Map.lookup rawId (tableEntries table) of
    Nothing -> ensureCapacity table >> pure (tableRetiredServerQueue table)
    Just entry
      | objectInfoLifecycle (entryInfo entry) == ObjectRetired -> do
          ensureCapacity table
          pure (maybe (tableRetiredServerQueue table) (`Map.delete` tableRetiredServerQueue table) (entryRetirementSeq entry))
      | otherwise -> Left (ObjectIdAlreadyRegistered allocatedId)
  validateVersion interface version
  let generation = tableNextGeneration table
      object = makeObject allocatedId interface version generation
      info = makeObjectInfo allocatedId interface version ServerCreatedObject ObjectActive
      entry = ObjectEntry info generation Nothing
      updated =
        table
          { tableEntries = Map.insert rawId entry (tableEntries table)
          , tableRetiredServerQueue = nextRetiredQueue
          , tableNextGeneration = generation + 1
          }
  pure (updated, object)

lookupObjectInfo :: ObjectId -> ObjectTable -> Maybe ObjectInfo
lookupObjectInfo identifier table = entryInfo <$> Map.lookup (objectIdValue identifier) (tableEntries table)

requireActiveObject :: ObjectId -> ObjectTable -> Either ObjectTableError ObjectInfo
requireActiveObject identifier table = do
  requireOpen table
  entry <- maybe (Left (UnknownObject identifier)) Right (Map.lookup (objectIdValue identifier) (tableEntries table))
  case objectInfoLifecycle (entryInfo entry) of
    ObjectActive -> Right (entryInfo entry)
    ObjectRetired -> Left (ObjectNotActive identifier)
    ObjectDestroyedByEvent -> Left (ObjectNotActive identifier)

-- | Validate that a typed handle still names the same active table generation.
validateObject :: Interface interface -> Object interface -> ObjectTable -> Either ObjectTableError ObjectInfo
validateObject interface object table =
  requireActiveObject (objectId object) table >> validateObjectHandle interface object table

{- | Validate that a typed handle still names the same table generation,
which may have been destroyed and retired.
-}
validateObjectHandle :: Interface interface -> Object interface -> ObjectTable -> Either ObjectTableError ObjectInfo
validateObjectHandle interface object table = do
  requireOpen table
  entry <- maybe (Left (UnknownObject (objectId object))) Right (Map.lookup (objectIdValue (objectId object)) (tableEntries table))
  let info = entryInfo entry
      expectedInterface = interfaceName interface
      handleInterface = objectInterfaceName object
  when (handleInterface /= expectedInterface) $
    Left (ObjectInterfaceMismatch (objectId object) expectedInterface handleInterface)
  when (objectInfoInterfaceName info /= expectedInterface) $
    Left (ObjectInterfaceMismatch (objectId object) expectedInterface (objectInfoInterfaceName info))
  if entryGeneration entry /= objectGeneration object || objectInfoVersion info /= objectVersion object
    then Left (StaleObjectHandle (objectId object))
    else Right info

{- | Apply a generated destructor request to an active object.

The compositor may have sent the object events before it reads the
request, so the object is retired rather than removed. A server-created
object stays retired until the compositor reuses its ID or older retired
server tombstones are evicted to keep table size bounded.
-}
destroyObjectByRequest :: Object interface -> ObjectTable -> Either ObjectTableError ObjectTable
destroyObjectByRequest object table = do
  requireOpen table
  entry <- validateHandle object table
  case objectInfoOrigin (entryInfo entry) of
    DisplayObject -> Left DisplayObjectCannotBeDestroyed
    ClientCreatedObject ->
      let retiredEntry = entry{entryInfo = (entryInfo entry){objectInfoLifecycle = ObjectRetired}}
       in Right table{tableEntries = Map.insert rawId retiredEntry (tableEntries table)}
    ServerCreatedObject ->
      let seqNo = tableNextRetirement table
          retiredEntry =
            entry
              { entryInfo = (entryInfo entry){objectInfoLifecycle = ObjectRetired}
              , entryRetirementSeq = Just seqNo
              }
          entriesWithRetired = Map.insert rawId retiredEntry (tableEntries table)
          queueWithRetired = Map.insert seqNo rawId (tableRetiredServerQueue table)
          (boundedEntries, boundedQueue) =
            evictRetiredServerObjects (retiredServerObjectLimit table) entriesWithRetired queueWithRetired
       in Right
            table
              { tableEntries = boundedEntries
              , tableRetiredServerQueue = boundedQueue
              , tableNextRetirement = seqNo + 1
              }
 where
  rawId = objectIdValue (objectId object)

{- | Apply a generated destructor event after it has decoded successfully.

A client-created object remains reserved as 'ObjectDestroyedByEvent' until
@wl_display.delete_id@ releases its ID, without permitting any further server
events. A server-created object is removed immediately.
-}
destroyObjectByEvent :: Object interface -> ObjectTable -> Either ObjectTableError ObjectTable
destroyObjectByEvent object table = do
  requireOpen table
  entry <- validateHandle object table
  case objectInfoOrigin (entryInfo entry) of
    DisplayObject -> Left DisplayObjectCannotBeDestroyed
    ClientCreatedObject ->
      let destroyedEntry = entry{entryInfo = (entryInfo entry){objectInfoLifecycle = ObjectDestroyedByEvent}}
       in Right table{tableEntries = Map.insert rawId destroyedEntry (tableEntries table)}
    ServerCreatedObject ->
      Right table{tableEntries = Map.delete rawId (tableEntries table)}
 where
  rawId = objectIdValue (objectId object)

-- | Release a client ID after @wl_display.delete_id@.
acknowledgeDeleteId :: Word32 -> ObjectTable -> Either ObjectTableError ObjectTable
acknowledgeDeleteId rawId table = do
  requireOpen table
  identifier <- maybe (Left (InvalidDeleteId rawId)) Right (mkObjectId rawId)
  entry <- maybe (Left (UnknownObject identifier)) Right (Map.lookup rawId (tableEntries table))
  case objectInfoOrigin (entryInfo entry) of
    DisplayObject -> Left DeleteIdForDisplay
    ServerCreatedObject -> Left (DeleteIdForServerObject identifier)
    ClientCreatedObject ->
      Right
        table
          { tableEntries = Map.delete rawId (tableEntries table)
          , tableReusableClientIds = Set.insert rawId (tableReusableClientIds table)
          }

objectCount :: ObjectTable -> Int
objectCount = Map.size . tableEntries

-- | Number of non-active tombstones currently retained in the table.
retiredObjectCount :: ObjectTable -> Int
retiredObjectCount = length . filter ((/= ObjectActive) . objectInfoLifecycle . entryInfo) . Map.elems . tableEntries

-- | Drop all objects and make subsequent operations fail deterministically.
closeObjectTable :: ObjectTable -> ObjectTable
closeObjectTable table =
  table
    { tableEntries = Map.empty
    , tableReusableClientIds = Set.empty
    , tableRetiredServerQueue = Map.empty
    , tableClosed = True
    }

evictRetiredServerObjects ::
  Int ->
  Map Word32 ObjectEntry ->
  Map Word64 Word32 ->
  (Map Word32 ObjectEntry, Map Word64 Word32)
evictRetiredServerObjects maxRetired entries queue
  | Map.size queue <= maxRetired = (entries, queue)
  | Just ((_, oldestRawId), remainingQueue) <- Map.minViewWithKey queue =
      evictRetiredServerObjects maxRetired (Map.delete oldestRawId entries) remainingQueue
  | otherwise = (entries, queue)

defaultRetiredServerObjectLimit :: Int
defaultRetiredServerObjectLimit = 4096

retiredServerObjectLimit :: ObjectTable -> Int
retiredServerObjectLimit table =
  let ObjectLimit limit = tableLimit table
   in min limit defaultRetiredServerObjectLimit

validateHandle :: Object interface -> ObjectTable -> Either ObjectTableError ObjectEntry
validateHandle object table = do
  entry <- maybe (Left (UnknownObject (objectId object))) Right (Map.lookup rawId (tableEntries table))
  case objectInfoLifecycle (entryInfo entry) of
    ObjectRetired -> Left (ObjectNotActive (objectId object))
    ObjectDestroyedByEvent -> Left (ObjectNotActive (objectId object))
    ObjectActive
      | entryGeneration entry /= objectGeneration object -> Left (StaleObjectHandle (objectId object))
      | objectInfoInterfaceName (entryInfo entry) /= objectInterfaceName object ->
          Left (ObjectInterfaceMismatch (objectId object) (objectInfoInterfaceName (entryInfo entry)) (objectInterfaceName object))
      | objectInfoVersion (entryInfo entry) /= objectVersion object -> Left (StaleObjectHandle (objectId object))
      | otherwise -> Right entry
 where
  rawId = objectIdValue (objectId object)

allocateClientId :: ObjectTable -> Either ObjectTableError (ObjectId, ObjectTable)
allocateClientId table = case Set.minView (tableReusableClientIds table) of
  Just (rawId, remaining) -> do
    identifier <- maybe (Left ClientObjectIdSpaceExhausted) Right (mkObjectId rawId)
    pure (identifier, table{tableReusableClientIds = remaining})
  Nothing
    | tableNextClientId table > clientObjectIdMaximum -> Left ClientObjectIdSpaceExhausted
    | otherwise -> do
        let rawId = tableNextClientId table
        identifier <- maybe (Left ClientObjectIdSpaceExhausted) Right (mkObjectId rawId)
        pure (identifier, table{tableNextClientId = rawId + 1})

ensureCapacity :: ObjectTable -> Either ObjectTableError ()
ensureCapacity table =
  let ObjectLimit limit = tableLimit table
      count = objectCount table - Map.size (tableRetiredServerQueue table)
   in if count >= limit then Left (ObjectLimitExceeded limit) else Right ()

validateVersion :: Interface interface -> Word32 -> Either ObjectTableError ()
validateVersion interface version
  | version == 0 || version > maximumVersion =
      Left (InvalidObjectVersion (interfaceName interface) version maximumVersion)
  | otherwise = Right ()
 where
  maximumVersion = interfaceMaximumVersion interface

requireOpen :: ObjectTable -> Either ObjectTableError ()
requireOpen table
  | tableClosed table = Left ObjectTableClosed
  | otherwise = Right ()

makeObject :: ObjectId -> Interface interface -> Word32 -> Word64 -> Object interface
makeObject identifier interface version generation =
  Object
    { objectId = identifier
    , objectVersion = version
    , objectInterfaceName = interfaceName interface
    , objectGeneration = generation
    }

makeObjectInfo :: ObjectId -> Interface interface -> Word32 -> ObjectOrigin -> ObjectLifecycle -> ObjectInfo
makeObjectInfo identifier interface version origin lifecycle =
  ObjectInfo
    { objectInfoId = identifier
    , objectInfoInterfaceName = interfaceName interface
    , objectInfoInterfaceMaximumVersion = interfaceMaximumVersion interface
    , objectInfoVersion = version
    , objectInfoOrigin = origin
    , objectInfoLifecycle = lifecycle
    }
