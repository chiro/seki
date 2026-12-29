{-# LANGUAGE OverloadedStrings #-}

module Seki.Scanner.GenerateTest (tests) where

import Data.ByteString qualified as ByteString
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Utf8
import Seki.Protocol.RiverInputManagementV1 qualified as Input
import Seki.Protocol.RiverLibinputConfigV1 qualified as Libinput
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Protocol.RiverXkbBindingsV1 qualified as RiverXkb
import Seki.Protocol.RiverXkbConfigV1 qualified as XkbConfig
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Scanner.Generate (
  GenerationConfig (..),
  GenerationError (..),
  generateProtocolModule,
  splitModuleReference,
 )
import Seki.Scanner.IR (Protocol)
import Seki.Scanner.Parse (parseProtocolBytes, parseProtocolFile)
import Seki.Wire.Arguments (
  ArgumentEncoder,
  DecodeResult (..),
  putArray,
  putNewId,
  putObject,
  putString,
  putUint,
  runArgumentEncoder,
  runCompleteArgumentDecoder,
 )
import Seki.Wire.Binding qualified as Binding
import Seki.Wire.Connection.Registry (applyRegistryEvent, emptyGlobalCatalog, globalVersion, selectGlobals)
import Seki.Wire.Types (ObjectId, Opcode (..), mkObjectId)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
  testGroup
    "Wayland binding generator"
    [ testCase "matches the committed Wayland binding" testGeneratedBindingFreshness
    , testCase "matches the committed river bindings" testGeneratedRiverBindingsFreshness
    , testCase "matches the committed input bindings" testInputBindingsFreshness
    , testCase "marks input batching and scrolllock with their negotiated versions" testInputMessageVersions
    , testCase "retains opaque libinput request arrays" testLibinputOpaqueArray
    , testCase "caps input global negotiation at generated and advertised versions" testInputVersions
    , testCase "matches the committed layer-surface fixture binding" testGeneratedFixtureBindingFreshness
    , testCase "matches the committed native probe bindings" testProbeBindingsFreshness
    , testCase "matches the committed virtual pointer binding" testVirtualPointerBindingFreshness
    , testCase "matches the committed wayland-protocols bindings" testWaylandProtocolsBindingsFreshness
    , testCase "produces identical output on repeated runs" testDeterministicGeneration
    , testCase "resolves cross-protocol enums to qualified modules" testCrossProtocolEnum
    , testCase "encodes static and dynamic new IDs" testRequestEncoders
    , testCase "decodes typed registry events and lifecycle metadata" testEventDecoders
    , testCase "compiles representative cross-protocol river bindings" testRiverBindings
    , testCase "types layer-shell children by the river objects they extend" testLayerShellObjectReferences
    , testCase "resolves wlr-layer-shell's xdg_popup only with xdg-shell" testWlrLayerShellReferences
    , testCase "keeps line breaks in documentation inside comments" testDocumentationLineBreaks
    , testCase "references foreign protocols by their configured modules" testReferenceModules
    , testCase "rejects invalid module names" testInvalidModuleNames
    , testCase "splits a module mapping from a reference path" testSplitModuleReference
    , testCase "rejects colliding types and data constructors" testDeclarationCollisions
    , testCase "rejects argument names that normalize to one parameter" testArgumentCollisions
    , testCase "accepts one name in separate Haskell namespaces" testSeparateNamespaces
    , testCase "rejects event new IDs that no route can handle" testDynamicEventNewId
    ]

testGeneratedBindingFreshness :: Assertion
testGeneratedBindingFreshness = do
  generated <- generateWayland
  committed <- Utf8.readFile generatedWaylandPath
  assertEqual "generated Wayland module" committed generated

testGeneratedRiverBindingsFreshness :: Assertion
testGeneratedRiverBindingsFreshness = do
  generatedWindow <- generateRiverWindow
  committedWindow <- Utf8.readFile generatedRiverWindowPath
  assertEqual "generated river window-management module" committedWindow generatedWindow
  generatedXkb <- generateRiverXkb
  committedXkb <- Utf8.readFile generatedRiverXkbPath
  assertEqual "generated river XKB module" committedXkb generatedXkb
  generatedLayerShell <- generateRiverLayerShell
  committedLayerShell <- Utf8.readFile generatedRiverLayerShellPath
  assertEqual "generated river layer-shell module" committedLayerShell generatedLayerShell

testGeneratedFixtureBindingFreshness :: Assertion
testGeneratedFixtureBindingFreshness = do
  generated <- generateWlrLayerShell
  committed <- Utf8.readFile generatedWlrLayerShellPath
  assertEqual "generated wlr-layer-shell fixture module" committed generated

testDeterministicGeneration :: Assertion
testDeterministicGeneration = do
  firstOutput <- generateWayland
  secondOutput <- generateWayland
  assertEqual "repeated generation" firstOutput secondOutput

testCrossProtocolEnum :: Assertion
testCrossProtocolEnum = do
  protocols <- mapM expectProtocolFile protocolPaths
  xkbProtocol <- case reverse protocols of
    protocol : _ -> pure protocol
    [] -> assertFailure "missing river XKB protocol"
  generated <- expectGenerated riverXkbConfig protocols xkbProtocol
  assertBool
    "qualified module import"
    ("import Seki.Protocol.RiverWindowManagementV1 qualified" `Text.isInfixOf` generated)
  assertBool
    "qualified enum field"
    ("Seki.Protocol.RiverWindowManagementV1.RiverSeatV1ModifiersFlags" `Text.isInfixOf` generated)
  assertBool
    "qualified enum accessor"
    ("Seki.Protocol.RiverWindowManagementV1.riverSeatV1ModifiersFlagsValue" `Text.isInfixOf` generated)

testRequestEncoders :: Assertion
testRequestEncoders = do
  callbackId <- requireObjectId 9
  let syncRequest = Wayland.encodeWlDisplaySync callbackId :: Binding.RequestEncoder ()
      expectedSync = runArgumentEncoder (putNewId callbackId)
  assertEqual "sync name" "sync" (Binding.requestName syncRequest)
  assertEqual "sync opcode" (Opcode 0) (Binding.requestOpcode syncRequest)
  assertEqual "sync since" 1 (Binding.requestSince syncRequest)
  assertBool "sync is not a destructor" (not (Binding.requestDestructor syncRequest))
  assertEqual "sync arguments" expectedSync (runArgumentEncoder (Binding.requestArguments syncRequest))

  boundId <- requireObjectId 12
  let dynamicId = Binding.DynamicNewId "wl_compositor" 4 boundId
      bindRequest = Wayland.encodeWlRegistryBind 27 dynamicId :: Binding.RequestEncoder ()
      expectedBind = runArgumentEncoder $ do
        putUint 27
        Binding.putDynamicNewId dynamicId
  assertEqual "bind opcode" (Opcode 0) (Binding.requestOpcode bindRequest)
  assertEqual "expanded dynamic new_id" expectedBind (runArgumentEncoder (Binding.requestArguments bindRequest))

testEventDecoders :: Assertion
testEventDecoders = do
  payload <- expectEncoded $ do
    putUint 27
    putString "wl_compositor"
    putUint 4
  registryDecoder <- case Wayland.decodeWlRegistryEvent (Opcode 0) of
    Nothing -> assertFailure "missing registry global decoder"
    Just decoder -> pure decoder
  assertEqual "global name" "global" (Binding.eventName registryDecoder)
  assertEqual "global since" 1 (Binding.eventSince registryDecoder)
  assertBool "global is not a destructor" (not (Binding.eventDestructor registryDecoder))
  assertEqual
    "typed registry event"
    (Done (Wayland.WlRegistryGlobal 27 "wl_compositor" 4) ByteString.empty [])
    (runCompleteArgumentDecoder (Binding.eventArguments registryDecoder) payload ([] :: [()]))

  callbackDecoder <- case Wayland.decodeWlCallbackEvent (Opcode 0) of
    Nothing -> assertFailure "missing callback done decoder"
    Just decoder -> pure decoder
  assertBool "callback done destroys its object" (Binding.eventDestructor callbackDecoder)
  assertBool "unknown opcode is rejected" (case Wayland.decodeWlRegistryEvent (Opcode 2) of Nothing -> True; Just _ -> False)

testRiverBindings :: Assertion
testRiverBindings = do
  assertEqual "window manager maximum" 4 (Binding.interfaceMaximumVersion River.riverWindowManagerV1Interface)
  assertEqual "XKB global maximum" 3 (Binding.interfaceMaximumVersion RiverXkb.riverXkbBindingsV1Interface)
  seatId <- requireObjectId 21
  bindingId <- requireObjectId 22
  let request =
        RiverXkb.encodeRiverXkbBindingsV1GetXkbBinding
          seatId
          bindingId
          0x41
          River.RiverSeatV1ModifiersFlagsShift ::
          Binding.RequestEncoder ()
      expected = runArgumentEncoder $ do
        putObject seatId
        putNewId bindingId
        putUint 0x41
        putUint 1
  assertEqual "cross-protocol request name" "get_xkb_binding" (Binding.requestName request)
  assertEqual "cross-protocol enum encoding" expected (runArgumentEncoder (Binding.requestArguments request))
  managerDecoder <- case River.decodeRiverWindowManagerV1Event (Opcode 2) of
    Nothing -> assertFailure "missing manage_start decoder"
    Just decoder -> pure decoder
  assertEqual
    "typed manage_start event"
    (Done River.RiverWindowManagerV1ManageStart ByteString.empty [])
    (runCompleteArgumentDecoder (Binding.eventArguments managerDecoder) ByteString.empty ([] :: [()]))
  serverId <- requireObjectId 0xff000001
  serverPayload <- expectEncoded (putNewId serverId)
  windowDecoder <- case River.decodeRiverWindowManagerV1Event (Opcode 6) of
    Nothing -> assertFailure "missing window decoder"
    Just decoder -> pure decoder
  case runCompleteArgumentDecoder (Binding.eventArguments windowDecoder) serverPayload ([] :: [()]) of
    Done event@(River.RiverWindowManagerV1Window newWindow) remaining remainingFds -> do
      assertEqual "server-created window ID" serverId (Binding.newObjectId newWindow)
      assertEqual "generated new-ID metadata" [serverId] (Binding.eventNewIds windowDecoder event)
      assertEqual "consumed server-created payload" ByteString.empty remaining
      assertEqual "consumed server-created descriptors" [] remainingFds
    other -> assertFailure ("unexpected server-created window decode: " <> show other)

generateWayland :: IO Text
generateWayland = do
  protocol <- expectProtocolFile waylandProtocolPath
  expectGenerated waylandConfig [protocol] protocol

generateRiverWindow :: IO Text
generateRiverWindow = do
  wayland <- expectProtocolFile waylandProtocolPath
  windowManagement <- expectProtocolFile riverWindowProtocolPath
  xkbBindings <- expectProtocolFile riverXkbProtocolPath
  expectGenerated riverWindowConfig [windowManagement, wayland, xkbBindings] windowManagement

generateRiverLayerShell :: IO Text
generateRiverLayerShell = do
  wayland <- expectProtocolFile waylandProtocolPath
  windowManagement <- expectProtocolFile riverWindowProtocolPath
  layerShell <- expectProtocolFile riverLayerShellProtocolPath
  expectGenerated riverLayerShellConfig [layerShell, wayland, windowManagement] layerShell

testLayerShellObjectReferences :: Assertion
testLayerShellObjectReferences = do
  generated <- generateRiverLayerShell
  assertBool
    "get_output takes the river output it extends"
    ("encodeRiverLayerShellV1GetOutput :: Wire.ObjectId -> Wire.ObjectId -> Binding.RequestEncoder fd" `Text.isInfixOf` generated)
  assertBool
    "get_seat takes the river seat it extends"
    ("encodeRiverLayerShellV1GetSeat :: Wire.ObjectId -> Wire.ObjectId -> Binding.RequestEncoder fd" `Text.isInfixOf` generated)

testWlrLayerShellReferences :: Assertion
testWlrLayerShellReferences = do
  wayland <- expectProtocolFile waylandProtocolPath
  wlrLayerShell <- expectProtocolFile wlrLayerShellProtocolPath
  case generateProtocolModule wlrLayerShellConfig [wlrLayerShell, wayland] wlrLayerShell of
    Left _ -> pure ()
    Right _ -> assertFailure "generated wlr-layer-shell without the xdg_popup definition"
  _ <- generateWlrLayerShell
  pure ()

testDocumentationLineBreaks :: Assertion
testDocumentationLineBreaks = do
  protocol <-
    expectProtocol
      "<protocol name=\"fixture\">\
      \<copyright>copyright&#13;split&#13;&#10;twice</copyright>\
      \<interface name=\"thing\" version=\"1\">\
      \<description summary=\"summary&#10;split\">body&#13;split</description>\
      \<request name=\"use\"><arg name=\"value\" type=\"uint\" summary=\"argument&#10;split&#13;twice\"/></request>\
      \</interface>\
      \</protocol>"
  generated <- expectGenerated (fixtureConfig "Fixture") [protocol] protocol
  assertBool "no carriage return" (not (Text.any (== '\r') generated))
  let documentation = filter (\line -> any (`Text.isInfixOf` line) ["split", "twice"]) (Text.lines generated)
  assertEqual
    "documentation lines"
    [ "-- split"
    , "-- twice"
    , "-- | summary split"
    , "-- split"
    , "-- @valueValue@: argument split twice"
    ]
    documentation

testReferenceModules :: Assertion
testReferenceModules = do
  base <- expectProtocol "<protocol name=\"base\"><interface name=\"thing\" version=\"1\"><enum name=\"mode\"/></interface></protocol>"
  other <- expectProtocol "<protocol name=\"other\"><interface name=\"gadget\" version=\"1\"><enum name=\"mode\"/></interface></protocol>"
  user <-
    expectProtocol
      "<protocol name=\"user\"><interface name=\"maker\" version=\"1\">\
      \<request name=\"use\"><arg name=\"a\" type=\"uint\" enum=\"thing.mode\"/><arg name=\"b\" type=\"uint\" enum=\"gadget.mode\"/></request>\
      \<event name=\"made\"><arg name=\"thing\" type=\"new_id\" interface=\"thing\"/></event>\
      \</interface></protocol>"
  let config = (fixtureConfig "Fixture.User"){generationReferenceModules = Map.singleton "base" "Fixture.Base"}
  generated <- expectGenerated config [user, base, other] user
  mapM_
    (\expected -> assertBool (Text.unpack expected) (expected `Text.isInfixOf` generated))
    [ "import Fixture.Base qualified\n"
    , "import Seki.Protocol.Other qualified\n"
    , "encodeMakerUse :: Fixture.Base.ThingModeEnum -> Seki.Protocol.Other.GadgetModeEnum -> "
    , "Fixture.Base.thingModeEnumValue aValue"
    , "(Binding.NewObject Fixture.Base.Thing)"
    ]
  assertBool "no conventional module for a mapped protocol" (not ("Seki.Protocol.Base" `Text.isInfixOf` generated))

testInvalidModuleNames :: Assertion
testInvalidModuleNames = do
  protocol <- expectProtocol "<protocol name=\"base\"/>"
  mapM_
    ( \name -> do
        assertEqual
          ("generated module " <> show name)
          (Left (GenerationInvalidHaskellName name))
          (generateProtocolModule (fixtureConfig name) [protocol] protocol)
        assertEqual
          ("referenced module " <> show name)
          (Left (GenerationInvalidHaskellName name))
          (generateProtocolModule (fixtureConfig "Fixture"){generationReferenceModules = Map.singleton "base" name} [protocol] protocol)
    )
    ["", "lower", "Fixture.", ".Fixture", "Fixture..Base", "Fixture.base", "Fix ture", "Fixture\nimport Evil", "Fixture-Base"]

testSplitModuleReference :: Assertion
testSplitModuleReference = do
  check "protocol/base.xml" (Nothing, "protocol/base.xml")
  check "Fixture.Base=protocol/base.xml" (Just "Fixture.Base", "protocol/base.xml")
  check "Fixture.Base=a=b.xml" (Just "Fixture.Base", "a=b.xml")
  check "./Fixture=base.xml" (Nothing, "./Fixture=base.xml")
  check "lower=base.xml" (Nothing, "lower=base.xml")
 where
  check argument expected = assertEqual argument expected (splitModuleReference argument)

testDeclarationCollisions :: Assertion
testDeclarationCollisions = do
  check
    "event constructors of two interfaces"
    "FooBarBaz"
    "<interface name=\"foo_bar\" version=\"1\"><event name=\"baz\"/></interface>\
    \<interface name=\"foo\" version=\"1\"><event name=\"bar_baz\"/></interface>"
  check
    "event and enum constructors"
    "FooBarEnum"
    "<interface name=\"foo\" version=\"1\"><event name=\"bar_enum\"/><enum name=\"bar\"/></interface>"
  check
    "event and entry constructors"
    "FooBarEnumOne"
    "<interface name=\"foo\" version=\"1\"><event name=\"bar_enum_one\"/><enum name=\"bar\"><entry name=\"one\" value=\"1\"/></enum></interface>"
  check
    "event type and interface marker"
    "FooEvent"
    "<interface name=\"foo\" version=\"1\"><event name=\"done\"/></interface><interface name=\"foo_event\" version=\"1\"/>"
  check
    "request encoders of two interfaces"
    "encodeFooBarBaz"
    "<interface name=\"foo_bar\" version=\"1\"><request name=\"baz\"/></interface>\
    \<interface name=\"foo\" version=\"1\"><request name=\"bar_baz\"/></interface>"
 where
  check label name = expectGenerationError label (GenerationNameCollision name)

testArgumentCollisions :: Assertion
testArgumentCollisions = do
  check "a_b" "a__b" "thing.use.aBValue"
  check "1" "n1" "thing.use.n1Value"
 where
  check left right name =
    mapM_
      ( \kind ->
          expectGenerationError
            (show kind)
            (GenerationNameCollision name)
            ( "<interface name=\"thing\" version=\"1\"><"
                <> kind
                <> " name=\"use\"><arg name=\""
                <> left
                <> "\" type=\"uint\"/><arg name=\""
                <> right
                <> "\" type=\"uint\"/></"
                <> kind
                <> "></interface>"
            )
      )
      ["request", "event"]

testSeparateNamespaces :: Assertion
testSeparateNamespaces = do
  protocol <-
    expectProtocol
      "<protocol name=\"fixture\"><interface name=\"foo\" version=\"1\"><event name=\"bar\"/></interface>\
      \<interface name=\"foo_bar\" version=\"1\"/></protocol>"
  _ <- expectGenerated (fixtureConfig "Fixture") [protocol] protocol
  pure ()

testDynamicEventNewId :: Assertion
testDynamicEventNewId =
  expectGenerationError
    "dynamic event new_id"
    (GenerationDynamicEventNewId "thing.made.child")
    "<interface name=\"thing\" version=\"1\"><event name=\"made\"><arg name=\"child\" type=\"new_id\"/></event></interface>"

expectGenerationError :: String -> GenerationError -> ByteString.ByteString -> Assertion
expectGenerationError label expected interfaces = do
  protocol <- expectProtocol ("<protocol name=\"fixture\">" <> interfaces <> "</protocol>")
  assertEqual label (Left expected) (generateProtocolModule (fixtureConfig "Fixture") [protocol] protocol)

generateWlrLayerShell :: IO Text
generateWlrLayerShell = do
  wayland <- expectProtocolFile waylandProtocolPath
  xdgShell <- expectProtocolFile xdgShellProtocolPath
  wlrLayerShell <- expectProtocolFile wlrLayerShellProtocolPath
  expectGenerated wlrLayerShellConfig [wlrLayerShell, wayland, xdgShell] wlrLayerShell

generateRiverXkb :: IO Text
generateRiverXkb = do
  wayland <- expectProtocolFile waylandProtocolPath
  windowManagement <- expectProtocolFile riverWindowProtocolPath
  xkbBindings <- expectProtocolFile riverXkbProtocolPath
  expectGenerated riverXkbConfig [xkbBindings, wayland, windowManagement] xkbBindings

expectGenerated :: GenerationConfig -> [Protocol] -> Protocol -> IO Text
expectGenerated config protocols target = case generateProtocolModule config protocols target of
  Left errorValue -> assertFailure ("unexpected generation error: " <> show errorValue)
  Right generated -> pure generated

expectProtocolFile :: FilePath -> IO Protocol
expectProtocolFile path = do
  result <- parseProtocolFile path
  case result of
    Left errorValue -> assertFailure ("unexpected scanner error: " <> show errorValue)
    Right protocol -> pure protocol

expectProtocol :: ByteString.ByteString -> IO Protocol
expectProtocol bytes = case parseProtocolBytes bytes of
  Left errorValue -> assertFailure ("unexpected scanner error: " <> show errorValue)
  Right protocol -> pure protocol

expectEncoded :: BindingRequest -> IO ByteString.ByteString
expectEncoded encoder = case runArgumentEncoder encoder of
  Left errorValue -> assertFailure ("unexpected argument encoding error: " <> show errorValue)
  Right ((), bytes, []) -> pure bytes
  Right (_, _, descriptors) -> assertFailure ("unexpected descriptors: " <> show (length descriptors))

type BindingRequest = ArgumentEncoder () ()

requireObjectId :: Word -> IO ObjectId
requireObjectId value = case mkObjectId (fromIntegral value) of
  Nothing -> assertFailure "test object ID must be non-zero"
  Just objectId -> pure objectId

fixtureConfig :: Text -> GenerationConfig
fixtureConfig moduleName =
  GenerationConfig
    { generationModuleName = moduleName
    , generationSourcePath = "fixture.xml"
    , generationSourcePin = "fixture 1"
    , generationReferenceModules = Map.empty
    }

waylandConfig :: GenerationConfig
waylandConfig =
  GenerationConfig
    { generationModuleName = "Seki.Protocol.Wayland"
    , generationSourcePath = Text.pack waylandProtocolPath
    , generationSourcePin = "Wayland 1.25.0, commit 3e673a438b0a9749e3bdf5cac4befac86333024c"
    , generationReferenceModules = Map.empty
    }

riverXkbConfig :: GenerationConfig
riverXkbConfig =
  GenerationConfig
    { generationModuleName = "Seki.Protocol.RiverXkbBindingsV1"
    , generationSourcePath = "protocol/river/river-xkb-bindings-v1.xml"
    , generationSourcePin = riverSourcePin
    , generationReferenceModules = Map.empty
    }

riverWindowConfig :: GenerationConfig
riverWindowConfig =
  GenerationConfig
    { generationModuleName = "Seki.Protocol.RiverWindowManagementV1"
    , generationSourcePath = Text.pack riverWindowProtocolPath
    , generationSourcePin = riverSourcePin
    , generationReferenceModules = Map.empty
    }

riverLayerShellConfig :: GenerationConfig
riverLayerShellConfig =
  GenerationConfig
    { generationModuleName = "Seki.Protocol.RiverLayerShellV1"
    , generationSourcePath = Text.pack riverLayerShellProtocolPath
    , generationSourcePin = riverSourcePin
    , generationReferenceModules = Map.empty
    }

wlrLayerShellConfig :: GenerationConfig
wlrLayerShellConfig =
  GenerationConfig
    { generationModuleName = "Seki.Fixture.Protocol.WlrLayerShellUnstableV1"
    , generationSourcePath = Text.pack wlrLayerShellProtocolPath
    , generationSourcePin = riverSourcePin
    , generationReferenceModules = Map.empty
    }

riverSourcePin :: Text
riverSourcePin = "river v0.4.5, commit f6d961773711dc29d3eb5b60bd14744a6a33894f"

waylandProtocolPath :: FilePath
waylandProtocolPath = "protocol/wayland/wayland.xml"

generatedWaylandPath :: FilePath
generatedWaylandPath = "src-generated/Seki/Protocol/Wayland.hs"

generatedRiverWindowPath :: FilePath
generatedRiverWindowPath = "src-generated/Seki/Protocol/RiverWindowManagementV1.hs"

generatedRiverXkbPath :: FilePath
generatedRiverXkbPath = "src-generated/Seki/Protocol/RiverXkbBindingsV1.hs"

riverWindowProtocolPath :: FilePath
riverWindowProtocolPath = "protocol/river/river-window-management-v1.xml"

riverXkbProtocolPath :: FilePath
riverXkbProtocolPath = "protocol/river/river-xkb-bindings-v1.xml"

generatedRiverLayerShellPath :: FilePath
generatedRiverLayerShellPath = "src-generated/Seki/Protocol/RiverLayerShellV1.hs"

riverLayerShellProtocolPath :: FilePath
riverLayerShellProtocolPath = "protocol/river/river-layer-shell-v1.xml"

wlrLayerShellProtocolPath :: FilePath
wlrLayerShellProtocolPath = "protocol/river/upstream/wlr-layer-shell-unstable-v1.xml"

generatedWlrLayerShellPath :: FilePath
generatedWlrLayerShellPath = "tools-generated/layer-surface-fixture/Seki/Fixture/Protocol/WlrLayerShellUnstableV1.hs"

xdgShellProtocolPath :: FilePath
xdgShellProtocolPath = "protocol/wayland-protocols/xdg-shell.xml"

protocolPaths :: [FilePath]
protocolPaths =
  [ waylandProtocolPath
  , riverWindowProtocolPath
  , riverXkbProtocolPath
  ]

testVirtualPointerBindingFreshness :: Assertion
testVirtualPointerBindingFreshness = do
  wayland <- expectProtocolFile waylandProtocolPath
  target <- expectProtocolFile path
  generated <-
    expectGenerated
      GenerationConfig
        { generationModuleName = "Seki.Fixture.Protocol.WlrVirtualPointerUnstableV1"
        , generationSourcePath = Text.pack path
        , generationSourcePin = "wayland-protocols-wlr 0.3.12"
        , generationReferenceModules = Map.empty
        }
      [target, wayland]
      target
  committed <- Utf8.readFile "tools-generated/layer-surface-fixture/Seki/Fixture/Protocol/WlrVirtualPointerUnstableV1.hs"
  assertEqual "virtual pointer generated binding" committed generated
 where
  path = "protocol/wlr-protocols/wlr-virtual-pointer-unstable-v1.xml"

testProbeBindingsFreshness :: Assertion
testProbeBindingsFreshness = do
  wayland <- expectProtocolFile waylandProtocolPath
  foreignList <- expectProtocolFile "protocol/wayland-protocols/ext-foreign-toplevel-list-v1.xml"
  source <- expectProtocolFile "protocol/wayland-protocols/ext-image-capture-source-v1.xml"
  mapM_
    (check wayland foreignList source)
    [("XdgShell", "xdg-shell"), ("ExtImageCaptureSourceV1", "ext-image-capture-source-v1"), ("ExtImageCopyCaptureV1", "ext-image-copy-capture-v1")]
 where
  check wayland foreignList source (moduleSuffix, stem) = do
    let path = "protocol/wayland-protocols/" <> stem <> ".xml"
        config =
          GenerationConfig
            { generationModuleName = "Seki.Fixture.Protocol." <> Text.pack moduleSuffix
            , generationSourcePath = Text.pack path
            , generationSourcePin = "wayland-protocols 1.49, commit ee78491a237eaff9389a0ccf8680521d074407d3"
            , generationReferenceModules = Map.empty
            }
    target <- expectProtocolFile path
    let references = if stem == "ext-image-copy-capture-v1" then [wayland, foreignList, source] else [wayland, foreignList]
    generated <- expectGenerated config (target : references) target
    committed <- Utf8.readFile ("tools-generated/layer-surface-fixture/Seki/Fixture/Protocol/" <> moduleSuffix <> ".hs")
    assertEqual (moduleSuffix <> " generated binding") committed generated

testWaylandProtocolsBindingsFreshness :: Assertion
testWaylandProtocolsBindingsFreshness = do
  wayland <- expectProtocolFile waylandProtocolPath
  tablet <- expectProtocolFile "protocol/wayland-protocols/tablet-unstable-v2.xml"
  mapM_
    (check wayland)
    [ ("Viewporter", "viewporter", [])
    , ("SinglePixelBufferV1", "single-pixel-buffer-v1", [])
    , ("CursorShapeV1", "cursor-shape-v1", [tablet])
    ]
 where
  check wayland (moduleSuffix, stem, extraReferences) = do
    let path = "protocol/wayland-protocols/" <> stem <> ".xml"
        config =
          GenerationConfig
            { generationModuleName = "Seki.Protocol." <> Text.pack moduleSuffix
            , generationSourcePath = Text.pack path
            , generationSourcePin = "wayland-protocols 1.49, commit ee78491a237eaff9389a0ccf8680521d074407d3"
            , generationReferenceModules = Map.empty
            }
    target <- expectProtocolFile path
    generated <- expectGenerated config (target : wayland : extraReferences) target
    committed <- Utf8.readFile ("src-generated/Seki/Protocol/" <> moduleSuffix <> ".hs")
    assertEqual (moduleSuffix <> " generated binding") committed generated

testInputBindingsFreshness :: Assertion
testInputBindingsFreshness = do
  wayland <- expectProtocolFile waylandProtocolPath
  input <- expectProtocolFile "protocol/river/river-input-management-v1.xml"
  mapM_
    (check wayland input)
    [ ("RiverInputManagementV1", "river-input-management-v1")
    , ("RiverLibinputConfigV1", "river-libinput-config-v1")
    , ("RiverXkbConfigV1", "river-xkb-config-v1")
    ]
 where
  check wayland input (suffix, stem) = do
    let path = "protocol/river/" <> stem <> ".xml"
    target <- expectProtocolFile path
    generated <-
      expectGenerated
        ( GenerationConfig
            ("Seki.Protocol." <> Text.pack suffix)
            (Text.pack path)
            "river v0.5.0, commit cc4a291b2b9375fe3d5fe5a64b6f510b463f888b"
            Map.empty
        )
        (if stem == "river-input-management-v1" then [target, wayland] else [target, wayland, input])
        target
    committed <- Utf8.readFile ("src-generated/Seki/Protocol/" <> suffix <> ".hs")
    assertEqual (suffix <> " generated binding") committed generated

testLibinputOpaqueArray :: Assertion
testLibinputOpaqueArray = do
  resultId <- requireObjectId 31
  let bytes = ByteString.pack [255, 0, 42, 128, 1]
      request = Libinput.encodeRiverLibinputDeviceV1SetAccelSpeed resultId bytes :: Binding.RequestEncoder ()
  assertEqual
    "preserves arbitrary opaque bytes, including malformed Double payloads"
    (runArgumentEncoder (putNewId resultId >> putArray bytes))
    (runArgumentEncoder (Binding.requestArguments request))

testInputVersions :: Assertion
testInputVersions = do
  check Input.riverInputManagerV1Interface 2
  check Libinput.riverLibinputConfigV1Interface 2
  check XkbConfig.riverXkbConfigV1Interface 3
 where
  check interface maximumVersion = mapM_ (one interface maximumVersion) [1, maximumVersion, 99]
  one interface maximumVersion advertised = do
    catalog <-
      either
        (assertFailure . show)
        pure
        (applyRegistryEvent (Wayland.WlRegistryGlobal 7 (Binding.interfaceName interface) advertised :: Wayland.WlRegistryEvent ()) emptyGlobalCatalog)
    globals <- either (assertFailure . show) pure (selectGlobals interface 99 catalog)
    assertEqual "negotiated version" [min advertised maximumVersion] (map globalVersion globals)

testInputMessageVersions :: Assertion
testInputMessageVersions = do
  check (Input.decodeRiverInputDeviceV1Event (Opcode 3))
  check (Libinput.decodeRiverLibinputDeviceV1Event (Opcode 55))
  check (XkbConfig.decodeRiverXkbKeyboardV1Event (Opcode 7))
  assertEqual
    "scrolllock requires v3"
    3
    (Binding.requestSince XkbConfig.encodeRiverXkbKeyboardV1ScrolllockEnable)
 where
  check Nothing = assertFailure "missing done event"
  check (Just decoder) = do
    assertEqual "batch boundary event" "done" (Binding.eventName decoder)
    assertEqual "done requires v2" 2 (Binding.eventSince decoder)
