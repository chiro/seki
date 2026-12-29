{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Seki.Scanner.ParseTest (tests) where

import Control.Exception (
  SomeAsyncException,
  SomeException,
  displayException,
  evaluate,
  fromException,
  throwIO,
  try,
 )
import Control.Monad (foldM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as RawByteString
import Data.ByteString.Char8 qualified as ByteString
import Data.Either (isLeft, isRight)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8)
import Seki.Scanner.Generate (GenerationConfig (..), generateProtocolModule)
import Seki.Scanner.IR (
  Argument (..),
  ArgumentType (..),
  Description (..),
  EnumDefinition (..),
  EnumEntry (..),
  Interface (..),
  Message (..),
  Protocol (..),
 )
import Seki.Scanner.Parse (
  ScannerError (..),
  ScannerProblem (..),
  parseProtocolBytes,
  parseProtocolFile,
  validateProtocols,
 )
import System.Timeout (timeout)
import Test.QuickCheck (
  Gen,
  Property,
  choose,
  chooseInt,
  counterexample,
  elements,
  forAll,
  frequency,
  ioProperty,
  oneof,
  property,
  vectorOf,
 )
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck qualified as QuickCheck

tests :: TestTree
tests =
  testGroup
    "Wayland protocol scanner"
    [ testCase "parses every schema form into the IR" testSchemaForms
    , testCase "parses and cross-validates all vendored protocols" testVendoredProtocols
    , testCase "rejects mismatched closing tags" testMismatchedClosingTag
    , testCase "rejects document type declarations" testDoctype
    , testCase "rejects unknown elements and attributes" testUnknownSchema
    , testCase "rejects invalid nullability and reference placement" testArgumentRules
    , testCase "rejects duplicate names" testDuplicateNames
    , testCase "rejects duplicate protocols and cross-document interfaces" testDuplicateDocuments
    , testCase "rejects versions beyond the interface" testVersionRange
    , testCase "rejects invalid and out-of-range enum values" testEnumValues
    , testCase "reports unresolved cross-document references" testUnknownReferences
    , testCase "accepts only plain in-range integers" testIntegerSyntax
    , testCase "rejects malformed and overflowing character references" testCharacterReferences
    , testCase "finds document type declarations only in the prolog" testDoctypePlacement
    , testCase "rejects CDATA outside the root element" testCdataPlacement
    , testCase "rejects enum entries older than their enum" testEntryVersion
    , testCase "rejects bitfield enums on int arguments" testBitfieldArgumentType
    , QuickCheck.testProperty
        "evaluates arbitrary ByteStrings totally within timeout"
        propArbitraryBytesTotal
    , withResource loadFuzzCorpus (const (pure ())) $ \getCorpus ->
        QuickCheck.testProperty
          "evaluates mutated protocol XML totally and preserves IR invariants"
          (propMutatedProtocolXml getCorpus)
    ]

testSchemaForms :: Assertion
testSchemaForms = do
  protocol <- expectParsed schemaFixture
  assertEqual "protocol name" "fixture" (protocolName protocol)
  assertEqual
    "decoded description entities"
    (Just (Description "A & B" "body λ"))
    (protocolDescription protocol)
  demo <- requireInterface "demo" protocol
  assertEqual "interface version" 3 (interfaceVersion demo)
  assertBool "frozen extension" (interfaceFrozen demo)
  request <- requireHead "request" (interfaceRequests demo)
  assertEqual "request opcode" 0 (messageOpcode request)
  assertEqual "request since" 2 (messageSince request)
  assertEqual "request deprecation" (Just 3) (messageDeprecatedSince request)
  assertBool "destructor request" (messageDestructor request)
  assertEqual
    "all argument types"
    [ArgumentInt, ArgumentUint, ArgumentFixed, ArgumentString, ArgumentObject, ArgumentNewId, ArgumentNewId, ArgumentArray, ArgumentFd]
    (map argumentType (messageArguments request))
  assertEqual "nullable string" True (argumentNullable (messageArguments request !! 3))
  assertEqual "interface reference" (Just "target") (argumentInterface (messageArguments request !! 4))
  assertEqual "dynamic new_id" Nothing (argumentInterface (messageArguments request !! 6))
  event <- requireHead "event" (interfaceEvents demo)
  assertBool "destructor event" (messageDestructor event)
  enumDefinition <- requireHead "enum" (interfaceEnums demo)
  assertBool "bitfield enum" (enumBitfield enumDefinition)
  assertEqual "enum values" [-1, 16] (map enumEntryValue (enumEntries enumDefinition))
  assertBool "fixture references validate" (isRight (validateProtocols [protocol]))

testVendoredProtocols :: Assertion
testVendoredProtocols = do
  protocols <- mapM expectProtocolFile protocolPaths
  assertEqual
    "protocol names"
    ["wayland", "river_window_management_v1", "river_xkb_bindings_v1", "river_layer_shell_v1", "xdg_shell", "wlr_layer_shell_unstable_v1"]
    (map protocolName protocols)
  assertEqual "interface counts" [23, 8, 3, 3, 5, 2] (map (length . protocolInterfaces) protocols)
  assertBool "all references resolve" (isRight (validateProtocols protocols))
  wayland <- requireHead "wayland protocol" protocols
  callback <- requireInterface "wl_callback" wayland
  done <- requireHead "wl_callback event" (interfaceEvents callback)
  assertBool "core destructor event" (messageDestructor done)

testMismatchedClosingTag :: Assertion
testMismatchedClosingTag =
  expectProblem
    (XmlMismatchedClosingTag "interface" "protocol")
    "<protocol name=\"p\"><interface name=\"i\" version=\"1\"></protocol>"

testDoctype :: Assertion
testDoctype =
  expectProblem
    XmlDoctypeNotAllowed
    "<!DOCTYPE protocol><protocol name=\"p\"/>"

testUnknownSchema :: Assertion
testUnknownSchema = do
  expectProblem
    (UnknownAttribute "future")
    "<protocol name=\"p\" future=\"yes\"/>"
  expectProblem
    (UnknownElement "future")
    "<protocol name=\"p\"><future/></protocol>"

testArgumentRules :: Assertion
testArgumentRules = do
  expectProblem
    (InvalidAttribute "allow-null" "true")
    (protocolWithArgument "<arg name=\"number\" type=\"uint\" allow-null=\"true\"/>")
  expectProblem
    (InvalidAttribute "interface" "target")
    (protocolWithArgument "<arg name=\"number\" type=\"uint\" interface=\"target\"/>")
  expectProblem
    (InvalidAttribute "enum" "mode")
    (protocolWithArgument "<arg name=\"text\" type=\"string\" enum=\"mode\"/>")

testDuplicateNames :: Assertion
testDuplicateNames =
  expectProblem
    (DuplicateName "same")
    "<protocol name=\"p\"><interface name=\"same\" version=\"1\"/><interface name=\"same\" version=\"1\"/></protocol>"

testDuplicateDocuments :: Assertion
testDuplicateDocuments = do
  protocol <- expectParsed "<protocol name=\"p\"><interface name=\"i\" version=\"1\"/></protocol>"
  case validateProtocols [protocol, protocol] of
    Left errors -> do
      assertBool "duplicate protocol" (hasProblem (DuplicateProtocolName "p") errors)
      assertBool "duplicate interface" (hasProblem (DuplicateInterfaceName "i") errors)
    Right _ -> assertFailure "expected duplicate document validation failure"

testVersionRange :: Assertion
testVersionRange =
  expectProblem
    (VersionOutOfRange 3 2)
    "<protocol name=\"p\"><interface name=\"i\" version=\"2\"><request name=\"late\" since=\"3\"/></interface></protocol>"

testEnumValues :: Assertion
testEnumValues = do
  expectProblem
    (InvalidAttribute "value" "1 << 2")
    (protocolWithEntry "1 &lt;&lt; 2")
  expectProblem
    (NumericValueOutOfRange 4294967296)
    (protocolWithEntry "4294967296")

testUnknownReferences :: Assertion
testUnknownReferences = do
  protocol <- expectParsed (protocolWithArgument "<arg name=\"object\" type=\"object\" interface=\"missing\"/>")
  case validateProtocols [protocol] of
    Left errors -> assertBool "unknown interface is reported" (hasProblem (UnknownInterfaceReference "missing") errors)
    Right _ -> assertFailure "expected reference validation failure"
  enumProtocol <- expectParsed (protocolWithArgument "<arg name=\"number\" type=\"uint\" enum=\"missing.mode\"/>")
  case validateProtocols [enumProtocol] of
    Left errors -> assertBool "unknown enum is reported" (hasProblem (UnknownEnumReference "missing.mode") errors)
    Right _ -> assertFailure "expected enum reference validation failure"

testIntegerSyntax :: Assertion
testIntegerSyntax = do
  mapM_
    ( \value -> do
        expectProblem
          (InvalidAttribute "version" (Text.pack value))
          (ByteString.pack ("<protocol name=\"p\"><interface name=\"i\" version=\"" <> value <> "\"/></protocol>"))
        expectProblem
          (InvalidAttribute "since" (Text.pack value))
          (ByteString.pack ("<protocol name=\"p\"><interface name=\"i\" version=\"1\"><request name=\"r\" since=\"" <> value <> "\"/></interface></protocol>"))
    )
    (malformed <> ["0", "-1", "4294967297", "-4294967295"])
  mapM_ (\value -> expectProblem (InvalidAttribute "value" (Text.pack value)) (protocolWithEntry value)) (malformed <> ["-", "--1", "- 1"])
 where
  malformed = ["", "(1)", " 1 ", "1 ", "0o1", "0b1", "1e0", "+1"]

testCharacterReferences :: Assertion
testCharacterReferences =
  mapM_
    ( \entity ->
        expectProblem
          (InvalidXmlEntity (Text.pack entity))
          (ByteString.pack ("<protocol name=\"p\"><copyright>&" <> entity <> ";</copyright></protocol>"))
    )
    ["#(65)", "# 65", "#0o101", "#18446744073709551681", "#x10000000000000041"]

testDoctypePlacement :: Assertion
testDoctypePlacement = do
  mapM_
    (expectProblem XmlDoctypeNotAllowed . (<> "<protocol name=\"p\"/>"))
    ["\n<!DOCTYPE protocol>", "<?xml version=\"1.0\"?>\n<!-- note -->\n<!DOCTYPE protocol>"]
  mapM_
    expectParsed
    [ "<!-- <!DOCTYPE x> --><protocol name=\"p\"/>"
    , "<protocol name=\"p\"><!-- <!DOCTYPE x> --></protocol>"
    , "<protocol name=\"p\"><copyright><![CDATA[<!DOCTYPE x>]]></copyright></protocol>"
    ]
  mapM_
    (\bytes -> assertBool (show bytes) (isLeft (parseProtocolBytes bytes)))
    [ "<protocol name=\"p\"><!DOCTYPE x></protocol>"
    , "<protocol name=\"p\"><!DOCTYPE></!DOCTYPE></protocol>"
    , "<protocol name=\"p\"/><!DOCTYPE x>"
    , "<!-- unclosed <!DOCTYPE x><protocol name=\"p\"/>"
    ]

testCdataPlacement :: Assertion
testCdataPlacement = do
  mapM_
    (expectProblem XmlTextOutsideRoot)
    [ "<![CDATA[ ]]><protocol name=\"p\"/>"
    , "<![CDATA[]]><protocol name=\"p\"/>"
    , "<protocol name=\"p\"/><![CDATA[ ]]>"
    , "<protocol name=\"p\"/><![CDATA[]]>"
    ]
  protocol <-
    expectParsed
      "<protocol name=\"p\">\
      \<copyright><![CDATA[Copyright & <Notice>]]></copyright>\
      \<description summary=\"cdata summary\"><![CDATA[body & <tag>]]></description>\
      \</protocol>"
  assertEqual "copyright CDATA" (Just "Copyright & <Notice>") (protocolCopyright protocol)
  assertEqual
    "description CDATA"
    (Just (Description "cdata summary" "body & <tag>"))
    (protocolDescription protocol)
  whitespaceCdata <-
    expectParsed
      "<protocol name=\"p\">\
      \<copyright><![CDATA[   ]]></copyright>\
      \<description summary=\"empty body\"><![CDATA[ ]]></description>\
      \</protocol>"
  assertEqual "whitespace copyright CDATA" (Just "") (protocolCopyright whitespaceCdata)
  assertEqual
    "whitespace description CDATA"
    (Just (Description "empty body" ""))
    (protocolDescription whitespaceCdata)

testEntryVersion :: Assertion
testEntryVersion =
  expectProblem
    (EntryVersionBeforeEnum 1 2)
    "<protocol name=\"p\"><interface name=\"i\" version=\"2\"><enum name=\"e\" since=\"2\"><entry name=\"x\" value=\"1\" since=\"1\"/></enum></interface></protocol>"

testBitfieldArgumentType :: Assertion
testBitfieldArgumentType = do
  check "int" "flags" [BitfieldEnumRequiresUint "flags"]
  check "int" "other.flags" [BitfieldEnumRequiresUint "other.flags"]
  check "uint" "flags" []
  check "uint" "other.flags" []
  check "int" "mode" []
 where
  check argumentTypeName reference expected = do
    protocol <-
      expectParsed . ByteString.pack $
        "<protocol name=\"p\"><interface name=\"i\" version=\"1\"><request name=\"r\"><arg name=\"a\" type=\""
          <> argumentTypeName
          <> "\" enum=\""
          <> reference
          <> "\"/></request><enum name=\"flags\" bitfield=\"true\"/><enum name=\"mode\"/></interface>\
             \<interface name=\"other\" version=\"1\"><enum name=\"flags\" bitfield=\"true\"/></interface></protocol>"
    assertEqual (argumentTypeName <> " " <> reference) expected (either (map scannerProblem) (const []) (validateProtocols [protocol]))

schemaFixture :: ByteString
schemaFixture =
  ByteString.pack
    "<protocol name=\"fixture\">\
    \<description summary=\"A &amp; B\">body &#x3bb;</description>\
    \<interface name=\"target\" version=\"1\"/>\
    \<interface name=\"demo\" version=\"3\" frozen=\"true\">\
    \<request name=\"everything\" since=\"2\" deprecated-since=\"3\" type=\"destructor\">\
    \<arg name=\"signed\" type=\"int\"/>\
    \<arg name=\"flags\" type=\"uint\" enum=\"mode\"/>\
    \<arg name=\"coordinate\" type=\"fixed\"/>\
    \<arg name=\"text\" type=\"string\" allow-null=\"true\"/>\
    \<arg name=\"object\" type=\"object\" interface=\"target\"/>\
    \<arg name=\"created\" type=\"new_id\" interface=\"target\"/>\
    \<arg name=\"dynamic\" type=\"new_id\"/>\
    \<arg name=\"bytes\" type=\"array\"/>\
    \<arg name=\"descriptor\" type=\"fd\"/>\
    \</request>\
    \<event name=\"finished\" type=\"destructor\"/>\
    \<enum name=\"mode\" since=\"2\" bitfield=\"true\">\
    \<entry name=\"negative\" value=\"-1\" since=\"2\"/>\
    \<entry name=\"hexadecimal\" value=\"0x10\" since=\"3\" deprecated-since=\"3\"/>\
    \</enum>\
    \</interface>\
    \</protocol>"

protocolPaths :: [FilePath]
protocolPaths =
  [ "protocol/wayland/wayland.xml"
  , "protocol/river/river-window-management-v1.xml"
  , "protocol/river/river-xkb-bindings-v1.xml"
  , "protocol/river/river-layer-shell-v1.xml"
  , "protocol/wayland-protocols/xdg-shell.xml"
  , "protocol/river/upstream/wlr-layer-shell-unstable-v1.xml"
  ]

protocolWithArgument :: String -> ByteString
protocolWithArgument argument =
  ByteString.pack
    ("<protocol name=\"p\"><interface name=\"i\" version=\"1\"><request name=\"r\">" <> argument <> "</request></interface></protocol>")

protocolWithEntry :: String -> ByteString
protocolWithEntry value =
  ByteString.pack
    ("<protocol name=\"p\"><interface name=\"i\" version=\"1\"><enum name=\"e\"><entry name=\"x\" value=\"" <> value <> "\"/></enum></interface></protocol>")

expectParsed :: ByteString -> IO Protocol
expectParsed bytes = case parseProtocolBytes bytes of
  Left errorValue -> assertFailure ("unexpected scanner error: " <> show errorValue)
  Right protocol -> pure protocol

expectProtocolFile :: FilePath -> IO Protocol
expectProtocolFile path =
  parseProtocolFile path >>= \case
    Left errorValue -> assertFailure ("unexpected scanner error for " <> path <> ": " <> show errorValue)
    Right protocol -> pure protocol

expectProblem :: ScannerProblem -> ByteString -> Assertion
expectProblem expected bytes = case parseProtocolBytes bytes of
  Left ScannerError{scannerProblem = actual} -> assertEqual "scanner problem" expected actual
  Right protocol -> assertFailure ("expected scanner error, parsed: " <> show protocol)

hasProblem :: ScannerProblem -> [ScannerError] -> Bool
hasProblem expected = any ((== expected) . scannerProblem)

requireInterface :: Text -> Protocol -> IO Interface
requireInterface name protocol = case find ((== name) . interfaceName) (protocolInterfaces protocol) of
  Nothing -> assertFailure ("missing interface: " <> show name)
  Just interface -> pure interface

requireHead :: String -> [value] -> IO value
requireHead label = \case
  [] -> assertFailure ("missing " <> label)
  value : _ -> pure value

propArbitraryBytesTotal :: Property
propArbitraryBytesTotal =
  forAll genArbitraryXmlBytes $ \bytes ->
    verifyScannerTotality ("arbitrary bytes (" <> show (RawByteString.length bytes) <> "B): " <> show bytes) bytes

propMutatedProtocolXml :: IO [(String, ByteString)] -> Property
propMutatedProtocolXml getCorpus =
  ioProperty $ do
    corpus <- getCorpus
    pure $
      forAll (genMutatedDocument corpus) $ \(sourceName, stepLabels, mutated) ->
        verifyScannerTotality
          ("source=" <> sourceName <> " mutations=" <> show stepLabels)
          mutated

loadFuzzCorpus :: IO [(String, ByteString)]
loadFuzzCorpus = do
  vendored <- mapM (\path -> (path,) <$> RawByteString.readFile path) fuzzProtocolPaths
  pure (("schemaFixture", schemaFixture) : vendored)

fuzzProtocolPaths :: [FilePath]
fuzzProtocolPaths =
  [ "protocol/wayland/wayland.xml"
  , "protocol/river/river-input-management-v1.xml"
  , "protocol/river/river-libinput-config-v1.xml"
  , "protocol/river/river-xkb-config-v1.xml"
  , "protocol/river/river-layer-shell-v1.xml"
  , "protocol/river/river-window-management-v1.xml"
  , "protocol/river/river-xkb-bindings-v1.xml"
  , "protocol/river/upstream/wlr-layer-shell-unstable-v1.xml"
  , "protocol/wayland-protocols/xdg-shell.xml"
  , "protocol/wayland-protocols/ext-image-capture-source-v1.xml"
  , "protocol/wayland-protocols/ext-image-copy-capture-v1.xml"
  , "protocol/wayland-protocols/ext-foreign-toplevel-list-v1.xml"
  , "protocol/wayland-protocols/viewporter.xml"
  , "protocol/wayland-protocols/single-pixel-buffer-v1.xml"
  , "protocol/wayland-protocols/cursor-shape-v1.xml"
  , "protocol/wayland-protocols/tablet-unstable-v2.xml"
  , "protocol/wlr-protocols/wlr-virtual-pointer-unstable-v1.xml"
  ]

verifyScannerTotality :: String -> ByteString -> Property
verifyScannerTotality contextLabel bytes =
  counterexample contextLabel . ioProperty $ do
    parsedOutcome <- evaluateWithinTimeout "parseProtocolBytes" (parseProtocolBytes bytes)
    case parsedOutcome of
      Left failureMessage -> pure (counterexample failureMessage False)
      Right (Left _) -> pure (property True)
      Right (Right proto) -> case verifyProtocolInvariants proto of
        Left invariantFailure -> pure (counterexample invariantFailure False)
        Right () -> do
          validatedOutcome <- evaluateWithinTimeout "validateProtocols" (validateProtocols [proto])
          case validatedOutcome of
            Left failureMessage -> pure (counterexample failureMessage False)
            Right _ -> do
              let generated = generateProtocolModule fuzzGenerationConfig [proto] proto
              generatedOutcome <- evaluateWithinTimeout "generateProtocolModule" generated
              case generatedOutcome of
                Left failureMessage -> pure (counterexample failureMessage False)
                Right _ -> pure (property True)

fuzzGenerationConfig :: GenerationConfig
fuzzGenerationConfig =
  GenerationConfig
    { generationModuleName = "Seki.Protocol.Fuzz"
    , generationSourcePath = "fuzz.xml"
    , generationSourcePin = "pin"
    , generationReferenceModules = Map.empty
    }

forceNormalForm :: (Show value) => value -> ()
forceNormalForm x = foldl' (\acc c -> acc `seq` c `seq` ()) () (show x)

evaluateWithinTimeout :: (Show value) => String -> value -> IO (Either String value)
evaluateWithinTimeout label value = do
  outcome <- timeout 500000 (try @SomeException (evaluate (forceNormalForm value)))
  case outcome of
    Nothing -> pure (Left (label <> " timed out after 500ms"))
    Just (Left exception)
      | Just asyncException <- fromException @SomeAsyncException exception -> throwIO asyncException
      | otherwise -> pure (Left (label <> " threw exception: " <> displayException exception))
    Just (Right ()) -> pure (Right value)

verifyProtocolInvariants :: Protocol -> Either String ()
verifyProtocolInvariants proto = do
  check
    "all interfaces have positive version"
    (all ((> 0) . interfaceVersion) (protocolInterfaces proto))
  mapM_ verifyInterface (protocolInterfaces proto)
 where
  verifyInterface iface = do
    let version = interfaceVersion iface
        requests = interfaceRequests iface
        events = interfaceEvents iface
    check
      "contiguous request opcodes [0 .. n-1]"
      (map (fromIntegral . messageOpcode) requests == [0 .. length requests - 1])
    check
      "contiguous event opcodes [0 .. n-1]"
      (map (fromIntegral . messageOpcode) events == [0 .. length events - 1])
    mapM_ (verifyMessage version) (requests <> events)
    mapM_ (verifyEnum version) (interfaceEnums iface)

  verifyMessage version msg = do
    check
      "1 <= messageSince <= interfaceVersion"
      (1 <= messageSince msg && messageSince msg <= version)
    case messageDeprecatedSince msg of
      Nothing -> pure ()
      Just deprecated ->
        check
          "messageSince <= messageDeprecatedSince <= interfaceVersion"
          (messageSince msg <= deprecated && deprecated <= version)

  verifyEnum version enumDef = do
    check
      "1 <= enumSince <= interfaceVersion"
      (1 <= enumSince enumDef && enumSince enumDef <= version)
    mapM_ (verifyEntry version (enumSince enumDef)) (enumEntries enumDef)

  verifyEntry version parentSince entry = do
    check
      "enumEntryValue within [-2147483648 .. 4294967295]"
      (enumEntryValue entry >= -2147483648 && enumEntryValue entry <= 4294967295)
    check
      "enumEntrySince >= enumSince and <= interfaceVersion"
      (enumEntrySince entry >= parentSince && enumEntrySince entry <= version)
    case enumEntryDeprecatedSince entry of
      Nothing -> pure ()
      Just deprecated ->
        check
          "enumEntrySince <= enumEntryDeprecatedSince <= interfaceVersion"
          (enumEntrySince entry <= deprecated && deprecated <= version)

  check label condition
    | condition = Right ()
    | otherwise = Left ("IR invariant violated (" <> label <> "): " <> show proto)

genArbitraryXmlBytes :: Gen ByteString
genArbitraryXmlBytes =
  frequency
    [ (1, pure RawByteString.empty)
    , (5, genRawAdversarialBytes)
    , (4, genXmlTokenSoupBytes)
    ]
 where
  genRawAdversarialBytes = do
    len <-
      frequency
        [ (1, pure 0)
        , (4, chooseInt (1, 64))
        , (3, chooseInt (65, 512))
        , (2, chooseInt (513, 2048))
        ]
    RawByteString.pack <$> vectorOf len genAdversarialByte

  genXmlTokenSoupBytes = do
    targetLen <- chooseInt (0, 2048)
    chunkCount <- chooseInt (0, 48)
    chunks <- vectorOf chunkCount genXmlChunk
    pure (RawByteString.take targetLen (RawByteString.concat chunks))

  genXmlChunk =
    oneof
      [ RawByteString.singleton <$> genAdversarialByte
      , elements
          [ "\0"
          , "\xc0\x80"
          , "\xc1\xbf"
          , "\xed\xa0\x80"
          , "\xed\xbf\xbf"
          , "\xf4\x90\x80\x80"
          , "\xff\xfe"
          , "<"
          , ">"
          , "&"
          , "\""
          , "'"
          , "/"
          , "?"
          , "!"
          , "["
          , "]"
          , "<!DOCTYPE protocol>"
          , "<!--"
          , "-->"
          , "<?xml version=\"1.0\"?>"
          , "<?"
          , "?>"
          , "<![CDATA["
          , "]]>"
          , "<![CDATA[ ]]>"
          , "<![CDATA[]]>"
          , "<protocol name=\"p\">"
          , "</protocol>"
          , "<protocol name=\"p\"/>"
          , "<interface name=\"i\" version=\"1\">"
          , "</interface>"
          , "&foo;"
          , "&#0;"
          , "&#xd800;"
          , "&#x110000;"
          , "&#999999999999999999999999;"
          , "&#x 41;"
          ]
      ]

genAdversarialByte :: Gen Word8
genAdversarialByte =
  frequency
    [ (3, choose (0, 255))
    , (2, pure 0)
    , (3, elements [0x80, 0xbf, 0xc0, 0xc1, 0xc2, 0xe0, 0xed, 0xf0, 0xf4, 0xf5, 0xfe, 0xff])
    , (5, elements xmlMetacharBytes)
    , (3, elements asciiXmlPayloadBytes)
    ]
 where
  xmlMetacharBytes = map (fromIntegral . fromEnum) ("<>\"'&/?![]" :: String)
  asciiXmlPayloadBytes = map (fromIntegral . fromEnum) ("=-;#x \t\r\n_" <> ['a' .. 'z'] <> ['0' .. '9'])

genMutatedDocument :: [(String, ByteString)] -> Gen (String, [String], ByteString)
genMutatedDocument corpus = do
  (sourceName, baseBytes) <-
    case corpus of
      [] -> pure ("schemaFixture", schemaFixture)
      firstDoc : restDocs ->
        frequency ((4, pure firstDoc) : map ((1,) . pure) restDocs)
  mutationCount <- chooseInt (1, 4)
  (labels, mutated) <-
    foldM
      ( \(accLabels, currentBytes) _ -> do
          (label, nextBytes) <- applyAdversarialMutation currentBytes
          pure (accLabels <> [label], nextBytes)
      )
      ([], baseBytes)
      [1 .. mutationCount]
  pure (sourceName, labels, mutated)

applyAdversarialMutation :: ByteString -> Gen (String, ByteString)
applyAdversarialMutation bytes =
  frequency
    [ (2, ("truncate",) <$> mutateTruncate bytes)
    , (2, ("delete-slice",) <$> mutateDeleteSlice bytes)
    , (2, ("overwrite-bytes",) <$> mutateOverwriteBytes bytes)
    , (2, ("closing-tag-mismatch",) <$> mutateClosingTagMismatch bytes)
    , (2, ("inject-doctype",) <$> mutateInjectDoctype bytes)
    , (2, ("unclosed-construct",) <$> mutateUnclosedConstruct bytes)
    , (2, ("outer-cdata",) <$> mutateOuterCdata bytes)
    , (3, ("duplicate-or-unknown-schema",) <$> mutateDuplicateOrUnknownSchema bytes)
    , (3, ("malformed-entity",) <$> mutateMalformedEntity bytes)
    , (3, ("out-of-range-numeric",) <$> mutateOutOfRangeNumeric bytes)
    , (2, ("valid-submutation",) <$> mutatePreservingStructure bytes)
    ]

mutateTruncate :: ByteString -> Gen ByteString
mutateTruncate bytes = do
  cut <- chooseInt (0, RawByteString.length bytes)
  oneof
    [ pure (RawByteString.take cut bytes)
    , pure (RawByteString.drop cut bytes)
    ]

mutateDeleteSlice :: ByteString -> Gen ByteString
mutateDeleteSlice bytes = do
  let total = RawByteString.length bytes
  start <- chooseInt (0, total)
  sliceLen <- frequency [(3, chooseInt (1, 16)), (1, chooseInt (17, 256))]
  pure (RawByteString.take start bytes <> RawByteString.drop (start + sliceLen) bytes)

mutateOverwriteBytes :: ByteString -> Gen ByteString
mutateOverwriteBytes bytes
  | RawByteString.null bytes = RawByteString.singleton <$> genAdversarialByte
  | otherwise = do
      count <- chooseInt (1, 6)
      foldM overwriteOne bytes [1 .. count]
 where
  overwriteOne current _ = do
    index <- chooseInt (0, RawByteString.length current - 1)
    replacement <-
      frequency
        [ (4, genAdversarialByte)
        , (2, elements (map (fromIntegral . fromEnum) ['a' .. 'z']))
        ]
    pure
      ( RawByteString.take index current
          <> RawByteString.singleton replacement
          <> RawByteString.drop (index + 1) current
      )

mutateClosingTagMismatch :: ByteString -> Gen ByteString
mutateClosingTagMismatch bytes = do
  target <- elements ["</interface>", "</request>", "</event>", "</enum>", "</description>", "</copyright>", "</protocol>"]
  replacement <- elements ["</mismatch>", "</protocol>", "</interface>", "</\xff>", "</>"]
  replaceOrInsert target replacement bytes

mutateInjectDoctype :: ByteString -> Gen ByteString
mutateInjectDoctype bytes = do
  doctype <-
    elements
      [ "<!DOCTYPE protocol>"
      , "\n<!DOCTYPE protocol>\n"
      , "<?xml version=\"1.0\"?>\n<!-- prolog -->\n<!DOCTYPE protocol>"
      , "<!DOCTYPE protocol [ <!ENTITY x \"y\"> ]>"
      ]
  oneof
    [ pure (doctype <> bytes)
    , insertAtRandom doctype bytes
    , pure (bytes <> doctype)
    ]

mutateUnclosedConstruct :: ByteString -> Gen ByteString
mutateUnclosedConstruct bytes = do
  construct <- elements ["<!-- unclosed comment", "<?unclosed pi", "<![CDATA[unclosed cdata"]
  mode <- chooseInt (0, 2)
  case mode of
    0 -> pure (construct <> bytes)
    1 -> pure (bytes <> construct)
    _ -> do
      pos <- chooseInt (0, RawByteString.length bytes)
      pure (RawByteString.take pos bytes <> construct)

mutateOuterCdata :: ByteString -> Gen ByteString
mutateOuterCdata bytes = do
  cdata <- elements ["<![CDATA[]]>", "<![CDATA[ ]]>", "<![CDATA[\n\t ]]>", "<![CDATA[outside]]>"]
  oneof
    [ pure (cdata <> bytes)
    , pure (bytes <> cdata)
    ]

mutateDuplicateOrUnknownSchema :: ByteString -> Gen ByteString
mutateDuplicateOrUnknownSchema bytes =
  oneof
    [ replaceOrInsert "<protocol name=\"" "<protocol name=\"dup\" name=\"" bytes
    , replaceOrInsert "<interface name=\"" "<interface name=\"dup\" name=\"" bytes
    , replaceOrInsert "<request name=\"" "<request name=\"dup\" name=\"" bytes
    , replaceOrInsert "<arg name=\"" "<arg name=\"dup\" name=\"" bytes
    , replaceOrInsert "<entry name=\"" "<entry name=\"dup\" name=\"" bytes
    , replaceOrInsert "<protocol " "<protocol unknown_attr=\"1\" " bytes
    , replaceOrInsert "<interface " "<interface unknown_attr=\"1\" " bytes
    , replaceOrInsert "<request " "<request unknown_attr=\"1\" " bytes
    , replaceOrInsert "<arg " "<arg unknown_attr=\"1\" " bytes
    , replaceOrInsert "</protocol>" "<unknown_element/></protocol>" bytes
    , replaceOrInsert "</interface>" "<unknown_element/></interface>" bytes
    , replaceOrInsert "</protocol>" "<copyright>one</copyright><copyright>two</copyright></protocol>" bytes
    , replaceOrInsert "</protocol>" "<interface name=\"dup_i\" version=\"1\"/><interface name=\"dup_i\" version=\"1\"/></protocol>" bytes
    ]

mutateMalformedEntity :: ByteString -> Gen ByteString
mutateMalformedEntity bytes = do
  entity <-
    elements
      [ "&foo;"
      , "&#0;"
      , "&#xd800;"
      , "&#x110000;"
      , "&#999999999999999999999999;"
      , "&#x 41;"
      , "&"
      , "&;"
      , "&#;"
      , "&#x;"
      , "&#-1;"
      , "&#xdfff;"
      , "&#xfffe;"
      ]
  oneof
    [ replaceOrInsert "summary=\"" ("summary=\"" <> entity) bytes
    , replaceOrInsert "</description>" (entity <> "</description>") bytes
    , replaceOrInsert "</copyright>" (entity <> "</copyright>") bytes
    , replaceOrInsert "name=\"" ("name=\"" <> entity) bytes
    , insertAtRandom entity bytes
    ]

mutateOutOfRangeNumeric :: ByteString -> Gen ByteString
mutateOutOfRangeNumeric bytes = do
  badVersion <- elements ["0", "-1", "4294967296", "999999999999999999999999", "99999", "+1", " 1"]
  badEnumValue <-
    elements
      [ "-2147483649"
      , "4294967296"
      , "0x100000000"
      , "-0x80000001"
      , "999999999999999999999999"
      , "-999999999999999999999999"
      , "1 << 2"
      , "0x 10"
      ]
  oneof
    [ replaceOrInsert "version=\"" ("version=\"" <> badVersion <> "\" ignored=\"") bytes
    , replaceAttributeValue "version=\"" badVersion bytes
    , replaceAttributeValue "since=\"" badVersion bytes
    , replaceAttributeValue "deprecated-since=\"" badVersion bytes
    , replaceAttributeValue "value=\"" badEnumValue bytes
    , replaceOrInsert "<request " ("<request since=\"" <> badVersion <> "\" ") bytes
    , replaceOrInsert "<event " ("<event deprecated-since=\"" <> badVersion <> "\" ") bytes
    , replaceOrInsert "<entry " "<entry since=\"0\" " bytes
    ]

mutatePreservingStructure :: ByteString -> Gen ByteString
mutatePreservingStructure bytes =
  oneof
    [ replaceOrInsert
        "</protocol>"
        "<interface name=\"fuzz_added\" version=\"2\">\
        \<description summary=\"fuzz\"><![CDATA[cdata & <ok>]]></description>\
        \<request name=\"ping\" since=\"2\"><arg name=\"x\" type=\"uint\"/></request>\
        \<event name=\"pong\" since=\"1\"/>\
        \<enum name=\"kind\" since=\"1\"><entry name=\"a\" value=\"0\" since=\"1\"/></enum>\
        \</interface></protocol>"
        bytes
    , replaceOrInsert "</description>" "<![CDATA[ extra cdata ]]></description>" bytes
    , replaceOrInsert "</copyright>" "<![CDATA[ extra notice ]]></copyright>" bytes
    , pure ("<!-- leading comment -->\n" <> bytes <> "\n<!-- trailing comment -->")
    ]

replaceAttributeValue :: ByteString -> ByteString -> ByteString -> Gen ByteString
replaceAttributeValue prefix newValue bytes = case findSubstringOffsets prefix bytes of
  [] -> insertAtRandom (prefix <> newValue <> "\"") bytes
  offsets -> do
    offset <- elements offsets
    let valueStart = offset + RawByteString.length prefix
        afterPrefix = RawByteString.drop valueStart bytes
        (_, quoteAndRest) = RawByteString.break (== 0x22) afterPrefix
    pure
      ( RawByteString.take valueStart bytes
          <> newValue
          <> quoteAndRest
      )

replaceOrInsert :: ByteString -> ByteString -> ByteString -> Gen ByteString
replaceOrInsert needle replacement bytes = case findSubstringOffsets needle bytes of
  [] -> insertAtRandom replacement bytes
  offsets -> do
    offset <- elements offsets
    pure
      ( RawByteString.take offset bytes
          <> replacement
          <> RawByteString.drop (offset + RawByteString.length needle) bytes
      )

insertAtRandom :: ByteString -> ByteString -> Gen ByteString
insertAtRandom snippet bytes = do
  offset <- chooseInt (0, RawByteString.length bytes)
  pure (RawByteString.take offset bytes <> snippet <> RawByteString.drop offset bytes)

findSubstringOffsets :: ByteString -> ByteString -> [Int]
findSubstringOffsets needle haystack
  | RawByteString.null needle = []
  | otherwise = go 0 haystack
 where
  needleLen = RawByteString.length needle
  go !offset remaining =
    let (before, matched) = RawByteString.breakSubstring needle remaining
     in if RawByteString.null matched
          then []
          else
            let matchOffset = offset + RawByteString.length before
             in matchOffset : go (matchOffset + needleLen) (RawByteString.drop needleLen matched)
