{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Seki.Run.InputTest (tests, fdLeakTests) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryTakeMVar)
import Control.Exception (IOException, bracket, try)
import Control.Monad (void)
import Data.Bits (shiftR, (.&.), (.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as Char8
import Data.Char (chr)
import Data.List (isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TextEncoding
import Data.Word (Word8)
import Seki.Internal.Input
import Seki.Protocol.RiverInputManagementV1 qualified as Input
import Seki.Protocol.RiverLibinputConfigV1 qualified as L
import Seki.Protocol.RiverXkbConfigV1 qualified as X
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Run.Input
import Seki.Run.Keymap
import Seki.Run.Libinput
import Seki.Run.XkbConfig
import Seki.TestSupport (assertNoFdLeak, defaultQuickCheckTests, orderedTestGroup)
import Seki.Wire.Connection.ObjectTable
import Seki.Wire.Transport (OwnedFd, closeOwnedFd, withOwnedFd)
import System.Directory (createDirectory, getSymbolicLinkTarget, listDirectory, removeFile, removePathForcibly)
import System.FilePath ((</>))
import System.IO (SeekMode (RelativeSeek), hClose, hPutStr, openTempFile)
import System.IO.Temp (createTempDirectory, withSystemTempDirectory)
import System.Posix.Files (createNamedPipe, createSymbolicLink, fileSize, getFdStatus, setFdSize)
import System.Posix.IO (FdOption (CloseOnExec), queryFdOption)
import System.Posix.IO.ByteString (OpenFileFlags (creat), OpenMode (WriteOnly), closeFd, defaultFileFlags, fdRead, fdSeek, fdWrite, openFd)
import System.Timeout (timeout)
import Test.QuickCheck (Gen, Property, arbitrary, chooseInt, elements, forAll, frequency, ioProperty, listOf, oneof, (===))
import Test.Tasty (DependencyType (AllFinish), TestTree, testGroup, withResource)
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck qualified as QuickCheck

tests :: TestTree
tests =
  testGroup
    "runtime input"
    [ testCase "local keymap failure is terminal for an unchanged target" $ do
        generic <- object 2
        (table, _) <- either (assertFailure . show) pure (newObjectTable defaultObjectLimit Wayland.wlDisplayInterface)
        (_, keyboard) <- either (assertFailure . show) pure (allocateClientObject X.riverXkbKeyboardV1Interface 3 table)
        rules <- rulesFor [Keymap "/missing.xkb"]
        let gen = InputGeneration 0
            base = updateInput gen Input.RiverInputDeviceV1Done (metadata gen (discoverInput generic emptyInputInventory))
            ready = base{inputDevices = Map.adjust (\d -> d{inputXkb = (emptyXkbFacet FacetReady){xkbObject = Just keyboard, xkbGeneration = Just (FacetGeneration 0)}}) gen (inputDevices base)}
            (planned, _) = planInput rules Map.empty ready
            failed = planned{inputDevices = Map.adjust (\d -> d{inputResults = fmap (\r -> r{settingOutcome = SettingUnavailable}) (inputResults d)}) gen (inputDevices planned)}
            (again, _) = planInput rules Map.empty failed
        assertEqual "no retry or revision churn" failed again
        changed <- rulesFor [Keymap "/changed.xkb"]
        let (retry, _) = planInput changed Map.empty again
        assertEqual "changed path is admitted" [SettingPending] [settingOutcome r | d <- Map.elems (inputDevices retry), r <- Map.elems (inputResults d)]
    , testCase "replanning keeps an in-flight keymap in flight" $ do
        generic <- object 2
        (table, _) <- either (assertFailure . show) pure (newObjectTable defaultObjectLimit Wayland.wlDisplayInterface)
        (_, keyboard) <- either (assertFailure . show) pure (allocateClientObject X.riverXkbKeyboardV1Interface 3 table)
        rules <- rulesFor [Keymap "/keymap.xkb"]
        let gen = InputGeneration 0
            base = updateInput gen Input.RiverInputDeviceV1Done (metadata gen (discoverInput generic emptyInputInventory))
            ready = base{inputDevices = Map.adjust (\d -> d{inputXkb = (emptyXkbFacet FacetReady){xkbObject = Just keyboard, xkbGeneration = Just (FacetGeneration 0)}}) gen (inputDevices base)}
            (planned, _) = planInput rules Map.empty ready
            loading = planned{inputDevices = Map.adjust (\d -> d{inputResults = fmap (\r -> r{settingOutcome = SettingInFlight}) (inputResults d)}) gen (inputDevices planned)}
            (again, _) = planInput rules Map.empty loading
        assertEqual "an in-flight load is not offered again" loading again
    , testCase "dependent XKB settings wait until a configured keymap is sent" $ do
        generic <- object 2
        (table, _) <- either (assertFailure . show) pure (newObjectTable defaultObjectLimit Wayland.wlDisplayInterface)
        (_, keyboard) <- either (assertFailure . show) pure (allocateClientObject X.riverXkbKeyboardV1Interface 3 table)
        withKeymap <- rulesFor [Keymap "/keymap.xkb", ActiveLayout (LayoutByIndex 1), CapsLock True, NumLock False]
        withoutKeymap <- rulesFor [ActiveLayout (LayoutByIndex 1), CapsLock True]
        let gen = InputGeneration 0
            base = updateInput gen Input.RiverInputDeviceV1Done (metadata gen (discoverInput generic emptyInputInventory))
            ready = base{inputDevices = Map.adjust (\d -> d{inputXkb = (emptyXkbFacet FacetReady){xkbObject = Just keyboard, xkbGeneration = Just (FacetGeneration 0)}}) gen (inputDevices base)}
            (planned, _) = planInput withKeymap Map.empty ready
            deviceOf inv = maybe (error "missing device") id (Map.lookup gen (inputDevices inv))
            withKeymapOutcome outcome =
              let dev = deviceOf planned
               in dev{inputResults = Map.adjust (\r -> r{settingOutcome = outcome}) KeymapKey (inputResults dev)}
            keys = map fst . readyXkbDependents
        assertEqual "pending keymap blocks dependents" [] (keys (deviceOf planned))
        assertEqual "in-flight keymap blocks dependents" [] (keys (withKeymapOutcome SettingInFlight))
        assertEqual "unavailable keymap blocks dependents" [] (keys (withKeymapOutcome SettingUnavailable))
        assertEqual "rejected keymap blocks dependents" [] (keys (withKeymapOutcome SettingRejectedInvalid))
        assertEqual "sent keymap releases dependents" [ActiveLayoutKey, CapsLockKey, NumLockKey] (keys (withKeymapOutcome SettingSent))
        let (noKeymapPlanned, _) = planInput withoutKeymap Map.empty ready
        assertEqual "absent keymap dispatches dependents immediately" [ActiveLayoutKey, CapsLockKey] (keys (deviceOf noKeymapPlanned))
    , testCase "XKB batches layout names/index and locks independently" $ do
        let initial = emptyXkbFacet FacetDiscovering
            staged = stageXkb (X.RiverXkbKeyboardV1Layout 1 (Just "Japanese")) (stageXkb X.RiverXkbKeyboardV1CapslockEnabled initial)
        assertEqual "initial current unavailable" Nothing (xkbLayout (xkbCurrent staged))
        assertEqual "generic discovery cannot commit XKB" FacetDiscovering (xkbLifecycle staged)
        let ready = commitXkb staged
        assertEqual "reported name and index" (Just (1, Just "Japanese")) (xkbLayout (xkbCurrent ready))
        assertEqual "caps observed" (Just True) (xkbCapsLock (xkbCurrent ready))
        assertEqual "unreported lock stays unknown" Nothing (xkbNumLock (xkbCurrent ready))
    , testCase "XKB planner gates scrolllock by negotiated version and preserves other facets" $ do
        generic <- object 2
        (table, _) <- either (assertFailure . show) pure (newObjectTable defaultObjectLimit Wayland.wlDisplayInterface)
        (_, keyboard) <- either (assertFailure . show) pure (allocateClientObject X.riverXkbKeyboardV1Interface 2 table)
        rules <- rulesFor [ActiveLayout (LayoutByName "Japanese"), CapsLock True, NumLock False, ScrollLock True, RepeatInfo 37 410]
        let gen = InputGeneration 0
            base = updateInput gen Input.RiverInputDeviceV1Done (metadata gen (discoverInput generic emptyInputInventory))
            ready = base{inputDevices = Map.adjust (\d -> d{inputXkb = (emptyXkbFacet FacetReady){xkbObject = Just keyboard, xkbGeneration = Just (FacetGeneration 0)}}) gen (inputDevices base)}
            (planned, requests) = planInput rules Map.empty ready
            outcome key = settingOutcome <$> (Map.lookup gen (inputDevices planned) >>= Map.lookup key . inputResults)
        assertEqual "older scrolllock unsupported" (Just SettingUnsupported) (outcome ScrollLockKey)
        assertEqual "layout planned" (Just SettingPending) (outcome ActiveLayoutKey)
        assertEqual "generic still planned" [GenericRepeat gen 37 410] requests
        assertEqual "no invented defaults" (Just Map.empty) (inputDefaults <$> Map.lookup gen (inputDevices planned))
    , testCase "libinput native float/double payloads reject malformed lengths and values" $ do
        assertEqual "six native floats" (Right [1, 0, 0, 0, 1, 0]) (decodeFloats (encodeFloats [1, 0, 0, 0, 1, 0]))
        assertEqual "one native double" (Right 0.25) (decodeDouble (encodeDoubles [0.25]))
        mapM_ (\n -> assertBool "wrong matrix length" (either (const True) (const False) (decodeFloats (BS.replicate n 0)))) [0, 8, 23, 25, 48]
        mapM_ (\n -> assertBool "wrong speed length" (either (const True) (const False) (decodeDouble (BS.replicate n 0)))) [0, 4, 7, 9, 16]
        assertBool "NaN rejected" (either (const True) (const False) (decodeDouble (encodeDoubles [0 / 0])))
        assertBool "Infinity rejected" (either (const True) (const False) (decodeFloats (encodeFloats [1, 0, 0, 0, 1, 1 / 0])))
        assertEqual "maximum native curve" (Right ()) (validateInputSetting (Acceleration (AccelerationCurves [AccelCurve CurveMotion 1 (replicate 64 0)])))
        assertEqual "oversize curve" (Left InvalidCurve) (validateInputSetting (Acceleration (AccelerationCurves [AccelCurve CurveMotion 1 (replicate 65 0)])))
        assertEqual "duplicate curve" (Left InvalidCurve) (validateInputSetting (Acceleration (AccelerationCurves [AccelCurve CurveMotion 1 [0, 1], AccelCurve CurveMotion 2 [1, 2]])))
    , testCase "libinput support and unknown wire values never invent defaults" $ do
        let initial = emptyFacet FacetDiscovering
            supported = updateFacet (L.RiverLibinputDeviceV1TapSupport 0) initial
            unknown = updateFacet (L.RiverLibinputDeviceV1TapCurrent (L.RiverLibinputDeviceV1TapStateEnum 17)) initial
            mask = updateFacet (L.RiverLibinputDeviceV1ScrollMethodSupport (L.RiverLibinputDeviceV1ScrollMethodsFlags 128)) initial
        assertEqual "no support event yet" Nothing (supportsSetting initial (Tap True))
        assertEqual "explicit unsupported" (Just False) (supportsSetting supported (Tap True))
        assertEqual "not readied by support" FacetDiscovering (facetLifecycle supported)
        assertBool "unknown enum diagnostic retained" (not (null (facetDiagnostics unknown)))
        assertEqual "unknown current not converted to disabled" Map.empty (facetCurrent unknown)
        assertEqual "unknown mask not supported" Nothing (supportsSetting mask (ScrollMethod ScrollOnButton))
    , testCase "libinput acknowledgements reject superseded and replaced generations" $ do
        generic <- object 2
        (table, _) <- either (assertFailure . show) pure (newObjectTable defaultObjectLimit Wayland.wlDisplayInterface)
        (_, lib) <- either (assertFailure . show) pure (allocateClientObject L.riverLibinputDeviceV1Interface 2 table)
        let gen = InputGeneration 0
            old = SettingResult (Tap True) 0 Nothing (Just (objectId lib)) SettingInFlight
            current = old{settingDesired = Tap False, settingRevision = 1}
            base = metadata gen (discoverInput generic emptyInputInventory)
            ready = updateInput gen Input.RiverInputDeviceV1Done base
            configured = ready{inputDevices = Map.adjust (\d -> d{inputLibinput = (emptyFacet FacetReady){facetObject = Just lib, facetSupport = Map.singleton TapKey (Right 3)}, inputResults = Map.singleton TapKey current}) gen (inputDevices ready)}
            stale = acknowledgeLibinput gen lib old SettingApplied configured
            applied = acknowledgeLibinput gen lib current SettingApplied stale
        let discovering = configured{inputDevices = Map.adjust (\d -> d{inputLibinput = (inputLibinput d){facetLifecycle = FacetDiscovering, facetGeneration = Just (FacetGeneration 1)}}) gen (inputDevices configured)}
        assertEqual "old v1 cohort cannot ready replacement facet" (Just FacetDiscovering) (facetLifecycle . inputLibinput <$> Map.lookup gen (inputDevices (finishFacetDiscovery lib (FacetGeneration 0) discovering)))
        assertEqual "own v1 cohort readies facet" (Just FacetReady) (facetLifecycle . inputLibinput <$> Map.lookup gen (inputDevices (finishFacetDiscovery lib (FacetGeneration 1) discovering)))
        assertEqual "removed child cannot revive at barrier" (Just Removed) (inputLifecycle <$> Map.lookup gen (inputDevices (finishFacetDiscovery lib (FacetGeneration 1) (updateInput gen Input.RiverInputDeviceV1Removed discovering))))
        assertEqual "old ack cannot overwrite replacement desired" (Just current) (Map.lookup gen (inputDevices stale) >>= Map.lookup TapKey . inputResults)
        assertEqual "real matching success applies" (Just SettingApplied) (settingOutcome <$> (Map.lookup gen (inputDevices applied) >>= Map.lookup TapKey . inputResults))
        assertEqual "generic refresh preserves applied" (Just SettingApplied) (settingOutcome <$> (Map.lookup gen (inputDevices (fst (planInput [InputRule (either (error . show) id (compileDevicePattern "*")) Nothing [Tap False]] Map.empty applied))) >>= Map.lookup TapKey . inputResults))
    , testCase "v1 captured callback excludes later hotplug and removed children" $ do
        a <- object 1
        b <- object 1
        let first = metadata (InputGeneration 0) (discoverInput a emptyInputInventory)
            cohort = discoveryCohort first
            second = metadata (InputGeneration 1) (discoverInput b first)
            removed = updateInput (InputGeneration 0) Input.RiverInputDeviceV1Removed second
            finished = finishDiscovery cohort removed
        assertEqual "removed remains retired" Removed (lifecycle 0 finished)
        assertEqual "later child still discovering" Discovering (lifecycle 1 finished)
        assertEqual "later callback readies its own child" Ready (lifecycle 1 (finishDiscovery (discoveryCohort finished) finished))
    , testCase "v2 stages metadata until done; later events do not repeat requests" $ do
        a <- object 2
        rules <- rulesFor [RepeatInfo 37 410]
        let initial = metadata (InputGeneration 0) (discoverInput a emptyInputInventory)
        assertEqual "no sends before done" [] (snd (planInput rules Map.empty initial))
        let ready = updateInput (InputGeneration 0) Input.RiverInputDeviceV1Done initial
            (sent, requests) = planInput rules Map.empty ready
        assertEqual "one request" [GenericRepeat (InputGeneration 0) 37 410] requests
        assertEqual "no feedback resend" [] (snd (planInput rules Map.empty (updateInput (InputGeneration 0) Input.RiverInputDeviceV1Done sent)))
        assertEqual "no fabricated application" (Just SettingPending) (settingOutcome <$> (Map.lookup (InputGeneration 0) (inputDevices sent) >>= Map.lookup RepeatInfoKey . inputResults))
    , testCase "wire ID reuse cannot revive a removed generation or old callback" $ do
        a <- object 1
        let first = metadata (InputGeneration 0) (discoverInput a emptyInputInventory)
            removed = updateInput (InputGeneration 0) Input.RiverInputDeviceV1Removed first
            replaced = metadata (InputGeneration 1) (discoverInput a removed)
            stale = finishDiscovery [InputGeneration 0] replaced
        assertEqual "old identity removed" Removed (lifecycle 0 stale)
        assertEqual "replacement not readied" Discovering (lifecycle 1 stale)
    , testCase "output absence and readd retry exactly once against fresh target" $ do
        a <- object 2
        out1 <- objectId <$> object 1
        out2 <- objectId <$> object 2
        rules <- rulesFor [MapOutput (Just "DP-1")]
        let gen = InputGeneration 0
            ready = updateInput gen Input.RiverInputDeviceV1Done (updateInput gen (Input.RiverInputDeviceV1Type Input.RiverInputDeviceV1TypeEnumPointer) (metadata gen (discoverInput a emptyInputInventory)))
            (missing, none) = planInput rules Map.empty ready
            (mapped, requests) = planInput rules (Map.singleton "DP-1" out1) missing
            (absent, removedRequests) = planInput rules Map.empty mapped
            (_, readded) = planInput rules (Map.singleton "DP-1" out2) absent
        assertEqual "absent" [] none
        assertEqual "map current handle" [GenericMapOutput gen (Just out1)] requests
        assertEqual "no request on removed output" [] removedRequests
        assertEqual "readded handle" [GenericMapOutput gen (Just out2)] readded
        assertEqual "same output no duplicate" [] (snd (planInput rules (Map.singleton "DP-1" out1) mapped))
    , testCase "generic precedence preserves explicit clears and deferred outcomes" $ do
        a <- object 2
        patternValue <- either (assertFailure . show) pure (compileDevicePattern "*")
        let gen = InputGeneration 0
            rules = [InputRule patternValue Nothing [ScrollFactor 1, MapOutput (Just "DP-1"), MapRectangle (Just (InputRectangle 1 2 3 4))], InputRule patternValue (Just Pointer) [ScrollFactor 2, MapOutput Nothing, MapRectangle Nothing, Tap True]]
            ready = updateInput gen Input.RiverInputDeviceV1Done (updateInput gen (Input.RiverInputDeviceV1Type Input.RiverInputDeviceV1TypeEnumPointer) (metadata gen (discoverInput a emptyInputInventory)))
            (planned, requests) = planInput rules Map.empty ready
        assertEqual "last fields and explicit clears" [GenericScroll gen 512, GenericMapOutput gen Nothing, GenericMapRectangle gen (InputRectangle 0 0 0 0)] requests
        assertEqual "deferred libinput unavailable" (Just SettingUnavailable) (settingOutcome <$> (Map.lookup gen (inputDevices planned) >>= Map.lookup TapKey . inputResults))
        let removed = updateInput gen Input.RiverInputDeviceV1Removed planned
        assertEqual "removed device never sends" [] (snd (planInput rules Map.empty removed))
        assertEqual "results retired" (Just [SettingRemoved, SettingRemoved, SettingRemoved, SettingRemoved]) (fmap (map settingOutcome . Map.elems . inputResults) (Map.lookup gen (inputDevices removed)))
    , testCase "positive sub-precision scroll is invalid; zero remains explicit" $ do
        assertEqual "rounding to zero" (Left InvalidScrollFactor) (validateInputSetting (ScrollFactor (1 / 1024)))
        assertEqual "tie rounds to zero" (Left InvalidScrollFactor) (validateInputSetting (ScrollFactor (1 / 512)))
        assertEqual "smallest exact positive" (Right ()) (validateInputSetting (ScrollFactor (1 / 256)))
        assertEqual "explicit zero" (Right ()) (validateInputSetting (ScrollFactor 0))
    ]
 where
  object version = do
    (table, _) <- either (assertFailure . show) pure (newObjectTable defaultObjectLimit Wayland.wlDisplayInterface)
    (_, obj) <- either (assertFailure . show) pure (allocateClientObject Input.riverInputDeviceV1Interface version table)
    pure obj
  metadata gen = updateInput gen (Input.RiverInputDeviceV1Name "fixture") . updateInput gen (Input.RiverInputDeviceV1Type Input.RiverInputDeviceV1TypeEnumKeyboard)
  lifecycle n inventory = maybe (error "missing device") inputLifecycle (Map.lookup (InputGeneration n) (inputDevices inventory))
  rulesFor settings = do
    patternValue <- either (assertFailure . show) pure (compileDevicePattern "*")
    pure [InputRule patternValue Nothing settings]

fdLeakTests :: TestTree
fdLeakTests =
  withResource (createTempDirectory "/tmp" "seki-keymap-qc") removePathForcibly $ \qcDir ->
    orderedTestGroup
      "keymap snapshot and UTF-8 validation"
      AllFinish
      [ testCase "keymap helper snapshots immutable bounded contents, sets FD_CLOEXEC, and closes idempotently" $
          assertNoFdLeak $
            bracket (openTempFile "/tmp" "seki-keymap-test") (\(path, _) -> removeFile path) $ \(path, handle) -> do
              hPutStr handle "xkb_keymap {};"
              hClose handle
              loadKeymapOnce path >>= \case
                Just fd -> do
                  writeFile path "changed"
                  cloexec <- withOwnedFd fd (`queryFdOption` CloseOnExec)
                  assertEqual "snapshot has FD_CLOEXEC" (Right True) cloexec
                  offset <- withOwnedFd fd (\raw -> fdSeek raw RelativeSeek 0)
                  assertEqual "snapshot cursor starts at 0" (Right 0) offset
                  bytes <- withOwnedFd fd (\raw -> fdRead raw 100)
                  assertEqual "source mutation cannot change sealed snapshot" (Right "xkb_keymap {};\0") bytes
                  rejected <- withOwnedFd fd (\raw -> try @IOException (fdWrite raw "mutation"))
                  assertBool "snapshot sealed against writes" (case rejected of Right (Left _) -> True; _ -> False)
                  shrunk <- withOwnedFd fd (\raw -> try @IOException (setFdSize raw 0))
                  assertBool "snapshot sealed against shrinking" (case shrunk of Right (Left _) -> True; _ -> False)
                  grown <- withOwnedFd fd (\raw -> try @IOException (setFdSize raw 1024))
                  assertBool "snapshot sealed against growing" (case grown of Right (Left _) -> True; _ -> False)
                  assertBool "close once" =<< closeOwnedFd fd
                  assertBool "second close no ownership" . not =<< closeOwnedFd fd
                Nothing -> assertFailure "valid keymap rejected"
      , testCase "keymap loader rejects missing, directory, empty, malformed UTF8 and embedded NUL" $
          assertNoFdLeak $
            bracket (openTempFile "/tmp" "seki-keymap-invalid") (\(path, _) -> removeFile path) $ \(path, handle) -> do
              hClose handle
              let check file = loadKeymapOnce file >>= assertRejected file
              check (path <> ".missing")
              check "/tmp"
              mapM_
                (\bytes -> BS.writeFile path bytes >> check path)
                [BS.empty, BS.pack [0xc0, 0x80], BS.pack [0xed, 0xa0, 0x80], BS.pack [0, 65], BS.replicate (keymapLimit + 1) 65]
      , testCase "keymap loads wake the owner and close results that arrive after close" $
          assertNoFdLeak $
            withSystemTempDirectory "seki-keymap" $ \directory -> do
              let path = directory </> "keymap.xkb"
              BS.writeFile path "xkb_keymap {};"
              loads <- newKeymapLoads
              woke <- newEmptyMVar
              startKeymapLoad loads (putMVar woke ()) (1 :: Int) path
              timeout 3000000 (takeMVar woke) >>= assertEqual "owner woken once the result is ready" (Just ())
              drainKeymaps loads >>= \case
                [(1, Just fd)] -> closeOwnedFd fd >>= assertBool "drained result owned by the caller"
                other -> assertFailure ("unexpected results " <> show (map fst other))
              closeKeymapLoads loads
              before <- keymapSnapshots
              done <- forkKeymapLoad loads (putMVar woke ()) 2 path
              timeout 3000000 (takeMVar done) >>= assertEqual "late load finished" (Just ())
              keymapSnapshots >>= assertEqual "late result closed" before
              tryTakeMVar woke >>= assertEqual "closed loads do not wake" Nothing
              map fst <$> drainKeymaps loads >>= assertEqual "closed loads deliver nothing" []
      , testCase "keymap loader handles trailing NUL at exact 4 MiB limit and single/double NUL" $
          assertNoFdLeak $
            withSystemTempDirectory "seki-keymap" $ \directory -> do
              let path = directory </> "keymap.xkb"
                  limit = BS.replicate keymapLimit 65
                  limitWithNul = BS.replicate (keymapLimit - 1) 65 <> "\0"
              BS.writeFile path "xkb_keymap {};\0"
              loadKeymapOnce path >>= snapshotOf >>= assertEqual "one terminating NUL" (Just "xkb_keymap {};\0")
              BS.writeFile path "\0"
              loadKeymapOnce path >>= snapshotOf >>= assertEqual "single NUL accepted" (Just "\0")
              BS.writeFile path "\0\0"
              loadKeymapOnce path >>= assertRejected "double NUL"
              BS.writeFile path limit
              loadKeymapOnce path >>= snapshotOf >>= assertEqual "limit-sized file and its NUL" (Just (limit <> "\0"))
              BS.writeFile path limitWithNul
              loadKeymapOnce path >>= snapshotOf >>= assertEqual "trailing NUL at exact 4 MiB limit" (Just limitWithNul)
              BS.writeFile path (limit <> "\0")
              loadKeymapOnce path >>= assertRejected "4 MiB + 1 with trailing NUL"
      , testCase "keymap loader rejects FIFOs, symlinks to non-regular files, and dangling symlinks" $
          assertNoFdLeak $
            withSystemTempDirectory "seki-keymap" $ \directory -> do
              let regular = directory </> "keymap.xkb"
                  fifo = directory </> "keymap.fifo"
                  subdir = directory </> "subdir"
                  symRegular = directory </> "sym-regular"
                  symFifo = directory </> "sym-fifo"
                  symDir = directory </> "sym-dir"
                  symDev = directory </> "sym-dev"
                  symDangling = directory </> "sym-dangling"
              BS.writeFile regular "xkb_keymap {};"
              createNamedPipe fifo 0o600
              createDirectory subdir
              createSymbolicLink regular symRegular
              createSymbolicLink fifo symFifo
              createSymbolicLink subdir symDir
              createSymbolicLink "/dev/null" symDev
              createSymbolicLink (directory </> "missing") symDangling
              loadKeymapOnce fifo >>= assertRejected "FIFO"
              loadKeymapOnce symFifo >>= assertRejected "symlink to FIFO"
              loadKeymapOnce symDir >>= assertRejected "symlink to directory"
              loadKeymapOnce symDev >>= assertRejected "symlink to /dev/null"
              loadKeymapOnce symDangling >>= assertRejected "dangling symlink"
              loadKeymapOnce symRegular >>= snapshotOf >>= assertEqual "symlink to regular file accepted" (Just "xkb_keymap {};\0")
      , testCase "keymap loader opens non-ASCII and raw-byte paths via filesystem encoding" $
          assertNoFdLeak $
            withSystemTempDirectory "seki-keymap" $ \directory -> do
              let writeRaw rawName content = do
                    let rawPath = Char8.pack directory <> "/" <> rawName
                    bracket
                      (openFd rawPath WriteOnly defaultFileFlags{creat = Just 0o600})
                      closeFd
                      (\fd -> void (fdWrite fd content))
              writeRaw (BS.pack [0xe3, 0x82, 0xad, 0xe3, 0x83, 0xbc, 0x2e, 0x78, 0x6b, 0x62]) "xkb_keymap { utf8 };"
              writeRaw (BS.pack [0x6b, 0x65, 0x79, 0x2d, 0xff, 0x2e, 0x78, 0x6b, 0x62]) "xkb_keymap { raw };"
              entries <- listDirectory directory
              assertEqual "two fixture files created" 2 (length entries)
              snapshots <- mapM (\name -> loadKeymapOnce (directory </> name) >>= snapshotOf) entries
              assertBool "UTF-8 filename loaded" (Just "xkb_keymap { utf8 };\0" `elem` snapshots)
              assertBool "raw non-UTF-8 byte filename loaded" (Just "xkb_keymap { raw };\0" `elem` snapshots)
      , testCase "keymap loader rejects overlong encodings, full surrogate range, and invalid leads" $
          assertNoFdLeak $
            withSystemTempDirectory "seki-keymap" $ \directory -> do
              let path = directory </> "utf8.xkb"
                  reject label bytes = BS.writeFile path bytes >> loadKeymapOnce path >>= assertRejected label
                  accept label bytes = BS.writeFile path bytes >> loadKeymapOnce path >>= snapshotOf >>= assertEqual label (Just (bytes <> "\0"))
              reject "overlong 2-byte min" (BS.pack [0xc0, 0x80])
              reject "overlong 2-byte max" (BS.pack [0xc1, 0xbf])
              reject "overlong 3-byte min" (BS.pack [0xe0, 0x80, 0x80])
              reject "overlong 3-byte max" (BS.pack [0xe0, 0x9f, 0xbf])
              reject "overlong 4-byte min" (BS.pack [0xf0, 0x80, 0x80, 0x80])
              reject "overlong 4-byte max" (BS.pack [0xf0, 0x8f, 0xbf, 0xbf])
              reject "above U+10FFFF" (BS.pack [0xf4, 0x90, 0x80, 0x80])
              reject "truncated 3-byte" (BS.pack [65, 0xe3, 0x81])
              accept "boundary below surrogates U+D7FF" (BS.pack [0xed, 0x9f, 0xbf])
              accept "boundary above surrogates U+E000" (BS.pack [0xee, 0x80, 0x80])
              mapM_
                (\cp -> reject ("surrogate " <> show cp) (encodeCodepoint3 cp))
                [0xd800 .. 0xdfff]
      , testCase "keymap loader validates multi-byte UTF-8 sequences split across the 16 KiB buffer boundary" $
          assertNoFdLeak $
            withSystemTempDirectory "seki-keymap" $ \directory -> do
              let path = directory </> "chunk.xkb"
                  chunkSize = 16384
                  suffix = BS.replicate 32 122
                  validSeqs =
                    [ ("2-byte", BS.pack [0xc3, 0xa9])
                    , ("3-byte", BS.pack [0xe3, 0x81, 0x82])
                    , ("4-byte", BS.pack [0xf0, 0x9f, 0x98, 0x80])
                    ]
                  invalidSeqs =
                    [ ("overlong 3-byte", BS.pack [0xe0, 0x80, 0x80])
                    , ("overlong 4-byte", BS.pack [0xf0, 0x80, 0x80, 0x80])
                    , ("surrogate start", BS.pack [0xed, 0xa0, 0x80])
                    , ("surrogate end", BS.pack [0xed, 0xbf, 0xbf])
                    , ("above U+10FFFF", BS.pack [0xf4, 0x90, 0x80, 0x80])
                    , ("bad cont 2-byte", BS.pack [0xc3, 0x20])
                    , ("bad cont 3-byte", BS.pack [0xe3, 0x81, 0x20])
                    , ("bad cont 4-byte", BS.pack [0xf0, 0x9f, 0x98, 0x20])
                    ]
              mapM_
                ( \(label, bytes) ->
                    mapM_
                      ( \before -> do
                          let payload = BS.replicate (chunkSize - before) 97 <> bytes <> suffix
                          BS.writeFile path payload
                          loadKeymapOnce path >>= snapshotOf >>= assertEqual (label <> " split @" <> show before) (Just (payload <> "\0"))
                      )
                      [1 .. BS.length bytes - 1]
                )
                validSeqs
              mapM_
                ( \(label, bytes) ->
                    mapM_
                      ( \before -> do
                          let payload = BS.replicate (chunkSize - before) 97 <> bytes <> suffix
                          BS.writeFile path payload
                          loadKeymapOnce path >>= assertRejected (label <> " split @" <> show before)
                      )
                      [1 .. BS.length bytes - 1]
                )
                invalidSeqs
              BS.writeFile path (BS.replicate (chunkSize - 1) 97 <> BS.singleton 0xc3)
              loadKeymapOnce path >>= assertRejected "truncated 2-byte at exact 16 KiB"
      , defaultQuickCheckTests 200 $
          QuickCheck.testProperty "loadKeymap matches Data.Text.Encoding.decodeUtf8'" (propKeymapMatchesDecodeUtf8 qcDir)
      , defaultQuickCheckTests 100 $
          QuickCheck.testProperty "loadKeymap matches decodeUtf8' across >16 KiB chunk boundaries" (propKeymapChunkBoundaryMatchesDecodeUtf8 qcDir)
      ]

keymapLimit :: Int
keymapLimit = 4 * 1024 * 1024

expectedKeymapResult :: BS.ByteString -> Maybe BS.ByteString
expectedKeymapResult bs
  | BS.null bs || BS.length bs > keymapLimit = Nothing
  | otherwise =
      let (body, expectedSnapshot) =
            if BS.last bs == 0
              then (BS.init bs, bs)
              else (bs, bs <> BS.singleton 0)
       in if BS.elem 0 body
            then Nothing
            else case TextEncoding.decodeUtf8' body of
              Left _ -> Nothing
              Right _ -> Just expectedSnapshot

propKeymapMatchesDecodeUtf8 :: IO FilePath -> Property
propKeymapMatchesDecodeUtf8 getDir =
  forAll genKeymapPayload $ \payload ->
    ioProperty $ do
      dir <- getDir
      let path = dir </> "differential.xkb"
      actual <- assertNoFdLeak $ do
        BS.writeFile path payload
        loadKeymapOnce path >>= snapshotOf
      pure (actual === expectedKeymapResult payload)

propKeymapChunkBoundaryMatchesDecodeUtf8 :: IO FilePath -> Property
propKeymapChunkBoundaryMatchesDecodeUtf8 getDir =
  forAll genChunkBoundaryPayload $ \payload ->
    ioProperty $ do
      dir <- getDir
      let path = dir </> "chunk-differential.xkb"
      actual <- assertNoFdLeak $ do
        BS.writeFile path payload
        loadKeymapOnce path >>= snapshotOf
      pure (actual === expectedKeymapResult payload)

genKeymapPayload :: Gen BS.ByteString
genKeymapPayload =
  frequency
    [ (4, genValidUtf8WithOptionalNul)
    , (4, genCorruptedUtf8)
    , (2, BS.pack <$> listOf arbitrary)
    ]

genValidUtf8Chunk :: Gen BS.ByteString
genValidUtf8Chunk = TextEncoding.encodeUtf8 . Text.pack <$> listOf genNonNulChar

genValidUtf8WithOptionalNul :: Gen BS.ByteString
genValidUtf8WithOptionalNul = do
  body <- genValidUtf8Chunk
  trailingNul <- elements [False, True]
  pure (if trailingNul then body <> BS.singleton 0 else body)

genCorruptedUtf8 :: Gen BS.ByteString
genCorruptedUtf8 = do
  prefix <- genValidUtf8Chunk
  fault <- genUtf8Fault
  suffix <- frequency [(3, genValidUtf8WithOptionalNul), (1, pure BS.empty)]
  pure (prefix <> fault <> suffix)

genChunkBoundaryPayload :: Gen BS.ByteString
genChunkBoundaryPayload = do
  chunkMultiple <- elements [1, 2]
  let boundary = chunkMultiple * 16384
  splitBytes <- chooseInt (1, 3)
  let prefixLen = boundary - splitBytes
  mid <- frequency [(5, genMultiByteValidSeq), (5, genUtf8Fault)]
  suffix <- frequency [(4, genValidUtf8WithOptionalNul), (1, pure BS.empty)]
  fillByte <- elements [65, 97, 32, 10]
  pure (BS.replicate prefixLen fillByte <> mid <> suffix)

genNonNulChar :: Gen Char
genNonNulChar =
  frequency
    [ (4, chr <$> chooseInt (1, 0x7f))
    , (3, chr <$> chooseInt (0x80, 0x7ff))
    , (3, chr <$> oneof [chooseInt (0x800, 0xd7ff), chooseInt (0xe000, 0xffff)])
    , (2, chr <$> chooseInt (0x10000, 0x10ffff))
    , (2, elements (map chr [1, 0x7f, 0x80, 0x7ff, 0x800, 0xd7ff, 0xe000, 0xffff, 0x10000, 0x10ffff]))
    ]

genMultiByteValidSeq :: Gen BS.ByteString
genMultiByteValidSeq =
  TextEncoding.encodeUtf8 . Text.singleton
    <$> oneof
      [ chr <$> chooseInt (0x80, 0x7ff)
      , chr <$> oneof [chooseInt (0x800, 0xd7ff), chooseInt (0xe000, 0xffff)]
      , chr <$> chooseInt (0x10000, 0x10ffff)
      ]

genUtf8Fault :: Gen BS.ByteString
genUtf8Fault =
  oneof
    [ elements
        [ BS.pack [0xc0, 0x80]
        , BS.pack [0xc1, 0xbf]
        , BS.pack [0xe0, 0x80, 0x80]
        , BS.pack [0xe0, 0x9f, 0xbf]
        , BS.pack [0xf0, 0x80, 0x80, 0x80]
        , BS.pack [0xf0, 0x8f, 0xbf, 0xbf]
        , BS.pack [0xf4, 0x90, 0x80, 0x80]
        , BS.pack [0xf5, 0x80, 0x80, 0x80]
        , BS.pack [0x80]
        , BS.pack [0xbf]
        , BS.pack [0xff]
        , BS.pack [0xc3]
        , BS.pack [0xe3, 0x81]
        , BS.pack [0xf0, 0x9f, 0x98]
        , BS.pack [0xc3, 0x20]
        , BS.pack [0xe3, 0x81, 0x20]
        , BS.pack [0xf0, 0x9f, 0x98, 0x20]
        , BS.pack [0x00, 0x41]
        , BS.pack [0x00, 0x00]
        ]
    , encodeCodepoint3 <$> chooseInt (0xd800, 0xdfff)
    ]

encodeCodepoint3 :: Int -> BS.ByteString
encodeCodepoint3 cp =
  BS.pack
    [ fromIntegral (0xe0 .|. (cp `shiftR` 12)) :: Word8
    , fromIntegral (0x80 .|. ((cp `shiftR` 6) .&. 0x3f)) :: Word8
    , fromIntegral (0x80 .|. (cp .&. 0x3f)) :: Word8
    ]

loadKeymapOnce :: FilePath -> IO (Maybe OwnedFd)
loadKeymapOnce path = timeout 3000000 (loadKeymap path) >>= maybe (assertFailure "keymap load hung") pure

keymapSnapshots :: IO Int
keymapSnapshots = do
  entries <- listDirectory "/proc/self/fd"
  targets <- mapM (\entry -> either (const "") id <$> try @IOException (getSymbolicLinkTarget ("/proc/self/fd" </> entry))) entries
  pure (length (filter ("/memfd:seki-keymap" `isPrefixOf`) targets))

snapshotOf :: Maybe OwnedFd -> IO (Maybe BS.ByteString)
snapshotOf = traverse $ \fd -> do
  let readExactly raw remaining
        | remaining <= 0 = pure []
        | otherwise = fdRead raw (fromIntegral remaining) >>= \chunk -> (chunk :) <$> readExactly raw (remaining - BS.length chunk)
  bytes <- withOwnedFd fd (\raw -> getFdStatus raw >>= fmap BS.concat . readExactly raw . fromIntegral . fileSize)
  _ <- closeOwnedFd fd
  either (assertFailure . show) pure bytes

assertRejected :: String -> Maybe OwnedFd -> IO ()
assertRejected label = \case
  Nothing -> pure ()
  Just fd -> closeOwnedFd fd >> assertFailure (label <> " was accepted")
