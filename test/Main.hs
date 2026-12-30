module Main (main) where

import Seki.Fixture.LayerSurfaceTest qualified as LayerSurfaceFixtureTest
import Seki.Fixture.ProbeTest qualified as ProbeFixtureTest
import Seki.Integration.HarnessTest qualified as HarnessTest
import Seki.Integration.SnapshotTest qualified as SnapshotTest
import Seki.Internal.Core.ActionTest qualified as ActionTest
import Seki.Internal.Core.EventTest qualified as CoreEventTest
import Seki.Internal.Core.GeometryTest qualified as GeometryTest
import Seki.Internal.Core.LayoutTest qualified as LayoutTest
import Seki.Internal.Core.ManageHookTest qualified as ManageHookTest
import Seki.Internal.Core.PointerOpTest qualified as PointerOpTest
import Seki.Internal.Core.RestoreTest qualified as RestoreTest
import Seki.Internal.Core.SceneTest qualified as SceneTest
import Seki.Internal.Core.ScratchpadTest qualified as ScratchpadTest
import Seki.Internal.Core.StackSetTest qualified as StackSetTest
import Seki.Internal.Core.StateTest qualified as StateTest
import Seki.Internal.InputTest qualified as InputTest
import Seki.Internal.Layout.FullTest qualified as FullLayoutTest
import Seki.Internal.Layout.TallTest qualified as TallTest
import Seki.Run.BackdropTest qualified as BackdropTest
import Seki.Run.BuildSessionTest qualified as BuildSessionTest
import Seki.Run.ConfigTest qualified as ConfigTest
import Seki.Run.ExternalTest qualified as ExternalTest
import Seki.Run.IPCBoundaryTest qualified as IPCBoundaryTest
import Seki.Run.IPCClientTest qualified as IPCClientTest
import Seki.Run.IPCTest qualified as IPCTest
import Seki.Run.InputSessionTest qualified as InputSessionTest
import Seki.Run.InputTest qualified as RuntimeInputTest
import Seki.Run.InventoryTest qualified as InventoryTest
import Seki.Run.LatencyPureTest qualified as LatencyPureTest
import Seki.Run.LatencyTest qualified as LatencyTest
import Seki.Run.LatencyWorkloadTest qualified as LatencyWorkloadTest
import Seki.Run.LibinputTest qualified as LibinputTest
import Seki.Run.LogTest qualified as LogTest
import Seki.Run.ManageWakeTest qualified as ManageWakeTest
import Seki.Run.PhaseTest qualified as PhaseTest
import Seki.Run.PolicyTest qualified as PolicyTest
import Seki.Run.ReconcileTest qualified as ReconcileTest
import Seki.Run.ReconcileTraceTest qualified as ReconcileTraceTest
import Seki.Run.RestartTest qualified as RestartTest
import Seki.Run.RiverTest qualified as RiverTest
import Seki.Run.RuntimeTest qualified as RuntimeTest
import Seki.Run.SequenceTest qualified as SequenceTest
import Seki.Run.SessionsTest qualified as SessionsTest
import Seki.Run.StartupTest qualified as StartupTest
import Seki.Scanner.GenerateTest qualified as GeneratorTest
import Seki.Scanner.ParseTest qualified as ScannerTest
import Seki.Scanner.ProtocolBindingsTest qualified as ProtocolBindingsTest
import Seki.TestSupport (newProcessLock, orderedTestGroup)
import Seki.Wire.ArgumentsTest qualified as ArgumentsTest
import Seki.Wire.CodecTest qualified as CodecTest
import Seki.Wire.Connection.BufferTest qualified as BufferTest
import Seki.Wire.Connection.DispatchTest qualified as DispatchTest
import Seki.Wire.Connection.EventTest qualified as EventTest
import Seki.Wire.Connection.ObjectTableTest qualified as ObjectTableTest
import Seki.Wire.Connection.RegistryTest qualified as RegistryTest
import Seki.Wire.Connection.RequestTest qualified as RequestTest
import Seki.Wire.ConnectionTest qualified as ConnectionTest
import Seki.Wire.Transport.DriverTest qualified as DriverTest
import Seki.Wire.TransportTest qualified as TransportTest
import Test.Tasty (DependencyType (AllFinish), defaultMain, testGroup, withResource)

main :: IO ()
main =
  defaultMain $
    withResource newProcessLock (const (pure ())) $ \processLock ->
      orderedTestGroup
        "seki"
        AllFinish
        [ testGroup
            "unit"
            [ BuildSessionTest.tests processLock
            , HarnessTest.tests processLock
            , SessionsTest.tests processLock
            , IPCBoundaryTest.tests processLock
            , TransportTest.tests processLock
            , ConfigTest.tests processLock
            , LogTest.tests processLock
            , PolicyTest.tests processLock
            , RestartTest.tests processLock
            , ScratchpadTest.tests
            , InputTest.tests
            , IPCTest.tests
            , IPCClientTest.tests
            , BackdropTest.tests
            , ExternalTest.tests
            , LatencyPureTest.tests
            , LatencyWorkloadTest.tests
            , SnapshotTest.tests
            , LatencyTest.tests
            , ReconcileTest.tests
            , ReconcileTraceTest.tests
            , SceneTest.tests
            , GeometryTest.tests
            , StackSetTest.tests
            , StateTest.tests
            , LayoutTest.tests
            , ManageHookTest.tests
            , PointerOpTest.tests
            , FullLayoutTest.tests
            , TallTest.tests
            , ActionTest.tests
            , CoreEventTest.tests
            , RestoreTest.tests
            , CodecTest.tests
            , ArgumentsTest.tests
            , DriverTest.tests
            , BufferTest.tests
            , ObjectTableTest.tests
            , RequestTest.tests
            , EventTest.tests
            , ConnectionTest.tests
            , DispatchTest.tests
            , RegistryTest.tests
            , StartupTest.tests
            , RiverTest.tests
            , ManageWakeTest.tests
            , RuntimeTest.tests
            , SequenceTest.tests
            , PhaseTest.tests
            , RuntimeInputTest.tests
            , InputSessionTest.tests
            , LibinputTest.tests
            , InventoryTest.tests
            , ScannerTest.tests
            , GeneratorTest.tests
            , ProtocolBindingsTest.tests
            , LayerSurfaceFixtureTest.tests
            , ProbeFixtureTest.tests
            ]
        , orderedTestGroup
            "descriptor leak checks"
            AllFinish
            [ TransportTest.fdLeakTests
            , RuntimeInputTest.fdLeakTests
            , IPCBoundaryTest.fdLeakTests processLock
            ]
        ]
