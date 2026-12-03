{-# LANGUAGE LambdaCase #-}

{- | Optional per-output transparent @river_shell_surface_v1@ backdrops and
seat default-cursor restoration.

When river advertises @wl_compositor@, @wp_viewporter@, and
@wp_single_pixel_buffer_manager_v1@, seki creates one transparent shell surface
per output at the bottom of the render list covering its non-exclusive area so
clicks on empty workspace space emit @river_seat_v1.shell_surface_interaction@.
When @wp_cursor_shape_manager_v1@ is also present, binding each seat's
@wl_seat@ lets seki restore the default cursor shape on @wl_pointer.enter@ so a
window's cursor does not stick when the pointer moves onto empty space.
-}
module Seki.Run.Backdrop (
  BackdropGlobals (..),
  RiverOutputBackdrop (..),
  SeatCursor,
  bindBackdropGlobals,
  createOutputBackdrop,
  destroyOutputBackdrop,
  bindSeatCursor,
  destroySeatCursor,
)
where

import Control.Monad (when)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Bits ((.&.))
import Data.Foldable (for_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Word (Word32)
import Seki.Protocol.CursorShapeV1 qualified as CursorShape
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Protocol.SinglePixelBufferV1 qualified as SinglePixel
import Seki.Protocol.Viewporter qualified as Viewporter
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Wire.Binding (requestSince)
import Seki.Wire.Connection (
  Connection,
  ConnectionError,
  eventRoute,
  submitInheritedObjectRequest,
  submitInheritedObjectRequestWithRoute,
  submitNewObjectRequest,
  submitNewObjectRequestWithRoute,
  submitRequest,
 )
import Seki.Wire.Connection.ObjectTable (Object, objectId, objectVersion)
import Seki.Wire.Connection.Registry (
  Global,
  GlobalCatalog,
  bindGlobal,
  bindGlobalWithRoute,
  globalNameFromWord,
  selectGlobal,
  selectGlobals,
 )

-- | Bound globals and the single shared transparent buffer used by output backdrops.
data BackdropGlobals = BackdropGlobals
  { backdropCompositor :: Object Wayland.WlCompositor
  , backdropViewporter :: Object Viewporter.WpViewporter
  , backdropSinglePixelManager :: Object SinglePixel.WpSinglePixelBufferManagerV1
  , backdropTransparentBuffer :: Object Wayland.WlBuffer
  , backdropCursorShapeManager :: Maybe (Object CursorShape.WpCursorShapeManagerV1)
  }
  deriving (Eq, Show)

-- | One output's transparent @river_shell_surface_v1@ backdrop objects.
data RiverOutputBackdrop = RiverOutputBackdrop
  { backdropSurface :: Object Wayland.WlSurface
  , backdropShellSurface :: Object River.RiverShellSurfaceV1
  , backdropNode :: Object River.RiverNodeV1
  , backdropViewport :: Object Viewporter.WpViewport
  , backdropBuffer :: Object Wayland.WlBuffer
  }
  deriving (Eq, Show)

data SeatCursorState = SeatCursorState
  { seatCursorSeat :: Object Wayland.WlSeat
  , seatCursorPointer :: Maybe (Object Wayland.WlPointer)
  , seatCursorShapeDevice :: Maybe (Object CursorShape.WpCursorShapeDeviceV1)
  , seatCursorDestroyed :: Bool
  }

-- | Live @wl_seat@ / @wl_pointer@ / @wp_cursor_shape_device_v1@ state for one seat.
newtype SeatCursor = SeatCursor (IORef SeatCursorState)

{- | Bind the optional globals needed for output backdrops when all three
(@wl_compositor@, @wp_viewporter@, @wp_single_pixel_buffer_manager_v1@) are
uniquely advertised. Returns @Right Nothing@ when any of them is absent.
-}
bindBackdropGlobals ::
  Connection ->
  Object Wayland.WlRegistry ->
  GlobalCatalog ->
  IO (Either ConnectionError (Maybe BackdropGlobals))
bindBackdropGlobals connection registry catalog =
  case (uniqueGlobal Wayland.wlCompositorInterface 4, uniqueGlobal Viewporter.wpViewporterInterface 1, uniqueGlobal SinglePixel.wpSinglePixelBufferManagerV1Interface 1) of
    (Just compositorGlobal, Just viewporterGlobal, Just singlePixelGlobal) ->
      runExceptT $ do
        compositor <- ExceptT (bindGlobal connection registry compositorGlobal)
        viewporter <- ExceptT (bindGlobal connection registry viewporterGlobal)
        singlePixel <- ExceptT (bindGlobal connection registry singlePixelGlobal)
        buffer <- ExceptT (createTransparentBuffer connection singlePixel)
        cursorShape <- ExceptT (bindOptionalCursorShape connection registry catalog)
        pure (Just (BackdropGlobals compositor viewporter singlePixel buffer cursorShape))
    _ -> pure (Right Nothing)
 where
  uniqueGlobal iface maxVer = case selectGlobals iface maxVer catalog of
    Right [global] -> Just global
    _ -> Nothing

bindOptionalCursorShape ::
  Connection ->
  Object Wayland.WlRegistry ->
  GlobalCatalog ->
  IO (Either ConnectionError (Maybe (Object CursorShape.WpCursorShapeManagerV1)))
bindOptionalCursorShape connection registry catalog =
  case selectGlobals CursorShape.wpCursorShapeManagerV1Interface 1 catalog of
    Right [global] -> fmap Just <$> bindGlobal connection registry global
    _ -> pure (Right Nothing)

createTransparentBuffer ::
  Connection ->
  Object SinglePixel.WpSinglePixelBufferManagerV1 ->
  IO (Either ConnectionError (Object Wayland.WlBuffer))
createTransparentBuffer connection singlePixel =
  submitNewObjectRequestWithRoute
    connection
    SinglePixel.wpSinglePixelBufferManagerV1Interface
    singlePixel
    Wayland.wlBufferInterface
    1
    (\buffer -> SinglePixel.encodeWpSinglePixelBufferManagerV1CreateU32RgbaBuffer (objectId buffer) 0 0 0 0)
    (eventRoute Wayland.decodeWlBufferEvent (\_ _ -> pure ()))

-- | Create an initially unmapped backdrop surface, shell surface, node, and viewport.
createOutputBackdrop ::
  Connection ->
  BackdropGlobals ->
  Object River.RiverWindowManagerV1 ->
  IO (Either ConnectionError RiverOutputBackdrop)
createOutputBackdrop connection globals manager =
  runExceptT $ do
    surface <-
      ExceptT $
        submitInheritedObjectRequestWithRoute
          connection
          Wayland.wlCompositorInterface
          (backdropCompositor globals)
          Wayland.wlSurfaceInterface
          (Wayland.encodeWlCompositorCreateSurface . objectId)
          (eventRoute Wayland.decodeWlSurfaceEvent (\_ _ -> pure ()))
    shellSurface <-
      ExceptT $
        submitInheritedObjectRequest
          connection
          River.riverWindowManagerV1Interface
          manager
          River.riverShellSurfaceV1Interface
          (\shell -> River.encodeRiverWindowManagerV1GetShellSurface (objectId shell) (objectId surface))
    node <-
      ExceptT $
        submitInheritedObjectRequest
          connection
          River.riverShellSurfaceV1Interface
          shellSurface
          River.riverNodeV1Interface
          (River.encodeRiverShellSurfaceV1GetNode . objectId)
    viewport <-
      ExceptT $
        submitInheritedObjectRequest
          connection
          Viewporter.wpViewporterInterface
          (backdropViewporter globals)
          Viewporter.wpViewportInterface
          (\vp -> Viewporter.encodeWpViewporterGetViewport (objectId vp) (objectId surface))
    pure (RiverOutputBackdrop surface shellSurface node viewport (backdropTransparentBuffer globals))

-- | Destroy a backdrop's viewport, node, shell surface, and base surface in dependency order.
destroyOutputBackdrop :: Connection -> RiverOutputBackdrop -> IO (Either ConnectionError ())
destroyOutputBackdrop connection backdrop =
  runExceptT $ do
    ExceptT (submitRequest connection Viewporter.wpViewportInterface (backdropViewport backdrop) Viewporter.encodeWpViewportDestroy)
    ExceptT (submitRequest connection River.riverNodeV1Interface (backdropNode backdrop) River.encodeRiverNodeV1Destroy)
    ExceptT (submitRequest connection River.riverShellSurfaceV1Interface (backdropShellSurface backdrop) River.encodeRiverShellSurfaceV1Destroy)
    ExceptT (submitRequest connection Wayland.wlSurfaceInterface (backdropSurface backdrop) Wayland.encodeWlSurfaceDestroy)

{- | Bind the seat's @wl_seat@ global and restore the default cursor shape on
@wl_pointer.enter@ whenever the seat has a pointer capability.
-}
bindSeatCursor ::
  Connection ->
  Object Wayland.WlRegistry ->
  GlobalCatalog ->
  Object CursorShape.WpCursorShapeManagerV1 ->
  Word32 ->
  (ConnectionError -> IO ()) ->
  IO (Either ConnectionError (Maybe SeatCursor))
bindSeatCursor connection registry catalog cursorShapeManager wlSeatName onError =
  case selectGlobal Wayland.wlSeatInterface 5 (globalNameFromWord wlSeatName) catalog of
    Left _ -> pure (Right Nothing)
    Right seatGlobal -> bindSeat seatGlobal
 where
  bindSeat :: Global Wayland.WlSeat -> IO (Either ConnectionError (Maybe SeatCursor))
  bindSeat seatGlobal = do
    stateRef <- newIORef Nothing
    bound <-
      bindGlobalWithRoute
        connection
        registry
        seatGlobal
        ( eventRoute
            Wayland.decodeWlSeatEvent
            ( \wlSeat -> \case
                Wayland.WlSeatCapabilities caps ->
                  readIORef stateRef >>= mapM_ (handleCapabilities wlSeat caps)
                _ -> pure ()
            )
        )
    case bound of
      Left err -> pure (Left err)
      Right wlSeat -> do
        cursorRef <- newIORef (SeatCursorState wlSeat Nothing Nothing False)
        atomicModifyIORef' stateRef (const (Just cursorRef, ()))
        pure (Right (Just (SeatCursor cursorRef)))
  handleCapabilities wlSeat caps cursorRef = do
    state <- readIORef cursorRef
    let hasPointer =
          Wayland.wlSeatCapabilityFlagsValue caps
            .&. Wayland.wlSeatCapabilityFlagsValue Wayland.WlSeatCapabilityFlagsPointer
            /= 0
    if seatCursorDestroyed state
      then pure ()
      else case (hasPointer, seatCursorPointer state) of
        (True, Nothing) -> attachPointer wlSeat cursorRef
        (False, Just _) -> detachPointer cursorRef
        _ -> pure ()
  attachPointer wlSeat cursorRef =
    runExceptT
      ( do
          pointer <-
            ExceptT $
              submitInheritedObjectRequestWithRoute
                connection
                Wayland.wlSeatInterface
                wlSeat
                Wayland.wlPointerInterface
                (Wayland.encodeWlSeatGetPointer . objectId)
                ( eventRoute
                    Wayland.decodeWlPointerEvent
                    ( \_ -> \case
                        Wayland.WlPointerEnter serial _ _ _ -> resetCursor serial cursorRef
                        _ -> pure ()
                    )
                )
          device <-
            ExceptT $
              submitNewObjectRequest
                connection
                CursorShape.wpCursorShapeManagerV1Interface
                cursorShapeManager
                CursorShape.wpCursorShapeDeviceV1Interface
                (objectVersion cursorShapeManager)
                (\dev -> CursorShape.encodeWpCursorShapeManagerV1GetPointer (objectId dev) (objectId pointer))
          pure (pointer, device)
      )
      >>= either
        onError
        (\(pointer, device) -> atomicModifyIORef' cursorRef (\st -> (st{seatCursorPointer = Just pointer, seatCursorShapeDevice = Just device}, ())))
  detachPointer cursorRef = do
    (mDevice, mPointer) <-
      atomicModifyIORef' cursorRef $ \st ->
        (st{seatCursorPointer = Nothing, seatCursorShapeDevice = Nothing}, (seatCursorShapeDevice st, seatCursorPointer st))
    releasePointerObjects connection mDevice mPointer >>= either onError pure
  resetCursor serial cursorRef = do
    state <- readIORef cursorRef
    case (seatCursorDestroyed state, seatCursorShapeDevice state) of
      (False, Just device) ->
        submitRequest
          connection
          CursorShape.wpCursorShapeDeviceV1Interface
          device
          (CursorShape.encodeWpCursorShapeDeviceV1SetShape serial CursorShape.WpCursorShapeDeviceV1ShapeEnumDefault)
          >>= either onError pure
      _ -> pure ()

-- | Release the seat's cursor-shape device, pointer, and @wl_seat@ objects.
destroySeatCursor :: Connection -> SeatCursor -> IO (Either ConnectionError ())
destroySeatCursor connection (SeatCursor cursorRef) = do
  state <-
    atomicModifyIORef' cursorRef $ \st ->
      (st{seatCursorPointer = Nothing, seatCursorShapeDevice = Nothing, seatCursorDestroyed = True}, st)
  if seatCursorDestroyed state
    then pure (Right ())
    else runExceptT $ do
      ExceptT (releasePointerObjects connection (seatCursorShapeDevice state) (seatCursorPointer state))
      let wlSeat = seatCursorSeat state
      when (objectVersion wlSeat >= requestSince Wayland.encodeWlSeatRelease) $
        ExceptT (submitRequest connection Wayland.wlSeatInterface wlSeat Wayland.encodeWlSeatRelease)

releasePointerObjects ::
  Connection ->
  Maybe (Object CursorShape.WpCursorShapeDeviceV1) ->
  Maybe (Object Wayland.WlPointer) ->
  IO (Either ConnectionError ())
releasePointerObjects connection mDevice mPointer =
  runExceptT $ do
    for_ mDevice $ \device ->
      ExceptT (submitRequest connection CursorShape.wpCursorShapeDeviceV1Interface device CursorShape.encodeWpCursorShapeDeviceV1Destroy)
    for_ mPointer $ \pointer ->
      when (objectVersion pointer >= requestSince Wayland.encodeWlPointerRelease) $
        ExceptT (submitRequest connection Wayland.wlPointerInterface pointer Wayland.encodeWlPointerRelease)
