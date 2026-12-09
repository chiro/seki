{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -optc=-D_GNU_SOURCE #-}

module Seki.Run.Keymap (KeymapLoads, newKeymapLoads, loadKeymap, startKeymapLoad, forkKeymapLoad, drainKeymaps, closeKeymapLoads) where

import Control.Concurrent (forkFinally)
import Control.Concurrent.MVar
import Control.Exception (IOException, bracket, mask, onException, try)
import Control.Monad (void)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe)
import Data.Text.Encoding qualified as TextEncoding
import Data.Word (Word8)
import Foreign.C.Error (throwErrnoIfMinus1, throwErrnoIfMinus1Retry)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import GHC.Foreign qualified as Foreign
import GHC.IO.Encoding (getFileSystemEncoding)
import Seki.Wire.Transport (OwnedFd, adoptFd, closeOwnedFd)
import System.IO (SeekMode (AbsoluteSeek))
import System.Posix.Files (fileSize, getFdStatus, isRegularFile)
import System.Posix.IO (closeFd)
import System.Posix.IO.ByteString qualified as PosixBS
import System.Posix.Types (CMode (..), CSsize (..), Fd (..))

-- Safe, so a file system that blocks open or read stalls only the loading thread.
foreign import capi safe "fcntl.h open"
  cOpen :: CString -> CInt -> CMode -> IO CInt

foreign import capi safe "unistd.h read"
  cRead :: CInt -> Ptr Word8 -> CSize -> IO CSsize

foreign import capi unsafe "fcntl.h value O_RDONLY"
  cORdonly :: CInt

foreign import capi unsafe "fcntl.h value O_CLOEXEC"
  cOCloexec :: CInt

foreign import capi unsafe "fcntl.h value O_NONBLOCK"
  cONonblock :: CInt

foreign import capi unsafe "fcntl.h value O_NOCTTY"
  cONoctty :: CInt

foreign import capi unsafe "sys/mman.h memfd_create"
  cMemfdCreate :: CString -> CUInt -> IO CInt

foreign import capi unsafe "sys/mman.h value MFD_CLOEXEC"
  cMfdCloexec :: CUInt

foreign import capi unsafe "sys/mman.h value MFD_ALLOW_SEALING"
  cMfdAllowSealing :: CUInt

foreign import capi unsafe "fcntl.h fcntl"
  cFcntlInt :: CInt -> CInt -> CInt -> IO CInt

foreign import capi unsafe "fcntl.h value F_ADD_SEALS"
  cFAddSeals :: CInt

foreign import capi unsafe "fcntl.h value F_SEAL_WRITE"
  cFSealWrite :: CInt

foreign import capi unsafe "fcntl.h value F_SEAL_SHRINK"
  cFSealShrink :: CInt

foreign import capi unsafe "fcntl.h value F_SEAL_GROW"
  cFSealGrow :: CInt

foreign import capi unsafe "fcntl.h value F_SEAL_SEAL"
  cFSealSeal :: CInt

keymapLimit :: Int
keymapLimit = 4 * 1024 * 1024

keymapChunkSize :: Int
keymapChunkSize = 16384

newtype KeymapLoads token = KeymapLoads (MVar (Maybe [(token, Maybe OwnedFd)]))

newKeymapLoads :: IO (KeymapLoads token)
newKeymapLoads = KeymapLoads <$> newMVar (Just [])

{- | Load, validate, and snapshot a NUL-terminated UTF-8 regular file of at most
4 MiB into a sealed CLOEXEC memfd.
-}
loadKeymap :: FilePath -> IO (Maybe OwnedFd)
loadKeymap path =
  either (const Nothing) id <$> try @IOException (loadKeymapIO path)

loadKeymapIO :: FilePath -> IO (Maybe OwnedFd)
loadKeymapIO path = do
  validated <- bracket openSource closeFd readAndValidate
  traverse createSealedSnapshot validated
 where
  openSource = do
    encoding <- getFileSystemEncoding
    Foreign.withCString encoding path $ \cPath ->
      Fd <$> throwErrnoIfMinus1 "open" (cOpen cPath (cORdonly .|. cOCloexec .|. cONonblock .|. cONoctty) 0)

  readAndValidate source = do
    status <- getFdStatus source
    let size = fileSize status
    if isRegularFile status && size > 0 && size <= fromIntegral keymapLimit
      then fmap (>>= validateKeymap) (readBounded source)
      else pure Nothing

readBounded :: Fd -> IO (Maybe ByteString)
readBounded (Fd rawFd) =
  allocaBytes keymapChunkSize $ \buf -> go buf 0 []
 where
  go buf !total acc = do
    let want = min keymapChunkSize (keymapLimit - total + 1)
    n <- fromIntegral <$> throwErrnoIfMinus1Retry "read" (cRead rawFd buf (fromIntegral want))
    if n == 0
      then pure (if total == 0 then Nothing else Just (BS.concat (reverse acc)))
      else
        let nextTotal = total + n
         in if nextTotal > keymapLimit
              then pure Nothing
              else do
                chunk <- BS.packCStringLen (castPtr buf, n)
                go buf nextTotal (chunk : acc)

validateKeymap :: ByteString -> Maybe ByteString
validateKeymap raw
  | BS.null raw || BS.length raw > keymapLimit = Nothing
  | otherwise =
      let (body, snapshotBytes) =
            if BS.last raw == 0
              then (BS.init raw, raw)
              else (raw, raw <> BS.singleton 0)
       in if BS.elem 0 body
            then Nothing
            else case TextEncoding.decodeUtf8' body of
              Left _ -> Nothing
              Right _ -> Just snapshotBytes

createSealedSnapshot :: ByteString -> IO OwnedFd
createSealedSnapshot snapshotBytes =
  mask $ \restore -> do
    rawFd <-
      withCString "seki-keymap" $ \name ->
        throwErrnoIfMinus1 "memfd_create" (cMemfdCreate name (cMfdCloexec .|. cMfdAllowSealing))
    owned <- adoptFd (Fd rawFd)
    restore
      ( do
          let fd = Fd rawFd
              seals = cFSealWrite .|. cFSealShrink .|. cFSealGrow .|. cFSealSeal
          writeAllFd fd snapshotBytes
          _ <- throwErrnoIfMinus1 "fcntl(F_ADD_SEALS)" (cFcntlInt rawFd cFAddSeals seals)
          void (PosixBS.fdSeek fd AbsoluteSeek 0)
      )
      `onException` void (closeOwnedFd owned)
    pure owned

writeAllFd :: Fd -> ByteString -> IO ()
writeAllFd fd bytes =
  BS.useAsCStringLen bytes $ \(ptr, len) ->
    go (castPtr ptr) len
 where
  go !p !remaining
    | remaining <= 0 = pure ()
    | otherwise = do
        written <- fromIntegral <$> PosixBS.fdWriteBuf fd p (fromIntegral remaining)
        if written <= 0
          then ioError (userError "short write to keymap memfd")
          else go (p `plusPtr` written) (remaining - written)

startKeymapLoad :: KeymapLoads token -> IO () -> token -> FilePath -> IO ()
startKeymapLoad loads wake token path = void (forkKeymapLoad loads wake token path)

forkKeymapLoad :: KeymapLoads token -> IO () -> token -> FilePath -> IO (MVar ())
forkKeymapLoad (KeymapLoads results) wake token path = do
  done <- newEmptyMVar
  void $
    forkFinally
      ( do
          loaded <- either (const Nothing) id <$> try @IOException (loadKeymap path)
          kept <- modifyMVar results $ \case
            Just pending -> pure (Just (pending <> [(token, loaded)]), True)
            Nothing -> pure (Nothing, False)
          if kept then wake else mapM_ (void . closeOwnedFd) loaded
      )
      (\_ -> putMVar done ())
  pure done

drainKeymaps :: KeymapLoads token -> IO [(token, Maybe OwnedFd)]
drainKeymaps (KeymapLoads results) = modifyMVar results (pure . maybe (Nothing, []) (\pending -> (Just [], pending)))

closeKeymapLoads :: KeymapLoads token -> IO ()
closeKeymapLoads (KeymapLoads results) = do
  pending <- modifyMVar results (\current -> pure (Nothing, fromMaybe [] current))
  mapM_ (mapM_ (void . closeOwnedFd) . snd) pending
