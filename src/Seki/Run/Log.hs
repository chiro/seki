-- | Write to the session log, which is this process's stderr.
module Seki.Run.Log (writeLogLine) where

import Data.ByteString qualified as ByteString
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import System.IO (stderr)

{- | Write one line as a single UTF-8 write, so lines from different threads
do not mix. @hPutStrLn@ would write each character separately.
-}
writeLogLine :: String -> IO ()
writeLogLine message = ByteString.hPut stderr (encodeUtf8 (Text.pack (message <> "\n")))
