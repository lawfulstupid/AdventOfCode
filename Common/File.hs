module AdventOfCode.Common.File where

import System.IO
import System.IO.Unsafe (unsafePerformIO)
import Data.String

getInput :: String -> [String]
getInput path = unsafePerformIO (lines <$> readFile path)

-- readFile :: String -> IO String
-- readFile path = do
--   handle <- openFile path ReadMode
--   content <- hGetContents handle
--   return content
