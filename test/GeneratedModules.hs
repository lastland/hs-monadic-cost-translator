-- This exact test-owned module is the only dynamic Haskell source writer.
module GeneratedModules (writeModule) where

import Control.Monad (unless)
import Data.Char (isAlphaNum, isUpper)
import System.FilePath ((</>), (<.>))

writeModule :: FilePath -> String -> String -> IO FilePath
writeModule root leaf contents = do
    unless (case leaf of { first:rest -> isUpper first && all isAlphaNum rest; [] -> False }) $
        fail ("invalid generated module filename: " ++ show leaf)
    writeFile (root </> leaf <.> "hs") contents
    pure (root </> leaf <.> "hs")
