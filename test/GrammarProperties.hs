-- One directly linked test group; generated clients use the external runtime.
module GrammarProperties (checkGrammarProperties) where

import Control.Monad (unless)
import GrammarPropertyRunner (runProperties, runRejectionMatrix)
import GrammarPropertySyntax (Policy(CoreOnly))
import System.Directory (getTemporaryDirectory)
import System.FilePath ((</>))
import System.IO.Temp (createTempDirectory)

checkGrammarProperties :: IO ()
checkGrammarProperties = do
    temporary <- getTemporaryDirectory
    root <- createTempDirectory temporary "cost-grammar-properties-"
    putStrLn ("Grammar properties and logs: " ++ root)
    first <- runProperties (root </> "seed-20261210") CoreOnly 20261210 6 2 4
    second <- runProperties (root </> "seed-17") CoreOnly 17 6 1 4
    unless (first && second) (fail ("grammar core replays failed; artifacts: " ++ root))
    runRejectionMatrix (root </> "rejections")
        "polymorphic or constrained local value bindings are unsupported" 29
