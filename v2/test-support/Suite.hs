{- |
Module      : Suite
Description : Entry point shared by the test suites

'suiteMain' runs a suite like Tasty's 'Test.Tasty.defaultMain', with two differences.

It fails if the tree and the test pattern leave no test to run, which Tasty alone reports as success.
'suiteIngredients' are Tasty's default ingredients behind this check.

It runs one test at a time, whatever @-j@ says, so the program keeps a single capability.
With several capabilities, GHC 9.10.3 can fail to wake a thread that waits for a thunk under evaluation in another thread, and the suite then hangs (GHC issue 26324).
The web suite also redirects standard error for some of its tests, which would mix the output of tests that run at the same time.
-}
module Suite (suiteMain, suiteIngredients) where

import System.IO (hPutStrLn, stderr)
import Test.Tasty (TestTree, defaultIngredients, defaultMainWithIngredients, localOption)
import Test.Tasty.Ingredients.Basic (testsNames)
import Test.Tasty.Runners (Ingredient (..), NumThreads (..))

suiteMain :: TestTree -> IO ()
suiteMain = defaultMainWithIngredients suiteIngredients . localOption (NumThreads 1)

suiteIngredients :: [Ingredient]
suiteIngredients = requireSelection : defaultIngredients

-- | Fail an empty selection, and leave every other one to the ingredients after this one.
requireSelection :: Ingredient
requireSelection = TestManager [] $ \options tree ->
    if null (testsNames options tree)
        then Just $ False <$ hPutStrLn stderr "No test is selected."
        else Nothing
