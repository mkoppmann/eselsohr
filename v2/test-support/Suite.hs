{- |
Module      : Suite
Description : Entry point shared by the test suites

'suiteMain' runs a suite like Tasty's 'Test.Tasty.defaultMain', but fails if the tree and the test pattern leave no test to run, which Tasty alone reports as success.
'suiteIngredients' are Tasty's default ingredients behind this check.

'suiteMain' also fails each test that takes longer than 30 seconds, because one that hangs would otherwise block CI until the limit of the job.
A suite can set another limit for its own tests, and @--timeout@ replaces this one for a single run.
No limit ends a foreign call or a computation that never allocates memory.
-}
module Suite (suiteMain, suiteIngredients) where

import System.IO (hPutStrLn, stderr)
import Test.Tasty (TestTree, Timeout (..), adjustOption, defaultIngredients, defaultMainWithIngredients, mkTimeout)
import Test.Tasty.Ingredients.Basic (testsNames)
import Test.Tasty.Runners (Ingredient (..))

suiteMain :: TestTree -> IO ()
suiteMain = defaultMainWithIngredients suiteIngredients . adjustOption limited
  where
    limited = \case
        NoTimeout -> mkTimeout 30000000
        chosen -> chosen

suiteIngredients :: [Ingredient]
suiteIngredients = requireSelection : defaultIngredients

-- | Fail an empty selection, and leave every other one to the ingredients after this one.
requireSelection :: Ingredient
requireSelection = TestManager [] $ \options tree ->
    if null (testsNames options tree)
        then Just $ False <$ hPutStrLn stderr "No test is selected."
        else Nothing
