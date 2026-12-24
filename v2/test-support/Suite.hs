{- |
Module      : Suite
Description : Entry point shared by the test suites

'suiteMain' runs a suite like Tasty's 'Test.Tasty.defaultMain', but fails if the tree and the test pattern leave no test to run.
Tasty alone reports success in that case.
'suiteIngredients' are Tasty's default ingredients behind this check.
-}
module Suite (suiteMain, suiteIngredients) where

import System.IO (hPutStrLn, stderr)
import Test.Tasty (TestTree, defaultIngredients, defaultMainWithIngredients)
import Test.Tasty.Ingredients.Basic (testsNames)
import Test.Tasty.Runners (Ingredient (..))

suiteMain :: TestTree -> IO ()
suiteMain = defaultMainWithIngredients suiteIngredients

suiteIngredients :: [Ingredient]
suiteIngredients = requireSelection : defaultIngredients

-- | Fail an empty selection, and leave every other one to the ingredients after this one.
requireSelection :: Ingredient
requireSelection = TestManager [] $ \options tree ->
    if null (testsNames options tree)
        then Just $ False <$ hPutStrLn stderr "No test is selected."
        else Nothing
