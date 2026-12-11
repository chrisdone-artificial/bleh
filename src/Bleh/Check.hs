-- | The checks an implementation must pass before it is stored: in each
-- of the definition's languages, a type check of it and its
-- dependencies, then its property checks (if it has any).
module Bleh.Check
  ( checkImplementation
  ) where

import Bleh.Block
import Bleh.Deno
import Bleh.Exec
import Bleh.Ghc
import Bleh.Graph
import Bleh.Store
import qualified Data.Text as T
import GHC.Clock (getMonotonicTime)
import Text.Printf (printf)

-- | A 'Checker' that type checks and property checks the candidate in
-- every one of its languages. It stops at the first failure. Each step's
-- heading says how long it took.
checkImplementation :: Config -> Checker
checkImplementation cfg defs d = go [] (concatMap steps (defLangs d))
  where
    sel = Only (defUuid d)
    hasProps l = not (null (fieldsOf (propKey l) (defBlock d)))
    steps l =
      [(langName l <> " type check", typeCheckIn l)]
        ++ [(langName l <> " property check", propertyCheckIn l) | hasProps l]
    typeCheckIn = \case
      Haskell -> typeCheck cfg defs sel
      TypeScript -> tsTypeCheck cfg defs sel
    propertyCheckIn = \case
      Haskell -> propertyCheck cfg defs sel
      TypeScript -> tsPropertyCheck cfg defs sel
    go acc [] = pure (True, T.intercalate "\n\n" (reverse acc))
    go acc ((name, act) : rest) = do
      t0 <- getMonotonicTime
      o <- act
      t1 <- getMonotonicTime
      let took = T.pack (printf " (%.2fs)" (t1 - t0))
          section = "## " <> name <> (if outcomeOk o then "" else " FAILED") <> took <> "\n" <> outcomeReport o
      if outcomeOk o
        then go (section : acc) rest
        else pure (False, T.intercalate "\n\n" (reverse (section : acc)))
