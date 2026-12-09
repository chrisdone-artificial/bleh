-- | Generation of Haskell modules from a block plus its implementation.
--
-- The stored implementation is the body of a module. It must define
-- @it@ (and may define helpers). Lines beginning with @import@ and
-- @{-# LANGUAGE ... #-}@ / @{-# OPTIONS_GHC ... #-}@ pragmas are hoisted to
-- the right place. Dependencies are imported qualified under their module
-- names, so code refers to them as @M_\<uuid\>.it@.
module Bleh.Codegen
  ( renderModule
  , splitCode
  ) where

import Bleh.Block
import Data.Char (isSpace)
import Data.Text (Text)
import qualified Data.Text as T

renderModule :: Text -> [Text] -> Block -> Text -> Text
renderModule modName depMods block code =
  T.unlines $
    pragmas
      ++ map ("-- " <>) (T.lines (blockTitle block))
      ++ map ("-- " <>) (T.lines (blockDesc block))
      ++ [header]
      ++ map ("import qualified " <>) depMods
      ++ imports
      ++ [""]
      ++ sig
      ++ body
      ++ mainWrapper
  where
    (pragmas, imports, body) = splitCode code
    main = isMain block
    header
      | main = "module Main (main, it) where"
      | otherwise = "module " <> modName <> " (it) where"
    hasSig = any (\l -> "it ::" `T.isPrefixOf` l || "it::" `T.isPrefixOf` l) body
    sig
      | hasSig = []
      | Just t <- T.strip <$> field kType block, not (T.null t) =
          ["it :: " <> T.unwords (T.words t)]
      | main = ["it :: IO ()"]
      | otherwise = []
    mainWrapper
      | main = ["", "main :: IO ()", "main = it"]
      | otherwise = []

-- | Split code into (pragmas, imports, body).
splitCode :: Text -> ([Text], [Text], [Text])
splitCode = go [] [] [] False . T.lines
  where
    go ps is bs _ [] = (reverse ps, reverse is, reverse bs)
    go ps is bs inImport (l : ls)
      | isPragma l = go (l : ps) is bs False ls
      | "import " `T.isPrefixOf` l = go ps (l : is) bs True ls
      | inImport, not (T.null l), isSpace (T.head l) = go ps (l : is) bs True ls
      | otherwise = go ps is (l : bs) False ls
    isPragma l =
      any (`T.isPrefixOf` T.toUpper l) ["{-# LANGUAGE", "{-# OPTIONS_GHC", "{-# OPTIONS "]
