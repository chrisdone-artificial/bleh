-- | Generation of source modules from a block plus its implementation.
--
-- The stored implementation is the body of a module and must define
-- @it@ (and may define helpers). Dependencies are imported qualified
-- under their module names, so code refers to them as @M_\<uuid\>.it@ in
-- both languages.
--
-- Haskell: lines beginning with @import@ and @{-# LANGUAGE ... #-}@ /
-- @{-# OPTIONS_GHC ... #-}@ pragmas are hoisted to the right place, and
-- the signature of @it@ comes from @hs-type@ unless the code has one.
--
-- TypeScript: dependency imports go first, then the code verbatim (ES
-- imports may appear anywhere at top level). @it@ is exported unless the
-- code exports it itself, and if @ts-type@ is given, @it@ is checked
-- against it.
--
-- Polyglot (more than one @system-lang@): the code is a single
-- expression, valid in every language, and becomes @it@: in Haskell
-- @it :: \<hs-type\>; it = \<expr\>@, in TypeScript
-- @export const it: \<ts-type\> = (\<expr\>);@.
module Bleh.Codegen
  ( renderModule
  , moduleNameFor
  , moduleExt
  , splitCode
  ) where

import Bleh.Block
import Data.Char (isAlphaNum, isSpace)
import Data.Text (Text)
import qualified Data.Text as T

-- | @5d9b37c5-c182-...@ → @M_5d9b37c5_c182_...@
moduleNameFor :: Text -> Text
moduleNameFor u = "M_" <> T.replace "-" "_" u

-- | File extension of generated modules.
moduleExt :: Lang -> String
moduleExt = \case
  Haskell -> ".hs"
  TypeScript -> ".ts"

-- | Render a module. Dependencies are given as (uuid, output hash); the
-- output hash locates a TypeScript dependency's file.
renderModule :: Lang -> Text -> [(Text, Text)] -> Block -> Text -> Text
renderModule lang modName deps block code =
      if isPolyglot block
        then renderExpression lang modName deps block code
        else case lang of
          Haskell -> renderHaskell modName deps block code
          TypeScript -> renderTypeScript modName deps block code

-- | A polyglot definition's module in one language.
renderExpression :: Lang -> Text -> [(Text, Text)] -> Block -> Text -> Text
renderExpression lang modName deps block code =
  T.unlines $ case lang of
    Haskell ->
      map ("-- " <>) (T.lines (blockTitle block))
        ++ map ("-- " <>) (T.lines (blockDesc block))
        ++ ["module " <> modName <> " (it) where"]
        ++ map (("import qualified " <>) . moduleNameFor . fst) deps
        ++ [""]
        ++ ["it :: " <> t | Just t <- [typeOf kType]]
        ++ ["it ="]
        ++ expr
    TypeScript ->
      map ("// " <>) (T.lines (blockTitle block))
        ++ map ("// " <>) (T.lines (blockDesc block))
        ++ tsImports deps
        ++ [""]
        ++ ["export const it" <> maybe "" (": " <>) (typeOf kTsType) <> " = ("]
        ++ expr
        ++ [");"]
  where
    expr = map ("  " <>) (T.lines (T.strip code))
    typeOf k = case T.unwords . T.words <$> field k block of
      Just t | not (T.null t) -> Just t
      _ -> Nothing

tsImports :: [(Text, Text)] -> [Text]
tsImports deps =
  [ "import * as " <> moduleNameFor u <> " from \"../" <> u <> "/" <> h <> ".ts\";"
  | (u, h) <- deps
  ]

renderHaskell :: Text -> [(Text, Text)] -> Block -> Text -> Text
renderHaskell modName deps block code =
  T.unlines $
    pragmas
      ++ map ("-- " <>) (T.lines (blockTitle block))
      ++ map ("-- " <>) (T.lines (blockDesc block))
      ++ [header]
      ++ map (("import qualified " <>) . moduleNameFor . fst) deps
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
      | Just t <- typeOf block, not (T.null t) =
          ["it :: " <> T.unwords (T.words t)]
      | main = ["it :: IO ()"]
      | otherwise = []
    mainWrapper
      | main = ["", "main :: IO ()", "main = it"]
      | otherwise = []
    typeOf = fmap T.strip . field kType

renderTypeScript :: Text -> [(Text, Text)] -> Block -> Text -> Text
renderTypeScript _modName deps block code =
  T.unlines $
    map ("// " <>) (T.lines (blockTitle block))
      ++ map ("// " <>) (T.lines (blockDesc block))
      ++ tsImports deps
      ++ [""]
      ++ T.lines (T.stripEnd code)
      ++ [""]
      ++ ["export { it };" | not (any exportsIt (T.lines code))]
      ++ typeCheck
  where
    typeCheck = case T.strip <$> field kTsType block of
      Just t
        | not (T.null t) ->
            [ "const __bleh_it_type: " <> T.unwords (T.words t) <> " = it;"
            , "void __bleh_it_type;"
            ]
      _ -> []

-- | Does this line export @it@ itself (@export const it@, @export
-- function it@, @export { it }@, ...)?
exportsIt :: Text -> Bool
exportsIt l =
  case words' l of
    ("export" : rest)
      | "{" `T.isPrefixOf` T.strip (T.drop 6 (T.strip l)) ->
          "it" `elem` words' (T.takeWhile (/= '}') (T.drop 1 (T.dropWhile (/= '{') l)))
      | otherwise -> case dropWhile (`elem` ["default", "async", "declare"]) rest of
          (kw : "it" : _) -> kw `elem` ["const", "let", "var", "function", "class"]
          _ -> False
    _ -> False
  where
    words' = filter (not . T.null) . T.split (not . isIdent) . T.strip
    isIdent c = isAlphaNum c || c == '_' || c == '$'

-- | Split Haskell code into (pragmas, imports, body).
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
