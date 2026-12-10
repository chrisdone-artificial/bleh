module Main (main) where

import Bleh.Block
import Bleh.Codegen
import Bleh.Glob
import Bleh.Graph
import Bleh.Parse
import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import System.Exit (exitFailure)

example :: Text
example =
  T.unlines
    [ "---"
    , "system-input-hash: x"
    , "system-output-hash:"
    , "system-uuid: 5d9b37c5-c182-4962-a781-ee22687f2a49"
    , "hs-type: Ord a => [a] -> [a]"
    , "hs-property-check: \\f xs -> length xs == length (f xs)"
    , "hs-property-check: \\f xs -> f (f xs) == f xs"
    , "meta-desc: sorts the list ascending"
    , "meta-title: sort asc"
    , "---"
    , "system-uuid: 9b0e0e2a-6685-4d27-b407-3d78398b2dfb"
    , "hs-type: Ord a => [a] -> [a]"
    , "hs-property-check: \\f xs -> f xs == reverse (M_5d9b37c5_c182_4962_a781_ee22687f2a49.it xs)"
    , "meta-desc: sorts the list descending,"
    , "  over two lines"
    , "meta-title: sort desc"
    ]

main :: IO ()
main = do
  bs <- either (fail . T.unpack) pure (parseBlocks example)
  check "two blocks" (length bs == 2)
  check "repeated keys" (length (fieldsOf kProp (head bs)) == 2)
  check "continuation" (blockDesc (bs !! 1) == "sorts the list descending,\nover two lines")
  check "roundtrip" (parseBlocks (renderBlocks bs) == Right bs)
  check "refs" (metadataDeps (bs !! 1) == ["5d9b37c5-c182-4962-a781-ee22687f2a49"])
  check "glob" (searchMatch "sort*" "Sort asc" && searchMatch "desc" "sort desc" && not (searchMatch "x?z" "xz"))

  let impls0 = Map.empty
  defs0 <- either (fail . T.unpack) pure (computeDefs impls0 bs)
  check "unimplemented has no output hash" (all ((== Nothing) . defOutputHash) defs0)

  -- implement the first: the second's input hash must change.
  let d1 = head defs0
      impls1 = Map.fromList [((defUuid d1, defInputHash d1), "import Data.List (sort)\nit = sort")]
  defs1 <- either (fail . T.unpack) pure (computeDefs impls1 bs)
  check "first implemented" (defOutputHash (head defs1) /= Nothing)
  check "first input hash stable" (defInputHash (head defs1) == defInputHash d1)
  check "dependent input hash changes" (defInputHash (defs1 !! 1) /= defInputHash (defs0 !! 1))

  -- changing metadata changes the input hash
  let bs' = setField kDesc "changed" (head bs) : tail bs
  defs2 <- either (fail . T.unpack) pure (computeDefs impls1 bs')
  check "metadata change invalidates" (defInputHash (head defs2) /= defInputHash d1 && defCode (head defs2) == Nothing)

  -- cycles are rejected
  let cyc = [addField kDep "9b0e0e2a-6685-4d27-b407-3d78398b2dfb" (head bs), bs !! 1]
  check "cycle rejected" (either (const True) (const False) (computeDefs impls0 cyc))

  let (ps, is, body) = splitCode "{-# LANGUAGE LambdaCase #-}\nimport Data.List\n  (sort)\nit = sort"
  check "splitCode" (length ps == 1 && length is == 2 && body == ["it = sort"])
  -- TypeScript
  let tsA =
        Block
          [ ("system-uuid", "11111111-1111-4111-8111-111111111111")
          , ("system-lang", "typescript")
          , ("meta-title", "dedupe")
          , ("ts-type", "<T>(xs: T[]) => T[]")
          ]
      tsB =
        Block
          [ ("system-uuid", "22222222-2222-4222-8222-222222222222")
          , ("system-lang", "typescript")
          , ("meta-title", "app")
          , ("system-main", "true")
          ]
      codeA = "function it<T>(xs: T[]): T[] { return [...new Set(xs)]; }"
  dsTs0 <- either (fail . T.unpack) pure (computeDefs Map.empty [tsA, tsB])
  check "ts lang" (map defLangs dsTs0 == [[TypeScript], [TypeScript]])
  let implsTs = Map.fromList [(("11111111-1111-4111-8111-111111111111", defInputHash (head dsTs0)), codeA)]
  dsTs1 <- either (fail . T.unpack) pure (computeDefs implsTs [tsA, tsB])
  let srcA = maybe "" id (defSource TypeScript (head dsTs1))
  check "ts exports it" ("export { it };" `elem` T.lines srcA)
  check "ts type check line" (any ("const __bleh_it_type: <T>(xs: T[]) => T[] = it;" ==) (T.lines srcA))
  let srcB =
        renderModule
          TypeScript
          "M_x"
          [("11111111-1111-4111-8111-111111111111", "abc")]
          tsB
          "export const it = () => M_11111111_1111_4111_8111_111111111111.it([1]);"
  check "ts dep import" ("import * as M_11111111_1111_4111_8111_111111111111 from \"../11111111-1111-4111-8111-111111111111/abc.ts\";" `elem` T.lines srcB)
  check "ts own export kept" (not ("export { it };" `elem` T.lines srcB))
  check "ts items not it" ("export { it };" `elem` T.lines (renderModule TypeScript "M_x" [] tsB "const it = 1;\nexport const items = it;"))
  let mixed = [setField kLang "haskell" tsA, addField kDep "11111111-1111-4111-8111-111111111111" tsB]
  check "cross-language dependency rejected" (either (T.isInfixOf "every language") (const False) (computeDefs Map.empty mixed))
  check "unknown language rejected" (either (T.isInfixOf "unknown system-lang") (const False) (computeDefs Map.empty [setField kLang "cobol" tsA]))
  -- Polyglot
  let poly =
        Block
          [ ("system-uuid", "33333333-3333-4333-8333-333333333333")
          , ("system-lang", "haskell")
          , ("system-lang", "typescript")
          , ("meta-title", "limit")
          , ("hs-type", "Int")
          , ("ts-type", "number")
          ]
      useHs = Block [("system-uuid", "44444444-4444-4444-8444-444444444444"), ("system-lang", "haskell"), ("system-dep", "33333333-3333-4333-8333-333333333333")]
      useTs = Block [("system-uuid", "55555555-5555-4555-8555-555555555555"), ("system-lang", "typescript"), ("system-dep", "33333333-3333-4333-8333-333333333333")]
  check "polyglot langs" (blockLangs poly == Right [Haskell, TypeScript] && isPolyglot poly && not (isPolyglot tsA))
  dsP0 <- either (fail . T.unpack) pure (computeDefs Map.empty [poly, useHs, useTs])
  let implsP = Map.fromList [(("33333333-3333-4333-8333-333333333333", defInputHash (head dsP0)), "4 * 1024")]
  dsP <- either (fail . T.unpack) pure (computeDefs implsP [poly, useHs, useTs])
  let pd = head dsP
  check "polyglot sources" (map fst (defSources pd) == [Haskell, TypeScript])
  check "polyglot haskell" (maybe False (\t -> "it :: Int" `elem` T.lines t && "  4 * 1024" `elem` T.lines t) (defSource Haskell pd))
  check "polyglot typescript" (maybe False (\t -> "export const it: number = (" `elem` T.lines t && "  4 * 1024" `elem` T.lines t) (defSource TypeScript pd))
  check "polyglot output hash" (defOutputHash pd /= Nothing)
  check "polyglot dependents see its hash" (all ((/= defInputHash (dsP0 !! 1)) . defInputHash) [dsP !! 1])
  let hsOnly = setFields kLang ["haskell"] poly
  check "single-lang dependency of a ts definition rejected" (either (T.isInfixOf "every language") (const False) (computeDefs Map.empty [hsOnly, useTs]))
  check "polyglot main rejected" (either (T.isInfixOf "system-main") (const False) (computeDefs Map.empty [addField kMain "true" poly]))
  putStrLn "all tests passed"
  where
    check name ok = unless ok (putStrLn ("FAIL: " <> name) >> exitFailure)
