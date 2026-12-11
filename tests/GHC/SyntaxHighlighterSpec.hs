{-# LANGUAGE OverloadedStrings #-}

module GHC.SyntaxHighlighterSpec (spec) where

import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Test.Hspec

import GHC.SyntaxHighlighter

spec :: Spec
spec = do
  describe "tokenizeHaskell" $ do
    it "parses a basic module" (withFile "data/Main.hs" basicModule)
    it "parses a type family" (withFile "data/TypeFamily.hs" typeFamily)
    it "parses an explicit forall" $
      withFile "data/Forall.hs" explicitForall
    it "parses lambda case correctly" $
      withFile "data/LambdaCase.hs" lambdaCase
    it "parses file header pragmas correctly" $
      withFile "data/Pragmas.hs" pragmas
    it "parses multiline strings" $
      withFile "data/MultilineStrings.hs" multilineStrings
  describe "tokenizeHaskellLoc" $
    forM_ inputs $ \(path, toks) ->
      it ("locates the tokens of " ++ path) $ do
        txt <- T.readFile path
        fmap (fmap (fmap (slice txt))) (tokenizeHaskellLoc txt)
          `shouldBe` Just [x | x@(t, _) <- toks, t /= SpaceTok]
  describe "tokenizeHaskellWithLoc" $ do
    forM_ inputs $ \(path, _) ->
      it ("locates every chunk of " ++ path) $ do
        txt <- T.readFile path
        case tokenizeHaskellWithLoc txt of
          Nothing -> expectationFailure "the lexer fails"
          Just xs -> do
            Just [(t, chunk) | (t, _, chunk) <- xs]
              `shouldBe` tokenizeHaskell txt
            let ps = scanl (T.foldl' advance) (1, 1) [c | (_, _, c) <- xs]
            [l | (_, l, _) <- xs] `shouldBe` zipWith toLoc ps (drop 1 ps)
    it "locates chunks after a tab and white space at the end" $
      tokenizeHaskellWithLoc "f\tx = x -- id\n  "
        `shouldBe` Just
          [ (VariableTok, Loc 1 1 1 2, "f"),
            (SpaceTok, Loc 1 2 1 9, "\t"),
            (VariableTok, Loc 1 9 1 10, "x"),
            (SpaceTok, Loc 1 10 1 11, " "),
            (SymbolTok, Loc 1 11 1 12, "="),
            (SpaceTok, Loc 1 12 1 13, " "),
            (VariableTok, Loc 1 13 1 14, "x"),
            (SpaceTok, Loc 1 14 1 15, " "),
            (CommentTok, Loc 1 15 1 20, "-- id"),
            (SpaceTok, Loc 1 20 2 3, "\n  ")
          ]
  where
    toLoc (sl, sc) (el, ec) = Loc sl sc el ec

withFile :: FilePath -> [(Token, Text)] -> Expectation
withFile path toks = do
  txt <- T.readFile path
  tokenizeHaskell txt `shouldBe` Just toks

-- | The input files along with their expected token streams.
inputs :: [(FilePath, [(Token, Text)])]
inputs =
  [ ("data/Main.hs", basicModule),
    ("data/TypeFamily.hs", typeFamily),
    ("data/Forall.hs", explicitForall),
    ("data/LambdaCase.hs", lambdaCase),
    ("data/Pragmas.hs", pragmas),
    ("data/MultilineStrings.hs", multilineStrings)
  ]

-- | Advance a line and column past a character as the lexer of GHC does.
advance :: (Int, Int) -> Char -> (Int, Int)
advance (l, c) ch =
  case ch of
    '\n' -> (l + 1, 1)
    '\t' -> (l, c + 8 - (c - 1) `rem` 8)
    _ -> (l, c + 1)

-- | The characters of the input at a location.
slice :: Text -> Loc -> Text
slice txt (Loc sl sc el ec) =
  T.pack
    [ ch
    | (p, ch) <- zip (scanl advance (1, 1) s) s,
      p >= (sl, sc),
      p < (el, ec)
    ]
  where
    s = T.unpack txt

----------------------------------------------------------------------------
-- Expected token streams

basicModule :: [(Token, Text)]
basicModule =
  [ (KeywordTok, "module"),
    (SpaceTok, " "),
    (ConstructorTok, "Main"),
    (SpaceTok, " "),
    (SymbolTok, "("),
    (VariableTok, "main"),
    (SymbolTok, ")"),
    (SpaceTok, " "),
    (KeywordTok, "where"),
    (SpaceTok, "\n\n"),
    (KeywordTok, "import"),
    (SpaceTok, " "),
    (ConstructorTok, "Data.Bits"),
    (SpaceTok, "\n\n"),
    (CommentTok, "-- | Program's entry point."),
    (SpaceTok, "\n"),
    (VariableTok, "main"),
    (SpaceTok, " "),
    (SymbolTok, "::"),
    (SpaceTok, " "),
    (ConstructorTok, "IO"),
    (SpaceTok, " "),
    (SymbolTok, "("),
    (SymbolTok, ")"),
    (SpaceTok, "\n"),
    (VariableTok, "main"),
    (SpaceTok, " "),
    (SymbolTok, "="),
    (SpaceTok, " "),
    (VariableTok, "return"),
    (SpaceTok, " "),
    (SymbolTok, "("),
    (SymbolTok, ")"),
    (SpaceTok, "\n")
  ]

typeFamily :: [(Token, Text)]
typeFamily =
  [ (KeywordTok, "type"),
    (SpaceTok, " "),
    (KeywordTok, "family"),
    (SpaceTok, " "),
    (ConstructorTok, "All"),
    (SpaceTok, " "),
    (SymbolTok, "("),
    (VariableTok, "c"),
    (SpaceTok, " "),
    (SymbolTok, "::"),
    (SpaceTok, " "),
    (VariableTok, "k"),
    (SpaceTok, " "),
    (SymbolTok, "->"),
    (SpaceTok, " "),
    (ConstructorTok, "Constraint"),
    (SymbolTok, ")"),
    (SpaceTok, " "),
    (SymbolTok, "("),
    (VariableTok, "xs"),
    (SpaceTok, " "),
    (SymbolTok, "::"),
    (SpaceTok, " "),
    (SymbolTok, "["),
    (VariableTok, "k"),
    (SymbolTok, "]"),
    (SymbolTok, ")"),
    (SpaceTok, " "),
    (SymbolTok, "::"),
    (SpaceTok, " "),
    (ConstructorTok, "Constraint"),
    (SpaceTok, " "),
    (KeywordTok, "where"),
    (SpaceTok, "\n  "),
    (ConstructorTok, "All"),
    (SpaceTok, " "),
    (VariableTok, "c"),
    (SpaceTok, " "),
    (SymbolTok, "'"),
    (SymbolTok, "["),
    (SymbolTok, "]"),
    (SpaceTok, " "),
    (SymbolTok, "="),
    (SpaceTok, " "),
    (SymbolTok, "("),
    (SymbolTok, ")"),
    (SpaceTok, "\n  "),
    (ConstructorTok, "All"),
    (SpaceTok, " "),
    (VariableTok, "c"),
    (SpaceTok, " "),
    (SymbolTok, "("),
    (VariableTok, "x"),
    (SpaceTok, " "),
    (SymbolTok, "'"),
    (SymbolTok, ":"),
    (SpaceTok, " "),
    (VariableTok, "xs"),
    (SymbolTok, ")"),
    (SpaceTok, " "),
    (SymbolTok, "="),
    (SpaceTok, " "),
    (SymbolTok, "("),
    (VariableTok, "c"),
    (SpaceTok, " "),
    (VariableTok, "x"),
    (SymbolTok, ","),
    (SpaceTok, " "),
    (ConstructorTok, "All"),
    (SpaceTok, " "),
    (VariableTok, "c"),
    (SpaceTok, " "),
    (VariableTok, "xs"),
    (SymbolTok, ")"),
    (SpaceTok, "\n")
  ]

explicitForall :: [(Token, Text)]
explicitForall =
  [ (VariableTok, "x"),
    (SpaceTok, " "),
    (SymbolTok, "::"),
    (SpaceTok, " "),
    (KeywordTok, "forall"),
    (SpaceTok, " "),
    (VariableTok, "a"),
    (OperatorTok, "."),
    (SpaceTok, " "),
    (VariableTok, "a"),
    (SpaceTok, "\n"),
    (VariableTok, "x"),
    (SpaceTok, " "),
    (SymbolTok, "="),
    (SpaceTok, " "),
    (VariableTok, "undefined"),
    (SpaceTok, "\n")
  ]

lambdaCase :: [(Token, Text)]
lambdaCase =
  [ (VariableTok, "foo"),
    (SpaceTok, " "),
    (SymbolTok, "::"),
    (SpaceTok, " "),
    (ConstructorTok, "Foo"),
    (SpaceTok, " "),
    (SymbolTok, "->"),
    (SpaceTok, " "),
    (ConstructorTok, "Maybe"),
    (SpaceTok, " "),
    (ConstructorTok, "Bar"),
    (SpaceTok, "\n"),
    (VariableTok, "foo"),
    (SpaceTok, " "),
    (SymbolTok, "="),
    (SpaceTok, " "),
    (SymbolTok, "\\"),
    (SymbolTok, "case"),
    (SpaceTok, "\n  "),
    (ConstructorTok, "Foo"),
    (SpaceTok, " "),
    (SymbolTok, "->"),
    (SpaceTok, " "),
    (ConstructorTok, "Just"),
    (SpaceTok, " "),
    (ConstructorTok, "Bar"),
    (SpaceTok, "\n  "),
    (SymbolTok, "_"),
    (SpaceTok, " "),
    (SymbolTok, "->"),
    (SpaceTok, " "),
    (ConstructorTok, "Nothing"),
    (SpaceTok, "\n")
  ]

pragmas :: [(Token, Text)]
pragmas =
  [ (PragmaTok, "{-# LANGUAGE OverloadedStrings #-}"),
    (SpaceTok, "\n"),
    (PragmaTok, "{-# OPTIONS_GHC -fno-warn-unused-matches #-}"),
    (SpaceTok, "\n\n"),
    (VariableTok, "main"),
    (SpaceTok, " "),
    (SymbolTok, "::"),
    (SpaceTok, " "),
    (ConstructorTok, "IO"),
    (SpaceTok, " "),
    (SymbolTok, "("),
    (SymbolTok, ")"),
    (SpaceTok, "\n"),
    (VariableTok, "main"),
    (SpaceTok, " "),
    (SymbolTok, "="),
    (SpaceTok, " "),
    (VariableTok, "return"),
    (SpaceTok, " "),
    (SymbolTok, "("),
    (SymbolTok, ")"),
    (SpaceTok, "\n")
  ]

multilineStrings :: [(Token, Text)]
multilineStrings =
  [ (VariableTok, "foo"),
    (SpaceTok, " "),
    (SymbolTok, "::"),
    (SpaceTok, " "),
    (ConstructorTok, "String"),
    (SpaceTok, "\n"),
    (VariableTok, "foo"),
    (SpaceTok, " "),
    (SymbolTok, "="),
    (SpaceTok, " "),
    (StringTok, "\"\"\"\n  hello\n  world\n  \"\"\""),
    (SpaceTok, "\n")
  ]
