{-# LANGUAGE QuasiQuotes #-}

module Main (main) where

import           Control.Lens                             ((^.))
import           Data.Either                              (rights)
import           Data.Foldable                            (find)
import           Data.Maybe                               (fromMaybe)
import qualified Data.Text                                as T
import           Development.IDE.Plugin.Completions.Types (PosPrefixInfo (..))
import           Ide.Plugin.Export                        (descriptor)
import qualified Language.LSP.Protocol.Lens               as L
import           Test.Hls
import           Test.Hls.FileSystem                      (FileTree,
                                                           directCradle, file,
                                                           mkVirtualFileTree,
                                                           text)

plugin :: PluginTestDescriptor ()
plugin = mkPluginTestDescriptor' descriptor "export"

-- | Open the source in a project of its own, next to the extra files. A @^@
-- marks the cursor in the line above it, see 'extractCursorPositions'.
withModule :: [FileTree] -> T.Text -> (TextDocumentIdentifier -> Range -> Session a) -> IO a
withModule extra marked act =
    runSessionWithTestConfig def
        { testDirLocation = Right $ mkVirtualFileTree "" $
            directCradle (flags <> ["M.hs"]) : file "M.hs" (text source) : extra
        , testPluginDescriptor = plugin
        } $ \_dir -> do
            doc <- openDoc "M.hs" "haskell"
            waitForKickDone
            act doc (Range cursor cursor)
  where
    -- Not pragmas in the sources, where '__i' needs every # escaped.
    flags = ["-XPatternSynonyms", "-XTypeFamilies", "-Wunused-top-binds"]
    (source, cursor) = case extractCursorPositions marked of
        (t, [info]) -> (t, cursorPos info)
        (_, infos)  -> error $ "expected one cursor, found " <> show (length infos)

actionsAt :: TextDocumentIdentifier -> Range -> Session [CodeAction]
actionsAt doc cursor = rights . map toEither <$> getCodeActions doc cursor

findAction :: T.Text -> TextDocumentIdentifier -> Range -> Session CodeAction
findAction title doc cursor = do
    actions <- actionsAt doc cursor
    case find ((== title) . (^. L.title)) actions of
        Just ca -> pure ca
        Nothing -> liftIO $ assertFailure $
            "no action " <> show title <> ", saw: " <> show (map (^. L.title) actions)

-- | Running the action with the title turns the first source into the second.
editCase :: TestName -> T.Text -> T.Text -> T.Text -> TestTree
editCase = editCaseWith []

editCaseWith :: [FileTree] -> TestName -> T.Text -> T.Text -> T.Text -> TestTree
editCaseWith extra name title source expected =
    testCase name $ withModule extra source $ \doc cursor -> do
        findAction title doc cursor >>= executeCodeAction
        actual <- documentContents doc
        liftIO $ actual == wanted
            @? T.unpack ("expected:\n" <> wanted <> "\nbut got:\n" <> actual)
  where
    -- The quasiquoter drops the final newline.
    wanted = T.unlines (T.lines expected)

-- | The actions offered at the cursor have exactly these titles.
offersCase :: TestName -> [T.Text] -> T.Text -> TestTree
offersCase name titles source = testCase name $ withModule [] source $ \doc cursor -> do
    actions <- actionsAt doc cursor
    liftIO $ map (^. L.title) actions @?= titles

-- | The action with the title carries the -Wunused-top-binds diagnostic.
fixesUnusedCase :: TestName -> T.Text -> T.Text -> TestTree
fixesUnusedCase name title source = testCase name $ withModule [] source $ \doc cursor -> do
    ca <- findAction title doc cursor
    liftIO $ not (null (fromMaybe [] (ca ^. L.diagnostics)))
        @? (T.unpack title <> " should carry the unused-binding diagnostic")

main :: IO ()
main = defaultTestRunner $ testGroup "Export"
    [ testGroup "Export"
        [ testGroup "declarations"
            [ editCase "value" "Export `bar`"
                [__i|
                  module M (foo) where
                  foo = 1
                  bar = 2
                  ^
                |]
                [__i|
                  module M (foo, bar) where
                  foo = 1
                  bar = 2
                |]
            , editCase "data type as T (..)" "Export `T`"
                [__i|
                  module M (foo) where
                  foo = 1
                  data T = A | B
                       ^
                |]
                [__i|
                  module M (foo, T (..)) where
                  foo = 1
                  data T = A | B
                |]
            , editCase "class as T (..)" "Export `Cls`"
                [__i|
                  module M (foo) where
                  foo = 1
                  class Cls a where
                        ^
                    method :: a -> Int
                |]
                [__i|
                  module M (foo, Cls (..)) where
                  foo = 1
                  class Cls a where
                    method :: a -> Int
                |]
            , editCase "pattern synonym with the pattern keyword" "Export `Pat`"
                [__i|
                  module M (foo) where
                  foo = 1
                  pattern Pat a = (a, a)
                          ^
                |]
                [__i|
                  module M (foo, pattern Pat) where
                  foo = 1
                  pattern Pat a = (a, a)
                |]
            , editCase "function operator in parentheses" "Export `(<|)`"
                [__i|
                  module M (foo) where
                  foo = 1
                  (<|) x _ = x
                   ^
                |]
                [__i|
                  module M (foo, (<|)) where
                  foo = 1
                  (<|) x _ = x
                |]
            , editCase "type synonym operator with the type keyword" "Export `(:<>)`"
                [__i|
                  module M (foo) where
                  foo = 1
                  type (:<>) = ()
                         ^
                |]
                [__i|
                  module M (foo, type (:<>)) where
                  foo = 1
                  type (:<>) = ()
                |]
            , editCase "type family operator with the type keyword" "Export `(:+:)`"
                [__i|
                  module M (foo) where
                  foo = 1
                  type family (:+:)
                                ^
                |]
                [__i|
                  module M (foo, type (:+:)) where
                  foo = 1
                  type family (:+:)
                |]
            , editCase "data type operator with the type keyword and (..)" "Export `(:<)`"
                [__i|
                  module M (foo) where
                  foo = 1
                  data (:<) = Mk
                         ^
                |]
                [__i|
                  module M (foo, type (:<) (..)) where
                  foo = 1
                  data (:<) = Mk
                |]
            ]

        , testGroup "constructors"
            [ editCase "appends T (C) when the type is not exported" "Export `T(A)`"
                [__i|
                  module M (foo) where
                  foo = 1
                  data T = A | B
                           ^
                |]
                [__i|
                  module M (foo, T (A)) where
                  foo = 1
                  data T = A | B
                |]
            , editCase "turns an exported T into T (C)" "Export `T(A)`"
                [__i|
                  module M (T, foo) where
                  foo = 1
                  data T = A | B
                           ^
                |]
                [__i|
                  module M (T (A), foo) where
                  foo = 1
                  data T = A | B
                |]
            , editCase "joins the constructors of an exported T (...)" "Export `T(C)`"
                [__i|
                  module M (T (A, B), foo) where
                  foo = 1
                  data T = A | B | C
                                   ^
                |]
                [__i|
                  module M (T (A, B, C), foo) where
                  foo = 1
                  data T = A | B | C
                |]
            ]

        , testGroup "layout"
            [ editCase "empty export list" "Export `foo`"
                [__i|
                  module M () where
                  foo = 1
                  ^
                |]
                [__i|
                  module M (foo) where
                  foo = 1
                |]
            , editCase "trailing comma" "Export `bar`"
                [__i|
                  module M
                    ( foo,
                    ) where
                  foo = 1
                  bar = 2
                  ^
                |]
                [__i|
                  module M
                    ( foo, bar,
                    ) where
                  foo = 1
                  bar = 2
                |]
            , editCase "leading commas, comments and a multi-line entry" "Export `bar`"
                [__i|
                  module M
                    ( foo -- the foo
                    -- * Types
                    , T
                        ( A -- first
                        , B -- second
                        )
                    ) where
                  foo = 1
                  bar = 2
                  ^
                  data T = A | B
                |]
                [__i|
                  module M
                    ( foo -- the foo
                    -- * Types
                    , T
                        ( A -- first
                        , B -- second
                        )
                    , bar
                    ) where
                  foo = 1
                  bar = 2
                  data T = A | B
                |]
            ]

        -- EXAMPLE_FLAG is never defined, so the server only parses the #ifndef
        -- branches. The edit must be valid in the other configuration too.
        , testGroup "CPP in the export list"
            [ editCaseWith
                [ file "Prelude.h" $ text "-- Three lines\n-- from one\n-- source line.\n"
                , file "Exports.h" $ text "  , included\n  , alsoIncluded\n"
                ]
                "keeps #include directives and an inactive branch" "Export `bar`"
                [__i|
                  {-\# LANGUAGE CPP \#-}
                  \#include "Prelude.h"
                  module M
                    ( foo
                  \#include "Exports.h"
                  \#ifdef EXAMPLE_FLAG
                    , flagged
                  \#endif
                    ) where
                  foo = 1
                  included = 2
                  alsoIncluded = 3
                  flagged = 4
                  bar = 5
                  ^
                |]
                [__i|
                  {-\# LANGUAGE CPP \#-}
                  \#include "Prelude.h"
                  module M
                    ( bar, foo
                  \#include "Exports.h"
                  \#ifdef EXAMPLE_FLAG
                    , flagged
                  \#endif
                    ) where
                  foo = 1
                  included = 2
                  alsoIncluded = 3
                  flagged = 4
                  bar = 5
                |]
            , editCase "adds a second entry for a type that is already exported" "Export `T(A)`"
                [__i|
                  {-\# LANGUAGE CPP \#-}
                  module M
                    ( T
                  \#ifdef EXAMPLE_FLAG
                    , flagged
                  \#endif
                    ) where
                  flagged = 1
                  data T = A | B
                           ^
                |]
                [__i|
                  {-\# LANGUAGE CPP \#-}
                  module M
                    ( T (A), T
                  \#ifdef EXAMPLE_FLAG
                    , flagged
                  \#endif
                    ) where
                  flagged = 1
                  data T = A | B
                |]
            -- The comma is legal even when the branch that follows it is empty.
            , editCase "every other entry is in a branch" "Export `bar`"
                [__i|
                  {-\# LANGUAGE CPP \#-}
                  module M
                    (
                  \#ifndef EXAMPLE_FLAG
                      foo
                  \#endif
                    ) where
                  foo = 1
                  bar = 2
                  ^
                |]
                [__i|
                  {-\# LANGUAGE CPP \#-}
                  module M
                    ( bar,
                  \#ifndef EXAMPLE_FLAG
                      foo
                  \#endif
                    ) where
                  foo = 1
                  bar = 2
                |]
            ]

        , knownBrokenForGhcVersions [GHC96]
            "TcRnUnusedName provenance is unstructured before GHC 9.8 (GHC #20115)" $
          testGroup "fixes the unused-binding warning"
            [ fixesUnusedCase "on a declaration" "Export `bar`"
                [__i|
                  module M (foo) where
                  foo = 1
                  bar = 2
                  ^
                |]
            , fixesUnusedCase "on a constructor" "Export `T(B)`"
                [__i|
                  module M (T (A)) where
                  data T = A | B
                               ^
                |]
            ]
        ]

    , testGroup "Unexport"
        [ testGroup "declarations"
            [ editCase "first entry, from the type signature" "Unexport `foo`"
                [__i|
                  module M (foo, T) where
                  foo :: Int
                  ^
                  foo = 1
                  data T = A
                |]
                [__i|
                  module M (T) where
                  foo :: Int
                  foo = 1
                  data T = A
                |]
            , editCase "middle entry" "Unexport `T`"
                [__i|
                  module M (foo, T, bar) where
                  foo = 1
                  bar = 2
                  data T = A
                       ^
                |]
                [__i|
                  module M (foo, bar) where
                  foo = 1
                  bar = 2
                  data T = A
                |]
            , editCase "type with its constructors" "Unexport `T`"
                [__i|
                  module M (foo, T (A, B), bar) where
                  foo = 1
                  bar = 2
                  data T = A | B
                       ^
                |]
                [__i|
                  module M (foo, bar) where
                  foo = 1
                  bar = 2
                  data T = A | B
                |]
            , editCase "only entry" "Unexport `(:+:)`"
                [__i|
                  module M (type (:+:) (Op)) where
                  data a :+: b = Op
                         ^
                |]
                [__i|
                  module M () where
                  data a :+: b = Op
                |]
            ]

        , testGroup "constructors"
            [ editCase "only constructor leaves the bare type" "Unexport `A`"
                [__i|
                  module M (foo, T (A), bar) where
                  foo = 1
                  bar = 2
                  data T = A | B
                           ^
                |]
                [__i|
                  module M (foo, T, bar) where
                  foo = 1
                  bar = 2
                  data T = A | B
                |]
            , editCase "last constructor" "Unexport `B`"
                [__i|
                  module M (T (A, B), foo) where
                  foo = 1
                  data T = A | B
                               ^
                |]
                [__i|
                  module M (T (A), foo) where
                  foo = 1
                  data T = A | B
                |]
            , editCase "exported as a pattern" "Unexport `A`"
                [__i|
                  module M (foo, pattern A, bar) where
                  foo = 1
                  bar = 2
                  data T = A | B
                           ^
                |]
                [__i|
                  module M (foo, bar) where
                  foo = 1
                  bar = 2
                  data T = A | B
                |]
            , editCase "only constructor of an operator keeps the type keyword" "Unexport `Op`"
                [__i|
                  module M (type (:+:) (Op)) where
                  data a :+: b = Op
                                 ^
                |]
                [__i|
                  module M (type (:+:)) where
                  data a :+: b = Op
                |]
            ]

        , testGroup "layout and comments"
            [ editCase "first entry goes with its comment" "Unexport `foo`"
                [__i|
                  module M
                    ( foo -- the foo
                    , bar -- the bar
                    -- * Types
                    , T
                    ) where
                  foo = 1
                  ^
                  bar = 2
                  data T = A
                |]
                [__i|
                  module M
                    ( bar -- the bar
                    -- * Types
                    , T
                    ) where
                  foo = 1
                  bar = 2
                  data T = A
                |]
            , editCase "first entry leaves the heading below it" "Unexport `foo`"
                [__i|
                  module M
                    ( foo -- the foo
                    -- * Types
                    , T
                    ) where
                  foo = 1
                  ^
                  data T = A
                |]
                [__i|
                  module M
                    ( -- * Types
                      T
                    ) where
                  foo = 1
                  data T = A
                |]
            , editCase "middle entry goes with its comment, not the heading below it" "Unexport `bar`"
                [__i|
                  module M
                    ( foo -- the foo
                    , bar -- the bar
                    -- * Types
                    , T
                    ) where
                  foo = 1
                  bar = 2
                  ^
                  data T = A
                |]
                [__i|
                  module M
                    ( foo -- the foo
                    -- * Types
                    , T
                    ) where
                  foo = 1
                  bar = 2
                  data T = A
                |]
            , editCase "first constructor goes with its comment" "Unexport `A`"
                [__i|
                  module M
                    ( T
                        ( A -- first
                        , B -- second
                        , C -- third
                        )
                    ) where
                  data T = A | B | C
                           ^
                |]
                [__i|
                  module M
                    ( T
                        ( B -- second
                        , C -- third
                        )
                    ) where
                  data T = A | B | C
                |]
            , editCase "middle constructor goes with its comment" "Unexport `B`"
                [__i|
                  module M
                    ( T
                        ( A -- first
                        , B -- second
                        , C -- third
                        )
                    ) where
                  data T = A | B | C
                               ^
                |]
                [__i|
                  module M
                    ( T
                        ( A -- first
                        , C -- third
                        )
                    ) where
                  data T = A | B | C
                |]
            ]
        ]

    , testGroup "Export all symbols"
        [ editCase "implicit module gets a list of every symbol" "Export all symbols"
            [__i|
              module M {-\# DEPRECATED "old" \#-} where
                     ^
              value = 1
              (<|) x _ = x
              data Rec = Rec { field :: Int }
              class Cls a where
                method :: a -> Int
              type Syn = Int
              pattern Pat a = a
              pattern PatRec {patField} = Just patField
              (left, right) = (2, 3)
              foreign import ccall "sin" c_sin :: Double -> Double
            |]
            [__i|
              module M {-\# DEPRECATED "old" \#-} (value, (<|), Rec (..), Cls (..), Syn, pattern Pat, pattern PatRec, patField, left, right, c_sin) where
              value = 1
              (<|) x _ = x
              data Rec = Rec { field :: Int }
              class Cls a where
                method :: a -> Int
              type Syn = Int
              pattern Pat a = a
              pattern PatRec {patField} = Just patField
              (left, right) = (2, 3)
              foreign import ccall "sin" c_sin :: Double -> Double
            |]
        , editCase "explicit list gains the missing symbols" "Export all symbols"
            [__i|
              module M (foo) where
                     ^
              foo = 1
              (<|) x _ = x
              type (:<>) = ()
              type family (:+:)
              data (:<) = Mk
              pattern Pat a = (a, a)
              class Cls a where
                method :: a -> Int
            |]
            [__i|
              module M (foo, (<|), type (:<>), type (:+:), type (:<) (..), pattern Pat, Cls (..)) where
              foo = 1
              (<|) x _ = x
              type (:<>) = ()
              type family (:+:)
              data (:<) = Mk
              pattern Pat a = (a, a)
              class Cls a where
                method :: a -> Int
            |]
        ]

    , testGroup "offered actions"
        [ testGroup "on a declaration"
            [ offersCase "exported value" ["Unexport `foo`"]
                [__i|
                  module M (foo) where
                  foo = 1
                  ^
                |]
            , offersCase "unexported value" ["Export `foo`"]
                [__i|
                  module M () where
                  foo = 1
                  ^
                |]
            , offersCase "implicit module" []
                [__i|
                  module M where
                  foo = 1
                  ^
                |]
            , offersCase "right-hand side" []
                [__i|
                  module M (foo) where
                  foo = 1
                        ^
                |]
            , offersCase "where-bound name" []
                [__i|
                  module M (foo) where
                  foo = bar
                    where bar = 1
                          ^
                |]
            , offersCase "record field" []
                [__i|
                  module M () where
                  data T = A { field :: Int }
                               ^
                |]
            , offersCase "class method" []
                [__i|
                  module M () where
                  class Cls a where
                    method :: a -> Int
                    ^
                |]
            -- Reprinting the list would erase the directives.
            , offersCase "exported value in a list with CPP" []
                [__i|
                  {-\# LANGUAGE CPP \#-}
                  module M
                    ( foo
                  \#ifdef EXAMPLE_FLAG
                    , flagged
                  \#endif
                    ) where
                  foo = 1
                  ^
                  flagged = 2
                |]
            ]

        , testGroup "on a constructor"
            [ offersCase "listed under its type" ["Unexport `A`"]
                [__i|
                  module M (T (A)) where
                  data T = A | B
                           ^
                |]
            , offersCase "missing under its type" ["Export `T(B)`"]
                [__i|
                  module M (T (A)) where
                  data T = A | B
                               ^
                |]
            , offersCase "exported through T (..)" []
                [__i|
                  module M (T (..)) where
                  data T = A | B
                           ^
                |]
            -- The entry denotes the type, which must stay exported.
            , offersCase "named like its exported type" []
                [__i|
                  module M (T) where
                  data T = T
                           ^
                |]
            ]

        , testGroup "on the module header"
            [ offersCase "every symbol is exported" []
                [__i|
                  module M (foo) where
                         ^
                  foo = 1
                |]
            , offersCase "explicit list with CPP" []
                [__i|
                  {-\# LANGUAGE CPP \#-}
                  module M
                         ^
                    ( foo
                  \#ifdef EXAMPLE_FLAG
                    , flagged
                  \#endif
                    ) where
                  foo = 1
                  flagged = 2
                |]
            , offersCase "implicit module with CPP" []
                [__i|
                  {-\# LANGUAGE CPP \#-}
                  module M where
                         ^
                  foo = 1
                  \#ifndef EXAMPLE_FLAG
                  active = 2
                  \#endif
                |]
            , offersCase "implicit module with a data instance" []
                [__i|
                  module M where
                         ^
                  foo = 1
                  data family Fam a
                  data instance Fam Int = FamInt
                |]
            ]
        ]
    ]
