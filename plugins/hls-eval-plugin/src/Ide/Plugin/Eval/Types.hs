{-# LANGUAGE DeriveAnyClass        #-}
{-# LANGUAGE DerivingStrategies    #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase            #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE RecordWildCards       #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE UndecidableInstances  #-}
{-# OPTIONS_GHC -Wwarn #-}

module Ide.Plugin.Eval.Types
    ( Log(..),
      CapturePhase(..),
      locate,
      locate0,
      EvalExpr (..),
      isProperty,
      Format (..),
      Language (..),
      Section (..),
      Sections (..),
      hasEvalExprs,
      hasPropertyEvalExpr,
      splitSections,
      Loc,
      Located (..),
      Comments (..),
      RawBlockComment (..),
      RawLineComment (..),
      unLoc,
      Txt,
      EvalParams(..),
      EvalRunParams (..),
      GetEvalComments(..),
      GetEvalRunTopLevelDecls (..),
      RunTopLevelDecls (..),
      DeclRunner (..),
      IsEvaluating(..),
      nullComments)
where

import           Control.Arrow                   ((>>>))
import           Control.DeepSeq                 (deepseq)
import           Control.Lens
import           Data.Aeson                      (FromJSON, ToJSON)
import           Data.List                       (partition)
import           Data.List.NonEmpty              (NonEmpty)
import           Data.Map.Strict                 (Map)
import           Data.String                     (IsString (..))
import           Data.Text                       (Text)
import qualified Data.Text                       as T
import           Development.IDE                 (FileDiagnostic, Range,
                                                  RuleResult, showDiagnostics)
import qualified Development.IDE.Core.Shake      as Shake
import qualified Development.IDE.GHC.Compat.Core as Core
import           Development.IDE.Graph.Classes
import           GHC.Generics                    (Generic)
import           Ide.Logger
import           Ide.Plugin.Eval.GHC             (showDynFlags)
import           Ide.Plugin.Eval.Util
import           Language.LSP.Protocol.Types     (TextDocumentIdentifier,
                                                  TextEdit)
import qualified System.Time.Extra               as Extra
import qualified Text.Megaparsec                 as P

data Log
    = LogShake Shake.Log
    | LogCodeLensFp FilePath
    | LogCodeLensComments Comments
    | LogExecutionTime T.Text Extra.Seconds
    | LogEvalExprs !Int !Int !Int !Int
    | LogRunEvalExprResults [T.Text]
    | LogRunEvalExprEdits TextEdit
    | LogEvalFlags [String]
    | LogRunnerFileDiagnostics [FileDiagnostic]
    | LogEvalPreSetDynFlags Core.DynFlags
    | LogEvalParsedFlags
        (Either
            Core.GhcException
            (Core.DynFlags, [Core.Located String], DynFlagsParsingWarnings))
    | LogEvalPostSetDynFlags Core.DynFlags
    | LogEvalStmtStart String
    | LogEvalStmtResult (Maybe [T.Text])
    | LogEvalImport String
    | LogEvalDeclaration String
    | LogEvalFailedSettingInteractivePrintFunction
    | LogEvalCaptureStdHandles CapturePhase String

-- | Phases required to capture standard handles
--
-- Phases of the @eval@ plugin:
-- - fire up a GHCi session
-- - inject code into the GHCi session
-- - run the code
-- - capture the output
--
-- The code injected into the GHCi session contains a setup and a teardown
-- preparing and closing the involved handles, see 'captureSetup' and
-- 'captureTeardown'.
data CapturePhase =
    CaptureSetup    String
  | CaptureTeardown String

instance Pretty CapturePhase where
    pretty = \case
        CaptureSetup{}    -> "setup"
        CaptureTeardown{} -> "teardown"

instance Pretty Log where
    pretty = \case
        LogShake shakeLog -> pretty shakeLog
        LogCodeLensFp fp -> "fp" <+> pretty fp
        LogCodeLensComments comments -> "comments" <+> viaShow comments
        LogExecutionTime lbl duration -> pretty lbl <> ":" <+> pretty (Extra.showDuration duration)
        LogEvalExprs nEvalExprs nNonSetupSections nSetupSections nLenses ->
          "EvalExprs" <+> fillSep [
              pretty nEvalExprs
            , "expressions to evaluate in"
            , pretty nNonSetupSections
            , "sections"
            , pretty nSetupSections
            , "setups"
            , pretty nLenses
            , "lenses."
            ]
        LogRunEvalExprResults results ->  "EVAL EXPR RESULTS" <+> viaShow results
        LogRunEvalExprEdits edits -> "EVAL EXPR EDIT" <+> viaShow edits
        LogEvalFlags flags -> "{:SET" <+> pretty flags

        LogRunnerFileDiagnostics diagnostics -> "Runner File" <+> pretty (showDiagnostics diagnostics)
        LogEvalPreSetDynFlags dynFlags -> "pre set" <+> pretty (showDynFlags dynFlags)
        LogEvalParsedFlags eans -> "parsed flags" <+> viaShow (eans
              <&> (_1 %~ showDynFlags >>> _3 %~ prettyWarnings))
        LogEvalPostSetDynFlags dynFlags -> "post set" <+> pretty (showDynFlags dynFlags)
        LogEvalStmtStart stmt -> "{STMT" <+> pretty stmt
        LogEvalStmtResult result -> "STMT}" <+> pretty result
        LogEvalImport stmt -> "{IMPORT" <+> pretty stmt
        LogEvalDeclaration stmt -> "{DECL" <+> pretty stmt
        LogEvalFailedSettingInteractivePrintFunction -> pretty $
               "Return value will not be captured: "
            ++ "Failed setting the interactive print function."
        LogEvalCaptureStdHandles phase err ->
            "Redirecting stdout/stderr failed during capture" <+> pretty phase
            <> ":" <+> pretty err

-- | A thing with a location attached.
data Located l a = Located {location :: l, located :: a}
    deriving (Eq, Show, Ord, Functor, Generic, FromJSON, ToJSON)

-- | Discard location information.
unLoc :: Located l a -> a
unLoc (Located _ a) = a

instance (NFData l, NFData a) => NFData (Located l a) where
    rnf (Located loc a) = loc `deepseq` a `deepseq` ()

type Loc = Located Line

type Line = Int

locate :: Loc [a] -> [Loc a]
locate (Located l tst) = zipWith Located [l ..] tst

locate0 :: [a] -> [Loc a]
locate0 = locate . Located 0

type Txt = String

data Sections = Sections
    { nonSetupSections :: [Section]
    , setupSections    :: [Section]
    }
    deriving (Show, Eq, Generic)

data Section = Section
    { sectionName      :: Txt
    , sectionEvalExprs :: [EvalExpr]
    , sectionLanguage  :: Language
    , sectionFormat    :: Format
    }
    deriving (Eq, Show, Generic, FromJSON, ToJSON, NFData)

hasEvalExprs :: Section -> Bool
hasEvalExprs = not . null . sectionEvalExprs

hasPropertyEvalExpr :: Section -> Bool
hasPropertyEvalExpr = any isProperty . sectionEvalExprs

-- |Split setup and normal sections
splitSections :: [Section] -> ([Section], [Section])
splitSections = partition ((== "setup") . sectionName)

data EvalExpr =
      Example {
          evalExprLines  :: NonEmpty Txt
        , evalExprOutput :: [Txt]
        , evalExprRange  :: Range
        }
    | Property {
          evalExprLine   :: Txt
        , evalExprOutput :: [Txt]
        , evalExprRange  :: Range
        }
    deriving (Eq, Show, Generic, FromJSON, ToJSON, NFData)

data IsEvaluating = IsEvaluating
    deriving (Eq, Show, Generic)
instance Hashable IsEvaluating
instance NFData   IsEvaluating

type instance RuleResult IsEvaluating = Bool

data GetEvalRunTopLevelDecls = GetEvalRunTopLevelDecls
    deriving (Eq, Show, Generic)

instance Hashable GetEvalRunTopLevelDecls
instance NFData   GetEvalRunTopLevelDecls

type instance RuleResult GetEvalRunTopLevelDecls = RunTopLevelDecls

data DeclRunner = DeclRunner
    { declRunnerQualifiedName :: Text
    , declRunnerFilePath      :: FilePath
    }
    deriving (Show, Eq, Ord, Generic, ToJSON, FromJSON)

instance NFData DeclRunner

data RunTopLevelDecls = RunTopLevelDecls
    { getRunTopLevelDecls :: [(Range, Text, Maybe DeclRunner)]
    }
    deriving (Show, Eq, Ord, Generic)

instance NFData RunTopLevelDecls

data GetEvalComments = GetEvalComments
    deriving (Eq, Show, Generic)
instance Hashable GetEvalComments
instance NFData   GetEvalComments

type instance RuleResult GetEvalComments = Comments
data Comments = Comments
    { lineComments  :: Map Range RawLineComment
    , blockComments :: Map Range RawBlockComment
    }
    deriving (Show, Eq, Ord, Generic)

nullComments :: Comments -> Bool
nullComments Comments{..} = null lineComments && null blockComments

instance NFData Comments

newtype RawBlockComment = RawBlockComment {getRawBlockComment :: String}
    deriving (Show, Eq, Ord)
    deriving newtype
        ( IsString
        , P.Stream
        , P.TraversableStream
        , P.VisualStream
        , Semigroup
        , Monoid
        , NFData
        )

newtype RawLineComment = RawLineComment {getRawLineComment :: String}
    deriving (Show, Eq, Ord)
    deriving newtype
        ( IsString
        , P.Stream
        , P.TraversableStream
        , P.VisualStream
        , Semigroup
        , Monoid
        , NFData
        )

instance Semigroup Comments where
    Comments ls bs <> Comments ls' bs' = Comments (ls <> ls') (bs <> bs')

instance Monoid Comments where
    mempty = Comments mempty mempty

isProperty :: EvalExpr -> Bool
isProperty Property {} = True
isProperty _           = False

data Format
    = SingleLine
    | -- | @Range@ is that of surrounding entire block comment, not section.
      -- Used for detecting no-newline eval-expr commands.
      MultiLine Range
    deriving (Eq, Show, Ord, Generic, FromJSON, ToJSON, NFData)

data Language = Plain | Haddock deriving (Eq, Show, Generic, Ord, FromJSON, ToJSON, NFData)

data ExpectedLine = ExpectedLine [LineChunk] | WildCardLine
    deriving (Eq, Show, Generic, FromJSON, ToJSON, NFData)

instance IsString ExpectedLine where
    fromString = ExpectedLine . return . LineChunk

data LineChunk = LineChunk String | WildCardChunk
    deriving (Eq, Show, Generic, FromJSON, ToJSON, NFData)

instance IsString LineChunk where
    fromString = LineChunk

type EvalId = Int

-- | Specify the eval-expr sections to execute
data EvalParams = EvalParams
    { sections :: [Section]
    , module_  :: !TextDocumentIdentifier
    , evalId   :: !EvalId -- ^ unique group id; for eval-expr uses
    }
    deriving (Eq, Show, Generic, FromJSON, ToJSON)


-- | Specify a top level value to execute
data EvalRunParams = EvalRunParams
    { module_ :: !TextDocumentIdentifier
    , value   :: !Text
    , runner  :: !(Maybe DeclRunner)
    }
    deriving (Eq, Show, Generic, FromJSON, ToJSON)
