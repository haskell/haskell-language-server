{-# LANGUAGE CPP #-}

module Ide.Plugin.Export.Exports
  ( Source (..)
  , getSource
  , addExport
  , addConstructorExport
  , removeExport
  , removeConstructorExport
  , exportAll
  ) where

import           Control.Applicative                ((<|>))
import           Control.Monad.Trans.Except         (ExceptT)
import           Data.Foldable                      (traverse_)
import           Data.Functor                       ((<&>))
import           Data.Maybe                         (isJust)
import           Data.Text                          (Text)
import qualified Data.Text                          as T
import           Data.Text.Utf16.Rope.Mixed         (Rope)
import           Development.IDE
import           Development.IDE.Core.PluginUtils   (useE)
import           Development.IDE.GHC.Compat
import           Development.IDE.GHC.ExactPrint.CPP (isCppModule, spanHasCpp)
import           Development.IDE.GHC.ExactPrint.IE  (parentNameIs, parseIE,
                                                     rdrNameFS)
import           Ide.Plugin.Error                   (PluginError)
import           Ide.Plugin.Export.Cursor           (ExportFlavor,
                                                     exportableEntities,
                                                     exportsImplicitly)
import           Ide.Plugin.Export.ExactPrint
import           Language.Haskell.GHC.ExactPrint    (makeDeltaAst)
import           Language.LSP.Protocol.Types

#if !MIN_VERSION_base(4,20,0)
import           Data.Foldable                      (foldl')
#endif

data Source = Source
  { parsed :: ParsedSource
  , buffer :: Rope
    -- ^ The parser strips CPP directives, so we find them in the buffer.
    -- Empty for a module without CPP.
  , dflags :: DynFlags
  }

getSource :: NormalizedFilePath -> ExceptT PluginError Action (Maybe Source)
getSource nfp = do
  pm <- useE GetParsedModuleWithComments nfp
  let dflags = ms_hspp_opts (pm_mod_summary pm)
  mbuffer <- if isCppModule dflags
    then snd <$> useE GetFileContents nfp
    else pure (Just mempty)
  pure (mbuffer <&> \buffer -> Source (pm_parsed_source pm) buffer dflags)

isExplicit :: ParsedSource -> Bool
isExplicit = isJust . hsmodExports . unLoc

isExported :: RdrName -> ParsedSource -> Bool
isExported n ps = case hsmodExports (unLoc ps) of
  Nothing          -> False
  Just (L _ items) -> any ((== rdrNameFS n) . rdrNameFS) (concatMap (ieNames . unLoc) items)

-- | When the list holds a CPP directive, inserts the splice's entry after the
-- opening parenthesis, otherwise reprints the whole export list.
withExportList
  :: Source
  -> (LExportList -> Maybe LExportList)
  -> Maybe (LExportList -> Maybe Text)
  -> Maybe [TextEdit]
withExportList src reprint splice = do
  exports <- hsmodExports (unLoc src.parsed)
  full@(Range (Position sl sc) _) <- srcSpanToRange (getLoc exports)
  if spanHasCpp src.buffer full
    then do
      entry <- splice >>= ($ exports)
      -- `sc` is the column of `(`.
      let pos = Position sl (sc + 1)
      Just [TextEdit (Range pos pos) (" " <> entry <> ",")]
    else do
      newList <- reprint (makeDeltaAst exports)
      Just [TextEdit full (printExportList newList)]

addExport :: Source -> ExportFlavor -> RdrName -> Maybe [TextEdit]
addExport src flavor n
  | n `isExported` src.parsed = Nothing
  | otherwise = appendExports src [renderExport flavor n]

appendExports :: Source -> [Text] -> Maybe [TextEdit]
appendExports src items = do
  ies <- traverse (parseIE src.dflags) items
  withExportList src (\l -> Just (foldl' (flip appendIE) l ies))
    (Just (const (Just (T.intercalate ", " items))))

addConstructorExport :: Source -> RdrName -> RdrName -> Maybe [TextEdit]
addConstructorExport src parent ctor
  | ctor `isExported` src.parsed = Nothing
  | otherwise =
      withExportList src (addCtorUnderParent src.dflags parent ctor)
        (Just (freshCtorEntry parent ctor . unLoc))

removeExport :: Source -> RdrName -> Maybe [TextEdit]
removeExport src name =
  -- No splice, so no unexporting when the export list holds a directive. It
  -- gets edge-casey trying to do this safely.
  withExportList src (removeMatchingIE (parentNameIs (rdrNameFS name))) Nothing

removeConstructorExport :: Source -> RdrName -> RdrName -> Maybe [TextEdit]
removeConstructorExport src parent ctor =
  withExportList src (removeCtorUnderParent src.dflags parent ctor) Nothing
    -- Fall back to a standalone entry for the constructor. A bare uppercase
    -- entry denotes the type, so skip a constructor named like its type.
    <|> if rdrNameFS ctor == rdrNameFS parent then Nothing else removeExport src ctor

-- | Exports every top-level entity that is not exported yet. Adds one, if the
-- module didn't declare exports.
exportAll :: Source -> Maybe [TextEdit]
exportAll src
  -- The parse shows only one CPP configuration, and the edit must hold in all.
  | isCppModule src.dflags = Nothing
  | null missing          = Nothing
  | isExplicit src.parsed = appendExports src missing
  -- The new list would drop these from the module's interface.
  | any (exportsImplicitly . unLoc) decls = Nothing
  | otherwise             = traverse_ (parseIE src.dflags) missing *> addExportList src.parsed missing
  where
    decls = hsmodDecls (unLoc src.parsed)
    missing =
      let entities = concatMap (exportableEntities . unLoc) decls
          unexported = filter (\(_, n) -> not (n `isExported` src.parsed)) entities
      in map (uncurry renderExport) unexported

addExportList :: ParsedSource -> [Text] -> Maybe [TextEdit]
addExportList ps items = do
  Range _ end <- anchor
  Just [TextEdit (Range end end) (" (" <> T.intercalate ", " items <> ")")]
  where
    modl = unLoc ps
    -- A module warning pragma sits between the module name and the export list.
    anchor = case hsmodDeprecMessage (hsmodExt modl) of
      Just lwarn -> srcSpanToRange (getLoc lwarn)
      Nothing    -> srcSpanToRange . getLoc =<< hsmodName modl
