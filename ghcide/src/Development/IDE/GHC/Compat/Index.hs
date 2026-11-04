{-# LANGUAGE CPP #-}
module Development.IDE.GHC.Compat.Index
    ( UnitIndexCache
    , initUnitIndexCache
    , hscUIC
    , setHscUIC
    )
    where

#if MIN_VERSION_ghc(9, 14, 2)
import           Development.IDE.GHC.Compat.Core (UnitEnv (ue_uic))
import           GHC.Driver.Env                  (HscEnv (hsc_unit_env), hscUIC)
import           GHC.Unit.External.Index         (UnitIndexCache,
                                                  initUnitIndexCache)
#endif

#if !MIN_VERSION_ghc(9, 14, 2)
data UnitIndexCache = UnitIndexCache

hscUIC :: HscEnv -> IO UnitIndexCache
hscUIC _hsc_env = pure UnitIndexCache
#endif

setHscUIC :: UnitIndexCache -> HscEnv -> HscEnv
setHscUIC _uic hsc_env =
#if MIN_VERSION_ghc(9, 14, 2)
    hsc_env { hsc_unit_env = (hsc_unit_env hsc_env) { ue_uic = _uic } }
#else
    hsc_env
#endif

#if !MIN_VERSION_ghc(9, 14, 2)
initUnitIndexCache :: IO UnitIndexCache
initUnitIndexCache = pure UnitIndexCache
#endif
