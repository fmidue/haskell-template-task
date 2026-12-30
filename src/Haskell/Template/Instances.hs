{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Haskell.Template.Instances (deriveConfigInstances) where

import Autolib.Reader (Reader)
import Autolib.Reader.Class (Reader (..))
import Autolib.ToDoc (ToDoc (..))
import Control.Monad (forM)
import Data.Functor.Identity (Identity (..))
import Data.List (isPrefixOf)
import GHC.Generics (Generic)
import qualified Language.Haskell.Exts as E
import qualified Language.Haskell.TH as TH
import Language.Haskell.TH.ReifyMany (
  reifyManyWithoutInstances,
 )

deriving stock instance Generic E.KnownExtension
deriving stock instance Generic E.Extension

$( do
     let
       roots = [''E.Module, ''E.SrcSpanInfo, ''E.Extension]
       isHse =
         maybe False ("Language.Haskell.Exts." `isPrefixOf`)
           . TH.nameModule

     fmap concat $ forM [''Reader, ''ToDoc] $ \cls -> do
       names <- reifyManyWithoutInstances cls roots isHse

       fmap concat $ forM names $ \name -> do
         info <- TH.reify name

         ty <- case info of
           TH.TyConI (TH.DataD _ _ [] _ _ _) ->
             pure $ TH.ConT name
           TH.TyConI (TH.DataD _ _ [_] _ _ _) ->
             pure $
               TH.AppT
                 (TH.ConT name)
                 (TH.ConT ''E.SrcSpanInfo)
           _ -> fail $ "Unsupported type: " ++ show name

         exists <- TH.isInstance cls [ty]

         pure
           [ TH.StandaloneDerivD
               (Just TH.AnyclassStrategy)
               []
               (TH.AppT (TH.ConT cls) ty)
           | not exists
           ]
 )

instance ToDoc a => ToDoc (Identity a) where
  toDocPrec p (Identity x) = toDocPrec p x
instance Reader a => Reader (Identity a) where
  atomic_readerPrec p = Identity <$> atomic_readerPrec p

deriveConfigInstances :: [TH.Name] -> [TH.Name] -> TH.Q [TH.Dec]
deriveConfigInstances configTypes wrappers =
  fmap concat $ forM configTypes $ \configType ->
    fmap concat $ forM wrappers $ \wrapper ->
      forM [''Show, ''Reader, ''ToDoc] $ \className ->
        pure $
          TH.StandaloneDerivD
            Nothing
            []
            ( TH.AppT
                (TH.ConT className)
                (TH.AppT (TH.ConT configType) (TH.ConT wrapper))
            )
