{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Haskell.Template.Instances () where

import Autolib.Reader (Reader)
import Autolib.ToDoc (ToDoc)
import GHC.Generics (Generic)
import Language.Haskell.Exts (
  Activation,
  Alt,
  Annotation,
  Assoc,
  Asst,
  BangType,
  Binds,
  BooleanFormula,
  Boxed,
  Bracket,
  CName,
  CallConv,
  ClassDecl,
  ConDecl,
  Context,
  DataOrNew,
  Decl,
  DeclHead,
  DerivStrategy,
  Deriving,
  EWildcard,
  Exp,
  ExportSpec,
  ExportSpecList,
  Extension (..),
  FieldDecl,
  FieldUpdate,
  FunDep,
  GadtDecl,
  GuardedRhs,
  IPBind,
  IPName,
  ImportDecl,
  ImportSpec,
  ImportSpecList,
  InjectivityInfo,
  InstDecl,
  InstHead,
  InstRule,
  KnownExtension (..),
  Literal,
  Match,
  MaybePromotedName,
  Module,
  ModuleHead,
  ModuleName,
  ModulePragma,
  Name,
  Namespace,
  Op,
  Overlap,
  PXAttr,
  Pat,
  PatField,
  PatternSynDirection,
  Promoted,
  QName,
  QOp,
  QualConDecl,
  QualStmt,
  RPat,
  RPatOp,
  ResultSig,
  Rhs,
  Role,
  Rule,
  RuleVar,
  Safety,
  Sign,
  SpecialCon,
  Splice,
  SrcSpan,
  SrcSpanInfo,
  Stmt,
  Tool,
  TyVarBind,
  Type,
  TypeEqn,
  Unpackedness,
  WarningText,
  XAttr,
  XName,
 )

deriving instance Generic KnownExtension
deriving instance Reader KnownExtension
deriving instance ToDoc KnownExtension

deriving instance Generic Extension
deriving instance Reader Extension
deriving instance ToDoc Extension

deriving instance Reader SrcSpan
deriving instance Reader SrcSpanInfo
deriving instance Reader (ModuleName SrcSpanInfo)
deriving instance Reader (WarningText SrcSpanInfo)
deriving instance Reader (ExportSpecList SrcSpanInfo)
deriving instance Reader (ExportSpec SrcSpanInfo)
deriving instance Reader (CName SrcSpanInfo)
deriving instance Reader (EWildcard SrcSpanInfo)
deriving instance Reader (Namespace SrcSpanInfo)
deriving instance Reader (QName SrcSpanInfo)
deriving instance Reader (SpecialCon SrcSpanInfo)
deriving instance Reader Boxed
deriving instance Reader (Name SrcSpanInfo)
deriving instance Reader (ModuleHead SrcSpanInfo)
deriving instance Reader (ModulePragma SrcSpanInfo)
deriving instance Reader Tool
deriving instance Reader (Annotation SrcSpanInfo)
deriving instance Reader (Exp SrcSpanInfo)
deriving instance Reader (XName SrcSpanInfo)
deriving instance Reader (XAttr SrcSpanInfo)
deriving instance Reader (FieldUpdate SrcSpanInfo)
deriving instance Reader (QualStmt SrcSpanInfo)
deriving instance Reader (QualConDecl SrcSpanInfo)
deriving instance Reader (ConDecl SrcSpanInfo)
deriving instance Reader (FieldDecl SrcSpanInfo)
deriving instance Reader (Bracket SrcSpanInfo)
deriving instance Reader (Decl SrcSpanInfo)
deriving instance Reader (BooleanFormula SrcSpanInfo)
deriving instance Reader (Role SrcSpanInfo)
deriving instance Reader (GadtDecl SrcSpanInfo)
deriving instance Reader (FunDep SrcSpanInfo)
deriving instance Reader (ClassDecl SrcSpanInfo)
deriving instance Reader (Overlap SrcSpanInfo)
deriving instance Reader (InstDecl SrcSpanInfo)
deriving instance Reader (Assoc SrcSpanInfo)
deriving instance Reader (Op SrcSpanInfo)
deriving instance Reader (Match SrcSpanInfo)
deriving instance Reader (PatternSynDirection SrcSpanInfo)
deriving instance Reader (CallConv SrcSpanInfo)
deriving instance Reader (Safety SrcSpanInfo)
deriving instance Reader (Rule SrcSpanInfo)
deriving instance Reader (Activation SrcSpanInfo)
deriving instance Reader (RuleVar SrcSpanInfo)
deriving instance Reader (Deriving SrcSpanInfo)
deriving instance Reader (InstRule SrcSpanInfo)
deriving instance Reader (InstHead SrcSpanInfo)
deriving instance Reader (DerivStrategy SrcSpanInfo)
deriving instance Reader (DeclHead SrcSpanInfo)
deriving instance Reader (ResultSig SrcSpanInfo)
deriving instance Reader (InjectivityInfo SrcSpanInfo)
deriving instance Reader (TypeEqn SrcSpanInfo)
deriving instance Reader (DataOrNew SrcSpanInfo)
deriving instance Reader (Context SrcSpanInfo)
deriving instance Reader (Asst SrcSpanInfo)
deriving instance Reader (Splice SrcSpanInfo)
deriving instance Reader (Alt SrcSpanInfo)
deriving instance Reader (Rhs SrcSpanInfo)
deriving instance Reader (GuardedRhs SrcSpanInfo)
deriving instance Reader (Stmt SrcSpanInfo)
deriving instance Reader (Binds SrcSpanInfo)
deriving instance Reader (IPBind SrcSpanInfo)
deriving instance Reader (QOp SrcSpanInfo)
deriving instance Reader (Type SrcSpanInfo)
deriving instance Reader (MaybePromotedName SrcSpanInfo)
deriving instance Reader (Promoted SrcSpanInfo)
deriving instance Reader (BangType SrcSpanInfo)
deriving instance Reader (Unpackedness SrcSpanInfo)
deriving instance Reader (TyVarBind SrcSpanInfo)
deriving instance Reader (Pat SrcSpanInfo)
deriving instance Reader (RPat SrcSpanInfo)
deriving instance Reader (PXAttr SrcSpanInfo)
deriving instance Reader (RPatOp SrcSpanInfo)
deriving instance Reader (PatField SrcSpanInfo)
deriving instance Reader (Sign SrcSpanInfo)
deriving instance Reader (Literal SrcSpanInfo)
deriving instance Reader (IPName SrcSpanInfo)
deriving instance Reader (ImportDecl SrcSpanInfo)
deriving instance Reader (ImportSpec SrcSpanInfo)
deriving instance Reader (ImportSpecList SrcSpanInfo)
deriving instance Reader (Module SrcSpanInfo)

deriving instance ToDoc SrcSpan
deriving instance ToDoc SrcSpanInfo
deriving instance ToDoc (ModuleName SrcSpanInfo)
deriving instance ToDoc (WarningText SrcSpanInfo)
deriving instance ToDoc (ExportSpecList SrcSpanInfo)
deriving instance ToDoc (ExportSpec SrcSpanInfo)
deriving instance ToDoc (CName SrcSpanInfo)
deriving instance ToDoc (EWildcard SrcSpanInfo)
deriving instance ToDoc (Namespace SrcSpanInfo)
deriving instance ToDoc (QName SrcSpanInfo)
deriving instance ToDoc (SpecialCon SrcSpanInfo)
deriving instance ToDoc Boxed
deriving instance ToDoc (Name SrcSpanInfo)
deriving instance ToDoc (ModuleHead SrcSpanInfo)
deriving instance ToDoc (ModulePragma SrcSpanInfo)
deriving instance ToDoc Tool
deriving instance ToDoc (Annotation SrcSpanInfo)
deriving instance ToDoc (Exp SrcSpanInfo)
deriving instance ToDoc (XName SrcSpanInfo)
deriving instance ToDoc (XAttr SrcSpanInfo)
deriving instance ToDoc (FieldUpdate SrcSpanInfo)
deriving instance ToDoc (QualStmt SrcSpanInfo)
deriving instance ToDoc (QualConDecl SrcSpanInfo)
deriving instance ToDoc (ConDecl SrcSpanInfo)
deriving instance ToDoc (FieldDecl SrcSpanInfo)
deriving instance ToDoc (Bracket SrcSpanInfo)
deriving instance ToDoc (Decl SrcSpanInfo)
deriving instance ToDoc (BooleanFormula SrcSpanInfo)
deriving instance ToDoc (Role SrcSpanInfo)
deriving instance ToDoc (GadtDecl SrcSpanInfo)
deriving instance ToDoc (FunDep SrcSpanInfo)
deriving instance ToDoc (ClassDecl SrcSpanInfo)
deriving instance ToDoc (Overlap SrcSpanInfo)
deriving instance ToDoc (InstDecl SrcSpanInfo)
deriving instance ToDoc (Assoc SrcSpanInfo)
deriving instance ToDoc (Op SrcSpanInfo)
deriving instance ToDoc (Match SrcSpanInfo)
deriving instance ToDoc (PatternSynDirection SrcSpanInfo)
deriving instance ToDoc (CallConv SrcSpanInfo)
deriving instance ToDoc (Safety SrcSpanInfo)
deriving instance ToDoc (Rule SrcSpanInfo)
deriving instance ToDoc (Activation SrcSpanInfo)
deriving instance ToDoc (RuleVar SrcSpanInfo)
deriving instance ToDoc (Deriving SrcSpanInfo)
deriving instance ToDoc (InstRule SrcSpanInfo)
deriving instance ToDoc (InstHead SrcSpanInfo)
deriving instance ToDoc (DerivStrategy SrcSpanInfo)
deriving instance ToDoc (DeclHead SrcSpanInfo)
deriving instance ToDoc (ResultSig SrcSpanInfo)
deriving instance ToDoc (InjectivityInfo SrcSpanInfo)
deriving instance ToDoc (TypeEqn SrcSpanInfo)
deriving instance ToDoc (DataOrNew SrcSpanInfo)
deriving instance ToDoc (Context SrcSpanInfo)
deriving instance ToDoc (Asst SrcSpanInfo)
deriving instance ToDoc (Splice SrcSpanInfo)
deriving instance ToDoc (Alt SrcSpanInfo)
deriving instance ToDoc (Rhs SrcSpanInfo)
deriving instance ToDoc (GuardedRhs SrcSpanInfo)
deriving instance ToDoc (Stmt SrcSpanInfo)
deriving instance ToDoc (Binds SrcSpanInfo)
deriving instance ToDoc (IPBind SrcSpanInfo)
deriving instance ToDoc (QOp SrcSpanInfo)
deriving instance ToDoc (Type SrcSpanInfo)
deriving instance ToDoc (MaybePromotedName SrcSpanInfo)
deriving instance ToDoc (Promoted SrcSpanInfo)
deriving instance ToDoc (BangType SrcSpanInfo)
deriving instance ToDoc (Unpackedness SrcSpanInfo)
deriving instance ToDoc (TyVarBind SrcSpanInfo)
deriving instance ToDoc (Pat SrcSpanInfo)
deriving instance ToDoc (RPat SrcSpanInfo)
deriving instance ToDoc (PXAttr SrcSpanInfo)
deriving instance ToDoc (RPatOp SrcSpanInfo)
deriving instance ToDoc (PatField SrcSpanInfo)
deriving instance ToDoc (Sign SrcSpanInfo)
deriving instance ToDoc (Literal SrcSpanInfo)
deriving instance ToDoc (IPName SrcSpanInfo)
deriving instance ToDoc (ImportDecl SrcSpanInfo)
deriving instance ToDoc (ImportSpec SrcSpanInfo)
deriving instance ToDoc (ImportSpecList SrcSpanInfo)
deriving instance ToDoc (Module SrcSpanInfo)
