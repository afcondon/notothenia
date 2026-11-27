module MinardDB.Schema where

import Prelude

import Data.Maybe (Maybe)

type Schema =
  { name :: String
  , tables :: Array Table
  }

type Table =
  { name :: String
  , schemaName :: String
  , columns :: Array Column
  , primaryKey :: Array String
  , foreignKeys :: Array ForeignKey
  , uniqueConstraints :: Array UniqueConstraint
  , checks :: Array CheckConstraint
  , functionalDependencies :: Array FunctionalDependency
  }

type Column =
  { name :: String
  , dataType :: PGType
  , nullable :: Boolean
  , defaultExpr :: Maybe String
  }

data PGType
  = PGInt
  | PGBigInt
  | PGText
  | PGVarchar Int
  | PGBoolean
  | PGTimestamp
  | PGDate
  | PGUUID
  | PGJsonb
  | PGDecimal
  | PGBlob

derive instance eqPGType :: Eq PGType
instance showPGType :: Show PGType where
  show = case _ of
    PGInt -> "PGInt"
    PGBigInt -> "PGBigInt"
    PGText -> "PGText"
    PGVarchar n -> "PGVarchar " <> show n
    PGBoolean -> "PGBoolean"
    PGTimestamp -> "PGTimestamp"
    PGDate -> "PGDate"
    PGUUID -> "PGUUID"
    PGJsonb -> "PGJsonb"
    PGDecimal -> "PGDecimal"
    PGBlob -> "PGBlob"

type ForeignKey =
  { columns :: Array String
  , refTable :: String
  , refColumns :: Array String
  , onDelete :: FKAction
  , onUpdate :: FKAction
  }

data FKAction
  = Cascade
  | SetNull
  | Restrict
  | NoAction

derive instance eqFKAction :: Eq FKAction
instance showFKAction :: Show FKAction where
  show = case _ of
    Cascade -> "Cascade"
    SetNull -> "SetNull"
    Restrict -> "Restrict"
    NoAction -> "NoAction"

-- | A `CHECK` constraint, column-level or table-level.
-- |
-- | `expression` is the surface text between the parentheses, always kept.
-- | `predicate` is its structured reading, present only for the fragment a
-- | downstream consumer can act on (see `CheckPredicate`). `Nothing` means
-- | "there is a constraint here that we did not understand", which a consumer
-- | must report and never treat as "no constraint".
type CheckConstraint =
  { name :: Maybe String
  , expression :: String
  , predicate :: Maybe CheckPredicate
  }

-- | The checks with a structured reading: one column against integer
-- | literals. This is the fragment that lowers to a refinement type on the
-- | decoded field, `{ v : Int | a <= v && v <= b }`.
data CheckPredicate
  = CheckBetween String Int Int
  | CheckCompare String CheckOp Int

derive instance eqCheckPredicate :: Eq CheckPredicate
instance showCheckPredicate :: Show CheckPredicate where
  show = case _ of
    CheckBetween c lo hi -> "CheckBetween " <> show c <> " " <> show lo <> " " <> show hi
    CheckCompare c op n -> "CheckCompare " <> show c <> " " <> show op <> " " <> show n

data CheckOp = CkEq | CkNe | CkLt | CkLe | CkGt | CkGe

derive instance eqCheckOp :: Eq CheckOp
instance showCheckOp :: Show CheckOp where
  show = case _ of
    CkEq -> "CkEq"
    CkNe -> "CkNe"
    CkLt -> "CkLt"
    CkLe -> "CkLe"
    CkGt -> "CkGt"
    CkGe -> "CkGe"

-- | The column a structured check constrains.
checkColumn :: CheckPredicate -> String
checkColumn = case _ of
  CheckBetween c _ _ -> c
  CheckCompare c _ _ -> c

type UniqueConstraint =
  { columns :: Array String }

-- | A functional dependency: determinant → dependent.
-- | Source distinguishes proof material (Declared) from candidates (Inferred).
type FunctionalDependency =
  { determinant :: Array String
  , dependent :: Array String
  , source :: FDSource
  }

data FDSource
  = Declared
  | Inferred { sampleSize :: Int, holdsRatio :: Number }

derive instance eqFDSource :: Eq FDSource
