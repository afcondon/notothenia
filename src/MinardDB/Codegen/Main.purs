-- | The code generators as a command line, so a consuming project can run
-- | them from its own build without writing a `main` of its own.
-- |
-- |   spago run -p minard-db --main MinardDB.Codegen.Main -- \
-- |       yoga --sql schema.sql --module Generated.Schema --out src/Generated/Schema.purs
-- |
-- | `yoga` writes the rowtype-yoga `Table` declarations for a DDL file
-- | (`MinardDB.Codegen.YogaTable.emitModule`). The output is a pure function
-- | of the DDL, so regenerating an unchanged schema is a no-op in the diff.
-- |
-- | Exit: 0 written · 2 usage, IO or parse error.
module MinardDB.Codegen.Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Effect (Effect)
import Effect.Aff (Aff, launchAff_, try)
import Effect.Class (liftEffect)
import Effect.Class.Console as Console
import Effect.Exception as Exception
import MinardDB.Codegen.YogaTable (emitModule)
import MinardDB.Migration.SQL (schemaFromSql)
import MinardDB.Schema (Schema)
import Node.Encoding (Encoding(..))
import Node.FS.Aff as FS
import Node.Path as Path
import Node.Process as Process

type Opts =
  { sql :: Maybe String
  , moduleName :: Maybe String
  , out :: Maybe String
  }

usage :: String
usage = joinWith "\n"
  [ "usage: notothenia codegen yoga --sql FILE --module NAME --out FILE"
  , "  yoga   rowtype-yoga Table declarations for the schema"
  ]

main :: Effect Unit
main = do
  argv <- Process.argv
  case Array.uncons (Array.drop 2 argv) of
    Just { head: "yoga", tail } -> withOpts tail \o -> generate o (\name schema -> Right (emitModule name schema))
    _ -> die usage

withOpts :: Array String -> (Opts -> Aff Unit) -> Effect Unit
withOpts args k = case go { sql: Nothing, moduleName: Nothing, out: Nothing } args of
  Left err -> die (err <> "\n" <> usage)
  Right o -> launchAff_ (k o)
  where
  go o xs = case Array.uncons xs of
    Nothing -> Right o
    Just { head: flag, tail } -> case Array.uncons tail of
      Nothing -> Left ("missing value after " <> flag)
      Just { head: v, tail: rest } -> case flag of
        "--sql" -> go (o { sql = Just v }) rest
        "--module" -> go (o { moduleName = Just v }) rest
        "--out" -> go (o { out = Just v }) rest
        other -> Left ("unknown argument: " <> other)

-- | Read the DDL, run one generator over it, write the result.
generate :: Opts -> (String -> Schema -> Either String String) -> Aff Unit
generate o emit = case o.sql, o.moduleName, o.out of
  Just sqlPath, Just moduleName, Just outPath -> do
    read <- try (FS.readTextFile UTF8 sqlPath)
    case read of
      Left err -> liftEffect (die ("cannot read " <> sqlPath <> ": " <> Exception.message err))
      Right ddl -> case schemaFromSql (Path.basename sqlPath) ddl >>= emit moduleName of
        Left err -> liftEffect (die (sqlPath <> ": " <> err))
        Right text -> do
          FS.writeTextFile UTF8 outPath text
          Console.log (sqlPath <> "  ->  " <> outPath)
  _, _, _ -> liftEffect (die ("--sql, --module and --out are all required\n" <> usage))

die :: String -> Effect Unit
die msg = do
  Console.error msg
  void (Process.exit' 2)
