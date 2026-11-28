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
-- |   spago run -p minard-db --main MinardDB.Codegen.Main -- \
-- |       lps --sql schema.sql --module Generated.Rows --out src/Generated/Rows.purs \
-- |           --spec specs/rows.lps --provenance "sha256:..."
-- |
-- | `lps` writes the refinement spec and its companion PureScript module
-- | (`MinardDB.Codegen.Lps.emitLps`). Whatever the fragment could not express
-- | is printed to stderr as well as into the spec file's header.
-- |
-- | Exit: 0 written · 2 usage, IO or parse error.
module MinardDB.Codegen.Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith)
import Effect (Effect)
import Effect.Aff (Aff, launchAff_, try)
import Effect.Class (liftEffect)
import Effect.Class.Console as Console
import Effect.Exception as Exception
import MinardDB.Codegen.Lps (Rows(..), emitLps)
import MinardDB.Codegen.Ranges (emitSmt, emitTla)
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
  , spec :: Maybe String
  , provenance :: Maybe String
  , rows :: Rows
  }

usage :: String
usage = joinWith "\n"
  [ "usage: notothenia codegen yoga --sql FILE --module NAME --out FILE"
  , "       notothenia codegen lps  --sql FILE --module NAME --out FILE --spec FILE [--provenance TEXT] [--rows constructors|records]"
  , "       notothenia codegen tla  --sql FILE --module NAME --out FILE [--provenance TEXT]"
  , "       notothenia codegen smt  --sql FILE --module NAME --out FILE [--provenance TEXT]"
  , "  yoga   rowtype-yoga Table declarations for the schema"
  , "  lps    liquid-purescript refinements for the schema's CHECK constraints (--spec),"
  , "         and the PureScript data types they refine (--out). --rows records states a"
  , "         row as a record (needs a liquid-purescript with records); the default,"
  , "         constructors, states it as a data type with a positional step"
  , "  tla    what each integer column may hold, as a TLA+ module named NAME"
  , "  smt    the same as SMT-LIB definitions (NAME is recorded, not used)"
  ]

main :: Effect Unit
main = do
  argv <- Process.argv
  case Array.uncons (Array.drop 2 argv) of
    Just { head: "yoga", tail } -> withOpts tail \o -> generate o \name schema ->
      pure [ { path: o.out, text: emitModule name schema } ]
    Just { head: "lps", tail } -> withOpts tail \o -> generate o \name schema -> do
      let made = emitLps { moduleName: name, provenance: fromMaybe "unrecorded" o.provenance, rows: o.rows } schema
      liftEffect (traverse_ (\u -> Console.error ("not expressed: " <> u)) made.unsupported)
      pure [ { path: o.out, text: made.purs }, { path: o.spec, text: made.spec } ]
    Just { head: "tla", tail } -> withOpts tail \o -> generate o \name schema -> do
      let made = emitTla { moduleName: name, provenance: fromMaybe "unrecorded" o.provenance } schema
      liftEffect (traverse_ (\u -> Console.error ("not expressed: " <> u)) made.unsupported)
      pure [ { path: o.out, text: made.text } ]
    Just { head: "smt", tail } -> withOpts tail \o -> generate o \name schema -> do
      let made = emitSmt { moduleName: name, provenance: fromMaybe "unrecorded" o.provenance } schema
      liftEffect (traverse_ (\u -> Console.error ("not expressed: " <> u)) made.unsupported)
      pure [ { path: o.out, text: made.text } ]
    _ -> die usage

withOpts :: Array String -> (Opts -> Aff Unit) -> Effect Unit
withOpts args k = case go { sql: Nothing, moduleName: Nothing, out: Nothing, spec: Nothing, provenance: Nothing, rows: Constructors } args of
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
        "--spec" -> go (o { spec = Just v }) rest
        "--provenance" -> go (o { provenance = Just v }) rest
        "--rows" -> case v of
          "records" -> go (o { rows = Records }) rest
          "constructors" -> go (o { rows = Constructors }) rest
          other -> Left ("--rows takes constructors or records, not " <> other)
        other -> Left ("unknown argument: " <> other)

-- | Read the DDL, run one generator over it, write what it produced. A file
-- | the generator wants to write and the caller gave no path for is an error.
generate :: Opts -> (String -> Schema -> Aff (Array { path :: Maybe String, text :: String })) -> Aff Unit
generate o emit = case o.sql, o.moduleName of
  Just sqlPath, Just moduleName -> do
    read <- try (FS.readTextFile UTF8 sqlPath)
    case read of
      Left err -> liftEffect (die ("cannot read " <> sqlPath <> ": " <> Exception.message err))
      Right ddl -> case schemaFromSql (Path.basename sqlPath) ddl of
        Left err -> liftEffect (die (sqlPath <> ": " <> err))
        Right schema -> do
          files <- emit moduleName schema
          for_ files \file -> case file.path of
            Nothing -> liftEffect (die ("an output path is missing\n" <> usage))
            Just path -> do
              FS.writeTextFile UTF8 path file.text
              Console.log (sqlPath <> "  ->  " <> path)
  _, _ -> liftEffect (die ("--sql and --module are required\n" <> usage))

die :: String -> Effect Unit
die msg = do
  Console.error msg
  void (Process.exit' 2)
