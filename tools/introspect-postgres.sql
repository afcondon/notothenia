-- Introspect a PostgreSQL database's `public` schema into the Schema-AST
-- JSON that MinardDB.Schema.JSON reads (the same shape
-- tools/introspect-duckdb.py prints).
--
-- Usage:
--     psql -XAt -d <database> -f tools/introspect-postgres.sql > catalog.json
--     notothenia check --catalog catalog.json --against-yoga Tables.purs
--
-- This is the live half of the bridge: the catalog is what the database
-- actually has, whatever any DDL file or table type says. CHECK constraints
-- come back as Postgres prints them (pg_get_constraintdef), which is the
-- text MinardDB.Migration.SQL.readCheck reads structurally.
--
-- One statement, one line of JSON on stdout. Read-only.

SELECT json_build_object(
  'name', current_database(),
  'tables', COALESCE((
    SELECT json_agg(t.tbl ORDER BY t.relname)
    FROM (
      SELECT c.relname,
        json_build_object(
          'name', c.relname,
          'schemaName', n.nspname,
          'columns', COALESCE((
            SELECT json_agg(json_build_object(
                'name', a.attname,
                'dataType', CASE format_type(a.atttypid, NULL)
                  WHEN 'integer' THEN 'PGInt'
                  WHEN 'smallint' THEN 'PGInt'
                  WHEN 'bigint' THEN 'PGBigInt'
                  WHEN 'boolean' THEN 'PGBoolean'
                  WHEN 'timestamp without time zone' THEN 'PGTimestamp'
                  WHEN 'timestamp with time zone' THEN 'PGTimestamp'
                  WHEN 'date' THEN 'PGDate'
                  WHEN 'uuid' THEN 'PGUUID'
                  WHEN 'json' THEN 'PGJsonb'
                  WHEN 'jsonb' THEN 'PGJsonb'
                  WHEN 'numeric' THEN 'PGDecimal'
                  WHEN 'bytea' THEN 'PGBlob'
                  ELSE 'PGText'
                END,
                'nullable', NOT a.attnotnull,
                'defaultExpr', pg_get_expr(d.adbin, d.adrelid)
              ) ORDER BY a.attnum)
            FROM pg_attribute a
            LEFT JOIN pg_attrdef d ON d.adrelid = a.attrelid AND d.adnum = a.attnum
            WHERE a.attrelid = c.oid AND a.attnum > 0 AND NOT a.attisdropped
          ), '[]'::json),
          'primaryKey', COALESCE((
            SELECT json_agg(a.attname ORDER BY k.ord)
            FROM pg_constraint pk
            CROSS JOIN LATERAL unnest(pk.conkey) WITH ORDINALITY AS k(attnum, ord)
            JOIN pg_attribute a ON a.attrelid = pk.conrelid AND a.attnum = k.attnum
            WHERE pk.conrelid = c.oid AND pk.contype = 'p'
          ), '[]'::json),
          'foreignKeys', COALESCE((
            SELECT json_agg(json_build_object(
                'columns', (
                  SELECT json_agg(a.attname ORDER BY k.ord)
                  FROM unnest(fk.conkey) WITH ORDINALITY AS k(attnum, ord)
                  JOIN pg_attribute a ON a.attrelid = fk.conrelid AND a.attnum = k.attnum),
                'refTable', rc.relname,
                'refColumns', (
                  SELECT json_agg(a.attname ORDER BY k.ord)
                  FROM unnest(fk.confkey) WITH ORDINALITY AS k(attnum, ord)
                  JOIN pg_attribute a ON a.attrelid = fk.confrelid AND a.attnum = k.attnum),
                'onDelete', CASE fk.confdeltype
                  WHEN 'c' THEN 'Cascade' WHEN 'n' THEN 'SetNull'
                  WHEN 'r' THEN 'Restrict' ELSE 'NoAction' END,
                'onUpdate', CASE fk.confupdtype
                  WHEN 'c' THEN 'Cascade' WHEN 'n' THEN 'SetNull'
                  WHEN 'r' THEN 'Restrict' ELSE 'NoAction' END
              ) ORDER BY fk.conname)
            FROM pg_constraint fk
            JOIN pg_class rc ON rc.oid = fk.confrelid
            WHERE fk.conrelid = c.oid AND fk.contype = 'f'
          ), '[]'::json),
          'uniqueConstraints', COALESCE((
            SELECT json_agg(json_build_object(
                'columns', (
                  SELECT json_agg(a.attname ORDER BY k.ord)
                  FROM unnest(uq.conkey) WITH ORDINALITY AS k(attnum, ord)
                  JOIN pg_attribute a ON a.attrelid = uq.conrelid AND a.attnum = k.attnum)
              ) ORDER BY uq.conname)
            FROM pg_constraint uq
            WHERE uq.conrelid = c.oid AND uq.contype = 'u'
          ), '[]'::json),
          'checks', COALESCE((
            SELECT json_agg(json_build_object(
                'name', ck.conname,
                -- pg_get_constraintdef prints `CHECK (<expression>)`; keep the
                -- expression, parentheses and all.
                'expression', substring(pg_get_constraintdef(ck.oid) from '^CHECK \((.*)\)$')
              ) ORDER BY ck.conname)
            FROM pg_constraint ck
            WHERE ck.conrelid = c.oid AND ck.contype = 'c'
          ), '[]'::json)
        ) AS tbl
      FROM pg_class c
      JOIN pg_namespace n ON n.oid = c.relnamespace
      WHERE n.nspname = 'public' AND c.relkind = 'r'
    ) t
  ), '[]'::json)
);
