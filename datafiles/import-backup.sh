#!/bin/sh
# Load a backup into an empty PostgreSQL database.
#
# usage: import-backup.sh BACKUP CONNECTION-STRING
#
# BACKUP is the unpacked backup tarball: a directory for each feature, in
# which there is a file <table>.csv for each table of schema.sql. They are
# loaded exactly as they are, in one transaction.
set -eu
backup=$1
conn=$2
here=$(dirname "$0")

{
  echo '\set ON_ERROR_STOP on'
  echo 'BEGIN;'
  echo "\\i '$here/schema.sql'"
  for file in "$backup"/*/*.csv; do
    table=$(basename "$file" .csv)
    # Naming the columns leaves serial ids to be assigned in the order of the
    # rows. PostgreSQL checks that the names are right.
    columns=$(head -n 1 "$file" | tr -d '\r')
    echo "\\copy $table ($columns) FROM '$file' WITH (FORMAT csv, HEADER MATCH, NULL '\\N')"
  done
  # Every package that some table mentions has to be in the tables of packages.
  # Get those from the foreign keys.
  cat <<'SQL'
DO $$
DECLARE
  fk RECORD;
BEGIN
  FOR fk IN
    SELECT conrelid::regclass AS child, confrelid::regclass AS parent
      FROM pg_constraint
     WHERE contype = 'f'
       AND confrelid IN ('package_versions'::regclass, 'packages'::regclass)
     -- package_versions itself refers to packages, so that comes last
     ORDER BY confrelid = 'packages'::regclass, conrelid = 'package_versions'::regclass
  LOOP
    EXECUTE format(
      'INSERT INTO %1$s SELECT DISTINCT %2$s FROM %3$s ON CONFLICT DO NOTHING',
      fk.parent,
      CASE WHEN fk.parent = 'packages'::regclass THEN 'pkg_name' ELSE 'pkg_name, pkg_version' END,
      fk.child);
  END LOOP;
END $$;
COMMIT;
SQL
} | psql --quiet --no-psqlrc "$conn"
