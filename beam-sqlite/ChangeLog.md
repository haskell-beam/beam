# 0.7.0.1

## Bug fixes

* `position_` is now written as `INSTR(haystack, needle)`: SQLite has no
  `POSITION(.. IN ..)` function (#831).

# 0.7.0.0

## Interface changes

* The legacy module-level `runInsertReturningList` and `runDeleteReturningList`
  functions exported from `Database.Beam.Sqlite` (which run a
  `SqliteInsertReturning` / `SqliteDeleteReturning` value) have been renamed
  to `runSqliteInsertReturningList` and `runSqliteDeleteReturningList` to
  avoid clashing with the `MonadBeamInsertReturning` /
  `MonadBeamDeleteReturning` class methods of the same name. This matches
  the existing `runSqliteUpdateReturningList`.
* `BeamSqlBackendHasSerial` for `Sqlite` is now polymorphic over the column
  type via a new `IsSqliteSerialIntegerType` constraint, so `genericSerial`
  can be used for any supported integer width rather than only `Int` (#534).

## Added features

* Added a `MonadBeamDeleteReturning Sqlite SqliteM` instance, allowing
  `runDeleteReturningList` (and `runDeleteReturningListWith`) to be used
  directly against `SqliteM` without going through the legacy
  `SqliteDeleteReturning` builder.
* Implemented the new `runInsertReturningListWith` /
  `runUpdateReturningListWith` / `runDeleteReturningListWith` class methods
  on `SqliteM`, allowing callers to project a subset of columns from the
  affected rows of an `INSERT` / `UPDATE` / `DELETE ... RETURNING` (#801).
* Implemented `weekField` for SQLite `EXTRACT`, mapped to
  `strftime('%W', ...)`, in support of the new backend-agnostic `week_`
  extract field from `beam-core`.

## Updated dependencies

* Bumped the lower bound on `beam-core` to `0.11`.

# 0.6.0.0

## Added features

* `SqliteM` now supports `runUpdateReturningList` via a `MonadBeamUpdateReturning` instance. The type is almost identical,
  but not quite, as the `runUpdateReturningList` function from previous releases. Instead, `runUpdateReturningList` has been
  renamed `runSqliteUpdateReturningList`.

* Support for temporary tables.

* `getDbConstraints` now discovers foreign key constraints via `PRAGMA foreign_key_list`, including `ON DELETE` / `ON UPDATE` actions.

## Bug fixes

* The SQLite migration framework no longer incorrectly concludes a migration
  would lose data due to the presence of internal `sqlite_*` tables.

# 0.5.7.0

## Added features

* Add support for creating secondary indices (`CREATE INDEX` and
  `CREATE UNIQUE INDEX`), including discovering user-created secondary indices
  via `PRAGMA index_list` / `PRAGMA index_info`.

# 0.5.6.0

## Performance optimizations

* `insertReturning` / `deleteReturning` / `updateReturning` now generate optimal SQL queries, minimizing the number
  of separate statements, by grouping similar statements in the presence of the `DEFAULT` keyword (#785).

# 0.5.5.0

## Added features

* `runInsertReturningList` now uses SQLite's relatively new `RETURNING` clause.

## Bux fixes

* Fixed an issue where values inserted with conflicts did not return then when using `runInsertReturningList` (#774)

## Updated dependencies

* Updated the lower bound of `direct-sqlite` to `2.3.27`.
* Updated the upper bound on `time` to include `time-1.14`.

# 0.5.4.1

## Dependencies

* Ensure that beam-sqlite uses sqlite-3.24+, which is the minimum supported version (#589).

# 0.5.4.0

## Added features

 * Removed the reliance on either the `unix` or `windows` package, which should enable (#738)
   `beam-sqlite` to be buildable on a wider variety of platforms.

# 0.5.3.1

## Added features

 * Replaced use of deprecated functions.

# 0.5.3.0

## Added features

 * Loosen some version bounds
 * `HasSqlEqualityCheck` instance for `Day`

# 0.5.2.0

## Bug fixes

 * Fix encoding for `UTCTime`

## Addded features

 * `IN (SELECT ...)` syntax via `inQuery_`

# 0.5.1.2

## Added features

 * Aeson 2.0 support

# 0.5.1.1

## Added features

 * GHC 9.2 and 9.0 support

## Bug fixes

 * Support inserting default values for all columns (except with upsert)

# 0.5.1.0

## Added features

 * `MonadBase` and `MonadBaseControl` instances for `SqliteM`

# 0.5.0.0

## Interface changes

 * Removed instances for machine-dependent ambiguous integer types `Int` and `Word`

## Added features

 * Support for `in_` on row values
 * Upsert support using `HasInsertOnConflict`
 * Fix build on Android and OpenBSD

## Bug fixes

 * Fix emitting and detection of `DECIMAL` and `DOUBLE PRECISION` types
 * Fix `bitLength`, `charLength_`, and `octectLength_` by emulating with `CAST` and `LENGTH`
 * Fix `runInsertReturningList` for when the database column order and beam column order disagree.

# 0.4.0.0

# 0.3.2.0

Add `Semigroup` instances to prepare for GHC 8.4 and Stackage nightly

# 0.3.1.0

Add `runBeamSqlite` and `runBeamSqliteDebug` functions

# 0.3.0.0

* Re-introduce backend parameter to `Database` class

# 0.2.0.0

First split of sqlite backend from main beam package
