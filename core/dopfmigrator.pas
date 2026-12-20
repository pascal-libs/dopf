(*
  Copyright (C) 2025 Renat Suleymanov

  See the file LICENSE.txt, included in this distribution,
  for details about the copyright.

  This library is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
*)

unit dOpfMigrator;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, FGL, dClasses, dUtils, dSqlBuilder;

type
  EdMigrator = class(EdException);

  { TdMigration - one registered migration: its number (the version it
    brings the schema to), a name that makes errors and the version table
    readable, the up operators and, optionally, the down ones. The lists
    are copied at registration and stay the migration's own - nothing
    hands them out, so nothing can change or free them behind the
    migrator's back - and the caller keeps and reuses its objects (build
    one list, register it under several migrators). Blank lines are
    readability, not operators: an up list without an operator is a
    marker migration (it records its version and runs nothing), a down
    list without one cannot undo anything - MigrateDown refuses it like
    a missing one }
  TdMigration = class(TdObject)
  private
    FNumber: Integer;
    FName: string;
    // TStrings: assigned from whatever the caller hands in, freed here
    FUp: TStrings;
    FDown: TStrings;
  public
    constructor Create(ANumber: Integer; const AName: string;
      AUp: TStrings; ADown: TStrings);
    destructor Destroy; override;
    // True when the down list carries at least one operator: nil, an
    // empty list and blank lines leave nothing to undo with -
    // MigrateDown refuses a migration without
    function HasDown: Boolean;
    property Number: Integer read FNumber;
    property Name: string read FName;
  end;

  // Named specializations (FPC): inline specialize spellings would
  // duplicate the identifier between field, signature and locals
  TdMigrationList = specialize TFPGObjectList<TdMigration>;
  TdVersionNumbers = specialize TFPGList<Integer>;

  { TdGMigrator - versioned schema migrations over the connection T1
    through the query T2 (the same statement path the OPFs use, no new
    way into the database). The version table (VersionTableName, default
    schema_version: columns version INTEGER PRIMARY KEY, name TEXT NOT
    NULL; the name must be a plain identifier and reaches the SQL
    quoted, so a reserved word is fine) records every applied number.
    Numbers start at 1: 0 is the base version, the one without
    migrations. MigrateUp applies the registered migrations the table
    does not list yet, each in its OWN transaction - operators, then
    the version row, one COMMIT: a migration that fails rolls back
    alone and the error names its number and name, the younger ones
    stay applied. MigrateDown undoes down to a version, only over
    migrations that carry down operators, and vets the whole range
    before the first operator runs: a migration it cannot undo refuses
    by number and name with nothing undone; with nothing applied it is
    a no-op that creates no table. A rollback that fails itself never
    hides the error that caused it. Every operator runs through the
    query and so under the transaction contract of the connection: an
    explicit transaction of the caller is refused (a rollback could not
    keep to the failed migration alone), an implicit one a read left
    open is adopted and committed with the migration's own work.
    Migration operators carry no parameters and the migration names
    travel through the driver as raw strings - keep them ASCII (UseUtf8
    does not extend to them). The dialect resolves from the connector
    type once per entry point (by substring, like LastInsertIdSql does):
    SQLite, PostgreSQL and MySQL are supported - the version table
    speaks each dialect's SQL (see the class functions), and every
    migration runs the same way; live PostgreSQL/MySQL servers are not
    exercised, the dialect behavior is pinned by golden strings and
    broker doubles in tests/test_migrator.pas. The schema diff reads
    the schema per dialect too: PRAGMA table_info at home,
    information_schema on the servers bound to the database in force
    (the current schema on PostgreSQL, DATABASE() on MySQL, like the
    version table look), its statements render in the dialect in force;
    the goldens and the doubles of that are pinned in
    tests/test_schema_diff.pas.
    Concurrent migrations of several processes are not supported - like
    the README says, a limitation, not a task }
  generic TdGMigrator<T1, T2> = class(TdComponent)
  private
    FConnection: T1;
    FQuery: T2;
    FMigrations: TdMigrationList; // sorted by number
    FVersionTableName: string;
    // The dialect the entry points speak, resolved by CheckEntry from
    // the connector type
    FDialect: TdSqlDialect;
    function GetUseUtf8: Boolean;
    procedure SetUseUtf8(const AValue: Boolean);
    procedure SetVersionTableName(const AValue: string);
    // The version table name as the SQL quotes it: the name in force
    // between double quotes, reserved words included
    function QuotedVersionTable: string;
    // Executes one operator: no parameters - the migrations travel as
    // written
    procedure ExecStatement(const ASql: string);
    // The version INSERT inside the open migration transaction
    procedure InsertVersion(ANumber: Integer; const AName: string);
    // The version DELETE inside the open down transaction
    procedure DeleteVersion(ANumber: Integer);
    // The applied numbers, ascending (a SELECT - no Execute, so an
    // idempotent MigrateUp runs no statement at all)
    procedure ReadAppliedVersions(AVersions: TdVersionNumbers);
    // True when the database holds the version table. The look is a
    // SELECT against sqlite_master, so nothing is executed for it
    function VersionTableExists: Boolean;
    // Creates the version table when it does not exist (its own
    // transaction through ExecuteDdl); a repeated MigrateUp executes
    // nothing
    procedure EnsureVersionTable;
    // The shared entry discipline of MigrateUp/MigrateDown/ExecuteDdl:
    // the dialect check, and the refusal of an explicit caller
    // transaction - each migration must own its transaction, a rollback
    // could not keep to the failed one alone otherwise
    procedure CheckEntry(const AMethod: string);
    // One migration under one transaction, up or down: operators, then
    // the version write, one COMMIT; a failure rolls the transaction
    // back and raises EdMigrator naming the number and the name - the
    // younger migrations stay applied (or undone, on the way down)
    procedure RunMigration(AMigration: TdMigration; ADown: Boolean);
    // Ends the transaction a failed migration (or DDL statement) left
    // open. Guarded: a rollback that fails itself must not hide the
    // error that brought the caller here - its message comes back
    // instead, for the caller to pass along
    procedure RollbackAfterFailure(out AError: string);
    // The registered migration of ANumber or nil
    function MigrationOf(ANumber: Integer): TdMigration;
    // The applied migration of ANumber when it can be undone: a
    // version no registered migration answers for, or one whose down
    // list is missing or carries no operator, is refused by number and
    // name
    function UndoableMigration(ANumber: Integer): TdMigration;
    // True when the database holds the table (a SELECT - nothing
    // executes)
    function TableExists(const ATableName: string): Boolean;
    // The columns of an existing table: lower case names and their
    // declared types upper case, in the table's own order (the pragma's
    // and the catalogs' ordinal order). The pragma embeds the table
    // name, the catalog look binds it as :table_name - the name is a
    // plain identifier the def render has already enforced
    procedure ReadTableColumns(const ATableName: string;
      ANames, ATypes: TStringList);
    // The affinity class of a declared column word: the SQLite rules
    // (a word carrying INT anywhere goes INTEGER, CHAR/CLOB/TEXT go
    // TEXT, BLOB or an empty word go BLOB, REAL/FLOA/DOUB go REAL,
    // everything else NUMERIC) applied to the declared word of the
    // dialect in force - SQLite's declared words, the canonical catalog
    // names of PostgreSQL (integer, bigint, double precision,
    // character varying, boolean) and the base types of MySQL (int,
    // bigint, tinyint, double, varchar, text) class the same way -
    // answered as the class' own common word ('INTEGER', 'TEXT', ...)
    class function AffinityClassOf(const AWord: string): string; static;
    // True for the words the date/time field kinds key on, by the same
    // prefix rule on every dialect: the words DATE and TIME start - and
    // their tails with them, TIMESTAMP included - map onto the field
    // kinds, so the canonical catalog words of the servers ('timestamp
    // without time zone' on PostgreSQL, DATETIME on MySQL) travel with
    // the SQLite ones. A word that merely contains DATE/TIME without
    // starting with one (smalldatetime) does not map and must not pass
    class function IsDateFamilyWord(const AWord: string): Boolean; static;
    // True when the two declared column words read the same way back on
    // the dialect in force. The date/time family travels together on
    // every dialect - the field kind of the result set keys on the
    // declared word itself (AsDateTime on a REAL column is refused), so
    // a datetime column passes for the def's timestamp and PostgreSQL's
    // 'timestamp without time zone' for it too, while a NUMERIC column
    // does not although its affinity class is the same one. Outside the
    // family the affinity classes decide: an INTEGER word reads the
    // same whatever it spells (INT, TINYINT, BIGINT, the servers'
    // integer, bigint), a TEXT word alike (varchar(100), CLOB, the
    // servers' character varying), a REAL word alike (DOUBLE, double
    // precision). One server word needs its own rule: MySQL stores a
    // BOOLEAN column as TINYINT and answers the catalog with it, so the
    // def's boolean reads the tinyint back - without that, a schema the
    // diff itself created would refuse its own second run
    class function SameDeclaredType(
      const ADeclared, AWanted: string;
      const ADialect: TdSqlDialect): Boolean; static;
  public
    // The connection stays the component owner: the migrator dies with
    // it, the historical behavior of the OPF constructors
    constructor Create(AConnection: T1); reintroduce;
    destructor Destroy; override;
    // Copies AUp (and ADown when given) into a new TdMigration; a
    // number already registered is refused - one migration per version
    // - and so is a number below 1: 0 is the base version, the one
    // MigrateDown(0) undoes down to, and a migration numbered that low
    // would be applied but never undone
    procedure RegisterMigration(ANumber: Integer; const AName: string;
      AUp: TStrings; ADown: TStrings = nil);
    // Applies every registered migration the version table does not list
    // yet, ascending by number (gaps allowed); nothing pending - nothing
    // executes. The order is by number, not by time: a number
    // registered below an already applied one runs at the next call.
    // Applied versions no registered migration answers for are left
    // alone - MigrateDown is the one that refuses them
    procedure MigrateUp;
    // Undoes the applied migrations above AToVersion, descending, each
    // through its own down operators and transaction. The whole range
    // is vetted before the first operator runs: a migration without
    // down operators, or an applied version nothing is registered for,
    // refuses with its number and name, and nothing is undone. A target
    // above the newest applied version undoes nothing, and so does a
    // database without the version table - left as it is, no table is
    // created for a no-op. A negative target is refused: 0 is the base
    procedure MigrateDown(const AToVersion: Integer);
    // One DDL statement under the migrator's own transaction - the path
    // of CreateTable and of one-off schema work. A blank statement is
    // refused before the database is touched. A failing statement rolls
    // back and the driver's exception passes through as it is (a
    // failing migration is the one wrapped into EdMigrator with its
    // number and name)
    procedure ExecuteDdl(const ASql: string);
    // The schema diff: every table the database misses is created, every
    // missing column of an existing table is added - nothing else is
    // compared or changed. The whole plan is vetted before the first
    // statement executes (the discipline of MigrateDown): the defs
    // render first (a non-plain table name, an empty column list and an
    // unmapped column are refused before anything runs), then the
    // existing schema is read. A column that is there under a declared
    // type that reads differently is refused with both declarations -
    // the diff does not alter a column type (SQLite cannot, the servers
    // are not asked to), and a silent bypass would break the mapping of
    // the read path. Each statement runs through
    // ExecuteDdl with its
    // own transaction: a failing one stops the run, the statements
    // before it stay applied. Nothing to do - nothing executes (the
    // schema look is a SELECT, an up-to-date schema runs no statement at
    // all, so the call is idempotent). The diff is additive and
    // idempotent by design, NOT NULL/PK drifts and extra columns of the
    // database are deliberately not compared: constraints do not ALTER,
    // and a table may carry more than the entity maps. An added column
    // is bare - a NOT NULL ADD COLUMN without a default refuses on the
    // non-empty tables of SQLite and PostgreSQL, MySQL would fill its
    // own defaults behind the diff's back - so existing rows read NULL:
    // zero values for the ordinary properties, HasValue=False for the
    // wrappers
    procedure EnsureSchema(const ATables: array of TdTableDef;
      const AFieldQuote: String = '');
    // The same diff without executing: the statements EnsureSchema would
    // run, in its order - a TStringList the caller frees. Reads the
    // schema the same way (a SELECT), executes nothing
    function PlanSchema(const ATables: array of TdTableDef;
      const AFieldQuote: String = ''): TStringList;
    // Refuses every connector type but the three supported dialects:
    // the classification is by substring into SQLite, PostgreSQL and
    // MySQL (like LastInsertIdSql does - the registered types are
    // driver dependent), anything else raises with its name
    class procedure CheckDialectSupported(const AConnectorType: string);
    // The SELECT that answers the version table's presence, per dialect
    // - the look is a SELECT, nothing executes (golden-tested): SQLite
    // looks into sqlite_master, PostgreSQL and MySQL into
    // information_schema.tables bound to the database in force (the
    // current schema on PostgreSQL, DATABASE() on MySQL) and to real
    // tables - a same-named table of another schema or a view answers
    // nothing
    class function VersionTableExistsSql(const ADialect: TdSqlDialect): string;
    // The SELECT that answers a table's presence for the schema diff,
    // per dialect - the generic twin of VersionTableExistsSql: the same
    // scoping, the :table_name parameter instead of :version_table
    class function TableExistsSql(const ADialect: TdSqlDialect): string;
    // The statement that reads a table's columns for the schema diff,
    // per dialect: the SQLite pragma carries the name in its text (a
    // plain identifier the def render has already enforced), the
    // servers answer through information_schema.columns bound to
    // :table_name and to the database in force (current_schema() on
    // PostgreSQL, DATABASE() on MySQL, like the version table look), in
    // the table's own column order - the catalog answers the type as
    // the server canonicalises it (integer, double precision,
    // timestamp without time zone, tinyint), not as it was declared
    class function TableColumnsSql(const ADialect: TdSqlDialect;
      const ATableName: string): string;
    // The CREATE TABLE of the version table, per dialect: the name
    // quoted the dialect's way (double quotes, MySQL backticks), the
    // version INTEGER/INT PRIMARY KEY - the versions are inserted
    // explicitly, no generated key - and name TEXT NOT NULL
    class function VersionTableDdl(const ADialect: TdSqlDialect;
      const ATableName: string): string;
    // The name as the dialect's SQL quotes it: double quotes on SQLite
    // and PostgreSQL, backticks on MySQL - the name in force is a plain
    // identifier already, a reserved word included
    class function QuotedIdentifier(const AName: string;
      const ADialect: TdSqlDialect): string;
    property Connection: T1 read FConnection;
    // The version table: name configurable, columns fixed (version
    // INTEGER PRIMARY KEY, name TEXT NOT NULL). Only a plain identifier
    // is taken - letters, digits and underscores, no digit first;
    // anything else, an empty name included, is refused with EdMigrator
    // and the name in force stays. The migrator quotes the name in its
    // own SQL, so a reserved word works
    property VersionTableName: string read FVersionTableName
      write SetVersionTableName;
    // The codec of the underlying query, like the OPFs expose it - the
    // version names are the exception, they travel raw (see above)
    property UseUtf8: Boolean read GetUseUtf8 write SetUseUtf8;
  end;

implementation

{ TdMigration }

constructor TdMigration.Create(ANumber: Integer; const AName: string;
  AUp: TStrings; ADown: TStrings);
begin
  inherited Create;
  if AUp = nil then
    raise EdMigrator.Create('Migration up operators are required.');
  FNumber := ANumber;
  FName := AName;
  FUp := TStringList.Create;
  FUp.Assign(AUp);
  if ADown <> nil then
  begin
    FDown := TStringList.Create;
    FDown.Assign(ADown);
  end;
end;

destructor TdMigration.Destroy;
begin
  FUp.Free;
  FDown.Free;
  inherited Destroy;
end;

function TdMigration.HasDown: Boolean;
var
  I: Integer;
begin
  Result := FDown <> nil;
  if not Result then
    Exit;
  for I := 0 to Pred(FDown.Count) do
    if Trim(FDown[I]) <> '' then
      Exit(True);
  Result := False;
end;

{ TdGMigrator }

constructor TdGMigrator.Create(AConnection: T1);
begin
  inherited Create(AConnection);
  FConnection := AConnection;
  // the query is owned by this migrator, like the OPF owns its one (see
  // TdGOpf.InitConnection): the connection can never free it behind a
  // still-living migrator's back
  FQuery := T2.Create(Self, AConnection);
  FMigrations := TdMigrationList.Create;
  FVersionTableName := 'schema_version';
end;

destructor TdGMigrator.Destroy;
begin
  FMigrations.Free;
  FQuery.Free;
  inherited Destroy;
end;

function TdGMigrator.GetUseUtf8: Boolean;
begin
  Result := FQuery.UseUtf8;
end;

procedure TdGMigrator.SetUseUtf8(const AValue: Boolean);
begin
  FQuery.UseUtf8 := AValue;
end;

procedure TdGMigrator.SetVersionTableName(const AValue: string);
begin
  // the name goes into the SQL four times over, quoted - and still a
  // plain identifier only, it is data elsewhere (the sqlite_master look
  // compares it unquoted): a space or a quote is refused here instead
  // of confusing the two, an empty name as well, which used to be
  // ignored and left the previous name in force. The rule itself is
  // the one of the library (dIsPlainIdentifier), the message stays
  // this layer's
  if AValue = '' then
    raise EdMigrator.Create('VersionTableName must not be empty.');
  if not dUtils.dIsPlainIdentifier(AValue) then
    raise EdMigrator.CreateFmt(
      'VersionTableName "%s" is not a plain identifier: letters, ' +
      'digits and underscores only, no digit first.', [AValue]);
  FVersionTableName := LowerCase(AValue);
end;

function TdGMigrator.QuotedVersionTable: string;
begin
  // the name in force is a plain identifier already (SetVersionTableName),
  // a reserved word included
  Result := QuotedIdentifier(FVersionTableName, FDialect);
end;

class function TdGMigrator.QuotedIdentifier(const AName: string;
  const ADialect: TdSqlDialect): string;
begin
  // double quotes are SQLite's and PostgreSQL's identifier quote,
  // backticks MySQL's
  if ADialect = dialectMySQL then
    Result := '`' + AName + '`'
  else
    Result := '"' + AName + '"';
end;

class procedure TdGMigrator.CheckDialectSupported(
  const AConnectorType: string);
var
  D: TdSqlDialect;
begin
  if not dDialectOfConnector(AConnectorType, D) then
    raise EdMigrator.CreateFmt(
      'DDL and migrations support SQLite, PostgreSQL and MySQL only ' +
      '(connector type "%s").', [AConnectorType]);
end;

class function TdGMigrator.VersionTableExistsSql(
  const ADialect: TdSqlDialect): string;
begin
  // the look is a SELECT in every dialect: a migrator run over an
  // up-to-date schema executes no statement at all. The table name
  // travels as the :version_table parameter. The server looks are
  // scoped to the database in force and to real tables: another
  // schema's same-named table, a view included, must not pass for the
  // version table - the CREATE of EnsureVersionTable lands in the
  // default schema, the look answers that schema alone
  case ADialect of
    dialectSQLite:
      Result := 'SELECT name FROM sqlite_master WHERE type = ''table''' +
        ' AND name = :version_table';
    dialectPostgres:
      // current_schema() - and BASE TABLE, information_schema carries
      // the views in the same listing
      Result := 'SELECT table_name FROM information_schema.tables' +
        ' WHERE table_name = :version_table' +
        ' AND table_schema = current_schema()' +
        ' AND table_type = ''BASE TABLE''';
    dialectMySQL:
      // DATABASE() - and BASE TABLE, information_schema carries the
      // views in the same listing
      Result := 'SELECT table_name FROM information_schema.tables' +
        ' WHERE table_name = :version_table' +
        ' AND table_schema = DATABASE()' +
        ' AND table_type = ''BASE TABLE''';
  else
    Result := '';
  end;
end;

class function TdGMigrator.VersionTableDdl(const ADialect: TdSqlDialect;
  const ATableName: string): string;
begin
  // the versions are inserted explicitly (InsertVersion), so the key
  // carries no generation clause on any dialect; MySQL takes INT and
  // quotes its identifiers with backticks
  if ADialect = dialectMySQL then
    Result := 'CREATE TABLE IF NOT EXISTS ' +
      QuotedIdentifier(ATableName, ADialect) +
      ' (version INT PRIMARY KEY, name TEXT NOT NULL)'
  else
    Result := 'CREATE TABLE IF NOT EXISTS ' +
      QuotedIdentifier(ATableName, ADialect) +
      ' (version INTEGER PRIMARY KEY, name TEXT NOT NULL)';
end;

procedure TdGMigrator.CheckEntry(const AMethod: string);
begin
  if FConnection = nil then
    raise EdMigrator.CreateFmt('"%s" requires a connection.', [AMethod]);
  CheckDialectSupported(FConnection.ConnectorType);
  // the dialect in force until the next entry: the version table SQL
  // and the quoting follow it
  dDialectOfConnector(FConnection.ConnectorType, FDialect);
  if FConnection.InTransaction and FConnection.ExplicitTransaction then
    raise EdMigrator.CreateFmt('"%s" must not run inside an explicit ' +
      'transaction: every migration commits its own transaction, a ' +
      'rollback could not keep to the failed one alone.', [AMethod]);
end;

procedure TdGMigrator.ExecStatement(const ASql: string);
begin
  FQuery.Close;
  FQuery.SQL.Text := ASql;
  FQuery.Execute;
end;

procedure TdGMigrator.InsertVersion(ANumber: Integer; const AName: string);
begin
  FQuery.Close;
  FQuery.SQL.Text := 'INSERT INTO ' + QuotedVersionTable +
    ' (version, name) VALUES (:version, :name)';
  FQuery.Param('version').AsInteger := ANumber;
  FQuery.Param('name').AsString := AName;
  FQuery.Execute;
end;

procedure TdGMigrator.DeleteVersion(ANumber: Integer);
begin
  FQuery.Close;
  FQuery.SQL.Text := 'DELETE FROM ' + QuotedVersionTable +
    ' WHERE version = :version';
  FQuery.Param('version').AsInteger := ANumber;
  FQuery.Execute;
end;

procedure TdGMigrator.ReadAppliedVersions(
  AVersions: specialize TFPGList<Integer>);
begin
  FQuery.Close;
  FQuery.SQL.Text := 'SELECT version FROM ' + QuotedVersionTable +
    ' ORDER BY version';
  FQuery.Open;
  while not FQuery.EoF do
  begin
    AVersions.Add(FQuery.Field('version').AsInteger);
    FQuery.Next;
  end;
  FQuery.Close;
end;

function TdGMigrator.TableExists(const ATableName: string): Boolean;
begin
  // the look is a SELECT in every dialect (TableExistsSql of the
  // dialect in force): a diff over an up-to-date schema executes no
  // statement at all
  FQuery.Close;
  FQuery.SQL.Text := TableExistsSql(FDialect);
  FQuery.Param('table_name').AsString := ATableName;
  FQuery.Open;
  Result := not FQuery.IsEmpty;
  FQuery.Close;
end;

function TdGMigrator.VersionTableExists: Boolean;
begin
  // the look is a SELECT (VersionTableExistsSql of the dialect in
  // force): a migrator run over an up-to-date schema executes no
  // statement at all (MigrateUp twice runs the CREATE once)
  FQuery.Close;
  FQuery.SQL.Text := VersionTableExistsSql(FDialect);
  FQuery.Param('version_table').AsString := FVersionTableName;
  FQuery.Open;
  Result := not FQuery.IsEmpty;
  FQuery.Close;
end;

class function TdGMigrator.TableExistsSql(
  const ADialect: TdSqlDialect): string;
begin
  // the look is a SELECT in every dialect: a diff over an up-to-date
  // schema executes no statement at all. The server looks are scoped to
  // the database in force and to real tables, exactly like the version
  // table's look is - another schema's same-named table, a view
  // included, must not pass for the table the def names
  case ADialect of
    dialectSQLite:
      Result := 'SELECT name FROM sqlite_master WHERE type = ''table''' +
        ' AND name = :table_name';
    dialectPostgres:
      // current_schema() - and BASE TABLE, information_schema carries
      // the views in the same listing
      Result := 'SELECT table_name FROM information_schema.tables' +
        ' WHERE table_name = :table_name' +
        ' AND table_schema = current_schema()' +
        ' AND table_type = ''BASE TABLE''';
    dialectMySQL:
      // DATABASE() - and BASE TABLE, information_schema carries the
      // views in the same listing
      Result := 'SELECT table_name FROM information_schema.tables' +
        ' WHERE table_name = :table_name' +
        ' AND table_schema = DATABASE()' +
        ' AND table_type = ''BASE TABLE''';
  else
    Result := '';
  end;
end;

class function TdGMigrator.TableColumnsSql(const ADialect: TdSqlDialect;
  const ATableName: string): string;
begin
  case ADialect of
    dialectSQLite:
      // the pragma carries the name in its text - it is a plain
      // identifier, the def render has already enforced that before the
      // read is reached
      Result := 'PRAGMA table_info(' + ATableName + ')';
    dialectPostgres:
      // current_schema() - the columns of the schema the CREATE lands
      // in, in the table's own order
      Result := 'SELECT column_name, data_type FROM information_schema.columns' +
        ' WHERE table_name = :table_name' +
        ' AND table_schema = current_schema()' +
        ' ORDER BY ordinal_position';
    dialectMySQL:
      // DATABASE() - likewise
      Result := 'SELECT column_name, data_type FROM information_schema.columns' +
        ' WHERE table_name = :table_name' +
        ' AND table_schema = DATABASE()' +
        ' ORDER BY ordinal_position';
  else
    Result := '';
  end;
end;

procedure TdGMigrator.ReadTableColumns(const ATableName: string;
  ANames, ATypes: TStringList);
var
  NameCol, TypeCol: string;
begin
  // the pragma answers the columns the table carries: their names in
  // the declared case and their declared types; the catalog look
  // answers the same per column, the type as the server canonicalises
  // it. The pragma carries the name in its text (a plain identifier the
  // def render refuses anything else before any statement is built),
  // the catalog look binds it
  FQuery.Close;
  FQuery.SQL.Text := TableColumnsSql(FDialect, ATableName);
  if FDialect = dialectSQLite then
  begin
    NameCol := 'name';
    TypeCol := 'type';
  end
  else
  begin
    FQuery.Param('table_name').AsString := ATableName;
    NameCol := 'column_name';
    TypeCol := 'data_type';
  end;
  FQuery.Open;
  while not FQuery.EoF do
  begin
    ANames.Add(LowerCase(FQuery.Field(NameCol).AsString));
    ATypes.Add(UpperCase(Trim(FQuery.Field(TypeCol).AsString)));
    FQuery.Next;
  end;
  FQuery.Close;
end;

procedure TdGMigrator.EnsureVersionTable;
begin
  if not VersionTableExists then
    ExecuteDdl(VersionTableDdl(FDialect, FVersionTableName));
end;

function TdGMigrator.MigrationOf(ANumber: Integer): TdMigration;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Pred(FMigrations.Count) do
    if FMigrations[I].Number = ANumber then
      Exit(FMigrations[I]);
end;

procedure TdGMigrator.RunMigration(AMigration: TdMigration; ADown: Boolean);
var
  I: Integer;
  Statements: TStrings;
  RollbackError: string;
begin
  if ADown then
    Statements := AMigration.FDown
  else
    Statements := AMigration.FUp;
  FConnection.StartTransaction;
  try
    // blank lines are readability, not operators: they never reach
    // the database
    for I := 0 to Pred(Statements.Count) do
      if Trim(Statements[I]) <> '' then
        ExecStatement(Statements[I]);
    if ADown then
      DeleteVersion(AMigration.Number)
    else
      InsertVersion(AMigration.Number, AMigration.Name);
    FConnection.Commit;
  except
    on E: Exception do
    begin
      // the migration answers for its own transaction only: the caller's
      // work outside it is not the migrator's to undo (and an explicit
      // caller transaction was refused at the entry)
      RollbackAfterFailure(RollbackError);
      // the driver's reason leads, a failing rollback is reported
      // alongside it - never instead of it
      if RollbackError = '' then
        raise EdMigrator.CreateFmt('Migration %d "%s" failed: %s',
          [AMigration.Number, AMigration.Name, E.Message]);
      raise EdMigrator.CreateFmt('Migration %d "%s" failed: %s ' +
        '(the rollback failed too: %s)',
        [AMigration.Number, AMigration.Name, E.Message, RollbackError]);
    end;
  end;
end;

procedure TdGMigrator.RegisterMigration(ANumber: Integer;
  const AName: string; AUp: TStrings; ADown: TStrings);
var
  M: TdMigration;
  At: Integer;
begin
  // 0 is the base version - the one without migrations, the floor of
  // MigrateDown - and nothing below it is a migration: a number that
  // low would be applied but never undone
  if ANumber <= 0 then
    raise EdMigrator.CreateFmt(
      'Migration number must be 1 or higher: 0 is the base version, ' +
      'the one without migrations (got %d).', [ANumber]);
  if MigrationOf(ANumber) <> nil then
    raise EdMigrator.CreateFmt('Migration %d is already registered ("%s").',
      [ANumber, MigrationOf(ANumber).Name]);
  M := TdMigration.Create(ANumber, AName, AUp, ADown);
  // keep the list sorted by number: MigrateUp applies ascending no
  // matter the registration order, gaps allowed
  At := 0;
  while (At < FMigrations.Count) and (FMigrations[At].Number < ANumber) do
    Inc(At);
  FMigrations.Insert(At, M);
end;

procedure TdGMigrator.RollbackAfterFailure(out AError: string);
begin
  AError := '';
  try
    if FConnection.InTransaction then
      FConnection.Rollback;
  except
    // the error that brought the caller here is the one to report; the
    // rollback's own failure goes alongside it, never instead of it
    on E: Exception do
      AError := E.Message;
  end;
end;

function TdGMigrator.UndoableMigration(ANumber: Integer): TdMigration;
begin
  Result := MigrationOf(ANumber);
  if Result = nil then
    raise EdMigrator.CreateFmt('Applied migration %d is not registered.',
      [ANumber]);
  // a missing list and an empty one are the same thing here: both
  // leave the schema in place while the version row would go
  if not Result.HasDown then
    raise EdMigrator.CreateFmt('Migration %d "%s" has no down ' +
      'operators to undo it.', [Result.Number, Result.Name]);
end;

procedure TdGMigrator.MigrateUp;
var
  Applied: TdVersionNumbers;
  I: Integer;
begin
  CheckEntry('MigrateUp');
  EnsureVersionTable;
  Applied := TdVersionNumbers.Create;
  try
    ReadAppliedVersions(Applied);
    for I := 0 to Pred(FMigrations.Count) do
      if Applied.IndexOf(FMigrations[I].Number) = -1 then
        RunMigration(FMigrations[I], False);
  finally
    Applied.Free;
  end;
end;

procedure TdGMigrator.MigrateDown(const AToVersion: Integer);
var
  Applied: TdVersionNumbers;
  Undo: TdMigrationList;
  I: Integer;
begin
  CheckEntry('MigrateDown');
  // 0 is the base version: there is nothing below it to undo down to
  if AToVersion < 0 then
    raise EdMigrator.Create('MigrateDown: the target version must be 0 or ' +
      'higher - 0 is the base version, the one without migrations.');
  // nothing applied, nothing to undo: a database without the version
  // table is left as it is, no table is created for a no-op (MigrateUp
  // is the one that creates it)
  if not VersionTableExists then
    Exit;
  Applied := TdVersionNumbers.Create;
  // holds the vetted migrations in the order of the descent; not their
  // owner - the registered list is
  Undo := TdMigrationList.Create(False);
  try
    ReadAppliedVersions(Applied);
    // the whole range is vetted before the first down operator runs: a
    // migration that cannot be undone would otherwise stop the descent
    // halfway, the newer ones already gone
    for I := Pred(Applied.Count) downto 0 do
      if Applied[I] > AToVersion then
        Undo.Add(UndoableMigration(Applied[I]));
    // descending: the newest applied version first, stop below the
    // target (the list is ascending) - Undo is in descent order already
    for I := 0 to Pred(Undo.Count) do
      RunMigration(Undo[I], True);
  finally
    Undo.Free;
    Applied.Free;
  end;
end;

procedure TdGMigrator.ExecuteDdl(const ASql: string);
var
  RollbackError: string;
begin
  CheckEntry('ExecuteDdl');
  // a blank statement never reaches the database (Build over a nil
  // table leaves one, say)
  if Trim(ASql) = '' then
    raise EdMigrator.Create('ExecuteDdl: the statement must not be empty.');
  FConnection.StartTransaction;
  try
    ExecStatement(ASql);
    FConnection.Commit;
  except
    on E: Exception do
    begin
      RollbackAfterFailure(RollbackError);
      // the driver's exception as it is - unless the rollback failed
      // too, then a named error carries both reasons
      if RollbackError = '' then
        raise;
      raise EdMigrator.CreateFmt('ExecuteDdl failed: %s (the rollback ' +
        'failed too: %s)', [E.Message, RollbackError]);
    end;
  end;
end;

{ TdGMigrator - the schema diff }

class function TdGMigrator.AffinityClassOf(const AWord: string): string;
var
  U: string;
begin
  U := UpperCase(Trim(AWord));
  if U = '' then
    Exit('BLOB');
  if Pos('INT', U) > 0 then
    Exit('INTEGER');
  if (Pos('CHAR', U) > 0) or (Pos('CLOB', U) > 0) or (Pos('TEXT', U) > 0) then
    Exit('TEXT');
  if Pos('BLOB', U) > 0 then
    Exit('BLOB');
  if (Pos('REAL', U) > 0) or (Pos('FLOA', U) > 0) or (Pos('DOUB', U) > 0) then
    Exit('REAL');
  Result := 'NUMERIC';
end;

class function TdGMigrator.IsDateFamilyWord(const AWord: string): Boolean;
var
  U: string;
begin
  U := UpperCase(Trim(AWord));
  Result := (Pos('DATE', U) = 1) or (Pos('TIME', U) = 1);
end;

class function TdGMigrator.SameDeclaredType(
  const ADeclared, AWanted: string;
  const ADialect: TdSqlDialect): Boolean;
var
  W: string;
begin
  // the date/time family travels together on every dialect: the words
  // DATE and TIME start - and their tails with them, TIMESTAMP
  // included - key the field kind of the result set, and the canonical
  // catalog words of the servers carry the same prefixes ('timestamp
  // without time zone' on PostgreSQL, DATETIME on MySQL). A word of
  // another family refuses even where the affinity classes would match
  if IsDateFamilyWord(ADeclared) <> IsDateFamilyWord(AWanted) then
    Exit(False);
  if IsDateFamilyWord(ADeclared) then
    Exit(True);
  // MySQL stores a BOOLEAN column as TINYINT and answers its catalog
  // with the stored type: the def's boolean is normalised onto it
  // before the classes are compared, so a schema the diff itself
  // created does not refuse its own second run
  if (ADialect = dialectMySQL) and (UpperCase(Trim(AWanted)) = 'BOOLEAN') then
    W := 'TINYINT'
  else
    W := AWanted;
  Result := AffinityClassOf(ADeclared) = AffinityClassOf(W);
end;

function TdGMigrator.PlanSchema(const ATables: array of TdTableDef;
  const AFieldQuote: String): TStringList;
var
  Def: TdTableDef;
  CreateSql: string;
  ExistingNames, ExistingTypes: TStringList;
  I, J, At: Integer;
  Declared, Wanted, CannotAlter: string;
begin
  CheckEntry('PlanSchema');
  Result := TStringList.Create;
  try
    ExistingNames := TStringList.Create;
    ExistingTypes := TStringList.Create;
    try
      // the whole plan is vetted before EnsureSchema executes anything:
      // the defs render first (a non-plain table name, an empty column
      // list, an unmapped column refuse here), then the existing schema
      // is read and compared
      for I := 0 to High(ATables) do
      begin
        Def := ATables[I];
        CreateSql := TdCreateTableSql.Render(Def, FDialect, False,
          AFieldQuote);
        if not TableExists(Def.Name) then
          // the absence is checked - no IF NOT EXISTS on purpose: the
          // statement is only built for a table the look did not find
          Result.Add(CreateSql)
        else
        begin
          ExistingNames.Clear;
          ExistingTypes.Clear;
          ReadTableColumns(Def.Name, ExistingNames, ExistingTypes);
          for J := 0 to High(Def.Columns) do
          begin
            At := ExistingNames.IndexOf(LowerCase(Def.Columns[J].Name));
            if At < 0 then
              // a bare column: SQLite refuses NOT NULL ADD COLUMN without
              // a default on a non-empty table (PostgreSQL fails it too,
              // MySQL would fill its own defaults behind the diff's
              // back), and an added column that ignored its own NOT NULL
              // would not converge - existing rows read NULL (zero
              // values, HasValue=False at wrappers)
              Result.Add('ALTER TABLE ' + Def.Name + ' ADD COLUMN ' +
                AFieldQuote + LowerCase(Def.Columns[J].Name) + AFieldQuote +
                ' ' + dUtils.dColumnTypeSql(Def.Columns[J].Kind, FDialect))
            else
            begin
              // the declared type decides how the read path reads the
              // field back (AsDateTime on a REAL column is refused): the
              // two words are equal when they read the same way back on
              // the dialect in force - the affinity classes match (an
              // INTEGER column reads the def's INTEGER, TINYINT, BIGINT
              // alike, TEXT accepts the database's varchar(100), the
              // servers' integer, bigint, character varying), and the
              // date/time family travels together, its field kind keying
              // on the declared word itself (the servers' catalog
              // answers it canonically: 'timestamp without time zone' on
              // PostgreSQL, tinyint for a MySQL boolean column). A drift
              // refuses with both declarations - the diff does not
              // alter a column type, and a silent bypass would break the
              // mapping (the comparison is case-insensitive, like the
              // names')
              Declared := ExistingTypes[At];
              Wanted := UpperCase(dUtils.dColumnTypeSql(
                Def.Columns[J].Kind, FDialect));
              if not SameDeclaredType(Declared, Wanted, FDialect) then
              begin
                if FDialect = dialectSQLite then
                  CannotAlter := 'SQLite cannot alter a column type.'
                else
                  CannotAlter := 'the diff does not alter column types.';
                raise EdMigrator.CreateFmt(
                  'Column "%s" of table "%s" is declared "%s" in the ' +
                  'database but "%s" in the definition: %s',
                  [Def.Columns[J].Name, Def.Name, Declared, Wanted,
                  CannotAlter]);
              end;
            end;
          end;
        end;
      end;
    finally
      ExistingNames.Free;
      ExistingTypes.Free;
    end;
  except
    // a refused plan answers nothing: the half-built list is freed
    // instead of handed out - the caller cannot free what it did not
    // get
    Result.Free;
    raise;
  end;
end;

procedure TdGMigrator.EnsureSchema(const ATables: array of TdTableDef;
  const AFieldQuote: String);
var
  Statements: TStringList;
  I: Integer;
begin
  CheckEntry('EnsureSchema');
  // PlanSchema vets everything - the renders and the schema reads -
  // before the first statement executes; each statement runs through
  // ExecuteDdl with its own transaction, a failing one stops the run and
  // the statements before it stay applied
  Statements := PlanSchema(ATables, AFieldQuote);
  try
    for I := 0 to Pred(Statements.Count) do
      ExecuteDdl(Statements[I]);
  finally
    Statements.Free;
  end;
end;

end.
