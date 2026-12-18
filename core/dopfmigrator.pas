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
  Classes, SysUtils, FGL, dClasses;

type
  EdMigrator = class(EdException);

  { TdMigration - one registered migration: its number (the version it
    brings the schema to), a name that makes errors and the version table
    readable, the up operators and, optionally, the down ones. The lists
    are copied at registration - the caller keeps and reuses its objects
    (build one list, register it under several migrators). Blank lines
    are readability, not operators: an up list without an operator is a
    marker migration (it records its version and runs nothing), a down
    list without one cannot undo anything - MigrateDown refuses it like
    a missing one }
  TdMigration = class(TdObject)
  private
    FNumber: Integer;
    FName: string;
    // TStrings, not TStringList: a direct property read specifier needs
    // the exact type (FPC), the lists live and die as TStringList anyway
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
    property Up: TStrings read FUp;
    property Down: TStrings read FDown;
  end;

  // Named specializations (FPC): inline specialize spellings would
  // duplicate the identifier between field, signature and locals
  TdMigrationList = specialize TFPGObjectList<TdMigration>;
  TdVersionNumbers = specialize TFPGList<Integer>;

  { TdGMigrator - versioned schema migrations over the connection T1
    through the query T2 (the same statement path the OPFs use, no new
    way into the database). The version table (VersionTableName, default
    schema_version: columns version INTEGER PRIMARY KEY, name TEXT NOT
    NULL; the name reaches the SQL unquoted, so it must be a plain
    identifier) records every applied number; MigrateUp applies the
    registered migrations the table does not list yet, each in its OWN
    transaction - operators, then the version row, one COMMIT: a
    migration that fails rolls back alone and the error names its number
    and name, the younger ones stay applied. MigrateDown undoes down to
    a version, only over migrations that carry down operators, and
    vets the whole range before the first operator runs: a migration it
    cannot undo refuses by number and name with nothing undone. A
    rollback that fails itself never hides the error that caused it.
    Every operator runs through the query and so under the transaction
    contract of the connection: an explicit transaction of the caller is
    refused (a rollback could not keep to the failed migration alone),
    an implicit one a read left open is adopted and committed with the
    migration's own work. Migration operators carry no parameters and
    the migration names travel through the driver as raw strings - keep
    them ASCII (UseUtf8 does not extend to them). SQLite only: the
    dialect check refuses every other connector type with a named
    error. Concurrent migrations of several processes are not supported
    - like the README says, a limitation, not a task }
  generic TdGMigrator<T1, T2> = class(TdComponent)
  private
    FConnection: T1;
    FQuery: T2;
    FMigrations: TdMigrationList; // sorted by number
    FVersionTableName: string;
    function GetUseUtf8: Boolean;
    procedure SetUseUtf8(const AValue: Boolean);
    procedure SetVersionTableName(const AValue: string);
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
    // Creates the version table when it does not exist (its own
    // transaction through ExecuteDdl); the existence look is a SELECT
    // against sqlite_master, so a repeated MigrateUp executes nothing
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
  public
    // The connection stays the component owner: the migrator dies with
    // it, the historical behavior of the OPF constructors
    constructor Create(AConnection: T1); reintroduce;
    destructor Destroy; override;
    // Copies AUp (and ADown when given) into a new TdMigration; a number
    // already registered is refused - one migration per version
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
    // refuses with its number and name, and nothing is undone
    procedure MigrateDown(const AToVersion: Integer);
    // One DDL statement under the migrator's own transaction - the path
    // of CreateTable and of one-off schema work. A blank statement is
    // refused before the database is touched. A failing statement rolls
    // back and the driver's exception passes through as it is (a
    // failing migration is the one wrapped into EdMigrator with its
    // number and name)
    procedure ExecuteDdl(const ASql: string);
    // Refuses every connector type but sqlite: the DDL and the version
    // table speak SQLite (the classification is by substring, like
    // LastInsertIdSql does - the registered types are driver dependent)
    class procedure CheckDialectSupported(const AConnectorType: string);
    property Connection: T1 read FConnection;
    // The version table: name configurable, columns fixed (version
    // INTEGER PRIMARY KEY, name TEXT NOT NULL). The name reaches the
    // SQL unquoted, so only a plain identifier is taken - letters,
    // digits and underscores, no digit first; anything else, an empty
    // name included, is refused with EdMigrator and the name in force
    // stays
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
var
  I: Integer;
begin
  // the name reaches the SQL unquoted, four times over: only a plain
  // identifier may, so a space, a quote or a semicolon is refused here
  // instead of being executed - an empty name as well, which used to
  // be ignored and left the previous name in force
  if AValue = '' then
    raise EdMigrator.Create('VersionTableName must not be empty.');
  for I := 1 to Length(AValue) do
    if not (AValue[I] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) or
      ((I = 1) and (AValue[I] in ['0'..'9'])) then
      raise EdMigrator.CreateFmt(
        'VersionTableName "%s" is not a plain identifier: letters, ' +
        'digits and underscores only, no digit first.', [AValue]);
  FVersionTableName := LowerCase(AValue);
end;

class procedure TdGMigrator.CheckDialectSupported(
  const AConnectorType: string);
begin
  if Pos('sqlite', LowerCase(AConnectorType)) = 0 then
    raise EdMigrator.CreateFmt(
      'DDL and migrations support SQLite only (connector type "%s").',
      [AConnectorType]);
end;

procedure TdGMigrator.CheckEntry(const AMethod: string);
begin
  if FConnection = nil then
    raise EdMigrator.CreateFmt('"%s" requires a connection.', [AMethod]);
  CheckDialectSupported(FConnection.ConnectorType);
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
  FQuery.SQL.Text := 'INSERT INTO ' + FVersionTableName +
    ' (version, name) VALUES (:version, :name)';
  FQuery.Param('version').AsInteger := ANumber;
  FQuery.Param('name').AsString := AName;
  FQuery.Execute;
end;

procedure TdGMigrator.DeleteVersion(ANumber: Integer);
begin
  FQuery.Close;
  FQuery.SQL.Text := 'DELETE FROM ' + FVersionTableName +
    ' WHERE version = :version';
  FQuery.Param('version').AsInteger := ANumber;
  FQuery.Execute;
end;

procedure TdGMigrator.ReadAppliedVersions(
  AVersions: specialize TFPGList<Integer>);
begin
  FQuery.Close;
  FQuery.SQL.Text := 'SELECT version FROM ' + FVersionTableName +
    ' ORDER BY version';
  FQuery.Open;
  while not FQuery.EoF do
  begin
    AVersions.Add(FQuery.Field('version').AsInteger);
    FQuery.Next;
  end;
  FQuery.Close;
end;

procedure TdGMigrator.EnsureVersionTable;
var
  Exists: Boolean;
begin
  // the look is a SELECT: a migrator run over an up-to-date schema
  // executes no statement at all (MigrateUp twice runs the CREATE once)
  FQuery.Close;
  FQuery.SQL.Text := 'SELECT name FROM sqlite_master WHERE type = ''table''' +
    ' AND name = :version_table';
  FQuery.Param('version_table').AsString := FVersionTableName;
  FQuery.Open;
  Exists := not FQuery.IsEmpty;
  FQuery.Close;
  if not Exists then
    ExecuteDdl('CREATE TABLE IF NOT EXISTS ' + FVersionTableName +
      ' (version INTEGER PRIMARY KEY, name TEXT NOT NULL)');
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
    Statements := AMigration.Down
  else
    Statements := AMigration.Up;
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
  I: Integer;
begin
  CheckEntry('MigrateDown');
  EnsureVersionTable;
  Applied := TdVersionNumbers.Create;
  try
    ReadAppliedVersions(Applied);
    // the whole range is vetted before the first down operator runs: a
    // migration that cannot be undone would otherwise stop the descent
    // halfway, the newer ones already gone
    for I := Pred(Applied.Count) downto 0 do
      if Applied[I] > AToVersion then
        UndoableMigration(Applied[I]);
    // descending: undo the newest applied version first, stop below the
    // target (the list is ascending); the vetting above has passed, so
    // nothing refuses anymore on the way down
    for I := Pred(Applied.Count) downto 0 do
      if Applied[I] > AToVersion then
        RunMigration(UndoableMigration(Applied[I]), True);
  finally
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

end.
