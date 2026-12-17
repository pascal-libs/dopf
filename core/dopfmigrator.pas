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
    (build one list, register it under several migrators) }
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
    NULL) records every applied number; MigrateUp applies the registered
    migrations the table does not list yet, each in its OWN transaction
    - operators, then the version row, one COMMIT: a migration that
    fails rolls back alone and the error names its number and name, the
    younger ones stay applied. MigrateDown undoes down to a version,
    only over migrations that carry down operators. Every operator runs
    through the query and so under the transaction contract of the
    connection: an explicit transaction of the caller is refused (a
    rollback could not keep to the failed migration alone), an implicit
    one a read left open is adopted and committed with the migration's
    own work. Migration operators carry no parameters and the migration
    names travel through the driver as raw strings - keep them ASCII
    (UseUtf8 does not extend to them). SQLite only: the dialect check
    refuses every other connector type with a named error. Concurrent
    migrations of several processes are not supported - like the README
    says, a limitation, not a task }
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
    // The registered migration of ANumber or nil
    function MigrationOf(ANumber: Integer): TdMigration;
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
    // executes
    procedure MigrateUp;
    // Undoes the applied migrations above AToVersion, descending, each
    // through its own down operators and transaction; a migration
    // without down operators refuses with its number and name
    procedure MigrateDown(const AToVersion: Integer);
    // One DDL statement under the migrator's own transaction - the path
    // of CreateTable and of one-off schema work
    procedure ExecuteDdl(const ASql: string);
    // Refuses every connector type but sqlite: the DDL and the version
    // table speak SQLite (the classification is by substring, like
    // LastInsertIdSql does - the registered types are driver dependent)
    class procedure CheckDialectSupported(const AConnectorType: string);
    property Connection: T1 read FConnection;
    // The version table: name configurable, columns fixed (version
    // INTEGER PRIMARY KEY, name TEXT NOT NULL)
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
  if Trim(AValue) = '' then
    Exit;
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
begin
  if ADown then
    Statements := AMigration.Down
  else
    Statements := AMigration.Up;
  FConnection.StartTransaction;
  try
    for I := 0 to Pred(Statements.Count) do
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
      if FConnection.InTransaction then
        FConnection.Rollback;
      raise EdMigrator.CreateFmt('Migration %d "%s" failed: %s',
        [AMigration.Number, AMigration.Name, E.Message]);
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
  M: TdMigration;
begin
  CheckEntry('MigrateDown');
  EnsureVersionTable;
  Applied := TdVersionNumbers.Create;
  try
    ReadAppliedVersions(Applied);
    // descending: undo the newest applied version first, stop below the
    // target (the list is ascending)
    for I := Pred(Applied.Count) downto 0 do
    begin
      if Applied[I] <= AToVersion then
        Break;
      M := MigrationOf(Applied[I]);
      if M = nil then
        raise EdMigrator.CreateFmt('Applied migration %d is not registered.',
          [Applied[I]]);
      if M.Down = nil then
        raise EdMigrator.CreateFmt('Migration %d "%s" has no down ' +
          'operators to undo it.', [M.Number, M.Name]);
      RunMigration(M, True);
    end;
  finally
    Applied.Free;
  end;
end;

procedure TdGMigrator.ExecuteDdl(const ASql: string);
begin
  CheckEntry('ExecuteDdl');
  FConnection.StartTransaction;
  try
    ExecStatement(ASql);
    FConnection.Commit;
  except
    on E: Exception do
    begin
      if FConnection.InTransaction then
        FConnection.Rollback;
      raise;
    end;
  end;
end;

end.
