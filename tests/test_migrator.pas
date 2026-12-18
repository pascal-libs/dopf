unit test_migrator;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, DB, dOpf, dNullable, dUtils,
  dSqlBuilder, dOpfMigrator, dSQLdbBroker, sqlite3conn;

type
  TShade = (shLight, shDark);
  TShades = set of TShade;

  { TPerson - the acceptance entity: the builder creates the table, the
    OPF works over it }
  TPerson = class(TObject)
  private
    FId: Int64;
    FName: string;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TWidget - one published property of every mapped kind plus nullable
    wrappers: the round trip goes through the table the builder made }
  TWidget = class(TObject)
  private
    FId: Int64;
    FName: string;
    FFlag: Boolean;
    FRate: Double;
    FStamp: TDateTime;
    FDay: TDate;
    FMoment: TTime;
    FInitial: Char;
    FShade: TShade;
    FShades: TShades;
    FNote: TdNullableStr;
    FQty: TdNullableInt;
    FSeen: TdNullableDateTime;
  public
    constructor Create;
    destructor Destroy; override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property Flag: Boolean read FFlag write FFlag;
    property Rate: Double read FRate write FRate;
    property Stamp: TDateTime read FStamp write FStamp;
    property Day: TDate read FDay write FDay;
    property Moment: TTime read FMoment write FMoment;
    property Initial: Char read FInitial write FInitial;
    property Shade: TShade read FShade write FShade;
    property Shades: TShades read FShades write FShades;
    property Note: TdNullableStr read FNote write FNote;
    property Qty: TdNullableInt read FQty write FQty;
    property Seen: TdNullableDateTime read FSeen write FSeen;
  end;

  TPersonTable = class(specialize TdGTable<TPerson>)
  public
    constructor Create; override;
  end;

  TPersonDdl = specialize TdGCreateTableBuilder<TPersonTable>;
  TPersonOpf = specialize TdGSQLdbOpf<TPerson>;

  TWidgetTable = class(specialize TdGTable<TWidget>)
  public
    constructor Create; override;
  end;

  TWidgetDdl = specialize TdGCreateTableBuilder<TWidgetTable>;
  TWidgetOpf = specialize TdGSQLdbOpf<TWidget>;

  { TCountingBroker - counts Execute calls through the class var: the
    counting query lives inside the migrator, the test reads the counter
    from the class }
  TCountingBroker = class(TdSQLdbQueryBroker)
  public
    // named ExecCount: Count is the broker's row-count method
    class var ExecCount: Integer;
    procedure Execute; override;
  end;

  TCountingQuery = specialize TdGQuery<TCountingBroker, TdSQLdbConnector>;
  TCountingMigrator = specialize TdGMigrator<TdSQLdbConnector, TCountingQuery>;

  { TBadRollbackBroker - the SQLdb connection broker with a Rollback
    that raises on demand: the rollback after a failed statement must
    not hide the error that caused it }
  TBadRollbackBroker = class(TdSQLdbConnectionBroker)
  public
    class var RollbackFails: Boolean;
    procedure Rollback; override;
  end;

  TBadRollbackConnection = class(specialize TdGConnection<TBadRollbackBroker,
    TdLogger>);
  TBadRollbackQuery = class(specialize TdGQuery<TdSQLdbQueryBroker,
    TBadRollbackConnection>);
  TBadRollbackMigrator = class(specialize TdGMigrator<TBadRollbackConnection,
    TBadRollbackQuery>);

  { TPgTypeBroker - reports the connector type of PostgreSQL without the
    pqconnection unit: SQLdb only knows a driver whose unit is linked
    in, and the dialect check reads the type string alone }
  TPgTypeBroker = class(TdSQLdbConnectionBroker)
  protected
    function GetConnectorType: string; override;
  end;

  TPgTypeConnection = class(specialize TdGConnection<TPgTypeBroker,
    TdLogger>);
  TPgTypeQuery = class(specialize TdGQuery<TdSQLdbQueryBroker,
    TPgTypeConnection>);
  TPgTypeMigrator = class(specialize TdGMigrator<TPgTypeConnection,
    TPgTypeQuery>);

  { TUnknownTypeBroker - reports the connector type no dialect answers
    for; SQLdb only knows a driver whose unit is linked in, so the type
    is a string like TPgTypeBroker's }
  TUnknownTypeBroker = class(TdSQLdbConnectionBroker)
  protected
    function GetConnectorType: string; override;
  end;

  TUnknownTypeConnection = class(specialize TdGConnection<TUnknownTypeBroker,
    TdLogger>);
  TUnknownTypeQuery = class(specialize TdGQuery<TdSQLdbQueryBroker,
    TUnknownTypeConnection>);
  TUnknownTypeMigrator = class(specialize TdGMigrator<TUnknownTypeConnection,
    TUnknownTypeQuery>);

  { TFakePgBroker - the connection side of the PostgreSQL double: the
    dialect string and a transaction state answered without a server }
  TFakePgBroker = class(TdSQLdbConnectionBroker)
  private
    class var InTx: Boolean;
  protected
    function GetConnectorType: string; override;
  public
    procedure StartTransaction; override;
    procedure Commit; override;
    procedure Rollback; override;
    function InTransaction: Boolean; override;
  end;

  { TFakePgQueryBroker - the query side: it records every Execute and
    answers the version-table SELECTs from state, so a MigrateUp over
    the PostgreSQL dialect runs to its golden statements with no server.
    The state is class-side and the test reads it, like TCountingBroker's
    counter }
  { TConstantField - the one column the versions read takes, answered
    without a dataset: a TField carrying its value straight from the
    getter }
  TConstantField = class(TIntegerField)
  protected
    function GetAsInteger: Integer; override;
    function GetAsString: string; override;
  end;

  TFakePgQueryBroker = class(TdSQLdbQueryBroker)
  private
    FRowField: TConstantField;
  public
    class var Execs: TStringList; // SQL of every Execute
    class var VersionTableCreated: Boolean;
    class var VersionsApplied: Integer; // rows the versions read feeds
    class var RowConsumed: Boolean;
    constructor Create; override;
    destructor Destroy; override;
    procedure Execute; override;
    procedure Open; override;
    procedure Close; override;
    procedure Next; override;
    function IsEmpty: Boolean; override;
    function GetEOF: Boolean; override;
    function Field(const AName: string): TField; override;
  end;

  TFakePgConnection = class(specialize TdGConnection<TFakePgBroker, TdLogger>);
  TFakePgQuery = class(specialize TdGQuery<TFakePgQueryBroker, TFakePgConnection>);
  TFakePgMigrator = class(specialize TdGMigrator<TFakePgConnection, TFakePgQuery>);

  { TTestMigrator }
  TTestMigrator = class(TTestCase)
  private
    FCon: TdSQLdbConnector;
    FPerson: TPerson;
    FPersonOpf: TPersonOpf;
    FWidget: TWidget;
    FWidgetOpf: TWidgetOpf;
    function TableExists(const AName: string): Boolean;
    function TableCount: Integer;
    function VersionRows(const ATable: string): TStringList;
    procedure StorePersonAdd;
    procedure StorePersonModify;
    procedure StorePersonRemove;
    procedure StoreWidget;
  public
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestAcceptanceCreateTableCrud;
    procedure TestRoundTripAllTypes;
    procedure TestRoundTripNulls;
    procedure TestMigrateUpOrderAndVersions;
    procedure TestOperatorListsCopiedAtRegistration;
    procedure TestRepeatedMigrateUpRunsNothing;
    procedure TestFailedMigrationRollsBackAndReports;
    procedure TestFailedMigrationUndoesItsOwnDdl;
    procedure TestMigrateDown;
    procedure TestMigrateDownTargets;
    procedure TestMigrateDownWithoutVersionTableIsNoOp;
    procedure TestDownWithoutOperatorsRefuses;
    procedure TestEmptyDownOperatorsRefuse;
    procedure TestDownVetsWholeRangeFirst;
    procedure TestUnregisteredInRangeRefusesBeforeUndo;
    procedure TestLateRegisteredMigrationRunsNext;
    procedure TestMigrateUpIgnoresUnregisteredVersions;
    procedure TestAppliedButUnregisteredDownRefuses;
    procedure TestBlankOperatorLinesSkipped;
    procedure TestEmptyUpIsAMarker;
    procedure TestFailingRollbackKeepsOriginalError;
    procedure TestExplicitTransactionRefused;
    procedure TestUnknownDialectRefused;
    procedure TestDialectCheckIsBySubstring;
    procedure TestVersionTableSqlGoldens;
    procedure TestMigrateUpOnPgDouble;
    procedure TestDuplicateNumberRefused;
    procedure TestNonPositiveNumberRefused;
    procedure TestCustomVersionTableName;
    procedure TestReservedWordVersionTableName;
    procedure TestVersionTableNameValidated;
    procedure TestEmptyDdlRefused;
  end;

implementation

constructor TPersonTable.Create;
begin
  inherited Create;
  Name := 'person';
end;

constructor TWidgetTable.Create;
begin
  inherited Create;
  Name := 'widget';
end;

constructor TWidget.Create;
begin
  inherited Create;
  // the entity owns its wrappers (the ownership contract of the README)
  FNote := TdNullableStr.Create;
  FQty := TdNullableInt.Create;
  FSeen := TdNullableDateTime.Create;
end;

destructor TWidget.Destroy;
begin
  FNote.Free;
  FQty.Free;
  FSeen.Free;
  inherited Destroy;
end;

procedure TCountingBroker.Execute;
begin
  Inc(ExecCount);
  inherited Execute;
end;

procedure TBadRollbackBroker.Rollback;
begin
  if RollbackFails then
    raise EdConnection.Create('rollback exploded');
  inherited Rollback;
end;

function TPgTypeBroker.GetConnectorType: string;
begin
  Result := 'postgresql';
end;

procedure TTestMigrator.SetUp;
begin
  FCon := TdSQLdbConnector.Create(nil);
  FCon.Driver := 'sqlite3';
  FCon.Database := ':memory:';
  // StrictTransactions keeps its default True: the migrator discipline
  // under the strict default is part of what these tests cover
  FCon.Connect;
  TCountingBroker.ExecCount := 0;
end;

procedure TTestMigrator.TearDown;
begin
  FPersonOpf.Free;
  FPersonOpf := nil;
  FWidgetOpf.Free;
  FWidgetOpf := nil;
  FPerson.Free;
  FPerson := nil;
  FWidget.Free;
  FWidget := nil;
  FCon.Disconnect;
  FCon.Free;
end;

function TTestMigrator.TableExists(const AName: string): Boolean;
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'SELECT name FROM sqlite_master WHERE type = ''table''' +
      ' AND name = :name';
    Q.Param('name').AsString := AName;
    Q.Open;
    Result := not Q.IsEmpty;
    Q.Close;
  finally
    Q.Free;
  end;
end;

function TTestMigrator.TableCount: Integer;
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'SELECT count(*) AS n FROM sqlite_master' +
      ' WHERE type = ''table''';
    Q.Open;
    Result := Q.Field('n').AsInteger;
    Q.Close;
  finally
    Q.Free;
  end;
end;

function TTestMigrator.VersionRows(const ATable: string): TStringList;
var
  Q: TdSQLdbQuery;
begin
  Result := TStringList.Create;
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'SELECT version, name FROM ' + ATable +
      ' ORDER BY version';
    Q.Open;
    while not Q.EOF do
    begin
      Result.Add(IntToStr(Q.Field('version').AsInteger) + ':' +
        Q.Field('name').AsString);
      Q.Next;
    end;
    Q.Close;
  finally
    Q.Free;
  end;
end;

procedure TTestMigrator.StorePersonAdd;
begin
  // the database generates the key, the entity receives it
  FPersonOpf.Add(FPerson);
end;

procedure TTestMigrator.StorePersonModify;
begin
  FPersonOpf.Modify(FPerson);
end;

procedure TTestMigrator.StorePersonRemove;
begin
  FPersonOpf.Remove(FPerson);
end;

procedure TTestMigrator.StoreWidget;
begin
  FWidgetOpf.Add(FWidget);
end;

procedure TTestMigrator.TestAcceptanceCreateTableCrud;
var
  Mig: TdSQLdbMigrator;
  Opf: TPersonOpf;
  Tbl: TPersonTable;
begin
  // The acceptance criterion: a clean database, CREATE TABLE from the
  // metadata, then the whole OPF write-and-read cycle over it
  Tbl := TPersonTable.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Opf := nil;
  try
    Mig.ExecuteDdl(TPersonDdl.Sql(Tbl));
    Opf := TPersonOpf.Create(FCon, 'person');
    FPersonOpf := Opf;
    FPerson := TPerson.Create;
    FPerson.Name := 'Waldir';
    FCon.RunInTransaction(@StorePersonAdd);
    AssertTrue('generated key after Add', FPerson.Id > 0);
    FPerson.Name := '';
    AssertTrue('Get by the generated key', Opf.Get(FPerson));
    AssertEquals('stored name', 'Waldir', FPerson.Name);
    FPerson.Name := 'Waldir Paim';
    FCon.RunInTransaction(@StorePersonModify);
    FPerson.Name := '';
    AssertTrue('Get after Modify', Opf.Get(FPerson));
    AssertEquals('modified name', 'Waldir Paim', FPerson.Name);
    FCon.RunInTransaction(@StorePersonRemove);
    FPerson.Name := '';
    AssertTrue('Get after Remove finds nothing', not Opf.Get(FPerson));
    // the OPF and the person live in the fixture fields: TearDown frees
    // them
  finally
    Mig.Free;
    Tbl.Free;
  end;
end;

procedure TTestMigrator.TestRoundTripAllTypes;
var
  Mig: TdSQLdbMigrator;
  Opf: TWidgetOpf;
  Tbl: TWidgetTable;
  W, R: TWidget;
  ExpectedStamp: TDateTime;
begin
  // Every mapped kind through the table the builder made, dates first:
  // the REAL columns must round the values exactly
  Tbl := TWidgetTable.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Opf := nil;
  W := nil;
  R := nil;
  try
    Mig.ExecuteDdl(TWidgetDdl.Sql(Tbl));
    Opf := TWidgetOpf.Create(FCon, 'widget');
    FWidgetOpf := Opf;
    W := TWidget.Create;
    W.Name := 'some';
    W.Flag := True;
    W.Rate := 12.5;
    // whole seconds: the SQLite driver binds the date/time family with
    // seconds precision - the round trip is exact at that granularity
    W.Stamp := EncodeDate(2026, 12, 17) + EncodeTime(3, 4, 5, 0);
    W.Day := EncodeDate(2026, 12, 17);
    W.Moment := EncodeTime(3, 4, 5, 0);
    W.Initial := 'X';
    W.Shade := shDark;
    W.Shades := [shLight, shDark];
    W.Note.HasValue := True;
    W.Note.Value := 'note text';
    W.Qty.HasValue := True;
    W.Qty.Value := -42;
    W.Seen.HasValue := True;
    W.Seen.Value := W.Stamp;
    ExpectedStamp := W.Stamp;
    FWidget := W;
    FCon.RunInTransaction(@StoreWidget);
    R := TWidget.Create;
    R.Id := W.Id;
    AssertTrue('widget found by the generated key', Opf.Get(R));
    AssertEquals('name', 'some', R.Name);
    AssertTrue('flag', R.Flag);
    AssertTrue('rate exact', R.Rate = 12.5);
    // the date/time family travels through the driver's seconds-precision
    // binding: equal to the second, a float hair apart in the double
    AssertTrue('datetime exact to the second',
      Abs(R.Stamp - ExpectedStamp) < 1e-6);
    AssertTrue('date exact', R.Day = EncodeDate(2026, 12, 17));
    AssertTrue('time exact to the second',
      Abs(R.Moment - EncodeTime(3, 4, 5, 0)) < 1e-6);
    AssertTrue('initial', R.Initial = 'X');
    AssertTrue('shade', R.Shade = shDark);
    AssertTrue('shades', R.Shades = [shLight, shDark]);
    AssertTrue('note has a value', R.Note.HasValue);
    AssertEquals('note value', 'note text', R.Note.Value);
    AssertTrue('qty has a value', R.Qty.HasValue);
    AssertEquals('qty value', -42, R.Qty.Value);
    AssertTrue('seen has a value', R.Seen.HasValue);
    AssertTrue('seen value exact to the second',
      Abs(R.Seen.Value - ExpectedStamp) < 1e-6);
    // the widget goes to the fixture field (TearDown frees it), the
    // read-back stays local
  finally
    R.Free;
    Mig.Free;
    Tbl.Free;
  end;
end;

procedure TTestMigrator.TestRoundTripNulls;
var
  Mig: TdSQLdbMigrator;
  Opf: TWidgetOpf;
  Tbl: TWidgetTable;
  W, R: TWidget;
begin
  // The wrappers carry NULL: an untouched wrapper stores NULL and reads
  // back untouched, an empty string stays a value
  Tbl := TWidgetTable.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Opf := nil;
  W := nil;
  R := nil;
  try
    Mig.ExecuteDdl(TWidgetDdl.Sql(Tbl));
    Opf := TWidgetOpf.Create(FCon, 'widget');
    FWidgetOpf := Opf;
    W := TWidget.Create;
    FWidget := W;
    FCon.RunInTransaction(@StoreWidget);
    R := TWidget.Create;
    R.Id := W.Id;
    AssertTrue('widget found', Opf.Get(R));
    AssertEquals('empty string is a value', '', R.Name);
    AssertTrue('note is null', not R.Note.HasValue);
    AssertTrue('qty is null', not R.Qty.HasValue);
    AssertTrue('seen is null', not R.Seen.HasValue);
  finally
    R.Free;
    Mig.Free;
    Tbl.Free;
  end;
end;

procedure TTestMigrator.TestMigrateUpOrderAndVersions;
var
  Mig: TdSQLdbMigrator;
  Up1, Up2, Up3: TStringList;
  Rows: TStringList;
begin
  // Registration order is not the application order: ascending numbers,
  // gaps allowed, every version row carrying its migration name
  Up1 := TStringList.Create;
  Up2 := TStringList.Create;
  Up3 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Up3.Add('create table t3 (id integer primary key)');
    Up1.Add('create table t1 (id integer primary key)');
    Up2.Add('create table t2 (id integer primary key)');
    Mig.RegisterMigration(2, 'second', Up2);
    Mig.RegisterMigration(1, 'first', Up1);
    Mig.RegisterMigration(3, 'third', Up3);
    Mig.MigrateUp;
    AssertTrue('t1 created', TableExists('t1'));
    AssertTrue('t2 created', TableExists('t2'));
    AssertTrue('t3 created', TableExists('t3'));
    Rows := VersionRows('schema_version');
    AssertEquals('version rows', '1:first', Rows[0]);
    AssertEquals('version rows', '2:second', Rows[1]);
    AssertEquals('version rows', '3:third', Rows[2]);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
    Up2.Free;
    Up3.Free;
  end;
end;

procedure TTestMigrator.TestOperatorListsCopiedAtRegistration;
var
  Mig: TdSQLdbMigrator;
  Up1, Down1: TStringList;
begin
  // The lists are copied at registration and stay the migration's own:
  // what the caller does with its objects afterwards - adding a line,
  // clearing, freeing - does not reach the migrator, and nothing hands
  // the copies out
  Up1 := TStringList.Create;
  Down1 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  try
    Up1.Add('create table t1 (id integer primary key)');
    Down1.Add('drop table t1');
    Mig.RegisterMigration(1, 'one', Up1, Down1);
    Up1.Add('create table t2 (id integer primary key)');
    Up1.Clear;
    Down1.Clear;
    FreeAndNil(Up1);
    FreeAndNil(Down1);
    Mig.MigrateUp;
    AssertTrue('the up list as it was at registration', TableExists('t1'));
    AssertTrue('the line added afterwards did not reach the migrator',
      not TableExists('t2'));
    Mig.MigrateDown(0);
    AssertTrue('the down list as it was at registration',
      not TableExists('t1'));
  finally
    Mig.Free;
    Up1.Free;
    Down1.Free;
  end;
end;

procedure TTestMigrator.TestRepeatedMigrateUpRunsNothing;
var
  Mig: TCountingMigrator;
  Up1: TStringList;
  Before, After: Integer;
begin
  // The second MigrateUp over an up-to-date schema executes no statement
  // at all (the version-table look is a SELECT, not an Execute)
  Up1 := TStringList.Create;
  Mig := TCountingMigrator.Create(FCon);
  try
    Up1.Add('create table t1 (id integer primary key)');
    Mig.RegisterMigration(1, 'once', Up1);
    Mig.MigrateUp;
    Before := TCountingBroker.ExecCount;
    AssertTrue('the first run did execute', Before > 0);
    Mig.MigrateUp;
    After := TCountingBroker.ExecCount;
    AssertEquals('no statement on the second run', Before, After);
  finally
    Mig.Free;
    Up1.Free;
  end;
end;

procedure TTestMigrator.TestFailedMigrationRollsBackAndReports;
var
  Mig: TdSQLdbMigrator;
  Up1, UpBroken, UpFixed, Up3: TStringList;
  Rows: TStringList;
begin
  // A failing migration rolls back alone: the younger ones stay applied
  // and committed, the error names the number and the name; after the
  // fix MigrateUp applies the fixed migration and the older ones
  Up1 := TStringList.Create;
  UpBroken := TStringList.Create;
  UpFixed := TStringList.Create;
  Up3 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Up1.Add('create table t1 (id integer primary key)');
    UpBroken.Add('insert into no_such_table values (1)');
    Up3.Add('create table t3 (id integer primary key)');
    Mig.RegisterMigration(1, 'fine', Up1);
    Mig.RegisterMigration(2, 'broken', UpBroken);
    Mig.RegisterMigration(3, 'later', Up3);
    try
      Mig.MigrateUp;
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertTrue('the error names the number and the name',
          Pos('Migration 2 "broken" failed:', E.Message) > 0);
    end;
    AssertTrue('t1 stayed applied', TableExists('t1'));
    AssertTrue('t3 did not run', not TableExists('t3'));
    Rows := VersionRows('schema_version');
    AssertEquals('only the first version recorded', 1, Rows.Count);
    AssertEquals('only the first version recorded', '1:fine', Rows[0]);
    Rows.Free;
    Rows := nil;
    // the fix: a fresh migrator over the same database registers the
    // corrected migration - the applied first one is skipped
    Mig.Free;
    Mig := TdSQLdbMigrator.Create(FCon);
    UpFixed.Add('create table t2 (id integer primary key)');
    Mig.RegisterMigration(2, 'fixed', UpFixed);
    Mig.RegisterMigration(3, 'later', Up3);
    Mig.MigrateUp;
    AssertTrue('t2 created after the fix', TableExists('t2'));
    AssertTrue('t3 created after the fix', TableExists('t3'));
    Rows := VersionRows('schema_version');
    AssertEquals('versions after the fix', '1:fine', Rows[0]);
    AssertEquals('versions after the fix', '2:fixed', Rows[1]);
    AssertEquals('versions after the fix', '3:later', Rows[2]);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
    UpBroken.Free;
    UpFixed.Free;
    Up3.Free;
  end;
end;

procedure TTestMigrator.TestFailedMigrationUndoesItsOwnDdl;
var
  Mig: TdSQLdbMigrator;
  Up1, Up2, Up3: TStringList;
  Rows: TStringList;
begin
  // The DDL of a failed migration is rolled back with it: the second
  // operator fails, and the table the first one created is not in the
  // schema - nor is the version recorded
  Up1 := TStringList.Create;
  Up2 := TStringList.Create;
  Up3 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Up1.Add('create table t1 (id integer primary key)');
    Up2.Add('create table t2 (id integer primary key)');
    Up2.Add('insert into no_such_table values (1)');
    Up3.Add('create table t3 (id integer primary key)');
    Mig.RegisterMigration(1, 'fine', Up1);
    Mig.RegisterMigration(2, 'ddl-then-fail', Up2);
    Mig.RegisterMigration(3, 'later', Up3);
    try
      Mig.MigrateUp;
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertTrue('the error names the number and the name',
          Pos('Migration 2 "ddl-then-fail" failed:', E.Message) > 0);
    end;
    AssertTrue('the table the failed migration created is gone',
      not TableExists('t2'));
    AssertTrue('t1 stays applied', TableExists('t1'));
    AssertTrue('t3 did not run', not TableExists('t3'));
    Rows := VersionRows('schema_version');
    AssertEquals('only the first version recorded', 1, Rows.Count);
    AssertEquals('only the first version recorded', '1:fine', Rows[0]);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
    Up2.Free;
    Up3.Free;
  end;
end;

procedure TTestMigrator.TestMigrateDown;
var
  Mig: TdSQLdbMigrator;
  Up1, Down1, Up2, Down2: TStringList;
  Rows: TStringList;
begin
  // Down to a version: the newest applied migrations undo first, each
  // through its down operators and its own transaction
  Up1 := TStringList.Create;
  Down1 := TStringList.Create;
  Up2 := TStringList.Create;
  Down2 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Up1.Add('create table t1 (id integer primary key)');
    Down1.Add('drop table t1');
    Up2.Add('create table t2 (id integer primary key)');
    Down2.Add('drop table t2');
    Mig.RegisterMigration(1, 'one', Up1, Down1);
    Mig.RegisterMigration(2, 'two', Up2, Down2);
    Mig.MigrateUp;
    Mig.MigrateDown(1);
    AssertTrue('t1 stays', TableExists('t1'));
    AssertTrue('t2 undone', not TableExists('t2'));
    Rows := VersionRows('schema_version');
    AssertEquals('version 1 remains', 1, Rows.Count);
    AssertEquals('version 1 remains', '1:one', Rows[0]);
    Rows.Free;
    Rows := nil;
    Mig.MigrateDown(0);
    AssertTrue('t1 undone', not TableExists('t1'));
    Rows := VersionRows('schema_version');
    AssertEquals('no versions left', 0, Rows.Count);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
    Down1.Free;
    Up2.Free;
    Down2.Free;
  end;
end;

procedure TTestMigrator.TestMigrateDownTargets;
var
  Mig: TdSQLdbMigrator;
  Up1, Down1, Up2, Down2: TStringList;
  Rows: TStringList;
begin
  // 0 is the base version: a negative target is refused. The newest
  // applied version as the target, or one above it: nothing to undo,
  // no error, nothing changes
  Up1 := TStringList.Create;
  Down1 := TStringList.Create;
  Up2 := TStringList.Create;
  Down2 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Up1.Add('create table t1 (id integer primary key)');
    Down1.Add('drop table t1');
    Up2.Add('create table t2 (id integer primary key)');
    Down2.Add('drop table t2');
    Mig.RegisterMigration(1, 'one', Up1, Down1);
    Mig.RegisterMigration(2, 'two', Up2, Down2);
    Mig.MigrateUp;
    try
      Mig.MigrateDown(-1);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals('MigrateDown: the target version must be 0 or ' +
          'higher - 0 is the base version, the one without migrations.',
          E.Message);
    end;
    Mig.MigrateDown(2);
    Mig.MigrateDown(99);
    AssertTrue('t1 stays', TableExists('t1'));
    AssertTrue('t2 stays', TableExists('t2'));
    Rows := VersionRows('schema_version');
    AssertEquals('both versions stay', 2, Rows.Count);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
    Down1.Free;
    Up2.Free;
    Down2.Free;
  end;
end;

procedure TTestMigrator.TestMigrateDownWithoutVersionTableIsNoOp;
var
  Mig: TCountingMigrator;
begin
  // Nothing applied, nothing to undo: over a database without the
  // version table MigrateDown is a no-op - no statement executed, no
  // table created for it (MigrateUp is the one that creates the
  // table). The existence look is a read, the only trace of the call
  Mig := TCountingMigrator.Create(FCon);
  try
    Mig.MigrateDown(0);
    AssertEquals('nothing executed', 0, TCountingBroker.ExecCount);
    AssertTrue('no version table created', not TableExists('schema_version'));
    AssertEquals('the schema stays empty', 0, TableCount);
  finally
    Mig.Free;
  end;
end;

procedure TTestMigrator.TestDownWithoutOperatorsRefuses;
var
  Mig: TdSQLdbMigrator;
  Up1: TStringList;
  Rows: TStringList;
begin
  // A migration without down operators cannot be undone: the refusal
  // names the number and the name, and the schema and the version row
  // stay as they were
  Up1 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Up1.Add('create table t1 (id integer primary key)');
    Mig.RegisterMigration(1, 'no-down', Up1);
    Mig.MigrateUp;
    try
      Mig.MigrateDown(0);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals('Migration 1 "no-down" has no down operators to ' +
          'undo it.', E.Message);
    end;
    AssertTrue('t1 stays', TableExists('t1'));
    Rows := VersionRows('schema_version');
    AssertEquals('the version row stays', 1, Rows.Count);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
  end;
end;

procedure TTestMigrator.TestEmptyDownOperatorsRefuse;
var
  Mig: TdSQLdbMigrator;
  Up1, Down1: TStringList;
  Rows: TStringList;
  I: Integer;
begin
  // An empty down list is no down list - nor is one of blank lines:
  // the version row would go while the schema stays in place. Refused
  // like a missing list, by number and name, nothing undone
  Up1 := TStringList.Create;
  Down1 := TStringList.Create;
  Mig := nil;
  Rows := nil;
  try
    Up1.Add('create table t1 (id integer primary key)');
    for I := 0 to 1 do
    begin
      Down1.Clear;
      if I = 1 then
        Down1.Add('   ');
      Mig := TdSQLdbMigrator.Create(FCon);
      Mig.RegisterMigration(1, 'empty-down', Up1, Down1);
      Mig.MigrateUp;
      try
        Mig.MigrateDown(0);
        Fail('Expected EdMigrator');
      except
        on E: EdMigrator do
          AssertEquals('Migration 1 "empty-down" has no down operators ' +
            'to undo it.', E.Message);
      end;
      AssertTrue('t1 stays', TableExists('t1'));
      Rows := VersionRows('schema_version');
      AssertEquals('the version row stays', 1, Rows.Count);
      AssertEquals('the version row stays', '1:empty-down', Rows[0]);
      FreeAndNil(Rows);
      FreeAndNil(Mig);
    end;
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
    Down1.Free;
  end;
end;

procedure TTestMigrator.TestDownVetsWholeRangeFirst;
var
  Mig: TdSQLdbMigrator;
  Up1, Down1, Up2, Up3, Down3: TStringList;
  Rows: TStringList;
begin
  // The whole range is vetted before the first down operator: applied
  // 1, 2, 3 with nothing to undo 2, MigrateDown(0) names 2 and leaves
  // everything as it was - 3 is not undone first for the descent to
  // stop halfway at 2. Above the gap the undo works as usual
  Up1 := TStringList.Create;
  Down1 := TStringList.Create;
  Up2 := TStringList.Create;
  Up3 := TStringList.Create;
  Down3 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Up1.Add('create table t1 (id integer primary key)');
    Down1.Add('drop table t1');
    Up2.Add('create table t2 (id integer primary key)');
    Up3.Add('create table t3 (id integer primary key)');
    Down3.Add('drop table t3');
    Mig.RegisterMigration(1, 'one', Up1, Down1);
    Mig.RegisterMigration(2, 'two', Up2);
    Mig.RegisterMigration(3, 'three', Up3, Down3);
    Mig.MigrateUp;
    try
      Mig.MigrateDown(0);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals('Migration 2 "two" has no down operators to undo it.',
          E.Message);
    end;
    AssertTrue('t3 stays applied', TableExists('t3'));
    AssertTrue('t2 stays applied', TableExists('t2'));
    AssertTrue('t1 stays applied', TableExists('t1'));
    Rows := VersionRows('schema_version');
    AssertEquals('all three versions stay', 3, Rows.Count);
    FreeAndNil(Rows);
    // the range above the gap is undoable: 2 is the target here
    Mig.MigrateDown(2);
    AssertTrue('t3 undone', not TableExists('t3'));
    AssertTrue('t2 stays', TableExists('t2'));
    Rows := VersionRows('schema_version');
    AssertEquals('versions 1 and 2 remain', 2, Rows.Count);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
    Down1.Free;
    Up2.Free;
    Up3.Free;
    Down3.Free;
  end;
end;

procedure TTestMigrator.TestUnregisteredInRangeRefusesBeforeUndo;
var
  Mig: TdSQLdbMigrator;
  Up1, Down1, Up2, Down2, Up3, Down3: TStringList;
  Rows: TStringList;
begin
  // An applied version nothing is registered for is vetted the same
  // way: applied 1, 2, 3, registered 1 and 3 - MigrateDown(0) names 2
  // before any operator runs, nothing is undone
  Up1 := TStringList.Create;
  Down1 := TStringList.Create;
  Up2 := TStringList.Create;
  Down2 := TStringList.Create;
  Up3 := TStringList.Create;
  Down3 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Up1.Add('create table t1 (id integer primary key)');
    Down1.Add('drop table t1');
    Up2.Add('create table t2 (id integer primary key)');
    Down2.Add('drop table t2');
    Up3.Add('create table t3 (id integer primary key)');
    Down3.Add('drop table t3');
    Mig.RegisterMigration(1, 'one', Up1, Down1);
    Mig.RegisterMigration(2, 'two', Up2, Down2);
    Mig.RegisterMigration(3, 'three', Up3, Down3);
    Mig.MigrateUp;
    // a fresh migrator that does not know migration 2
    Mig.Free;
    Mig := TdSQLdbMigrator.Create(FCon);
    Mig.RegisterMigration(1, 'one', Up1, Down1);
    Mig.RegisterMigration(3, 'three', Up3, Down3);
    try
      Mig.MigrateDown(0);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals('Applied migration 2 is not registered.', E.Message);
    end;
    AssertTrue('t3 stays applied', TableExists('t3'));
    AssertTrue('t2 stays applied', TableExists('t2'));
    AssertTrue('t1 stays applied', TableExists('t1'));
    Rows := VersionRows('schema_version');
    AssertEquals('all three versions stay', 3, Rows.Count);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
    Down1.Free;
    Up2.Free;
    Down2.Free;
    Up3.Free;
    Down3.Free;
  end;
end;

procedure TTestMigrator.TestLateRegisteredMigrationRunsNext;
var
  Mig: TdSQLdbMigrator;
  Up1, Up2, Up3: TStringList;
  Rows: TStringList;
begin
  // The order is by number, not by time: {1, 3} applied, then 2 is
  // registered - the next MigrateUp runs it, below the applied 3
  Up1 := TStringList.Create;
  Up2 := TStringList.Create;
  Up3 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Up1.Add('create table t1 (id integer primary key)');
    Up2.Add('create table t2 (id integer primary key)');
    Up3.Add('create table t3 (id integer primary key)');
    Mig.RegisterMigration(1, 'one', Up1);
    Mig.RegisterMigration(3, 'three', Up3);
    Mig.MigrateUp;
    AssertTrue('t1 created', TableExists('t1'));
    AssertTrue('t3 created', TableExists('t3'));
    AssertTrue('t2 not there yet', not TableExists('t2'));
    // the late number joins the registered set
    Mig.RegisterMigration(2, 'two', Up2);
    Mig.MigrateUp;
    AssertTrue('t2 created by the next MigrateUp', TableExists('t2'));
    Rows := VersionRows('schema_version');
    AssertEquals('three versions', 3, Rows.Count);
    AssertEquals('versions', '1:one', Rows[0]);
    AssertEquals('versions', '2:two', Rows[1]);
    AssertEquals('versions', '3:three', Rows[2]);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
    Up2.Free;
    Up3.Free;
  end;
end;

procedure TTestMigrator.TestMigrateUpIgnoresUnregisteredVersions;
var
  Mig: TdSQLdbMigrator;
  Up1, Down1, Up2, Down2, Up3, Down3: TStringList;
  Rows: TStringList;
begin
  // Applied versions nothing is registered for are left alone by
  // MigrateUp - it applies the rest -, and MigrateDown is the one
  // that refuses them, before its first operator
  Up1 := TStringList.Create;
  Down1 := TStringList.Create;
  Up2 := TStringList.Create;
  Down2 := TStringList.Create;
  Up3 := TStringList.Create;
  Down3 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Up1.Add('create table t1 (id integer primary key)');
    Down1.Add('drop table t1');
    Up2.Add('create table t2 (id integer primary key)');
    Down2.Add('drop table t2');
    Up3.Add('create table t3 (id integer primary key)');
    Down3.Add('drop table t3');
    Mig.RegisterMigration(1, 'one', Up1, Down1);
    Mig.RegisterMigration(2, 'two', Up2, Down2);
    Mig.MigrateUp;
    // a migrator that knows 1 and a new 3, but not the applied 2
    Mig.Free;
    Mig := TdSQLdbMigrator.Create(FCon);
    Mig.RegisterMigration(1, 'one', Up1, Down1);
    Mig.RegisterMigration(3, 'three', Up3, Down3);
    Mig.MigrateUp;
    AssertTrue('the new migration is applied', TableExists('t3'));
    AssertTrue('the unregistered version stays applied', TableExists('t2'));
    Rows := VersionRows('schema_version');
    AssertEquals('three versions', 3, Rows.Count);
    AssertEquals('the row of the unregistered version is untouched',
      '2:two', Rows[1]);
    FreeAndNil(Rows);
    try
      Mig.MigrateDown(0);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals('Applied migration 2 is not registered.', E.Message);
    end;
    // 3 is above 2: it is not undone before the refusal
    AssertTrue('t3 stays applied', TableExists('t3'));
    Rows := VersionRows('schema_version');
    AssertEquals('all three versions stay', 3, Rows.Count);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
    Down1.Free;
    Up2.Free;
    Down2.Free;
    Up3.Free;
    Down3.Free;
  end;
end;

procedure TTestMigrator.TestAppliedButUnregisteredDownRefuses;
var
  Mig: TdSQLdbMigrator;
  Up1: TStringList;
begin
  // A version the database records but no registered migration answers
  // for cannot be undone
  Up1 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  try
    Up1.Add('create table t1 (id integer primary key)');
    Mig.RegisterMigration(1, 'one', Up1);
    Mig.MigrateUp;
    Mig.Free;
    Mig := TdSQLdbMigrator.Create(FCon);
    try
      Mig.MigrateDown(0);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals('Applied migration 1 is not registered.', E.Message);
    end;
  finally
    Mig.Free;
    Up1.Free;
  end;
end;

procedure TTestMigrator.TestBlankOperatorLinesSkipped;
var
  Mig: TdSQLdbMigrator;
  Up1, Down1: TStringList;
begin
  // Blank lines in the operator lists are readability: they are
  // skipped both ways, never sent to the database
  Up1 := TStringList.Create;
  Down1 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  try
    Up1.Add('');
    Up1.Add('create table t1 (id integer primary key)');
    Up1.Add('   ');
    Up1.Add('create table t2 (id integer primary key)');
    Down1.Add('drop table t2');
    Down1.Add('');
    Down1.Add('drop table t1');
    Mig.RegisterMigration(1, 'spaced', Up1, Down1);
    Mig.MigrateUp;
    AssertTrue('t1 created', TableExists('t1'));
    AssertTrue('t2 created', TableExists('t2'));
    Mig.MigrateDown(0);
    AssertTrue('t1 undone', not TableExists('t1'));
    AssertTrue('t2 undone', not TableExists('t2'));
  finally
    Mig.Free;
    Up1.Free;
    Down1.Free;
  end;
end;

procedure TTestMigrator.TestEmptyUpIsAMarker;
var
  Mig: TdSQLdbMigrator;
  Up1: TStringList;
  Rows: TStringList;
begin
  // An up list without an operator is a marker migration: MigrateUp
  // records its version and runs nothing - the schema holds the
  // version table alone
  Up1 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Up1.Add('');
    Up1.Add('   ');
    Mig.RegisterMigration(1, 'marker', Up1);
    Mig.MigrateUp;
    Rows := VersionRows('schema_version');
    AssertEquals('the marker version is recorded', 1, Rows.Count);
    AssertEquals('the marker version is recorded', '1:marker', Rows[0]);
    AssertEquals('nothing but the version table in the schema',
      1, TableCount);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
  end;
end;

procedure TTestMigrator.TestFailingRollbackKeepsOriginalError;
var
  Con: TBadRollbackConnection;
  Mig: TBadRollbackMigrator;
  Up1: TStringList;
begin
  // A rollback that fails itself must not hide the error that caused
  // it. The driver's reason leads in every case: a migration fails
  // naming its number and its name, ExecuteDdl answers with the
  // driver's exception itself, and with a failing rollback both report
  // that failure alongside the reason
  Con := TBadRollbackConnection.Create(nil);
  Mig := nil;
  Up1 := TStringList.Create;
  try
    Con.Driver := 'sqlite3';
    Con.Database := ':memory:';
    Con.Connect;
    Mig := TBadRollbackMigrator.Create(Con);
    Up1.Add('insert into no_such_table values (1)');
    Mig.RegisterMigration(1, 'broken', Up1);
    // the rollback works: the driver's exception passes through as
    // it is
    try
      Mig.ExecuteDdl('insert into no_such_table values (1)');
      Fail('Expected the driver''s exception');
    except
      on E: Exception do
      begin
        AssertTrue('not wrapped into EdMigrator', not (E is EdMigrator));
        AssertTrue('the driver''s reason', Pos('no_such_table', E.Message) > 0);
      end;
    end;
    TBadRollbackBroker.RollbackFails := True;
    try
      try
        Mig.MigrateUp;
        Fail('Expected EdMigrator');
      except
        on E: EdMigrator do
        begin
          AssertTrue('the migration is still named',
            Pos('Migration 1 "broken" failed:', E.Message) > 0);
          AssertTrue('the driver''s reason survives',
            Pos('no_such_table', E.Message) > 0);
          AssertTrue('the rollback failure is reported alongside',
            Pos('the rollback failed too: rollback exploded', E.Message) > 0);
        end;
      end;
      // the failing rollback left the transaction open: end it for
      // real before the next statement
      TBadRollbackBroker.RollbackFails := False;
      Con.Rollback;
      TBadRollbackBroker.RollbackFails := True;
      try
        Mig.ExecuteDdl('insert into no_such_table values (1)');
        Fail('Expected an exception');
      except
        on E: Exception do
        begin
          AssertTrue('the driver''s reason survives',
            Pos('no_such_table', E.Message) > 0);
          AssertTrue('the rollback failure is reported alongside',
            Pos('the rollback failed too: rollback exploded', E.Message) > 0);
        end;
      end;
    finally
      TBadRollbackBroker.RollbackFails := False;
      if Con.InTransaction then
        Con.Rollback;
    end;
  finally
    Mig.Free;
    Up1.Free;
    Con.Free;
  end;
end;

procedure TTestMigrator.TestExplicitTransactionRefused;
var
  Mig: TdSQLdbMigrator;
  Up1: TStringList;
begin
  // An explicit transaction of the caller is refused by every entry
  // point: each migration commits its own transaction, a rollback could
  // not keep to the failed one alone
  Up1 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  try
    Up1.Add('create table t1 (id integer primary key)');
    Mig.RegisterMigration(1, 'one', Up1);
    FCon.StartTransaction;
    try
      try
        Mig.MigrateUp;
        Fail('Expected EdMigrator from MigrateUp');
      except
        on E: EdMigrator do
          AssertTrue('MigrateUp refused',
            Pos('must not run inside an explicit transaction',
              E.Message) > 0);
      end;
      try
        Mig.ExecuteDdl('create table t9 (id integer primary key)');
        Fail('Expected EdMigrator from ExecuteDdl');
      except
        on E: EdMigrator do ;
      end;
      try
        Mig.MigrateDown(0);
        Fail('Expected EdMigrator from MigrateDown');
      except
        on E: EdMigrator do ;
      end;
      AssertTrue('nothing ran inside the caller transaction',
        not TableExists('t9'));
    finally
      FCon.Rollback;
    end;
  finally
    Mig.Free;
    Up1.Free;
  end;
end;

function TUnknownTypeBroker.GetConnectorType: string;
begin
  Result := 'firebird';
end;

function TConstantField.GetAsInteger: Integer;
begin
  // the one applied version the double feeds: 1
  Result := 1;
end;

function TConstantField.GetAsString: string;
begin
  Result := '1';
end;

function TFakePgBroker.GetConnectorType: string;
begin
  Result := 'postgresql';
end;

procedure TFakePgBroker.StartTransaction;
begin
  // no server: the transaction lives in this flag - and the connection
  // asks InTransaction back, like over a real one
  InTx := True;
end;

procedure TFakePgBroker.Commit;
begin
  InTx := False;
end;

procedure TFakePgBroker.Rollback;
begin
  InTx := False;
end;

function TFakePgBroker.InTransaction: Boolean;
begin
  Result := InTx;
end;

constructor TFakePgQueryBroker.Create;
begin
  inherited Create;
  FreeAndNil(Execs);
  Execs := TStringList.Create;
  FRowField := TConstantField.Create(nil);
  FRowField.FieldName := 'version';
  VersionTableCreated := False;
  VersionsApplied := 0;
  RowConsumed := True;
end;

destructor TFakePgQueryBroker.Destroy;
begin
  FreeAndNil(Execs);
  FRowField.Free;
  inherited Destroy;
end;

procedure TFakePgQueryBroker.Execute;
begin
  // the text of the statement, trimmed of the line ending TStrings.Text
  // appends
  Execs.Add(Trim(GetSQL.Text));
  // the version table comes into being with its DDL, and every version
  // INSERT is a row the versions read feeds back afterwards
  if Pos('CREATE TABLE', GetSQL.Text) = 1 then
    VersionTableCreated := True
  else if Pos('INSERT INTO', GetSQL.Text) = 1 then
  begin
    Inc(VersionsApplied);
    RowConsumed := False;
  end;
end;

procedure TFakePgQueryBroker.Open;
var
  S: string;
begin
  // the SELECTs answer from state: the presence look finds the table
  // once its DDL ran; the versions read is empty while none were applied
  S := GetSQL.Text;
  if Pos('information_schema', S) > 0 then
    RowConsumed := not VersionTableCreated
  else
    RowConsumed := VersionsApplied = 0;
end;

procedure TFakePgQueryBroker.Close;
begin
  RowConsumed := True;
end;

procedure TFakePgQueryBroker.Next;
begin
  RowConsumed := True;
end;

function TFakePgQueryBroker.IsEmpty: Boolean;
begin
  // the presence look answers through this: the table is there once its
  // DDL ran
  Result := RowConsumed;
end;

function TFakePgQueryBroker.GetEOF: Boolean;
begin
  Result := RowConsumed;
end;

function TFakePgQueryBroker.Field(const AName: string): TField;
begin
  // the one column the reads take: version = 1
  Result := FRowField;
end;

procedure TTestMigrator.TestUnknownDialectRefused;
var
  Con: TUnknownTypeConnection;
  Mig: TUnknownTypeMigrator;
begin
  // the connector type no dialect answers for refuses every entry
  // point before any statement (no connection is even opened). The
  // type comes from a broker double: SQLdb only knows a driver whose
  // unit is linked in, and the dialect check reads the string alone -
  // PostgreSQL and MySQL are accepted now (the behavior over a
  // PostgreSQL double is TestMigrateUpOnPgDouble)
  Con := TUnknownTypeConnection.Create(nil);
  Mig := nil;
  try
    Mig := TUnknownTypeMigrator.Create(Con);
    try
      Mig.ExecuteDdl('create table t1 (id integer primary key)');
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals(
          'DDL and migrations support SQLite, PostgreSQL and MySQL only ' +
          '(connector type "firebird").', E.Message);
    end;
    try
      Mig.MigrateUp;
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do ;
    end;
    try
      Mig.MigrateDown(0);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do ;
    end;
  finally
    Mig.Free;
    Con.Free;
  end;
end;

procedure TTestMigrator.TestDialectCheckIsBySubstring;
const
  KnownTypes: array[0..7] of string = ('sqlite3', 'SQLite', 'not_sqlite',
    'postgresql', 'postgres', 'mysql', 'mariadb', 'MySQL 5.7');
  UnknownTypes: array[0..2] of string = ('', 'oracle', 'firebird');
var
  T: string;
begin
  // The classification is by substring, like LastInsertIdSql does:
  // every spelling of the three dialects passes - and so does a type
  // that merely carries the word. The registered ConnectorType names
  // are driver dependent, so nothing stricter is attempted; this is
  // the contract
  for T in KnownTypes do
    TdSQLdbMigrator.CheckDialectSupported(T);
  for T in UnknownTypes do
  begin
    try
      TdSQLdbMigrator.CheckDialectSupported(T);
      Fail('Expected EdMigrator for "' + T + '"');
    except
      on E: EdMigrator do
        AssertEquals(
          'DDL and migrations support SQLite, PostgreSQL and MySQL only ' +
          '(connector type "' + T + '").', E.Message);
    end;
  end;
end;

procedure TTestMigrator.TestVersionTableSqlGoldens;
begin
  // the version table speaks each dialect: sqlite_master at home,
  // information_schema on the servers - bound to the database in force
  // (current_schema() on PostgreSQL, DATABASE() on MySQL) and to real
  // tables, another schema's same-named table and a view answering
  // nothing; the DDL quotes the name the dialect's way and keeps the
  // version key ungenerated - the versions are inserted explicitly
  AssertEquals('SELECT name FROM sqlite_master WHERE type = ''table''' +
    ' AND name = :version_table',
    TdSQLdbMigrator.VersionTableExistsSql(dialectSQLite));
  AssertEquals('SELECT table_name FROM information_schema.tables' +
    ' WHERE table_name = :version_table' +
    ' AND table_schema = current_schema()' +
    ' AND table_type = ''BASE TABLE''',
    TdSQLdbMigrator.VersionTableExistsSql(dialectPostgres));
  AssertEquals('SELECT table_name FROM information_schema.tables' +
    ' WHERE table_name = :version_table' +
    ' AND table_schema = DATABASE()' +
    ' AND table_type = ''BASE TABLE''',
    TdSQLdbMigrator.VersionTableExistsSql(dialectMySQL));
  AssertEquals('CREATE TABLE IF NOT EXISTS "schema_version" (version ' +
    'INTEGER PRIMARY KEY, name TEXT NOT NULL)',
    TdSQLdbMigrator.VersionTableDdl(dialectSQLite, 'schema_version'));
  AssertEquals('CREATE TABLE IF NOT EXISTS "schema_version" (version ' +
    'INTEGER PRIMARY KEY, name TEXT NOT NULL)',
    TdSQLdbMigrator.VersionTableDdl(dialectPostgres, 'schema_version'));
  AssertEquals('CREATE TABLE IF NOT EXISTS `schema_version` (version ' +
    'INT PRIMARY KEY, name TEXT NOT NULL)',
    TdSQLdbMigrator.VersionTableDdl(dialectMySQL, 'schema_version'));
  AssertEquals('"id"', TdSQLdbMigrator.QuotedIdentifier('id', dialectPostgres));
  AssertEquals('`id`', TdSQLdbMigrator.QuotedIdentifier('id', dialectMySQL));
end;

procedure TTestMigrator.TestMigrateUpOnPgDouble;
var
  Con: TFakePgConnection;
  Mig: TFakePgMigrator;
  up1: TStringList;
begin
  // MigrateUp over the PostgreSQL dialect runs against the double: the
  // version DDL, the operator and the version INSERT in order - and a
  // second MigrateUp reads the applied version and executes nothing.
  // No live server: every statement is a golden
  Con := TFakePgConnection.Create(nil);
  Mig := nil;
  up1 := nil;
  try
    Mig := TFakePgMigrator.Create(Con);
    up1 := TStringList.Create;
    up1.Add('create table widgets (id integer primary key)');
    Mig.RegisterMigration(1, 'pg first', up1);
    Mig.MigrateUp;
    AssertEquals('Three statements executed', 3,
      TFakePgQueryBroker.Execs.Count);
    AssertEquals(TdSQLdbMigrator.VersionTableDdl(dialectPostgres,
      'schema_version'), TFakePgQueryBroker.Execs[0]);
    AssertEquals('create table widgets (id integer primary key)',
      TFakePgQueryBroker.Execs[1]);
    AssertEquals('INSERT INTO "schema_version" (version, name) VALUES ' +
      '(:version, :name)', TFakePgQueryBroker.Execs[2]);

    TFakePgQueryBroker.Execs.Clear;
    Mig.MigrateUp;
    AssertEquals('The second run executes nothing', 0,
      TFakePgQueryBroker.Execs.Count);
  finally
    up1.Free;
    Mig.Free;
    Con.Free;
  end;
end;

procedure TTestMigrator.TestDuplicateNumberRefused;
var
  Mig: TdSQLdbMigrator;
  Up1: TStringList;
begin
  Up1 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  try
    Up1.Add('create table t1 (id integer primary key)');
    Mig.RegisterMigration(1, 'one', Up1);
    try
      Mig.RegisterMigration(1, 'another', Up1);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals('Migration 1 is already registered ("one").',
          E.Message);
    end;
  finally
    Mig.Free;
    Up1.Free;
  end;
end;

procedure TTestMigrator.TestNonPositiveNumberRefused;
const
  BadNumbers: array[0..1] of Integer = (0, -1);
var
  Mig: TdSQLdbMigrator;
  Up1: TStringList;
  Number: Integer;
begin
  // 0 is the base version - the one MigrateDown(0) undoes down to -
  // and nothing below it is a migration: a number that low would be
  // applied but never undone. Refused at registration, nothing left
  // registered
  Up1 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  try
    Up1.Add('create table t1 (id integer primary key)');
    for Number in BadNumbers do
    begin
      try
        Mig.RegisterMigration(Number, 'zero', Up1);
        Fail('Expected EdMigrator');
      except
        on E: EdMigrator do
          AssertEquals(
            'Migration number must be 1 or higher: 0 is the base ' +
            'version, the one without migrations (got ' +
            IntToStr(Number) + ').', E.Message);
      end;
    end;
    Mig.MigrateUp;
    AssertTrue('nothing was registered', not TableExists('t1'));
    AssertEquals('the version table alone', 1, TableCount);
  finally
    Mig.Free;
    Up1.Free;
  end;
end;

procedure TTestMigrator.TestCustomVersionTableName;
var
  Mig: TdSQLdbMigrator;
  Up1: TStringList;
  Rows: TStringList;
begin
  // The version table name is configurable; the default table must not
  // spring into existence behind it
  Up1 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Mig.VersionTableName := 'my_versions';
    Up1.Add('create table t1 (id integer primary key)');
    Mig.RegisterMigration(1, 'one', Up1);
    Mig.MigrateUp;
    AssertTrue('my_versions created', TableExists('my_versions'));
    AssertTrue('schema_version not created',
      not TableExists('schema_version'));
    Rows := VersionRows('my_versions');
    AssertEquals('the version is recorded', 1, Rows.Count);
    AssertEquals('the version is recorded', '1:one', Rows[0]);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
  end;
end;

procedure TTestMigrator.TestReservedWordVersionTableName;
var
  Mig: TdSQLdbMigrator;
  Up1, Down1: TStringList;
  Rows: TStringList;
begin
  // The migrator quotes the version table name in its own SQL: a
  // reserved word is a valid name, and the table is still found under
  // the plain one
  Up1 := TStringList.Create;
  Down1 := TStringList.Create;
  Mig := TdSQLdbMigrator.Create(FCon);
  Rows := nil;
  try
    Mig.VersionTableName := 'select';
    Up1.Add('create table t1 (id integer primary key)');
    Down1.Add('drop table t1');
    Mig.RegisterMigration(1, 'one', Up1, Down1);
    Mig.MigrateUp;
    AssertTrue('the reserved-word table is created', TableExists('select'));
    Rows := VersionRows('"select"');
    AssertEquals('the version is recorded', 1, Rows.Count);
    AssertEquals('the version is recorded', '1:one', Rows[0]);
    FreeAndNil(Rows);
    Mig.MigrateDown(0);
    Rows := VersionRows('"select"');
    AssertEquals('undone through the same table', 0, Rows.Count);
  finally
    Rows.Free;
    Mig.Free;
    Up1.Free;
    Down1.Free;
  end;
end;

procedure TTestMigrator.TestVersionTableNameValidated;
const
  BadNames: array[0..4] of string = ('my versions', '1versions', 'a-b',
    'x; drop table t', '"q"');
var
  Mig: TdSQLdbMigrator;
  Up1: TStringList;
  Bad: string;
begin
  // The version table name reaches the SQL unquoted: only a plain
  // identifier is taken. Empty - silently ignored before - and any
  // other character is refused, and the name in force stays
  Mig := TdSQLdbMigrator.Create(FCon);
  Up1 := TStringList.Create;
  try
    try
      Mig.VersionTableName := '';
      Fail('Expected EdMigrator for the empty name');
    except
      on E: EdMigrator do
        AssertEquals('VersionTableName must not be empty.', E.Message);
    end;
    for Bad in BadNames do
    begin
      try
        Mig.VersionTableName := Bad;
        Fail('Expected EdMigrator for "' + Bad + '"');
      except
        on E: EdMigrator do
          AssertEquals('VersionTableName "' + Bad + '" is not a plain ' +
            'identifier: letters, digits and underscores only, no digit ' +
            'first.', E.Message);
      end;
      AssertEquals('the name in force stays', 'schema_version',
        Mig.VersionTableName);
    end;
    // letters, digits and underscores are taken, folded to lower case
    Mig.VersionTableName := 'My_Versions2';
    AssertEquals('folded to lower case', 'my_versions2',
      Mig.VersionTableName);
    Up1.Add('create table t1 (id integer primary key)');
    Mig.RegisterMigration(1, 'one', Up1);
    Mig.MigrateUp;
    AssertTrue('the table was created under the folded name',
      TableExists('my_versions2'));
  finally
    Mig.Free;
    Up1.Free;
  end;
end;

procedure TTestMigrator.TestEmptyDdlRefused;
var
  Mig: TCountingMigrator;
begin
  // A blank statement is refused before the database is touched: a
  // named error, no statement executed, no transaction left open
  // (Build over a nil table leaves such a string)
  Mig := TCountingMigrator.Create(FCon);
  try
    try
      Mig.ExecuteDdl('');
      Fail('Expected EdMigrator for the empty statement');
    except
      on E: EdMigrator do
        AssertEquals('ExecuteDdl: the statement must not be empty.',
          E.Message);
    end;
    try
      Mig.ExecuteDdl(#9' '#13#10);
      Fail('Expected EdMigrator for the whitespace statement');
    except
      on E: EdMigrator do
        AssertEquals('ExecuteDdl: the statement must not be empty.',
          E.Message);
    end;
    AssertEquals('nothing executed', 0, TCountingBroker.ExecCount);
    AssertTrue('no transaction left open', not FCon.InTransaction);
    AssertTrue('no version table created', not TableExists('schema_version'));
  finally
    Mig.Free;
  end;
end;

initialization
  RegisterTest(TTestMigrator);
end.
