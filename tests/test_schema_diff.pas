unit test_schema_diff;

{$mode objfpc}{$H+}

{ The schema diff of the migrator (EnsureSchema/PlanSchema): a clean
  database plans nothing but CREATEs, a second run executes nothing, a
  missing column arrives as a bare ADD COLUMN and reads NULL on the rows
  that were there before, a drifted declared type refuses with both
  declarations before any statement runs, and the plan is the whole
  vetting - a bad def anywhere in the list stops everything. }

interface

uses
  Classes, SysUtils, fpcunit, testregistry, dNullable, dSqlBuilder,
  dOpf, dOpfMigrator, dSQLdbBroker;

type

  { TDiffPersonV1 - the entity the schema starts with }

  TDiffPersonV1 = class(TObject)
  private
    FId: Int64;
    FName: string;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TDiffPersonV2 - the entity after the change: two columns more }

  TDiffPersonV2 = class(TObject)
  private
    FId: Int64;
    FName: string;
    FRate: Double;
    FNote: TdNullableStr;
  public
    constructor Create;
    destructor Destroy; override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property Rate: Double read FRate write FRate;
    property Note: TdNullableStr read FNote write FNote;
  end;

  { TDiffTag - a second table, so a diff of several defs is covered }

  TDiffTag = class(TObject)
  private
    FId: Int64;
    FWord: string;
  published
    property Id: Int64 read FId write FId;
    property Word: string read FWord write FWord;
  end;

  { TDiffEvent - the date/time family: the field kind of the result set
    keys on the declared word itself }

  TDiffEvent = class(TObject)
  private
    FId: Int64;
    FStamp: TDateTime;
  published
    property Id: Int64 read FId write FId;
    property Stamp: TDateTime read FStamp write FStamp;
  end;

  TDiffPersonV1Table = class(specialize TdGTable<TDiffPersonV1>)
  public
    constructor Create; override;
  end;

  TDiffPersonV1Ddl = specialize TdGCreateTableBuilder<TDiffPersonV1Table>;

  TDiffPersonV2Table = class(specialize TdGTable<TDiffPersonV2>)
  public
    constructor Create; override;
  end;

  TDiffPersonV2Ddl = specialize TdGCreateTableBuilder<TDiffPersonV2Table>;

  TDiffTagTable = class(specialize TdGTable<TDiffTag>)
  public
    constructor Create; override;
  end;

  TDiffTagDdl = specialize TdGCreateTableBuilder<TDiffTagTable>;

  TDiffEventTable = class(specialize TdGTable<TDiffEvent>)
  public
    constructor Create; override;
  end;

  TDiffEventDdl = specialize TdGCreateTableBuilder<TDiffEventTable>;

  { TCountBroker - counts Execute calls through the class var and keeps
    the SQL text of every one of them: the counting query lives inside
    the migrator, the test reads the counter and the texts from the
    class }
  TCountBroker = class(TdSQLdbQueryBroker)
  public
    class var ExecCount: Integer;
    class var ExecutedSql: string;
    procedure Execute; override;
  end;

  TCountQuery = specialize TdGQuery<TCountBroker, TdSQLdbConnector>;
  TCountMigrator = specialize TdGMigrator<TdSQLdbConnector, TCountQuery>;

  { TDiffPgBroker - the PostgreSQL connector type without the
    pqconnection unit: the diff refusal reads the type string alone }
  TDiffPgBroker = class(TdSQLdbConnectionBroker)
  protected
    function GetConnectorType: string; override;
  end;

  TDiffPgConnection = class(specialize TdGConnection<TDiffPgBroker, TdLogger>);
  TDiffPgQuery = class(specialize TdGQuery<TdSQLdbQueryBroker, TDiffPgConnection>);
  TDiffPgMigrator = class(specialize TdGMigrator<TDiffPgConnection, TDiffPgQuery>);

  { TTestSchemaDiff }
  TTestSchemaDiff = class(TTestCase)
  private
    FCon: TdSQLdbConnector;
    FOpf: specialize TdGSQLdbEntityOpf<TDiffPersonV2>;
    function TableExists(const AName: string): Boolean;
    // The declared types the database carries for ATable's columns
    function DeclaredTypes(const ATable: string): TStringList;
    procedure Exec(const ASql: string);
  public
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestPlanOnCleanDatabase;
    procedure TestEnsureSchemaRunsAndIsIdempotent;
    procedure TestPlanEqualsExecutedStatements;
    procedure TestMissingColumnsArriveAsAddColumn;
    procedure TestTypeMismatchRefusedBeforeAnyStatement;
    procedure TestAddedColumnsReadNullOnExistingRows;
    procedure TestBadDefVetsTheWholePlanAway;
    procedure TestDiffRefusesPostgresDouble;
    procedure TestSameAffinityReadsTheSame;
    procedure TestDateFamilyWordsTravelTogether;
  end;

implementation

constructor TDiffPersonV1Table.Create;
begin
  inherited Create;
  Name := 'diffperson';
end;

constructor TDiffPersonV2Table.Create;
begin
  inherited Create;
  Name := 'diffperson';
end;

constructor TDiffPersonV2.Create;
begin
  inherited Create;
  FNote := TdNullableStr.Create;
end;

destructor TDiffPersonV2.Destroy;
begin
  FNote.Free;
  inherited Destroy;
end;

constructor TDiffTagTable.Create;
begin
  inherited Create;
  Name := 'difftag';
end;

constructor TDiffEventTable.Create;
begin
  inherited Create;
  Name := 'diffevent';
end;

procedure TCountBroker.Execute;
begin
  Inc(ExecCount);
  // SQL.Text carries the trailing line ending itself
  ExecutedSql := ExecutedSql + SQL.Text;
  inherited Execute;
end;

function TDiffPgBroker.GetConnectorType: string;
begin
  Result := 'postgresql';
end;

procedure TTestSchemaDiff.SetUp;
begin
  FCon := TdSQLdbConnector.Create(nil);
  FCon.Driver := 'sqlite3';
  FCon.Database := ':memory:';
  // StrictTransactions keeps its default True: the migrator discipline
  // under the strict default is part of what these tests cover
  FCon.Connect;
  TCountBroker.ExecCount := 0;
  TCountBroker.ExecutedSql := '';
end;

procedure TTestSchemaDiff.TearDown;
begin
  FOpf.Free;
  FOpf := nil;
  FCon.Disconnect;
  FCon.Free;
end;

function TTestSchemaDiff.TableExists(const AName: string): Boolean;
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

function TTestSchemaDiff.DeclaredTypes(const ATable: string): TStringList;
var
  Q: TdSQLdbQuery;
begin
  Result := TStringList.Create;
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'PRAGMA table_info(' + ATable + ')';
    Q.Open;
    while not Q.EOF do
    begin
      Result.Add(LowerCase(Q.Field('name').AsString) + '=' +
        UpperCase(Trim(Q.Field('type').AsString)));
      Q.Next;
    end;
    Q.Close;
  finally
    Q.Free;
  end;
end;

procedure TTestSchemaDiff.Exec(const ASql: string);
var
  Q: TdSQLdbQuery;
begin
  // the raw helper statements run under their own explicit transaction:
  // the strict default requires one for a write, and the migrator's own
  // discipline is not theirs to borrow
  FCon.StartTransaction;
  try
    Q := TdSQLdbQuery.Create(FCon);
    try
      Q.SQL.Text := ASql;
      Q.Execute;
    finally
      Q.Free;
    end;
    FCon.Commit;
  except
    FCon.Rollback;
    raise;
  end;
end;

procedure TTestSchemaDiff.TestPlanOnCleanDatabase;
var
  Person: TDiffPersonV2Table;
  Tag: TDiffTagTable;
  Defs: array of TdTableDef;
  Plan: TStringList;
begin
  // a clean database: the plan is the two CREATEs, and reading the
  // schema for it executes nothing (the counting broker never fires).
  // The migrator takes the defs the builder extracts; the temporary
  // migrator stays owned by the connection and dies with it
  Person := TDiffPersonV2Table.Create;
  Tag := TDiffTagTable.Create;
  Plan := nil;
  try
    SetLength(Defs, 2);
    AssertTrue('person def builds', TDiffPersonV2Ddl.MakeTableDef(Person, Defs[0]));
    AssertTrue('tag def builds', TDiffTagDdl.MakeTableDef(Tag, Defs[1]));
    Plan := TCountMigrator.Create(FCon).PlanSchema(Defs);
    AssertEquals('The plan runs no statement', 0, TCountBroker.ExecCount);
    AssertEquals('Two statements for two missing tables', 2, Plan.Count);
    AssertEquals(
      'CREATE TABLE diffperson (id INTEGER PRIMARY KEY, name TEXT NOT NULL, ' +
      'rate REAL NOT NULL, note TEXT)',
      Plan[0]);
    AssertEquals(
      'CREATE TABLE difftag (id INTEGER PRIMARY KEY, word TEXT NOT NULL)',
      Plan[1]);
  finally
    Plan.Free;
    Tag.Free;
    Person.Free;
  end;
end;

procedure TTestSchemaDiff.TestEnsureSchemaRunsAndIsIdempotent;
var
  Mig: TCountMigrator;
  Person: TDiffPersonV2Table;
  Tag: TDiffTagTable;
  Defs: array of TdTableDef;
  Plan: TStringList;
begin
  // a clean database - diff - the tables are there; a second diff
  // executes nothing at all (the counting broker never fires) and the
  // plan comes back empty
  Mig := TCountMigrator.Create(FCon);
  Person := TDiffPersonV2Table.Create;
  Tag := TDiffTagTable.Create;
  Plan := nil;
  try
    SetLength(Defs, 2);
    AssertTrue('person def builds', TDiffPersonV2Ddl.MakeTableDef(Person, Defs[0]));
    AssertTrue('tag def builds', TDiffTagDdl.MakeTableDef(Tag, Defs[1]));
    Mig.EnsureSchema(Defs);
    AssertEquals('Both tables created', 2, TCountBroker.ExecCount);
    AssertTrue('diffperson is there', TableExists('diffperson'));
    AssertTrue('difftag is there', TableExists('difftag'));

    TCountBroker.ExecCount := 0;
    Mig.EnsureSchema(Defs);
    AssertEquals('The second diff executes nothing', 0, TCountBroker.ExecCount);

    Plan := Mig.PlanSchema(Defs);
    AssertEquals('The plan of an up-to-date schema is empty', 0, Plan.Count);
    AssertEquals('The plan of an up-to-date schema runs nothing', 0,
      TCountBroker.ExecCount);
  finally
    Plan.Free;
    Tag.Free;
    Person.Free;
    Mig.Free;
  end;
end;

procedure TTestSchemaDiff.TestPlanEqualsExecutedStatements;
var
  Mig: TCountMigrator;
  Person: TDiffPersonV1Table;
  Defs: array of TdTableDef;
  Plan: TStringList;
begin
  // the statements PlanSchema answers are exactly the ones
  // EnsureSchema executes: one call before (the plan), one after (the
  // counter) - and the executed CREATE is the planned one
  Mig := TCountMigrator.Create(FCon);
  Person := TDiffPersonV1Table.Create;
  Plan := nil;
  try
    SetLength(Defs, 1);
    AssertTrue('person def builds', TDiffPersonV1Ddl.MakeTableDef(Person, Defs[0]));
    Plan := Mig.PlanSchema(Defs);
    AssertEquals('One statement planned', 1, Plan.Count);
    AssertEquals(
      'CREATE TABLE diffperson (id INTEGER PRIMARY KEY, name TEXT NOT NULL)',
      Plan[0]);

    Mig.EnsureSchema(Defs);
    AssertEquals('EnsureSchema executed the planned one statement', 1,
      TCountBroker.ExecCount);
    // the executed statement is the planned one, text and all - the
    // second half of the promise the test's name makes
    AssertEquals('The executed statement is the planned one',
      Plan[0] + LineEnding, TCountBroker.ExecutedSql);
  finally
    Plan.Free;
    Person.Free;
    Mig.Free;
  end;
end;

procedure TTestSchemaDiff.TestMissingColumnsArriveAsAddColumn;
var
  Mig: TdSQLdbMigrator;
  V1: TDiffPersonV1Table;
  V2: TDiffPersonV2Table;
  Defs: array of TdTableDef;
  Plan: TStringList;
  Types: TStringList;
begin
  // a table the database already holds is compared column by column:
  // the missing two arrive as bare ADD COLUMNs (no NOT NULL - SQLite
  // refuses it without a default on a non-empty table), the declared
  // types land as the def renders them
  Mig := TdSQLdbMigrator.Create(FCon);
  V1 := TDiffPersonV1Table.Create;
  V2 := TDiffPersonV2Table.Create;
  Plan := nil;
  Types := nil;
  try
    SetLength(Defs, 1);
    AssertTrue('V1 def builds', TDiffPersonV1Ddl.MakeTableDef(V1, Defs[0]));
    Mig.EnsureSchema(Defs);
    AssertTrue('V2 def builds', TDiffPersonV2Ddl.MakeTableDef(V2, Defs[0]));
    Plan := Mig.PlanSchema(Defs);
    AssertEquals('Two columns to add', 2, Plan.Count);
    AssertEquals('ALTER TABLE diffperson ADD COLUMN rate REAL', Plan[0]);
    AssertEquals('ALTER TABLE diffperson ADD COLUMN note TEXT', Plan[1]);
    Plan.Free;
    Plan := nil;

    Mig.EnsureSchema(Defs);
    Types := DeclaredTypes('diffperson');
    AssertEquals('id=INTEGER', 'id=INTEGER', Types[0]);
    AssertEquals('name=TEXT', 'name=TEXT', Types[1]);
    AssertEquals('rate=REAL', 'rate=REAL', Types[2]);
    AssertEquals('note=TEXT', 'note=TEXT', Types[3]);
  finally
    Types.Free;
    Plan.Free;
    V2.Free;
    V1.Free;
    Mig.Free;
  end;
end;

procedure TTestSchemaDiff.TestTypeMismatchRefusedBeforeAnyStatement;
var
  Mig: TCountMigrator;
  V2: TDiffPersonV2Table;
  Defs: array of TdTableDef;
begin
  // a column that is there under another declared type refuses the
  // whole run - SQLite cannot alter a column type - and refuses before
  // the first statement: the counting broker never fires (the migrator
  // runs over it, its Execute is what the counter reads)
  Mig := TCountMigrator.Create(FCon);
  V2 := TDiffPersonV2Table.Create;
  try
    // rate exists as INTEGER, the def carries REAL
    Exec('create table diffperson (id integer primary key, ' +
      'name text not null, rate integer)');
    SetLength(Defs, 1);
    AssertTrue('V2 def builds', TDiffPersonV2Ddl.MakeTableDef(V2, Defs[0]));
    try
      Mig.EnsureSchema(Defs);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals(
          'Column "Rate" of table "diffperson" is declared "INTEGER" in ' +
          'the database but "REAL" in the definition: SQLite cannot alter ' +
          'a column type.', E.Message);
    end;
    AssertEquals('Nothing executed for a refused plan', 0,
      TCountBroker.ExecCount);
  finally
    V2.Free;
    Mig.Free;
  end;
end;

procedure TTestSchemaDiff.TestAddedColumnsReadNullOnExistingRows;
var
  Mig: TdSQLdbMigrator;
  V1: TDiffPersonV1Table;
  V2: TDiffPersonV2Table;
  Defs: array of TdTableDef;
begin
  // rows written before the diff keep their values and read the added
  // columns as NULL: zero for the ordinary property, HasValue=False for
  // the wrapper
  Mig := TdSQLdbMigrator.Create(FCon);
  V1 := TDiffPersonV1Table.Create;
  V2 := TDiffPersonV2Table.Create;
  try
    SetLength(Defs, 1);
    AssertTrue('V1 def builds', TDiffPersonV1Ddl.MakeTableDef(V1, Defs[0]));
    Mig.EnsureSchema(Defs);
    Exec('insert into diffperson (id, name) values (5, ''old row'')');
    AssertTrue('V2 def builds', TDiffPersonV2Ddl.MakeTableDef(V2, Defs[0]));
    Mig.EnsureSchema(Defs);

    FOpf := specialize TdGSQLdbEntityOpf<TDiffPersonV2>.Create(FCon, 'diffperson');
    FOpf.Entity.Id := 5;
    FOpf.Entity.Name := '';
    AssertTrue('The old row is found', FOpf.Get);
    AssertEquals('The stored name survives', 'old row', FOpf.Entity.Name);
    AssertEquals('The added REAL reads as zero', 0.0, FOpf.Entity.Rate);
    AssertFalse('The added wrapper has no value', FOpf.Entity.Note.HasValue);
  finally
    V2.Free;
    V1.Free;
    Mig.Free;
  end;
end;

procedure TTestSchemaDiff.TestBadDefVetsTheWholePlanAway;
var
  Mig: TCountMigrator;
  Good: TDiffPersonV2Table;
  Bad: TDiffTagTable;
  Defs: array of TdTableDef;
begin
  // the whole plan is vetted before the first statement executes: a bad
  // def - here a table name that is no plain identifier - refuses the
  // run with nothing executed, not even the good table before it (the
  // counting migrator makes the counter read the run)
  Mig := TCountMigrator.Create(FCon);
  Good := TDiffPersonV2Table.Create;
  Bad := TDiffTagTable.Create;
  try
    SetLength(Defs, 2);
    AssertTrue('person def builds', TDiffPersonV2Ddl.MakeTableDef(Good, Defs[0]));
    // the bad name must be in before the def is extracted - the def
    // carries the name the render then refuses
    Bad.Name := 'bad tag';
    AssertTrue('tag def builds', TDiffTagDdl.MakeTableDef(Bad, Defs[1]));
    try
      Mig.EnsureSchema(Defs);
      Fail('Expected EdSqlBuilder');
    except
      on E: EdSqlBuilder do
        AssertEquals('Table name must be a plain identifier: "bad tag".',
          E.Message);
    end;
    AssertEquals('Nothing executed for a refused plan', 0,
      TCountBroker.ExecCount);
    AssertFalse('The good table was not created either',
      TableExists('diffperson'));
  finally
    Bad.Free;
    Good.Free;
    Mig.Free;
  end;
end;

procedure TTestSchemaDiff.TestDiffRefusesPostgresDouble;
var
  Con: TDiffPgConnection;
  Mig: TDiffPgMigrator;
  V2: TDiffPersonV2Table;
  Defs: array of TdTableDef;
begin
  // the schema diff reads the schema through PRAGMA table_info: the
  // PostgreSQL dialect refuses with its name before the first
  // statement - the connector type comes from a broker double, no
  // server involved
  Con := TDiffPgConnection.Create(nil);
  Mig := nil;
  V2 := nil;
  try
    Mig := TDiffPgMigrator.Create(Con);
    V2 := TDiffPersonV2Table.Create;
    SetLength(Defs, 1);
    AssertTrue('def builds', TDiffPersonV2Ddl.MakeTableDef(V2, Defs[0]));
    try
      Mig.EnsureSchema(Defs);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals('"EnsureSchema" reads the schema through PRAGMA ' +
          'table_info and supports SQLite only (dialect "postgresql").',
          E.Message);
    end;
    try
      Mig.PlanSchema(Defs);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals('"PlanSchema" reads the schema through PRAGMA ' +
          'table_info and supports SQLite only (dialect "postgresql").',
          E.Message);
    end;
  finally
    V2.Free;
    Mig.Free;
    Con.Free;
  end;
end;

procedure TTestSchemaDiff.TestSameAffinityReadsTheSame;
var
  Mig: TCountMigrator;
  V2: TDiffPersonV2Table;
  Defs: array of TdTableDef;
  Plan: TStringList;
begin
  // an existing database may spell its declared types differently: the
  // words are equal when they read the same way back - the affinity
  // classes match (bigint for the def's INTEGER, varchar(100) for the
  // def's TEXT, double precision for the def's REAL, clob for the def's
  // TEXT) - so the def applies with no statement at all and the rows
  // read through the entity mapping
  Mig := TCountMigrator.Create(FCon);
  V2 := TDiffPersonV2Table.Create;
  Plan := nil;
  try
    Exec('create table diffperson (id bigint primary key, ' +
      'name varchar(100) not null, rate double precision, note clob)');
    Exec('insert into diffperson (id, name, rate, note) values ' +
      '(1, ''ada'', 2.5, ''first'')');
    SetLength(Defs, 1);
    AssertTrue('V2 def builds', TDiffPersonV2Ddl.MakeTableDef(V2, Defs[0]));
    Plan := Mig.PlanSchema(Defs);
    AssertEquals('The plan of equivalent words is empty', 0, Plan.Count);
    AssertEquals('The schema look ran no statement', 0,
      TCountBroker.ExecCount);

    Mig.EnsureSchema(Defs);
    AssertEquals('Nothing to execute for equivalent words', 0,
      TCountBroker.ExecCount);

    FOpf := specialize TdGSQLdbEntityOpf<TDiffPersonV2>.Create(FCon, 'diffperson');
    FOpf.Entity.Id := 1;
    AssertTrue('The row is found', FOpf.Get);
    AssertEquals('The varchar(100) name reads', 'ada', FOpf.Entity.Name);
    AssertEquals('The double precision rate reads', 2.5, FOpf.Entity.Rate);
    AssertTrue('The clob note has a value', FOpf.Entity.Note.HasValue);
    AssertEquals('The clob note reads', 'first', FOpf.Entity.Note.Value);
  finally
    Plan.Free;
    V2.Free;
    Mig.Free;
  end;
end;

procedure TTestSchemaDiff.TestDateFamilyWordsTravelTogether;
var
  Mig: TCountMigrator;
  Event: TDiffEventTable;
  Defs: array of TdTableDef;
begin
  // the date/time words read by their declared spelling - the SQLite
  // connection maps TIMESTAMP, DATETIME, DATE, TIME prefixes onto the
  // field kinds: they travel together (datetime passes for the def's
  // timestamp), while a NUMERIC column does not although its affinity
  // class is the same one (its field kind is no date kind, AsDateTime
  // would refuse it) - and the refusal names both declarations as
  // before, nothing executed
  Mig := TCountMigrator.Create(FCon);
  Event := TDiffEventTable.Create;
  try
    Exec('create table diffevent (id integer primary key, stamp datetime)');
    SetLength(Defs, 1);
    AssertTrue('event def builds', TDiffEventDdl.MakeTableDef(Event, Defs[0]));
    Mig.EnsureSchema(Defs);
    AssertEquals('The date family word passes for the def''s timestamp',
      0, TCountBroker.ExecCount);

    Exec('drop table diffevent');
    Exec('create table diffevent (id integer primary key, stamp numeric)');
    try
      Mig.EnsureSchema(Defs);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals(
          'Column "Stamp" of table "diffevent" is declared "NUMERIC" in ' +
          'the database but "TIMESTAMP" in the definition: SQLite cannot ' +
          'alter a column type.', E.Message);
    end;
    AssertEquals('Nothing executed for the refused plan', 0,
      TCountBroker.ExecCount);
  finally
    Event.Free;
    Mig.Free;
  end;
end;

initialization
  RegisterTest(TTestSchemaDiff);
end.
