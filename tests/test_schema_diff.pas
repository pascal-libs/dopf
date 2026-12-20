unit test_schema_diff;

{$mode objfpc}{$H+}

{ The schema diff of the migrator (EnsureSchema/PlanSchema): a clean
  database plans nothing but CREATEs, a second run executes nothing, a
  missing column arrives as a bare ADD COLUMN and reads NULL on the rows
  that were there before, a drifted declared type refuses with both
  declarations before any statement runs, and the plan is the whole
  vetting - a bad def anywhere in the list stops everything. The diff
  runs on every dialect: the SQLite behavior runs over the real
  in-memory database, the PostgreSQL and MySQL behavior runs over a
  catalog double that answers the schema reads from state the executed
  statements themselves wrote - no live server, every statement is a
  golden. }

interface

uses
  Classes, SysUtils, DB, fpcunit, testregistry, dNullable, dUtils,
  dSqlBuilder, dOpf, dOpfMigrator, dSQLdbBroker;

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

  { TDiffFlag - the MySQL boolean: the engine stores a BOOLEAN column as
    TINYINT and answers its catalog with the stored type }

  TDiffFlag = class(TObject)
  private
    FId: Int64;
    FFlag: Boolean;
  published
    property Id: Int64 read FId write FId;
    property Flag: Boolean read FFlag write FFlag;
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

  TDiffFlagTable = class(specialize TdGTable<TDiffFlag>)
  public
    constructor Create; override;
  end;

  TDiffFlagDdl = specialize TdGCreateTableBuilder<TDiffFlagTable>;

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

  { TDiffCatalogField - a TField carrying its string straight from the
    getter, the shape of the two columns the schema reads take }
  TDiffCatalogField = class(TStringField)
  private
    FValue: string;
  protected
    function GetAsString: string; override;
  public
    property Value: string read FValue write FValue;
  end;

  { TDiffCatalogBroker - the connection side of the catalog double: the
    connector type is a string the test reports ('postgresql', 'mysql' -
    or 'firebird' for the refusal), no unit of a server linked in, the
    transaction lives in a flag like a real one asks it back }
  TDiffCatalogBroker = class(TdSQLdbConnectionBroker)
  public
    class var ReportedType: string;
    class var InTx: Boolean;
  protected
    function GetConnectorType: string; override;
  public
    procedure StartTransaction; override;
    procedure Commit; override;
    procedure Rollback; override;
    function InTransaction: Boolean; override;
  end;

  TDiffCatalogConnection = class(specialize TdGConnection<TDiffCatalogBroker,
    TdLogger>);

  { TDiffCatalogQueryBroker - the query side: it records every Execute,
    applies what the executed statements say to an in-memory catalog
    (a CREATE adds the table with its columns as rendered, an ADD
    COLUMN extends it), and answers the schema reads - the presence
    look and the columns read - from that catalog through the bound
    :table_name, so a diff over the server dialects runs to its golden
    statements with no server. The state is class-side and the test
    reads it, like TCountBroker's counter; the reads go through
    TDiffCatalogField values fed from the row in force }
  TDiffCatalogQueryBroker = class(TdSQLdbQueryBroker)
  private
    FNameField: TDiffCatalogField;
    FTypeField: TDiffCatalogField;
    // the rows of the read in force: 'name=TYPE' pairs of the columns
    // read, the bare name of a found presence look
    class var Rows: TStringList;
    class var RowIndex: Integer;
  public
    class var Execs: TStringList; // SQL of every Execute
    // the catalog: the table name (lower case) mapped to its columns, a
    // TStringList of 'name=TYPE' pairs - the names lower case, the
    // types upper case
    class var Tables: TStringList;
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

  TDiffCatalogQuery = class(specialize TdGQuery<TDiffCatalogQueryBroker,
    TDiffCatalogConnection>);
  TDiffCatalogMigrator = class(specialize TdGMigrator<TDiffCatalogConnection,
    TDiffCatalogQuery>);

  { TTestSchemaDiff }
  TTestSchemaDiff = class(TTestCase)
  private
    FCon: TdSQLdbConnector;
    FOpf: specialize TdGSQLdbEntityOpf<TDiffPersonV2>;
    function TableExists(const AName: string): Boolean;
    // The declared types the database carries for ATable's columns
    function DeclaredTypes(const ATable: string): TStringList;
    procedure Exec(const ASql: string);
    // Puts a table with its columns into the catalog double, as a real
    // server answers it: 'col=TYPE' pairs, the types the canonical
    // words of information_schema
    procedure SeedCatalog(const AName, APairs: string);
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
    procedure TestSchemaReadSqlGoldens;
    procedure TestDiffRunsOnThePgDialect;
    procedure TestDiffRunsOnTheMySQLDialect;
    procedure TestMissingColumnsOnTheServerDialects;
    procedure TestServerTypeMismatchRefusesBeforeAnyStatement;
    procedure TestServerDateFamilyWordsTravelTogether;
    procedure TestMySqlBooleanReadsTheTinyintBack;
    procedure TestDiffRefusesTheUnknownConnectorStill;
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

constructor TDiffFlagTable.Create;
begin
  inherited Create;
  Name := 'diffflag';
end;

procedure TCountBroker.Execute;
begin
  Inc(ExecCount);
  // SQL.Text carries the trailing line ending itself
  ExecutedSql := ExecutedSql + SQL.Text;
  inherited Execute;
end;

function TDiffCatalogField.GetAsString: string;
begin
  Result := FValue;
end;

function TDiffCatalogBroker.GetConnectorType: string;
begin
  Result := ReportedType;
end;

procedure TDiffCatalogBroker.StartTransaction;
begin
  // no server: the transaction lives in this flag - and the connection
  // asks InTransaction back, like over a real one
  InTx := True;
end;

procedure TDiffCatalogBroker.Commit;
begin
  InTx := False;
end;

procedure TDiffCatalogBroker.Rollback;
begin
  InTx := False;
end;

function TDiffCatalogBroker.InTransaction: Boolean;
begin
  Result := InTx;
end;

constructor TDiffCatalogQueryBroker.Create;
begin
  inherited Create;
  FreeAndNil(Execs);
  Execs := TStringList.Create;
  FreeAndNil(Tables);
  Tables := TStringList.Create;
  FreeAndNil(Rows);
  Rows := TStringList.Create;
  RowIndex := -1;
  FNameField := TDiffCatalogField.Create(nil);
  FNameField.FieldName := 'column_name';
  FTypeField := TDiffCatalogField.Create(nil);
  FTypeField.FieldName := 'data_type';
end;

destructor TDiffCatalogQueryBroker.Destroy;
begin
  FreeAndNil(Execs);
  FreeAndNil(Tables);
  FreeAndNil(Rows);
  FNameField.Free;
  FTypeField.Free;
  inherited Destroy;
end;

procedure TDiffCatalogQueryBroker.Execute;
var
  S, Body, Item, Col, Typ, Name: string;
  Cols: TStringList;
  P: Integer;

  // the columns of a CREATE's body, as the statement rendered them: the
  // name lower case, the type upper case - the modifiers cut off, the
  // table constraints and the foreign keys skipped (the diff's CREATEs
  // carry none of them: a single key inlines, the skip keeps the parse
  // total)
  procedure ReadColumns(const ABody: string; AList: TStringList);
  var
    Rest, It: string;
    Q: Integer;
  begin
    Rest := ABody;
    while Rest <> '' do
    begin
      Q := Pos(', ', Rest);
      if Q = 0 then
        Q := Length(Rest) + 1;
      It := Trim(Copy(Rest, 1, Q - 1));
      System.Delete(Rest, 1, Q);
      if (Pos('PRIMARY KEY (', It) = 1) or (Pos('FOREIGN KEY (', It) = 1) or
         (Pos('UNIQUE (', It) = 1) then
        Continue;
      // the type ends where the modifiers start - System.Delete, the
      // broker's own Delete would shadow the routine here
      Q := Pos(' NOT NULL', It);
      if Q > 0 then
        System.Delete(It, Q, MaxInt);
      Q := Pos(' PRIMARY KEY', It);
      if Q > 0 then
        System.Delete(It, Q, MaxInt);
      Q := Pos(' GENERATED', It);
      if Q > 0 then
        System.Delete(It, Q, MaxInt);
      Q := Pos(' AUTO_INCREMENT', It);
      if Q > 0 then
        System.Delete(It, Q, MaxInt);
      Q := Pos(' ', It);
      AList.Add(LowerCase(Copy(It, 1, Q - 1)) + '=' +
        UpperCase(Trim(Copy(It, Q + 1, MaxInt))));
    end;
  end;

begin
  // the text of the statement, trimmed of the line ending TStrings.Text
  // appends - and the catalog becomes what the statement says: a CREATE
  // adds its table with the columns as rendered, an ADD COLUMN extends
  // it, so a second diff reads back what the first one wrote and
  // executes nothing
  S := Trim(SQL.Text);
  Execs.Add(S);
  if Pos('CREATE TABLE ', S) = 1 then
  begin
    P := Pos(' (', S);
    Name := LowerCase(Copy(S, Length('CREATE TABLE ') + 1,
      P - Length('CREATE TABLE ') - 1));
    Body := Copy(S, P + 2, Length(S) - P - 2);
    Cols := TStringList.Create;
    ReadColumns(Body, Cols);
    Tables.AddObject(Name, Cols);
  end
  else if Pos('ALTER TABLE ', S) = 1 then
  begin
    // ALTER TABLE <name> ADD COLUMN <col> <type...> - the statement the
    // diff builds, with the bare column the plan carries
    S := Copy(S, Length('ALTER TABLE ') + 1, MaxInt);
    P := Pos(' ADD COLUMN ', S);
    Name := LowerCase(Copy(S, 1, P - 1));
    Item := Copy(S, P + Length(' ADD COLUMN '), MaxInt);
    P := Pos(' ', Item);
    Col := LowerCase(Copy(Item, 1, P - 1));
    Typ := UpperCase(Trim(Copy(Item, P + 1, MaxInt)));
    Cols := TStringList(Tables.Objects[Tables.IndexOf(Name)]);
    if Cols <> nil then
      Cols.Add(Col + '=' + Typ);
  end;
end;

procedure TDiffCatalogQueryBroker.Open;
var
  Cols: TStringList;
  T: string;
begin
  // the reads answer from state: the presence look answers the bound
  // :table_name against the catalog, the columns read feeds its rows
  Rows.Clear;
  RowIndex := 0;
  T := Param('table_name').AsString;
  if Pos('information_schema.columns', SQL.Text) > 0 then
  begin
    Cols := TStringList(Tables.Objects[Tables.IndexOf(LowerCase(T))]);
    if Cols <> nil then
      Rows.AddStrings(Cols);
  end
  else if Pos('information_schema.tables', SQL.Text) > 0 then
  begin
    if Tables.IndexOf(LowerCase(T)) > -1 then
      Rows.Add(T);
  end;
end;

procedure TDiffCatalogQueryBroker.Close;
begin
  RowIndex := -1;
  Rows.Clear;
end;

procedure TDiffCatalogQueryBroker.Next;
begin
  Inc(RowIndex);
end;

function TDiffCatalogQueryBroker.IsEmpty: Boolean;
begin
  Result := Rows.Count = 0;
end;

function TDiffCatalogQueryBroker.GetEOF: Boolean;
begin
  Result := RowIndex >= Rows.Count;
end;

function TDiffCatalogQueryBroker.Field(const AName: string): TField;
var
  N, T, Pair: string;
  P: Integer;
begin
  // the two columns the read takes, fed from the row in force
  N := '';
  T := '';
  if (RowIndex >= 0) and (RowIndex < Rows.Count) then
  begin
    Pair := Rows[RowIndex];
    P := Pos('=', Pair);
    N := Copy(Pair, 1, P - 1);
    T := Copy(Pair, P + 1, MaxInt);
  end;
  FNameField.Value := N;
  FTypeField.Value := T;
  if SameText(AName, 'column_name') then
    Result := FNameField
  else
    Result := FTypeField;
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

procedure TTestSchemaDiff.SeedCatalog(const AName, APairs: string);
var
  Cols: TStringList;
  Rest, Pair: string;
  P: Integer;
begin
  // the catalog as a real server answers it: 'col=TYPE' pairs, the
  // types the canonical words of information_schema - the name is what
  // the presence look finds, the pairs what the columns read feeds
  // back
  Cols := TStringList.Create;
  Rest := APairs;
  while Rest <> '' do
  begin
    P := Pos(',', Rest);
    if P = 0 then
      P := Length(Rest) + 1;
    Pair := Trim(Copy(Rest, 1, P - 1));
    Delete(Rest, 1, P);
    if Pair <> '' then
      Cols.Add(Pair);
  end;
  TDiffCatalogQueryBroker.Tables.AddObject(LowerCase(AName), Cols);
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

procedure TTestSchemaDiff.TestSchemaReadSqlGoldens;
begin
  // the schema reads are SELECTs in every dialect, pinned like the
  // version table's ones: the servers go through information_schema
  // bound to the database in force (current_schema() on PostgreSQL,
  // DATABASE() on MySQL) - the same scoping the version table look
  // applies, the columns in the table's own order; the SQLite pragma
  // carries the name in its text, a plain identifier the def render
  // has already enforced
  AssertEquals('SELECT name FROM sqlite_master WHERE type = ''table''' +
    ' AND name = :table_name',
    TdSQLdbMigrator.TableExistsSql(dialectSQLite));
  AssertEquals('SELECT table_name FROM information_schema.tables' +
    ' WHERE table_name = :table_name' +
    ' AND table_schema = current_schema()' +
    ' AND table_type = ''BASE TABLE''',
    TdSQLdbMigrator.TableExistsSql(dialectPostgres));
  AssertEquals('SELECT table_name FROM information_schema.tables' +
    ' WHERE table_name = :table_name' +
    ' AND table_schema = DATABASE()' +
    ' AND table_type = ''BASE TABLE''',
    TdSQLdbMigrator.TableExistsSql(dialectMySQL));
  AssertEquals('PRAGMA table_info(diffperson)',
    TdSQLdbMigrator.TableColumnsSql(dialectSQLite, 'diffperson'));
  AssertEquals('SELECT column_name, data_type FROM information_schema.columns' +
    ' WHERE table_name = :table_name' +
    ' AND table_schema = current_schema()' +
    ' ORDER BY ordinal_position',
    TdSQLdbMigrator.TableColumnsSql(dialectPostgres, 'diffperson'));
  AssertEquals('SELECT column_name, data_type FROM information_schema.columns' +
    ' WHERE table_name = :table_name' +
    ' AND table_schema = DATABASE()' +
    ' ORDER BY ordinal_position',
    TdSQLdbMigrator.TableColumnsSql(dialectMySQL, 'diffperson'));
end;

procedure TTestSchemaDiff.TestDiffRunsOnThePgDialect;
var
  Con: TDiffCatalogConnection;
  Mig: TDiffCatalogMigrator;
  Person: TDiffPersonV2Table;
  Defs: array of TdTableDef;
  Plan: TStringList;
begin
  // the diff runs on the PostgreSQL dialect over the catalog double: a
  // clean database executes the golden CREATE (the identity key, DOUBLE
  // PRECISION for the float), the catalog is what the statement said,
  // the second diff executes nothing and the plan of the up-to-date
  // schema is empty. No live server
  TDiffCatalogBroker.ReportedType := 'postgresql';
  Con := TDiffCatalogConnection.Create(nil);
  Mig := nil;
  Person := nil;
  Plan := nil;
  try
    Mig := TDiffCatalogMigrator.Create(Con);
    Person := TDiffPersonV2Table.Create;
    SetLength(Defs, 1);
    AssertTrue('person def builds', TDiffPersonV2Ddl.MakeTableDef(Person, Defs[0]));
    Mig.EnsureSchema(Defs);
    AssertEquals('One statement executed', 1,
      TDiffCatalogQueryBroker.Execs.Count);
    AssertEquals(
      'CREATE TABLE diffperson (id BIGINT GENERATED BY DEFAULT AS ' +
      'IDENTITY PRIMARY KEY, name TEXT NOT NULL, rate DOUBLE PRECISION ' +
      'NOT NULL, note TEXT)', TDiffCatalogQueryBroker.Execs[0]);

    Mig.EnsureSchema(Defs);
    AssertEquals('The second diff executes nothing', 1,
      TDiffCatalogQueryBroker.Execs.Count);

    Plan := Mig.PlanSchema(Defs);
    AssertEquals('The plan of an up-to-date schema is empty', 0, Plan.Count);
  finally
    Plan.Free;
    Person.Free;
    Mig.Free;
    Con.Free;
  end;
end;

procedure TTestSchemaDiff.TestDiffRunsOnTheMySQLDialect;
var
  Con: TDiffCatalogConnection;
  Mig: TDiffCatalogMigrator;
  Person: TDiffPersonV2Table;
  Defs: array of TdTableDef;
  Plan: TStringList;
begin
  // the same run on the MySQL dialect: the AUTO_INCREMENT key, DOUBLE
  // for the float - the statement is the dialect's own, the second diff
  // executes nothing, the plan is empty
  TDiffCatalogBroker.ReportedType := 'mysql';
  Con := TDiffCatalogConnection.Create(nil);
  Mig := nil;
  Person := nil;
  Plan := nil;
  try
    Mig := TDiffCatalogMigrator.Create(Con);
    Person := TDiffPersonV2Table.Create;
    SetLength(Defs, 1);
    AssertTrue('person def builds', TDiffPersonV2Ddl.MakeTableDef(Person, Defs[0]));
    Mig.EnsureSchema(Defs);
    AssertEquals('One statement executed', 1,
      TDiffCatalogQueryBroker.Execs.Count);
    AssertEquals(
      'CREATE TABLE diffperson (id BIGINT AUTO_INCREMENT PRIMARY KEY, ' +
      'name TEXT NOT NULL, rate DOUBLE NOT NULL, note TEXT)',
      TDiffCatalogQueryBroker.Execs[0]);

    Mig.EnsureSchema(Defs);
    AssertEquals('The second diff executes nothing', 1,
      TDiffCatalogQueryBroker.Execs.Count);

    Plan := Mig.PlanSchema(Defs);
    AssertEquals('The plan of an up-to-date schema is empty', 0, Plan.Count);
  finally
    Plan.Free;
    Person.Free;
    Mig.Free;
    Con.Free;
  end;
end;

procedure TTestSchemaDiff.TestMissingColumnsOnTheServerDialects;
var
  Con: TDiffCatalogConnection;
  Mig: TDiffCatalogMigrator;
  V2: TDiffPersonV2Table;
  Defs: array of TdTableDef;
  Plan: TStringList;
begin
  // an existing table on the server dialects is compared column by
  // column: the missing two arrive as bare ADD COLUMNs in the dialect's
  // own type words, the run is idempotent - the catalog becomes what
  // the statements said - and the plan of the diff the double executed
  // comes back empty. The seed is the catalog word a real server
  // answers for the V1 shape
  V2 := nil;
  Plan := nil;
  try
    // PostgreSQL
    TDiffCatalogBroker.ReportedType := 'postgresql';
    Con := TDiffCatalogConnection.Create(nil);
    try
      Mig := TDiffCatalogMigrator.Create(Con);
      try
        SeedCatalog('diffperson', 'id=BIGINT,name=TEXT');
        V2 := TDiffPersonV2Table.Create;
        SetLength(Defs, 1);
        AssertTrue('V2 def builds', TDiffPersonV2Ddl.MakeTableDef(V2, Defs[0]));
        Plan := Mig.PlanSchema(Defs);
        AssertEquals('Two columns to add', 2, Plan.Count);
        AssertEquals('ALTER TABLE diffperson ADD COLUMN rate DOUBLE PRECISION',
          Plan[0]);
        AssertEquals('ALTER TABLE diffperson ADD COLUMN note TEXT', Plan[1]);
        FreeAndNil(Plan);

        Mig.EnsureSchema(Defs);
        AssertEquals('Both columns executed', 2,
          TDiffCatalogQueryBroker.Execs.Count);
        Mig.EnsureSchema(Defs);
        AssertEquals('The second diff executes nothing', 2,
          TDiffCatalogQueryBroker.Execs.Count);
        Plan := Mig.PlanSchema(Defs);
        AssertEquals('The plan of the executed diff is empty', 0, Plan.Count);
        FreeAndNil(Plan);
      finally
        Mig.Free;
      end;
    finally
      Con.Free;
      FreeAndNil(V2);
    end;

    // MySQL
    TDiffCatalogBroker.ReportedType := 'mysql';
    Con := TDiffCatalogConnection.Create(nil);
    try
      Mig := TDiffCatalogMigrator.Create(Con);
      try
        SeedCatalog('diffperson', 'id=BIGINT,name=TEXT');
        V2 := TDiffPersonV2Table.Create;
        SetLength(Defs, 1);
        AssertTrue('V2 def builds', TDiffPersonV2Ddl.MakeTableDef(V2, Defs[0]));
        Plan := Mig.PlanSchema(Defs);
        AssertEquals('Two columns to add on MySQL', 2, Plan.Count);
        AssertEquals('ALTER TABLE diffperson ADD COLUMN rate DOUBLE', Plan[0]);
        AssertEquals('ALTER TABLE diffperson ADD COLUMN note TEXT', Plan[1]);
        FreeAndNil(Plan);

        Mig.EnsureSchema(Defs);
        AssertEquals('Both columns executed on MySQL', 2,
          TDiffCatalogQueryBroker.Execs.Count);
        Mig.EnsureSchema(Defs);
        AssertEquals('The second diff executes nothing on MySQL', 2,
          TDiffCatalogQueryBroker.Execs.Count);
        Plan := Mig.PlanSchema(Defs);
        AssertEquals('The plan of the executed diff is empty on MySQL', 0,
          Plan.Count);
      finally
        Mig.Free;
      end;
    finally
      Con.Free;
      FreeAndNil(V2);
    end;
  finally
    Plan.Free;
    V2.Free;
  end;
end;

procedure TTestSchemaDiff.TestServerTypeMismatchRefusesBeforeAnyStatement;
var
  Con: TDiffCatalogConnection;
  Mig: TDiffCatalogMigrator;
  V2: TDiffPersonV2Table;
  Defs: array of TdTableDef;
begin
  // a server column that is there under another declared type refuses
  // the whole run with both declarations - the diff does not alter a
  // column type, a silent bypass would break the mapping of the read
  // path - and refuses before the first statement: the statements log
  // stays empty
  V2 := nil;
  try
    // PostgreSQL: an INTEGER column under the def's DOUBLE PRECISION
    TDiffCatalogBroker.ReportedType := 'postgresql';
    Con := TDiffCatalogConnection.Create(nil);
    try
      Mig := TDiffCatalogMigrator.Create(Con);
      try
        SeedCatalog('diffperson', 'id=BIGINT,name=TEXT,rate=INTEGER');
        V2 := TDiffPersonV2Table.Create;
        SetLength(Defs, 1);
        AssertTrue('V2 def builds', TDiffPersonV2Ddl.MakeTableDef(V2, Defs[0]));
        try
          Mig.EnsureSchema(Defs);
          Fail('Expected EdMigrator');
        except
          on E: EdMigrator do
            AssertEquals(
              'Column "Rate" of table "diffperson" is declared "INTEGER" ' +
              'in the database but "DOUBLE PRECISION" in the definition: ' +
              'the diff does not alter column types.', E.Message);
        end;
        AssertEquals('Nothing executed for a refused plan', 0,
          TDiffCatalogQueryBroker.Execs.Count);
      finally
        Mig.Free;
      end;
    finally
      Con.Free;
      FreeAndNil(V2);
    end;

    // MySQL: a DECIMAL column under the def's DOUBLE - the NUMERIC
    // class refuses the REAL one, like SQLite's NUMERIC does
    TDiffCatalogBroker.ReportedType := 'mysql';
    Con := TDiffCatalogConnection.Create(nil);
    try
      Mig := TDiffCatalogMigrator.Create(Con);
      try
        SeedCatalog('diffperson', 'id=BIGINT,name=TEXT,rate=DECIMAL');
        V2 := TDiffPersonV2Table.Create;
        SetLength(Defs, 1);
        AssertTrue('V2 def builds', TDiffPersonV2Ddl.MakeTableDef(V2, Defs[0]));
        try
          Mig.EnsureSchema(Defs);
          Fail('Expected EdMigrator');
        except
          on E: EdMigrator do
            AssertEquals(
              'Column "Rate" of table "diffperson" is declared "DECIMAL" ' +
              'in the database but "DOUBLE" in the definition: the diff ' +
              'does not alter column types.', E.Message);
        end;
        AssertEquals('Nothing executed for a refused plan on MySQL', 0,
          TDiffCatalogQueryBroker.Execs.Count);
      finally
        Mig.Free;
      end;
    finally
      Con.Free;
      FreeAndNil(V2);
    end;
  finally
    V2.Free;
  end;
end;

procedure TTestSchemaDiff.TestServerDateFamilyWordsTravelTogether;
var
  Con: TDiffCatalogConnection;
  Mig: TDiffCatalogMigrator;
  Event: TDiffEventTable;
  Defs: array of TdTableDef;
begin
  // the date/time family travels together on the server dialects too:
  // the catalog answers it canonically - PostgreSQL 'timestamp without
  // time zone' for the def's timestamp, MySQL 'timestamp' for the def's
  // DATETIME - and they pass with no statement at all; a word of
  // another family refuses with both declarations as everywhere else
  Event := nil;
  try
    // PostgreSQL: the canonical timestamp word passes
    TDiffCatalogBroker.ReportedType := 'postgresql';
    Con := TDiffCatalogConnection.Create(nil);
    try
      Mig := TDiffCatalogMigrator.Create(Con);
      try
        SeedCatalog('diffevent', 'id=BIGINT,stamp=TIMESTAMP WITHOUT TIME ZONE');
        Event := TDiffEventTable.Create;
        SetLength(Defs, 1);
        AssertTrue('event def builds', TDiffEventDdl.MakeTableDef(Event, Defs[0]));
        Mig.EnsureSchema(Defs);
        AssertEquals('The canonical word passes for the def''s timestamp',
          0, TDiffCatalogQueryBroker.Execs.Count);
      finally
        Mig.Free;
      end;
    finally
      Con.Free;
      FreeAndNil(Event);
    end;

    // MySQL: the timestamp word passes for the def's DATETIME - the
    // same field kind of the result set
    TDiffCatalogBroker.ReportedType := 'mysql';
    Con := TDiffCatalogConnection.Create(nil);
    try
      Mig := TDiffCatalogMigrator.Create(Con);
      try
        SeedCatalog('diffevent', 'id=BIGINT,stamp=TIMESTAMP');
        Event := TDiffEventTable.Create;
        SetLength(Defs, 1);
        AssertTrue('event def builds', TDiffEventDdl.MakeTableDef(Event, Defs[0]));
        Mig.EnsureSchema(Defs);
        AssertEquals('The timestamp word passes for the def''s DATETIME',
          0, TDiffCatalogQueryBroker.Execs.Count);
      finally
        Mig.Free;
      end;
    finally
      Con.Free;
      FreeAndNil(Event);
    end;

    // PostgreSQL: a word of another family refuses - the NUMERIC class
    // is no date kind, AsDateTime would refuse it
    TDiffCatalogBroker.ReportedType := 'postgresql';
    Con := TDiffCatalogConnection.Create(nil);
    try
      Mig := TDiffCatalogMigrator.Create(Con);
      try
        SeedCatalog('diffevent', 'id=BIGINT,stamp=NUMERIC');
        Event := TDiffEventTable.Create;
        SetLength(Defs, 1);
        AssertTrue('event def builds', TDiffEventDdl.MakeTableDef(Event, Defs[0]));
        try
          Mig.EnsureSchema(Defs);
          Fail('Expected EdMigrator');
        except
          on E: EdMigrator do
            AssertEquals(
              'Column "Stamp" of table "diffevent" is declared "NUMERIC" ' +
              'in the database but "TIMESTAMP" in the definition: the ' +
              'diff does not alter column types.', E.Message);
        end;
        AssertEquals('Nothing executed for the refused plan', 0,
          TDiffCatalogQueryBroker.Execs.Count);
      finally
        Mig.Free;
      end;
    finally
      Con.Free;
      FreeAndNil(Event);
    end;
  finally
    Event.Free;
  end;
end;

procedure TTestSchemaDiff.TestMySqlBooleanReadsTheTinyintBack;
var
  Con: TDiffCatalogConnection;
  Mig: TDiffCatalogMigrator;
  Flag: TDiffFlagTable;
  Defs: array of TdTableDef;
begin
  // MySQL stores a BOOLEAN column as TINYINT and answers its catalog
  // with the stored type: the def's boolean reads the tinyint back, so
  // a schema a real server holds executes nothing - without that rule
  // the diff would refuse the very schema it created
  TDiffCatalogBroker.ReportedType := 'mysql';
  Con := TDiffCatalogConnection.Create(nil);
  Mig := nil;
  Flag := nil;
  try
    Mig := TDiffCatalogMigrator.Create(Con);
    SeedCatalog('diffflag', 'id=BIGINT,flag=TINYINT');
    Flag := TDiffFlagTable.Create;
    SetLength(Defs, 1);
    AssertTrue('flag def builds', TDiffFlagDdl.MakeTableDef(Flag, Defs[0]));
    Mig.EnsureSchema(Defs);
    AssertEquals('The def''s boolean reads the catalog''s tinyint back',
      0, TDiffCatalogQueryBroker.Execs.Count);
    Mig.EnsureSchema(Defs);
    AssertEquals('The second diff executes nothing', 0,
      TDiffCatalogQueryBroker.Execs.Count);
  finally
    Flag.Free;
    Mig.Free;
    Con.Free;
  end;
end;

procedure TTestSchemaDiff.TestDiffRefusesTheUnknownConnectorStill;
var
  Con: TDiffCatalogConnection;
  Mig: TDiffCatalogMigrator;
  V2: TDiffPersonV2Table;
  Defs: array of TdTableDef;
begin
  // the server dialects are accepted now, the connector type no dialect
  // answers for still refuses - through the same double, no server
  // involved: the refusal is the entry check's, before any statement,
  // and its message names the connector type
  TDiffCatalogBroker.ReportedType := 'firebird';
  Con := TDiffCatalogConnection.Create(nil);
  Mig := nil;
  V2 := nil;
  try
    Mig := TDiffCatalogMigrator.Create(Con);
    V2 := TDiffPersonV2Table.Create;
    SetLength(Defs, 1);
    AssertTrue('def builds', TDiffPersonV2Ddl.MakeTableDef(V2, Defs[0]));
    try
      Mig.EnsureSchema(Defs);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals('DDL and migrations support SQLite, PostgreSQL and ' +
          'MySQL only (connector type "firebird").', E.Message);
    end;
    try
      Mig.PlanSchema(Defs);
      Fail('Expected EdMigrator');
    except
      on E: EdMigrator do
        AssertEquals('DDL and migrations support SQLite, PostgreSQL and ' +
          'MySQL only (connector type "firebird").', E.Message);
    end;
    AssertEquals('Nothing executed for a refused entry', 0,
      TDiffCatalogQueryBroker.Execs.Count);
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
