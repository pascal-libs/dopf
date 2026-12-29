unit test_readpath;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dopf, dSQLdbBroker, sqlite3conn, sqldb, DB, Classes;

type
  TPerson = class(TObject)
  private
    FId: Int64;
    FName: string;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  TPersonExt = class(TObject)
  private
    FId: Int64;
    FName: string;
    FEmail: string;
    FAge: Integer;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property Email: string read FEmail write FEmail;
    property Age: Integer read FAge write FAge;
  end;

  TPersonOpf = specialize TdGSQLdbEntityOpf<TPerson>;
  TPersonExtOpf = specialize TdGSQLdbEntityOpf<TPersonExt>;

  { Counts the GetFields calls: List/Search/Find must keep dispatching the
    fill through the public virtual method so that overrides (custom
    hydration, conversion) run for every row, not only for single reads. }
  TCountingPersonOpf = class(TPersonOpf)
  private
    FGetFieldsCalls: Integer;
  public
    procedure GetFields(AEntity: TObject); override;
    property GetFieldsCalls: Integer read FGetFieldsCalls;
  end;

  { TSqlMockConnectionBroker }

  TSqlMockConnectionBroker = class(TdConnectionBroker)
  protected
    function GetConnection: TObject; override;
  end;

  TMockConnection = class(specialize TdGConnection<TSqlMockConnectionBroker, TdLogger>);

  { TSqlMockQueryBroker }

  TSqlMockQueryBroker = class(TdQueryBroker)
  private
    FParams: TParams;
    FSql: TStringList;
  public
    LastSql: string;
    ExecCount: Integer;
    constructor Create; override;
    destructor Destroy; override;
  protected
    function GetSQL: TStrings; override;
    function GetParams: TParams; override;
    function GetUseUtf8: Boolean; override;
    function GetConnection: TObject; override;
    procedure SetConnection(AValue: TObject); override;
    procedure Close; override;
    procedure Execute; override;
  end;

  TMockQuery = class(specialize TdGQuery<TSqlMockQueryBroker, TMockConnection>);

  TPersonSqlOpf = specialize TdGEntityOpf<TMockConnection, TMockQuery, TPerson>;
  TPersonExtSqlOpf = specialize TdGEntityOpf<TMockConnection, TMockQuery, TPersonExt>;

  TTestReadPath = class(TTestCase)
  private
    FCon: TdSQLdbConnector;
    FOpf: TPersonOpf;
    FExtOpf: TPersonExtOpf;
    // mock stack for the statement shape tests: SQLdb rewrites the query
    // text on execution, so the exact statement is taken from a broker
    // that records what SetSql delivered
    FSqlCon: TMockConnection;
    FSqlOpf: TPersonSqlOpf;
    FSqlExtOpf: TPersonExtSqlOpf;
  public
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // resolved RTTI mapping in the read path
    procedure TestListMapsEveryRowThroughResolvedMapping;
    procedure TestListDispatchesThroughVirtualGetFields;
    procedure TestMixedCaseColumnsMapped;
    procedure TestUnknownColumnSkipped;
    procedure TestTwoEntityClassesInterleaved;
    procedure TestResolvedLengthMismatchRaises;
    procedure TestGetFillsEntity;
    procedure TestAddModifyRemoveRoundtrip;
    procedure TestSaveInsertsAnUnsetKey;
    procedure TestSaveUpdatesASetKey;
    // write statement reuse (no builder instances, cached SQL per OPF)
    procedure TestAddSqlReusedAcrossCalls;
    procedure TestAddAlternatesIgnorePrimaryKeys;
    procedure TestModifyAndRemoveSqlReused;
    procedure TestIgnoredFieldsChangeRebuildsSql;
    procedure TestWatchedFieldsChangeRebuildsSql;
    procedure TestFieldQuoteChangeRebuildsSql;
    procedure TestTableNameChangeRebuildsSql;
    procedure TestTableSwapRebuildsSql;
    procedure TestAllFieldsIgnoredRaises;
    procedure TestEmptyTableNameRaises;
  end;

implementation

uses
  SysUtils, dClasses, dUtils, dSqlBuilder
  ;

var
  GMockConnection: TObject;

function TSqlMockConnectionBroker.GetConnection: TObject;
begin
  Result := Self;
end;

procedure TCountingPersonOpf.GetFields(AEntity: TObject);
begin
  Inc(FGetFieldsCalls);
  inherited GetFields(AEntity);
end;

constructor TSqlMockQueryBroker.Create;
begin
  inherited Create;
  FSql := TStringList.Create;
  FParams := TParams.Create(nil);
end;

destructor TSqlMockQueryBroker.Destroy;
begin
  FParams.Free;
  FSql.Free;
  inherited Destroy;
end;

function TSqlMockQueryBroker.GetSQL: TStrings;
begin
  Result := FSql;
end;

function TSqlMockQueryBroker.GetParams: TParams;
begin
  Result := FParams;
end;

function TSqlMockQueryBroker.GetUseUtf8: Boolean;
begin
  Result := False;
end;

function TSqlMockQueryBroker.GetConnection: TObject;
begin
  Result := GMockConnection;
end;

procedure TSqlMockQueryBroker.SetConnection(AValue: TObject);
begin
  GMockConnection := AValue;
end;

procedure TSqlMockQueryBroker.Close;
begin
  // no dataset behind the mock
end;

procedure TSqlMockQueryBroker.Execute;
begin
  // TStrings.Text appends a line ending after the last line; trim it the
  // same way TdGQuery.Execute trims the statement it parameterizes
  LastSql := Trim(FSql.Text);
  Inc(ExecCount);
end;

procedure TTestReadPath.SetUp;
var
  Q: TdSQLdbQuery;
begin
  FCon := TdSQLdbConnector.Create(nil);
  FCon.Driver := 'sqlite3';
  FCon.Database := ':memory:';
  // opt out of the strict transaction default: these tests cover the
  // read paths, not transactions
  FCon.StrictTransactions := False;
  FCon.Connect;
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'create table person (id integer primary key autoincrement, ' +
      'name varchar(100))';
    Q.Execute;
    Q.SQL.Text := 'create table contact (id integer primary key autoincrement, ' +
      'name varchar(100), email varchar(100), age int)';
    Q.Execute;
  finally
    Q.Free;
  end;
  // SQLdb auto-starts the transaction on Execute; close it so that every
  // test starts with no active transaction.
  if FCon.InTransaction then
    FCon.Commit;
  FOpf := TPersonOpf.Create(FCon, 'person');
  FExtOpf := TPersonExtOpf.Create(FCon, 'contact');
  FSqlCon := TMockConnection.Create(nil);
  FSqlCon.StrictTransactions := False; // see FCon above
  FSqlOpf := TPersonSqlOpf.Create(FSqlCon, 'person');
  FSqlExtOpf := TPersonExtSqlOpf.Create(FSqlCon, 'contact');
end;

procedure TTestReadPath.TearDown;
begin
  FSqlExtOpf.Free;
  FSqlOpf.Free;
  FSqlCon.Free;
  FExtOpf.Free;
  FOpf.Free;
  FCon.Disconnect;
  FCon.Free;
end;

procedure TTestReadPath.TestListMapsEveryRowThroughResolvedMapping;
var
  Pers: TPersonOpf.TEntities;
  I: Integer;
begin
  // the resolved mapping is built once per query and must land the right
  // column values in every entity of the list
  FCon.StartTransaction;
  for I := 1 to 100 do
  begin
    FOpf.Entity.Name := 'name_' + IntToStr(I);
    FOpf.Add;
  end;
  FOpf.Apply;
  Pers := TPersonOpf.TEntities.Create;
  try
    AssertTrue(FOpf.List(Pers));
    AssertEquals(100, Pers.Count);
    for I := 0 to Pred(Pers.Count) do
    begin
      AssertEquals(I + 1, Pers[I].Id);
      AssertEquals('name_' + IntToStr(I + 1), Pers[I].Name);
    end;
  finally
    Pers.Free;
  end;
end;

procedure TTestReadPath.TestListDispatchesThroughVirtualGetFields;
var
  Opf: TCountingPersonOpf;
  Pers: TPersonOpf.TEntities;
  I: Integer;
begin
  // Codex review of this stage: the resolved-mapping optimization must not
  // bypass the public virtual GetFields - collection reads and single reads
  // have to behave the same for GetFields overrides
  FCon.StartTransaction;
  for I := 1 to 3 do
  begin
    FOpf.Entity.Name := 'row' + IntToStr(I);
    FOpf.Add;
  end;
  FOpf.Apply;
  Opf := TCountingPersonOpf.Create(FCon, 'person');
  Pers := TPersonOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(Pers));
    AssertEquals(3, Pers.Count);
    // 3 row fills + the Entity fill of TdGEntityOpf.List - all through the
    // override (before the fix only the Entity fill ran, the rows bypassed it)
    AssertEquals(4, Opf.GetFieldsCalls);
    AssertEquals('row1', Pers[0].Name);  // and the default fill still runs
  finally
    Pers.Free;
    Opf.Free;
  end;
end;

procedure TTestReadPath.TestMixedCaseColumnsMapped;
var
  Q: TdSQLdbQuery;
  OddOpf: TPersonOpf;
  Pers: TPersonOpf.TEntities;
begin
  // dataset column names may differ in case from the properties: the
  // resolved mapping must match them exactly like GetPropInfo did
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'create table odd ("ID" integer primary key autoincrement, ' +
      '"Name" varchar(100))';
    Q.Execute;
    Q.SQL.Text := 'insert into odd ("ID", "Name") values (41, ''Answer'')';
    Q.Execute;
  finally
    Q.Free;
  end;
  OddOpf := TPersonOpf.Create(FCon, 'odd');
  Pers := TPersonOpf.TEntities.Create;
  try
    AssertTrue(OddOpf.List(Pers));
    AssertEquals(1, Pers.Count);
    AssertEquals(41, Pers[0].Id);
    AssertEquals('Answer', Pers[0].Name);
  finally
    Pers.Free;
    OddOpf.Free;
  end;
end;

procedure TTestReadPath.TestUnknownColumnSkipped;
var
  Q: TdSQLdbQuery;
  WideOpf: TPersonOpf;
  Pers: TPersonOpf.TEntities;
begin
  // a column without a published property resolves to no property and is
  // skipped instead of breaking the fill
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'create table wide (id integer primary key autoincrement, ' +
      'name varchar(100), extra varchar(100))';
    Q.Execute;
    Q.SQL.Text := 'insert into wide (id, name, extra) values (5, ''Five'', ''z'')';
    Q.Execute;
  finally
    Q.Free;
  end;
  WideOpf := TPersonOpf.Create(FCon, 'wide');
  Pers := TPersonOpf.TEntities.Create;
  try
    AssertTrue(WideOpf.List(Pers));
    AssertEquals(1, Pers.Count);
    AssertEquals(5, Pers[0].Id);
    AssertEquals('Five', Pers[0].Name);
  finally
    Pers.Free;
    WideOpf.Free;
  end;
end;

procedure TTestReadPath.TestTwoEntityClassesInterleaved;
var
  Ext: TPersonExtOpf.TEntities;
  Pers: TPersonOpf.TEntities;
begin
  // reads of different entity classes alternate: every List resolves its
  // own mapping and must not leak entries between the classes
  FExtOpf.Entity.Name := 'a';
  FExtOpf.Entity.Email := 'a@x';
  FExtOpf.Entity.Age := 1;
  FExtOpf.Add;
  FOpf.Entity.Name := 'b';
  FOpf.Add;
  Ext := TPersonExtOpf.TEntities.Create;
  Pers := TPersonOpf.TEntities.Create;
  try
    AssertTrue(FExtOpf.List(Ext));
    AssertTrue(FOpf.List(Pers));
    AssertEquals(1, Ext.Count);
    AssertEquals(1, Pers.Count);
    AssertEquals('a@x', Ext[0].Email);
    AssertEquals(1, Ext[0].Age);
    AssertEquals('b', Pers[0].Name);
    // second round in the opposite order
    Ext.Clear;
    Pers.Clear;
    AssertTrue(FOpf.List(Pers));
    AssertTrue(FExtOpf.List(Ext));
    AssertEquals('b', Pers[0].Name);
    AssertEquals('a@x', Ext[0].Email);
  finally
    Ext.Free;
    Pers.Free;
  end;
end;

procedure TTestReadPath.TestResolvedLengthMismatchRaises;
var
  E: TPerson;
  Q: TdSQLdbQuery;
  RP: TdFieldProps;
begin
  // the resolved mapping belongs to one field list: a foreign one is a
  // programming error and must be reported, not silently misapplied
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'select * from person';
    Q.Open;
    E := TPerson.Create;
    try
      RP := dUtils.dResolveFields(TPerson, Q.Fields);
      SetLength(RP, Length(RP) + 1);
      try
        dUtils.dGetFields(E, Q.Fields, RP, False);
        Fail('Expected exception');
      except
        on Ex: EdException do
          AssertTrue(Pos('must match', Ex.Message) > 0);
      end;
    finally
      E.Free;
    end;
  finally
    Q.Free;
  end;
end;

procedure TTestReadPath.TestGetFillsEntity;
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'insert into person (id, name) values (7, ''Seven'')';
    Q.Execute;
  finally
    Q.Free;
  end;
  FOpf.Entity.Id := 7;
  AssertTrue(FOpf.Get);
  AssertEquals(7, FOpf.Entity.Id);
  AssertEquals('Seven', FOpf.Entity.Name);
end;

procedure TTestReadPath.TestAddModifyRemoveRoundtrip;
begin
  FOpf.Entity.Name := 'One';
  FOpf.Add; // becomes id 1
  FOpf.Entity.Name := 'Uno';
  FOpf.Modify;
  FOpf.Remove;
end;

procedure TTestReadPath.TestSaveInsertsAnUnsetKey;
begin
  // a zero key is an insert: the row lands and the generated key comes
  // back, exactly like Add, every Save over a zero key inserts anew
  FOpf.Entity.Name := 'One';
  FOpf.Save;
  AssertEquals('the generated key lands in the entity', 1, FOpf.Entity.Id);
  FOpf.Entity.Id := 0;
  FOpf.Entity.Name := 'Two';
  FOpf.Save;
  AssertEquals('the second insert takes the next key', 2, FOpf.Entity.Id);
end;

procedure TTestReadPath.TestSaveUpdatesASetKey;
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'insert into person (id, name) values (7, ''Seven'')';
    Q.Execute;
  finally
    Q.Free;
  end;
  FOpf.Entity.Id := 7;
  FOpf.Entity.Name := 'Seventh';
  FOpf.Save;
  // one row only - the set key updated instead of inserting a second
  AssertEquals('no second row', 1, FOpf.Count(nil));
  FOpf.Entity.Id := 7;
  AssertTrue('read back by the key', FOpf.Get);
  AssertEquals('the update went through', 'Seventh', FOpf.Entity.Name);
end;

procedure TTestReadPath.TestAddSqlReusedAcrossCalls;
begin
  FSqlOpf.Entity.Name := 'first';
  FSqlOpf.Add;
  AssertEquals('INSERT INTO person (name) VALUES (:name)',
    FSqlOpf.Query.Broker.LastSql);
  FSqlOpf.Entity.Name := 'second';
  FSqlOpf.Add;
  AssertEquals('INSERT INTO person (name) VALUES (:name)',
    FSqlOpf.Query.Broker.LastSql);
  AssertEquals(2, FSqlOpf.Query.Broker.ExecCount);
end;

procedure TTestReadPath.TestAddAlternatesIgnorePrimaryKeys;
var
  I: Integer;
begin
  // the ignore flag is part of the cache key: alternating it between calls
  // must always produce the statement of the current call
  for I := 1 to 3 do
  begin
    FSqlOpf.Entity.Id := 100 + I;
    FSqlOpf.Entity.Name := 'p' + IntToStr(I);
    FSqlOpf.Add(False);
    AssertEquals('INSERT INTO person (id, name) VALUES (:id, :name)',
      FSqlOpf.Query.Broker.LastSql);
    FSqlOpf.Entity.Name := 'q' + IntToStr(I);
    FSqlOpf.Add(True);
    AssertEquals('INSERT INTO person (name) VALUES (:name)',
      FSqlOpf.Query.Broker.LastSql);
  end;
end;

procedure TTestReadPath.TestModifyAndRemoveSqlReused;
begin
  FSqlOpf.Entity.Id := 1;
  FSqlOpf.Entity.Name := 'One';
  FSqlOpf.Modify;
  AssertEquals('UPDATE person SET name = :name WHERE id = :id',
    FSqlOpf.Query.Broker.LastSql);
  FSqlOpf.Entity.Name := 'Uno';
  FSqlOpf.Modify;
  AssertEquals('UPDATE person SET name = :name WHERE id = :id',
    FSqlOpf.Query.Broker.LastSql);
  FSqlOpf.Remove;
  AssertEquals('DELETE FROM person WHERE id = :id',
    FSqlOpf.Query.Broker.LastSql);
  FSqlOpf.Remove;
  AssertEquals('DELETE FROM person WHERE id = :id',
    FSqlOpf.Query.Broker.LastSql);
end;

procedure TTestReadPath.TestIgnoredFieldsChangeRebuildsSql;
begin
  FSqlExtOpf.Entity.Name := 'a';
  FSqlExtOpf.Entity.Email := 'a@x';
  FSqlExtOpf.Entity.Age := 3;
  FSqlExtOpf.Add;
  AssertEquals('INSERT INTO contact (name, email, age) VALUES (:name, :email, :age)',
    FSqlExtOpf.Query.Broker.LastSql);
  // mutating the table configuration after a cached write must drop the
  // stale statement (Table.Version based invalidation)
  FSqlExtOpf.Table.IgnoredFields.Add('Email');
  FSqlExtOpf.Entity.Name := 'b';
  FSqlExtOpf.Entity.Age := 4;
  FSqlExtOpf.Add;
  AssertEquals('INSERT INTO contact (name, age) VALUES (:name, :age)',
    FSqlExtOpf.Query.Broker.LastSql);
end;

procedure TTestReadPath.TestWatchedFieldsChangeRebuildsSql;
begin
  FSqlExtOpf.Add; // caches the full-column statement
  FSqlExtOpf.Table.WatchedFields.Add('Name');
  FSqlExtOpf.Entity.Name := 'w';
  FSqlExtOpf.Add;
  AssertEquals('INSERT INTO contact (name) VALUES (:name)',
    FSqlExtOpf.Query.Broker.LastSql);
end;

procedure TTestReadPath.TestFieldQuoteChangeRebuildsSql;
begin
  // as with the builder instances: the quote wraps fields and key
  // conditions, the table name stays unquoted
  FSqlExtOpf.Add;
  FSqlExtOpf.FieldQuote := '"';
  FSqlExtOpf.Add;
  AssertEquals('INSERT INTO contact ("name", "email", "age") ' +
    'VALUES (:name, :email, :age)', FSqlExtOpf.Query.Broker.LastSql);
  FSqlExtOpf.Remove;
  AssertEquals('DELETE FROM contact WHERE "id" = :id',
    FSqlExtOpf.Query.Broker.LastSql);
end;

procedure TTestReadPath.TestTableNameChangeRebuildsSql;
begin
  FSqlOpf.Entity.Name := 'first';
  FSqlOpf.Add;
  AssertEquals('INSERT INTO person (name) VALUES (:name)',
    FSqlOpf.Query.Broker.LastSql);
  FSqlOpf.Table.Name := 'contact';
  FSqlOpf.Entity.Name := 'moved';
  FSqlOpf.Add;
  AssertEquals('INSERT INTO contact (name) VALUES (:name)',
    FSqlOpf.Query.Broker.LastSql);
end;

procedure TTestReadPath.TestTableSwapRebuildsSql;
var
  OldTable: TPersonSqlOpf.TTable;
begin
  FSqlOpf.Entity.Name := 'first';
  FSqlOpf.Add;
  AssertEquals('INSERT INTO person (name) VALUES (:name)',
    FSqlOpf.Query.Broker.LastSql);
  // the swapped-out table is released by the caller, the swapped-in one
  // lives in the OPF and is freed on destruction
  OldTable := FSqlOpf.Table;
  FSqlOpf.Table := TPersonSqlOpf.TTable.Create;
  FSqlOpf.Table.Name := 'contact';
  OldTable.Free;
  FSqlOpf.Entity.Name := 'moved';
  FSqlOpf.Add;
  AssertEquals('INSERT INTO contact (name) VALUES (:name)',
    FSqlOpf.Query.Broker.LastSql);
end;

procedure TTestReadPath.TestAllFieldsIgnoredRaises;
begin
  // nothing to write: the builders reject the configuration outright,
  // also on the cached path
  FSqlExtOpf.Table.IgnoredFields.Add('Id');
  FSqlExtOpf.Table.IgnoredFields.Add('Name');
  FSqlExtOpf.Table.IgnoredFields.Add('Email');
  FSqlExtOpf.Table.IgnoredFields.Add('Age');
  try
    FSqlExtOpf.Add;
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Field list must not be empty.', E.Message);
  end;
end;

procedure TTestReadPath.TestEmptyTableNameRaises;
var
  OldTable: TPersonSqlOpf.TTable;
begin
  // a table without a name cannot produce valid SQL: the cached path must
  // raise the same EdSqlBuilder the builder instances used to raise.
  // The swapped-out table is released here, like the swap test does
  OldTable := FSqlOpf.Table;
  FSqlOpf.Table := TPersonSqlOpf.TTable.Create;
  OldTable.Free;
  try
    FSqlOpf.Add;
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Table name must not be empty.', E.Message);
  end;
end;

initialization
  RegisterTest(TTestReadPath);
end.
