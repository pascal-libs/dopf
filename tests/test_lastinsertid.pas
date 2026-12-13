unit test_lastinsertid;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpf, dSQLdbBroker, sqlite3conn, Classes, SysUtils;

type

  { TPerson }

  TPerson = class(TObject)
  private
    FId: Int64;
    FName: string;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  TPersonOpf = specialize TdGSQLdbOpf<TPerson>;
  TPersonEntityOpf = specialize TdGSQLdbEntityOpf<TPerson>;

  { TTestLastInsertId }

  TTestLastInsertId = class(TTestCase)
  private
    FCon: TdSQLdbConnector;
    FOpf: TPersonOpf;
  public
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestAddFillsGeneratedKey;
    procedure TestAddTwiceGetsDistinctKeys;
    procedure TestAddWithManualKeyDoesNotOverwrite;
    procedure TestEntityOpfAddFillsGeneratedKey;
    procedure TestBaseBrokerReportsZero;
    procedure TestLastInsertIdSqlMapping;
  end;

implementation

{ TTestLastInsertId }

procedure TTestLastInsertId.SetUp;
var
  Q: TdSQLdbQuery;
begin
  FCon := TdSQLdbConnector.Create(nil);
  FCon.Driver := 'sqlite3';
  FCon.Database := ':memory:';
  // opt out of the strict transaction default: these tests cover the
  // generated-key read-back, not transactions
  FCon.StrictTransactions := False;
  FCon.Connect;
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table person (id integer primary key autoincrement, ' +
      'name varchar(100))';
    Q.Execute;
  finally
    Q.Free;
  end;
  // SQLdb auto-starts the transaction on Execute; close it so that every
  // test starts with no active transaction.
  if FCon.InTransaction then
    FCon.Commit;
  FOpf := TPersonOpf.Create(FCon, 'person');
end;

procedure TTestLastInsertId.TearDown;
begin
  FOpf.Free;
  FCon.Disconnect;
  FCon.Free;
end;

procedure TTestLastInsertId.TestAddFillsGeneratedKey;
var
  Person: TPerson;
begin
  Person := TPerson.Create;
  try
    Person.Name := 'Waldir';
    FOpf.Add(Person);
    AssertTrue('Database key assigned after Add', Person.Id > 0);
    // The key must be readable back from the database
    Person.Name := '';
    AssertTrue('Row found by the generated key', FOpf.Get(Person));
    AssertEquals('Stored name', 'Waldir', Person.Name);
  finally
    Person.Free;
  end;
end;

procedure TTestLastInsertId.TestAddTwiceGetsDistinctKeys;
var
  First, Second: TPerson;
begin
  First := TPerson.Create;
  Second := TPerson.Create;
  try
    First.Name := 'A';
    FOpf.Add(First);
    Second.Name := 'B';
    FOpf.Add(Second);
    AssertTrue('First key assigned', First.Id > 0);
    AssertTrue('Second key distinct and growing', Second.Id > First.Id);
  finally
    Second.Free;
    First.Free;
  end;
end;

procedure TTestLastInsertId.TestAddWithManualKeyDoesNotOverwrite;
var
  Person: TPerson;
begin
  Person := TPerson.Create;
  try
    Person.Id := 77;
    Person.Name := 'Manual';
    FOpf.Add(Person, False); // the key is part of the INSERT
    AssertTrue('Manual key kept', Person.Id = 77);
    // and the row exists under that key
    Person.Name := '';
    AssertTrue('Row stored under the manual key', FOpf.Get(Person));
    AssertEquals('Stored name', 'Manual', Person.Name);
  finally
    Person.Free;
  end;
end;

procedure TTestLastInsertId.TestEntityOpfAddFillsGeneratedKey;
var
  EntityOpf: TPersonEntityOpf;
begin
  EntityOpf := TPersonEntityOpf.Create(FCon, 'person');
  try
    EntityOpf.Entity.Name := 'Wrapped';
    EntityOpf.Add;
    AssertTrue('EntityOpf wrapper assigns the key', EntityOpf.Entity.Id > 0);
  finally
    EntityOpf.Free;
  end;
end;

procedure TTestLastInsertId.TestBaseBrokerReportsZero;
var
  Broker: TdQueryBroker;
begin
  // The neutral contract: a broker that cannot report a DB-generated key
  // returns 0 instead of raising, so custom brokers keep working.
  Broker := TdQueryBroker.Create;
  try
    AssertEquals('Base broker reports no key', 0, Broker.GetLastInsertId);
  finally
    Broker.Free;
  end;
end;

procedure TTestLastInsertId.TestLastInsertIdSqlMapping;
begin
  AssertEquals('SQLite (lowercase driver)', 'select last_insert_rowid()',
    TdSQLdbQueryBroker.LastInsertIdSql('sqlite3'));
  AssertEquals('SQLite (fcl type name)', 'select last_insert_rowid()',
    TdSQLdbQueryBroker.LastInsertIdSql('SQLite3'));
  AssertEquals('MySQL (fcl type name carries the version)',
    'select LAST_INSERT_ID()', TdSQLdbQueryBroker.LastInsertIdSql('MySQL 5.7'));
  AssertEquals('MariaDB', 'select LAST_INSERT_ID()',
    TdSQLdbQueryBroker.LastInsertIdSql('mariadb'));
  AssertEquals('PostgreSQL', 'select lastval()',
    TdSQLdbQueryBroker.LastInsertIdSql('PostgreSQL'));
  AssertEquals('Unsupported driver reports nothing', '',
    TdSQLdbQueryBroker.LastInsertIdSql('Firebird'));
end;

initialization
  RegisterTest(TTestLastInsertId);
end.
