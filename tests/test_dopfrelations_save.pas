unit test_dopfrelations_save;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpfRelations, dSQLdbBroker, sqlite3conn, sqldb,
  Classes, Contnrs
  ;

type
  { TSavePerson }
  TSavePerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TSaveOrder }
  TSaveOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
    FAmount: Double;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: Int64 read FPersonId write FPersonId;
    property Amount: Double read FAmount write FAmount;
  end;

  TSavePersonOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TSavePerson>;
  TSavePersonEntityOpf = specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TSavePerson>;

  { TTestSaveWithRelations - SaveWithRelations insert/update decision by the
    primary key value, on a real SQLite database }
  TTestSaveWithRelations = class(TTestCase)
  private
    FCon: TdSQLdbConnector;
    FOpf: TSavePersonOpf;
    procedure AssertSinglePerson(const AName: string);
    procedure AddOrdersRelation(APerson: TSavePerson);
  public
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestSaveNewEntityInserts;
    procedure TestSaveExistingEntityUpdates;
    procedure TestEntityOpfWrapperInsertsNewEntity;
  end;

implementation

uses
  SysUtils
  ;

{ TSavePerson }

procedure TSavePerson.ConfigureRelations(ARelations: TdRelationList);
begin
  HasMany('Orders', TSaveOrder, 'orders', 'person_id', 'id');
end;

{ TSaveOrder }

procedure TSaveOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  BelongsTo('Person', TSavePerson, 'person', 'id', 'person_id');
end;

{ TTestSaveWithRelations }

procedure TTestSaveWithRelations.SetUp;
var
  Q: TdSQLdbQuery;
begin
  FCon := TdSQLdbConnector.Create(nil);
  FCon.Driver := 'sqlite3';
  FCon.Database := ':memory:';
  // opt out of the strict transaction default: these tests cover the
  // relation save paths, not transactions
  FCon.StrictTransactions := False;
  FCon.Connect;
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table person (id integer primary key autoincrement, name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table orders (id integer primary key autoincrement, ' +
      'person_id integer not null, amount decimal(10,2))';
    Q.Execute;
  finally
    Q.Free;
  end;
  // SQLdb auto-starts the transaction on Execute; close it so that every
  // test starts with no active transaction.
  if FCon.InTransaction then
    FCon.Commit;
  FOpf := TSavePersonOpf.Create(FCon, 'person');
end;

procedure TTestSaveWithRelations.TearDown;
begin
  FOpf.Free;
  FCon.Disconnect;
  FCon.Free;
end;

procedure TTestSaveWithRelations.AddOrdersRelation(APerson: TSavePerson);
var
  Orders: TObjectList;
  Order: TSaveOrder;
begin
  // The entity takes ownership of the relation value (OwnsObjects)
  Orders := TObjectList.Create(True);
  Order := TSaveOrder.Create;
  Order.PersonId := 0;
  Order.Amount := 42.5;
  Orders.Add(Order);
  APerson.SetRelationValue('Orders', Orders);
end;

procedure TTestSaveWithRelations.AssertSinglePerson(const AName: string);
var
  List: TSavePersonOpf.TEntities;
begin
  List := TSavePersonOpf.TEntities.Create;
  try
    FOpf.List(List);
    AssertEquals('One person row expected', 1, List.Count);
    AssertEquals('Stored name', AName, List[0].Name);
    AssertTrue('Database assigned the primary key', List[0].Id > 0);
  finally
    List.Free;
  end;
end;

procedure TTestSaveWithRelations.TestSaveNewEntityInserts;
var
  Person: TSavePerson;
begin
  Person := TSavePerson.Create;
  try
    Person.Name := 'New Person';
    AddOrdersRelation(Person);
    FOpf.SaveWithRelations(Person);
    // The insert omitted the key: the database generated one and the
    // entity received it (the key children will reference, stage 7+)
    AssertTrue('Generated key assigned after SaveWithRelations',
      Person.Id > 0);
  finally
    Person.Free;
  end;
  // A new entity (unset key) must be readable back from the database
  AssertSinglePerson('New Person');
end;

procedure TTestSaveWithRelations.TestSaveExistingEntityUpdates;
var
  Person: TSavePerson;
  List: TSavePersonOpf.TEntities;
begin
  Person := TSavePerson.Create;
  try
    Person.Name := 'Before';
    AddOrdersRelation(Person);
    FOpf.SaveWithRelations(Person); // inserts
  finally
    Person.Free;
  end;
  List := TSavePersonOpf.TEntities.Create;
  try
    FOpf.List(List);
    AssertEquals('One person row expected', 1, List.Count);
    List[0].Name := 'After';
    FOpf.SaveWithRelations(List[0]); // updates by the loaded key
  finally
    List.Free;
  end;
  // Still exactly one row, carrying the new name
  AssertSinglePerson('After');
end;

procedure TTestSaveWithRelations.TestEntityOpfWrapperInsertsNewEntity;
var
  EntityOpf: TSavePersonEntityOpf;
begin
  EntityOpf := TSavePersonEntityOpf.Create(FCon, 'person');
  try
    EntityOpf.Entity.Name := 'Wrapped';
    AddOrdersRelation(EntityOpf.Entity);
    EntityOpf.SaveWithRelations; // forwards to TdGRelationalOpf.SaveWithRelations
  finally
    EntityOpf.Free;
  end;
  AssertSinglePerson('Wrapped');
end;

initialization
  RegisterTest(TTestSaveWithRelations);
end.
