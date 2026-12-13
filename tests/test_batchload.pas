unit test_batchload;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpfRelations, dSQLdbBroker, dOpf, DB, Classes,
  SysUtils, Contnrs
  ;

type
  // Entities for the batch (WHERE ... IN (...)) relation loading tests
  { TBLPerson }
  TBLPerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TBLOrder }
  TBLOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: Int64 read FPersonId write FPersonId;
  end;

  { TBLPost }
  TBLPost = class(TdRelationalEntity)
  private
    FId: Int64;
    FUserId: Int64;
    FTitle: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property UserId: Int64 read FUserId write FUserId;
    property Title: string read FTitle write FTitle;
  end;

  { TBLUser }
  TBLUser = class(TdRelationalEntity)
  private
    FId: Int64;
    FUserName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property UserName: string read FUserName write FUserName;
  end;

  { TBLTag }
  TBLTag = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { String-key entities: case-distinct ids must stay distinct keys }
  { TBLStringDoc }
  TBLStringDoc = class(TdRelationalEntity)
  private
    FId: string;
    FTitle: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: string read FId write FId;
    property Title: string read FTitle write FTitle;
  end;

  { TBLStringLine }
  TBLStringLine = class(TdRelationalEntity)
  private
    FId: Int64;
    FDocId: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property DocId: string read FDocId write FDocId;
  end;

  { Round 4: a tag target entity publishing a property named exactly like
    the batch owner-key helper column }
  { TBLTagEx }
  TBLTagEx = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
    FOwnerKey: Int64;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property d_owner_key: Int64 read FOwnerKey write FOwnerKey;
  end;

  { Round 5: same shape as TBLStringDoc over case-insensitive tables }
  { TBLStringDocCI }
  TBLStringDocCI = class(TdRelationalEntity)
  private
    FId: string;
    FTitle: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: string read FId write FId;
    property Title: string read FTitle write FTitle;
  end;

  { TBLUserEx }
  TBLUserEx = class(TdRelationalEntity)
  private
    FId: Int64;
    FUserName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property UserName: string read FUserName write FUserName;
  end;

  TBLPersonOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TBLPerson>;
  TBLPostOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TBLPost>;
  TBLUserOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TBLUser>;
  TBLStringDocOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TBLStringDoc>;
  TBLUserExOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TBLUserEx>;
  TBLStringDocCIOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TBLStringDocCI>;

  { TTestBatchLoad }
  TTestBatchLoad = class(TTestCase)
  private
    FConnection: TdSQLdbConnector;
    FQueries: Integer;
    FLastLog: string;
    procedure CountQuery(const AType: TdLogType; const AMsg: string);
    procedure Exec(const ASql: string);
    procedure StartCounting;
    procedure SeedPersons(const ACount: Integer);
    function FindPerson(AList: TBLPersonOpf.TEntities; AId: Int64): TBLPerson;
    function FindUser(AList: TBLUserOpf.TEntities; AId: Int64): TBLUser;
    function OrdersOf(AEntity: TBLPerson): TObjectList;
    function TagsOf(AEntity: TBLUser): TObjectList;
    procedure CheckOwnership(APersons: TBLPersonOpf.TEntities);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestOneToManyExactlyTwoQueries;
    procedure TestOneToManyDistribution;
    procedure TestChunkedLoad;
    procedure TestBelongsToOneQuery;
    procedure TestEmptyRelationAndEmptyList;
    procedure TestManyToManyBatch;
    // codex review of PR #15: owners sharing a local-key value
    procedure TestSharedKeyOwnersAllGetRows;
    // codex review round 3
    procedure TestStringKeysCaseSensitive;
    procedure TestManyToManyTargetColumnCollision;
    // codex review round 4
    procedure TestOwnerAliasKeptOutOfEntityFill;
    // codex review round 5
    procedure TestCollationInsensitiveFallback;
    // codex review round 6
    procedure TestCollationEquivalentOwners;
  end;

implementation

uses
  sqlite3conn
  ;

{ TBLPerson }

procedure TBLPerson.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  HasMany('Orders', TBLOrder, 'orders', 'personid', 'id');
end;

{ TBLOrder }

procedure TBLOrder.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  BelongsTo('Person', TBLPerson, 'persons', 'id', 'person_id');
end;

{ TBLPost }

procedure TBLPost.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  BelongsTo('User', TBLUser, 'users', 'id', 'userid');
end;

{ TBLUser }

procedure TBLUser.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // LocalKey names the entity's key property; the mapping table's local
  // column follows the TdRelationSelectBuilder convention (<localkey>_id),
  // hence user_tags.id_id (the quirky naming is stage-10 metadata debt).
  BelongsToMany('Tags', TBLTag, 'tags', 'user_tags', 'tagid', 'id');
end;

{ TBLTag }

procedure TBLTag.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // reciprocal side is not exercised in these tests
end;

{ TBLStringDoc }

procedure TBLStringDoc.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  HasMany('Lines', TBLStringLine, 'strlines', 'docid', 'id');
end;

{ TBLStringLine }

procedure TBLStringLine.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // belongs-to side is not exercised in these tests
end;

{ TBLTagEx }

procedure TBLTagEx.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // reciprocal side is not exercised in these tests
end;

{ TBLStringDocCI }

procedure TBLStringDocCI.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  HasMany('Lines', TBLStringLine, 'strlines_ci', 'docid', 'id');
end;

{ TBLUserEx }

procedure TBLUserEx.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  BelongsToMany('Tags', TBLTagEx, 'tags', 'user_tags', 'tagid', 'id');
end;

{ TTestBatchLoad }

procedure TTestBatchLoad.CountQuery(const AType: TdLogType; const AMsg: string);
begin
  if AType = ltSQL then
    FLastLog := AMsg;
  // TdGQuery.Open/Execute log every statement through the connection
  // logger right before it runs, so counting ltSQL records counts queries
  // without touching production code (works with no log file attached)
  if AType = ltSQL then
    if (Pos('Trying Query.Open:', AMsg) > 0) or (Pos('Trying Query.Execute:', AMsg) > 0) then
      Inc(FQueries);
end;

procedure TTestBatchLoad.Exec(const ASql: string);
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FConnection);
  try
    Q.SQL.Text := ASql;
    Q.Execute;
  finally
    Q.Free;
  end;
end;

procedure TTestBatchLoad.StartCounting;
begin
  FQueries := 0;
  FConnection.Logger.OnLogging := @CountQuery;
  FConnection.Logger.Active := True;
end;

procedure TTestBatchLoad.SeedPersons(const ACount: Integer);
var
  I, J, OrderId: Integer;
begin
  // person i gets i mod 4 orders (0..3), order ids sequential
  OrderId := 0;
  for I := 1 to ACount do
  begin
    Exec(Format('insert into persons (id, name) values (%d, ''person_%d'')', [I, I]));
    for J := 1 to I mod 4 do
    begin
      Inc(OrderId);
      Exec(Format('insert into orders (id, personid) values (%d, %d)', [OrderId, I]));
    end;
  end;
end;

function TTestBatchLoad.FindPerson(AList: TBLPersonOpf.TEntities; AId: Int64): TBLPerson;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Pred(AList.Count) do
    if AList[I].Id = AId then
      Exit(AList[I]);
end;

function TTestBatchLoad.FindUser(AList: TBLUserOpf.TEntities; AId: Int64): TBLUser;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Pred(AList.Count) do
    if AList[I].Id = AId then
      Exit(AList[I]);
end;

function TTestBatchLoad.OrdersOf(AEntity: TBLPerson): TObjectList;
begin
  Result := TObjectList(AEntity.GetRelationValue('Orders'));
end;

function TTestBatchLoad.TagsOf(AEntity: TBLUser): TObjectList;
begin
  Result := TObjectList(AEntity.GetRelationValue('Tags'));
end;

procedure TTestBatchLoad.CheckOwnership(APersons: TBLPersonOpf.TEntities);
var
  I, J: Integer;
  Orders: TObjectList;
  Order: TBLOrder;
begin
  // every order of the list sits on exactly its own person: per-person
  // counts match the seed rule and no child points at a foreign owner
  for I := 0 to Pred(APersons.Count) do
  begin
    Orders := OrdersOf(APersons[I]);
    AssertNotNull('orders list of person ' + IntToStr(APersons[I].Id), Orders);
    AssertEquals('order count of person ' + IntToStr(APersons[I].Id),
      APersons[I].Id mod 4, Orders.Count);
    for J := 0 to Pred(Orders.Count) do
    begin
      Order := TBLOrder(Orders[J]);
      AssertEquals('owner of order ' + IntToStr(Order.Id),
        APersons[I].Id, Order.PersonId);
    end;
  end;
end;

procedure TTestBatchLoad.SetUp;
begin
  inherited SetUp;
  FQueries := 0;
  FConnection := TdSQLdbConnector.Create(nil);
  FConnection.Driver := 'sqlite3';
  FConnection.Database := ':memory:';
  // opt out of the strict transaction default: these tests cover the
  // ORM, not transactions
  FConnection.StrictTransactions := False;
  FConnection.Connect;

  Exec('create table persons (id integer primary key, name varchar(100))');
  Exec('create table orders (id integer primary key, personid integer)');
  Exec('create table users (id integer primary key, username varchar(100))');
  Exec('create table posts (id integer primary key, userid integer, title varchar(100))');
  Exec('create table tags (id integer primary key, name varchar(100), d_owner_key integer, d_owner_key_extra integer)');
  // Column names match the published property names exactly (case apart):
  // the field mapping resolves property by column name, so person_id-style
  // snake_case columns would never fill PersonId. The mapping table's local
  // column follows the TdRelationSelectBuilder convention (<localkey>_id,
  // see JoinParamName); with LocalKey='id' that column is id_id (quirky
  // naming is stage-10 metadata debt).
  Exec('create table user_tags (id_id integer, tagid integer, ' +
    'primary key (id_id, tagid))');
  Exec('create table strdocs (id varchar(20) primary key, title varchar(100))');
  Exec('create table strlines (id integer primary key, docid varchar(20))');
  // Case-insensitive collation stand-in (MySQL *_ci etc.): the server may
  // return rows stored under a different spelling than the requested key
  Exec('create table strdocs_ci (id varchar(20) collate nocase primary key, title varchar(100))');
  Exec('create table strlines_ci (id integer primary key, docid varchar(20) collate nocase)');

  // SQLdb auto-starts a transaction on the schema statements; close it so
  // every test starts with no active transaction.
  if FConnection.InTransaction then
    FConnection.Commit;
end;

procedure TTestBatchLoad.TearDown;
begin
  if Assigned(FConnection) then
  begin
    FConnection.Logger.Active := False;
    FConnection.Logger.OnLogging := nil;
    if FConnection.Connected then
      FConnection.Disconnect;
    FreeAndNil(FConnection);
  end;
  inherited TearDown;
end;

procedure TTestBatchLoad.TestOneToManyExactlyTwoQueries;
var
  Opf: TBLPersonOpf;
  Persons: TBLPersonOpf.TEntities;
  I, Total: Integer;
begin
  SeedPersons(100);
  Opf := TBLPersonOpf.Create(FConnection, 'persons');
  Persons := TBLPersonOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.List(Persons));
    AssertEquals('list fetch', 1, FQueries);
    Opf.LoadRelationForList(Persons, 'Orders');
    // one batch query replaces the 100 per-entity queries of LoadRelation
    AssertEquals('exactly 2 queries: list + batch IN', 2, FQueries);
    AssertEquals(100, Persons.Count);

    Total := 0;
    for I := 0 to Pred(Persons.Count) do
    begin
      AssertNotNull('every person keeps a list', OrdersOf(Persons[I]));
      Total := Total + OrdersOf(Persons[I]).Count;
    end;
    // SeedPersons rule: sum(i mod 4) over 1..100 = 25 * (1+2+3+0)
    AssertEquals('all orders distributed', 150, Total);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestBatchLoad.TestOneToManyDistribution;
var
  Opf: TBLPersonOpf;
  Persons: TBLPersonOpf.TEntities;
  I, J: Integer;
begin
  SeedPersons(30);
  Opf := TBLPersonOpf.Create(FConnection, 'persons');
  Persons := TBLPersonOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(Persons));
    Opf.LoadRelationForList(Persons, 'Orders');

    CheckOwnership(Persons);
    // and the loaded rows are the real rows, not just the right count
    for I := 0 to Pred(Persons.Count) do
      for J := 0 to Pred(OrdersOf(Persons[I]).Count) do
        AssertTrue(TBLOrder(OrdersOf(Persons[I])[J]).Id > 0);
    AssertEquals('all 30 persons present', 30, Persons.Count);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestBatchLoad.TestChunkedLoad;
var
  Opf: TBLPersonOpf;
  Persons: TBLPersonOpf.TEntities;
begin
  SeedPersons(100);
  Opf := TBLPersonOpf.Create(FConnection, 'persons');
  Persons := TBLPersonOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(Persons));
    StartCounting;
    // 100 keys with a limit of 40 per IN list -> ceil(100/40) = 3 queries
    Opf.LoadRelationForList(Persons, 'Orders', 40);
    AssertEquals('chunked into 3 IN queries', 3, FQueries);
    CheckOwnership(Persons);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestBatchLoad.TestBelongsToOneQuery;
var
  Opf: TBLPostOpf;
  Posts: TBLPostOpf.TEntities;
  User, FirstRef, SecondRef: TBLUser;
  I: Integer;
begin
  for I := 1 to 5 do
    Exec(Format('insert into users (id, username) values (%d, ''user_%d'')', [I, I]));
  // posts 1 and 6 reference user 1, post p references ((p-1) mod 5) + 1
  for I := 1 to 10 do
    Exec(Format('insert into posts (id, userid, title) values (%d, %d, ''post_%d'')',
      [I, ((I - 1) mod 5) + 1, I]));
  Opf := TBLPostOpf.Create(FConnection, 'posts');
  Posts := TBLPostOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(Posts));
    AssertEquals('post 1 userid filled', 1, Posts[0].UserId);
    StartCounting;
    try
      Opf.LoadRelationForList(Posts, 'User');
    except
      on E: Exception do
        Fail('batch raised ' + E.ClassName + ': ' + E.Message + ' | last SQL: ' + FLastLog);
    end;
    AssertEquals('one IN query for the whole list', 1, FQueries);
    AssertEquals(10, Posts.Count);

    for I := 0 to Pred(Posts.Count) do
    begin
      User := specialize TdGRelatedObjectHelper<TBLUser>.SafeCast(Posts[I].GetRelationValue('User'));
      AssertNotNull('user loaded', User);
      AssertEquals('correct user for post ' + IntToStr(I + 1), Posts[I].UserId, User.Id);
    end;

    // posts sharing one user row each get their own instance: relation
    // values are owned by their entity, sharing would double-free
    FirstRef := specialize TdGRelatedObjectHelper<TBLUser>.SafeCast(Posts[0].GetRelationValue('User'));
    SecondRef := specialize TdGRelatedObjectHelper<TBLUser>.SafeCast(Posts[5].GetRelationValue('User'));
    AssertTrue('independent instances', FirstRef <> SecondRef);
  finally
    Posts.Free;
    Opf.Free;
  end;
end;

procedure TTestBatchLoad.TestEmptyRelationAndEmptyList;
var
  Opf: TBLPersonOpf;
  Persons, Empty: TBLPersonOpf.TEntities;
  WithOrders, WithoutOrders: TBLPerson;
  Orders: TObjectList;
begin
  // person 1 has orders, person 2 has none
  Exec('insert into persons (id, name) values (1, ''a'')');
  Exec('insert into persons (id, name) values (2, ''b'')');
  Exec('insert into orders (id, personid) values (1, 1)');
  Opf := TBLPersonOpf.Create(FConnection, 'persons');
  Persons := TBLPersonOpf.TEntities.Create;
  Empty := TBLPersonOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(Persons));
    StartCounting;
    Opf.LoadRelationForList(Persons, 'Orders');
    AssertEquals(1, FQueries);

    WithOrders := FindPerson(Persons, 1);
    WithoutOrders := FindPerson(Persons, 2);
    Orders := OrdersOf(WithOrders);
    AssertNotNull('loaded person keeps a list', Orders);
    AssertEquals(1, Orders.Count);

    // person without orders: empty list, not nil
    Orders := OrdersOf(WithoutOrders);
    AssertNotNull('empty relation stays an empty list', Orders);
    AssertEquals(0, Orders.Count);

    // the batch marks participants loaded: per-entity lazy load must not
    // run a new query for them
    FQueries := 0;
    Opf.LoadRelation(WithOrders, 'Orders');
    Opf.LoadRelation(WithoutOrders, 'Orders');
    AssertEquals('no re-query after the batch', 0, FQueries);

    // an empty list of entities does not query at all
    Opf.LoadRelationForList(Empty, 'Orders');
    AssertEquals('no queries for an empty list', 0, FQueries);
  finally
    Empty.Free;
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestBatchLoad.TestManyToManyBatch;
var
  Opf: TBLUserOpf;
  Users: TBLUserOpf.TEntities;
  Tags: TObjectList;
  User1, User2: TBLUser;
  User1Tag1, User2Tag1: TBLTag;
  I: Integer;
begin
  for I := 1 to 3 do
    Exec(Format('insert into users (id, username) values (%d, ''u%d'')', [I, I]));
  Exec('insert into tags (id, name) values (1, ''sql'')');
  Exec('insert into tags (id, name) values (2, ''orm'')');
  Exec('insert into tags (id, name) values (3, ''pascal'')');
  // user 1 -> tags 1,2; user 2 -> tags 1,3; user 3 -> tag 3
  Exec('insert into user_tags (id_id, tagid) values (1, 1)');
  Exec('insert into user_tags (id_id, tagid) values (1, 2)');
  Exec('insert into user_tags (id_id, tagid) values (2, 1)');
  Exec('insert into user_tags (id_id, tagid) values (2, 3)');
  Exec('insert into user_tags (id_id, tagid) values (3, 3)');
  Opf := TBLUserOpf.Create(FConnection, 'users');
  Users := TBLUserOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(Users));
    StartCounting;
    Opf.LoadRelationForList(Users, 'Tags');
    AssertEquals('one join query for the whole list', 1, FQueries);
    AssertEquals(3, Users.Count);

    for I := 0 to Pred(Users.Count) do
    begin
      Tags := TagsOf(Users[I]);
      AssertNotNull('every user keeps a tag list', Tags);
    end;

    // rows stream in tag-id order, so per-owner lists follow that order
    User1 := FindUser(Users, 1);
    User2 := FindUser(Users, 2);
    AssertEquals('user 1 first tag', 1, TBLTag(TagsOf(User1)[0]).Id);
    AssertEquals('user 1 second tag', 2, TBLTag(TagsOf(User1)[1]).Id);
    AssertEquals('user 2 first tag', 1, TBLTag(TagsOf(User2)[0]).Id);
    AssertEquals('user 2 second tag', 3, TBLTag(TagsOf(User2)[1]).Id);

    // a tag row shared by two users is loaded twice, once per owner
    User1Tag1 := TBLTag(TagsOf(User1)[0]);
    User2Tag1 := TBLTag(TagsOf(User2)[0]);
    AssertTrue('shared row loads per owner', User1Tag1 <> User2Tag1);
  finally
    Users.Free;
    Opf.Free;
  end;
end;

procedure TTestBatchLoad.TestSharedKeyOwnersAllGetRows;
var
  Opf: TBLPersonOpf;
  Persons: TBLPersonOpf.TEntities;
  Twin: TBLPerson;
  Orders: TObjectList;
begin
  // codex review of PR #15: two distinct entity instances with the same
  // local-key value in one list must both receive the fetched rows, each
  // with its own child instances (relation values are per-entity owned).
  // AMaxInParams=1 puts a chunk boundary inside the shared key: the key
  // must be fetched once, not once per owner occurrence (codex round 2)
  Exec('insert into persons (id, name) values (1, ''a'')');
  Exec('insert into orders (id, personid) values (1, 1)');
  Exec('insert into orders (id, personid) values (2, 1)');
  Opf := TBLPersonOpf.Create(FConnection, 'persons');
  Persons := TBLPersonOpf.TEntities.Create;
  Twin := TBLPerson.Create;
  try
    AssertTrue(Opf.List(Persons));
    AssertEquals(1, Persons.Count);
    Twin.Id := Persons[0].Id;
    Twin.Name := Persons[0].Name;
    Persons.Add(Twin); // second owner, same key value

    StartCounting;
    Opf.LoadRelationForList(Persons, 'Orders', 1);
    AssertEquals('deduped keys: one IN query despite the duplicate', 1, FQueries);

    Orders := OrdersOf(Persons[0]);
    AssertNotNull('first owner has orders', Orders);
    AssertEquals(2, Orders.Count);
    AssertTrue('no duplicate rows in the first list',
      TBLOrder(Orders[0]) <> TBLOrder(Orders[1]));

    Orders := OrdersOf(Twin);
    AssertNotNull('second owner has orders too', Orders);
    AssertEquals(2, Orders.Count);
    AssertTrue('no duplicate rows in the second list',
      TBLOrder(Orders[0]) <> TBLOrder(Orders[1]));
    AssertTrue('independent child instances',
      TBLOrder(OrdersOf(Persons[0])[0]) <> TBLOrder(Orders[0]));
  finally
    Persons.Free; // owns Twin as well
    Opf.Free;
  end;
end;

procedure TTestBatchLoad.TestStringKeysCaseSensitive;
var
  Opf: TBLStringDocOpf;
  Docs: TBLStringDocOpf.TEntities;
  Lines: TObjectList;
begin
  // codex review of PR #15, round 3: 'abc' and 'ABC' are distinct keys in
  // most engines (SQLite TEXT compares byte-wise); the key bookkeeping must
  // not collapse them, or the 'ABC' owner stays empty and marked Loaded
  Exec('insert into strdocs (id, title) values (''abc'', ''lower'')');
  Exec('insert into strdocs (id, title) values (''ABC'', ''upper'')');
  Exec('insert into strlines (id, docid) values (1, ''abc'')');
  Exec('insert into strlines (id, docid) values (2, ''ABC'')');
  Exec('insert into strlines (id, docid) values (3, ''abc'')');
  Opf := TBLStringDocOpf.Create(FConnection, 'strdocs');
  Docs := TBLStringDocOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(Docs));
    AssertEquals(2, Docs.Count);
    StartCounting;
    Opf.LoadRelationForList(Docs, 'Lines');
    AssertEquals('both case-distinct keys in one IN query', 1, FQueries);

    Lines := TObjectList(Docs[0].GetRelationValue('Lines'));
    AssertNotNull(Lines);
    AssertEquals('lower-case doc keeps only its rows', 2, Lines.Count);
    AssertEquals(1, TBLStringLine(Lines[0]).Id);
    AssertEquals(3, TBLStringLine(Lines[1]).Id);

    Lines := TObjectList(Docs[1].GetRelationValue('Lines'));
    AssertNotNull('upper-case doc got its rows too', Lines);
    AssertEquals(1, Lines.Count);
    AssertEquals(2, TBLStringLine(Lines[0]).Id);
    AssertEquals('ABC', TBLStringLine(Lines[0]).DocId);
  finally
    Docs.Free;
    Opf.Free;
  end;
end;

procedure TTestBatchLoad.TestManyToManyTargetColumnCollision;
var
  Opf: TBLUserOpf;
  Users: TBLUserOpf.TEntities;
  User1, User2: TBLUser;
begin
  // codex review of PR #15, round 3: the tags table carries its own
  // d_owner_key column with deliberately misleading values; grouping must
  // use the mapping-table key (last result column), not the target's
  Exec('insert into users (id, username) values (1, ''u1'')');
  Exec('insert into users (id, username) values (2, ''u2'')');
  Exec('insert into tags (id, name, d_owner_key) values (1, ''sql'', 2)');
  Exec('insert into tags (id, name, d_owner_key) values (2, ''orm'', 1)');
  Exec('insert into user_tags (id_id, tagid) values (1, 1)');
  Exec('insert into user_tags (id_id, tagid) values (2, 1)');
  Exec('insert into user_tags (id_id, tagid) values (2, 2)');
  Opf := TBLUserOpf.Create(FConnection, 'users');
  Users := TBLUserOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(Users));
    Opf.LoadRelationForList(Users, 'Tags');
    AssertEquals(2, Users.Count);

    User1 := FindUser(Users, 1);
    User2 := FindUser(Users, 2);
    AssertEquals('user 1 grouped by mapping key, not target column', 1,
      TagsOf(User1).Count);
    AssertEquals(1, TBLTag(TagsOf(User1)[0]).Id);
    AssertEquals(2, TagsOf(User2).Count);
    AssertEquals(1, TBLTag(TagsOf(User2)[0]).Id);
    AssertEquals(2, TBLTag(TagsOf(User2)[1]).Id);
  finally
    Users.Free;
    Opf.Free;
  end;
end;

procedure TTestBatchLoad.TestOwnerAliasKeptOutOfEntityFill;
var
  Opf: TBLUserExOpf;
  Users: TBLUserExOpf.TEntities;
  Tags: TObjectList;
  Tag: TBLTagEx;
begin
  // codex review of PR #15, round 4: the mapping-key helper column is
  // named d_owner_key; a target entity publishing a property of the same
  // name must not receive the owner key instead of its row value
  Exec('insert into users (id, username) values (1, ''u1'')');
  Exec('insert into tags (id, name, d_owner_key, d_owner_key_extra) values (1, ''sql'', 999, 777)');
  Exec('insert into user_tags (id_id, tagid) values (1, 1)');
  Opf := TBLUserExOpf.Create(FConnection, 'users');
  Users := TBLUserExOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(Users));
    Opf.LoadRelationForList(Users, 'Tags');
    AssertEquals(1, Users.Count);

    Tags := TObjectList(Users[0].GetRelationValue('Tags'));
    AssertNotNull('tag loaded', Tags);
    AssertEquals(1, Tags.Count);
    Tag := TBLTagEx(Tags[0]);
    AssertEquals(1, Tag.Id);
    // the driver renames the target's own d_owner_key column and the
    // loader remaps it, so the property keeps the real row value (999),
    // never the owner key (1) nor a default; the unrelated prefix-named
    // column (d_owner_key_extra = 777) must not be remapped onto it
    AssertEquals('target property keeps its row value', 999, Tag.d_owner_key);
  finally
    Users.Free;
    Opf.Free;
  end;
end;

procedure TTestBatchLoad.TestCollationEquivalentOwners;
var
  Opf: TBLStringDocCIOpf;
  Docs: TBLStringDocCIOpf.TEntities;
  Twin: TBLStringDocCI;
  Lines, TwinLines: TObjectList;
begin
  // codex review of PR #15, round 6: on a case-insensitive collation two
  // owners whose keys differ only by case are collation-equivalent and
  // must share the fetched rows (each with its own child instances), like
  // separate LoadRelation calls would
  Exec('insert into strdocs_ci (id, title) values (''abc'', ''doc'')');
  Exec('insert into strlines_ci (id, docid) values (1, ''abc'')');
  Exec('insert into strlines_ci (id, docid) values (2, ''ABC'')');
  Opf := TBLStringDocCIOpf.Create(FConnection, 'strdocs_ci');
  Docs := TBLStringDocCIOpf.TEntities.Create;
  Twin := TBLStringDocCI.Create;
  try
    AssertTrue(Opf.List(Docs));
    AssertEquals(1, Docs.Count);
    Twin.Id := 'ABC'; // collation-equivalent spelling of Docs[0].Id
    Twin.Title := Docs[0].Title;
    Docs.Add(Twin);

    StartCounting;
    Opf.LoadRelationForList(Docs, 'Lines', dMaxRelationInParams, True);
    AssertEquals('one IN query despite two spellings', 1, FQueries);

    Lines := TObjectList(Docs[0].GetRelationValue('Lines'));
    AssertNotNull(Lines);
    AssertEquals('exact-spelling owner gets both rows', 2, Lines.Count);

    TwinLines := TObjectList(Twin.GetRelationValue('Lines'));
    AssertNotNull('equivalent-spelling owner gets the rows too', TwinLines);
    AssertEquals(2, TwinLines.Count);
    AssertTrue('independent child instances',
      TBLStringLine(Lines[0]) <> TBLStringLine(TwinLines[0]));
  finally
    Docs.Free; // owns Twin as well
    Opf.Free;
  end;
end;

procedure TTestBatchLoad.TestCollationInsensitiveFallback;
var
  Opf: TBLStringDocCIOpf;
  Docs: TBLStringDocCIOpf.TEntities;
  Lines: TObjectList;
begin
  // codex review of PR #15, round 5: on a case-insensitive collation the
  // server matches the requested key 'ABC' to rows stored as 'abc' (and
  // the single-entity LoadRelation loads them the same way), so the batch
  // distribution must pair them with the owner instead of rejecting
  Exec('insert into strdocs_ci (id, title) values (''ABC'', ''upper'')');
  Exec('insert into strlines_ci (id, docid) values (1, ''abc'')');
  Exec('insert into strlines_ci (id, docid) values (2, ''ABC'')');
  Opf := TBLStringDocCIOpf.Create(FConnection, 'strdocs_ci');
  Docs := TBLStringDocCIOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(Docs));
    AssertEquals(1, Docs.Count);
    StartCounting;
    Opf.LoadRelationForList(Docs, 'Lines');
    AssertEquals(1, FQueries);

    Lines := TObjectList(Docs[0].GetRelationValue('Lines'));
    AssertNotNull('owner keeps a list', Lines);
    AssertEquals('both stored spellings reach the owner', 2, Lines.Count);
    AssertEquals(1, TBLStringLine(Lines[0]).Id);
    AssertEquals('abc', TBLStringLine(Lines[0]).DocId);
    AssertEquals(2, TBLStringLine(Lines[1]).Id);
  finally
    Docs.Free;
    Opf.Free;
  end;
end;

initialization
  RegisterTest(TTestBatchLoad);

end.
