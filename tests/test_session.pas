unit test_session;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpf, dSQLdbBroker, dOpfSession, dOpfRelations,
  dSqlBuilder, sqlite3conn, sqldb, Classes, SysUtils, Contnrs;

type
  { TSessionPerson - the session fixture person, with one HasMany }
  TSessionPerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  TSessionOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
    FAmount: Double;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: Int64 read FPersonId write FPersonId;
    property Amount: Double read FAmount write FAmount;
  end;

  TPersonSessionOpf = specialize TdGSQLdbSessionOpf<TSessionPerson>;
  TOrderSessionOpf = specialize TdGSQLdbSessionOpf<TSessionOrder>;
  TRelPersonSessionOpf = specialize TdGSQLdbRelationalSessionOpf<TSessionPerson>;
  // a standalone (session-less) person OPF for the assertions
  TPlainPersonOpf = specialize TdGSQLdbEntityOpf<TSessionPerson>;

  TTestSession = class(TTestCase)
  private
    FCon: TdSQLdbConnector;
    FSess: TdSQLdbSession;
    FPersonOpf: TPersonSessionOpf;
    function PersonOpf: TPersonSessionOpf;
    procedure AddPersonProc;
    procedure AddPersonAndRaiseProc;
    procedure AssertPersonCount(AExpected: Integer);
    procedure SeedOrdersFor(ARel: TRelPersonSessionOpf);
  public
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestCreateCachesByClass;
    procedure TestSecondCreateForSameClassRaises;
    procedure TestDifferentClassesGetOwnOpfs;
    procedure TestSessionWithoutConnectionRaises;
    procedure TestSessionFreedBeforeConnection;
    procedure TestOpfFreedEarlyDropsFromCache;
    procedure TestConnectionDeathInvalidatesSession;
    procedure TestConnectionPropertyRaisesAfterDeath;
    procedure TestTransactionCommitAndRollback;
    procedure TestRunInTransactionCommitAndRollback;
    procedure TestConnectionDestroyedBeforeStandaloneOpf;
    procedure TestTwoSessionsOneConnection;
    procedure TestSessionOpfRoundtrip;
    procedure TestRelationalSessionOpfLoadsRelation;
    procedure TestGetRelatedObjectListIsCopyView;
    procedure TestUnloadRelationFreesCachedValue;
  end;

implementation

procedure TSessionPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  HasMany('Orders', TSessionOrder, 'sessionorder', 'personid');
end;

procedure TSessionOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // no relations of its own
end;

procedure TTestSession.SetUp;
var
  Q: TdSQLdbQuery;
begin
  FCon := TdSQLdbConnector.Create(nil);
  FCon.Driver := 'sqlite3';
  FCon.Database := ':memory:';
  FCon.Connect;
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table sessionperson (id integer primary key autoincrement, name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table sessionorder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
  finally
    Q.Free;
  end;
  // SQLdb auto-starts the transaction on Execute; close it so that every
  // test starts with no active transaction.
  if FCon.InTransaction then
    FCon.Commit;
  FSess := TdSQLdbSession.Create(FCon);
  FPersonOpf := nil;
end;

procedure TTestSession.TearDown;
begin
  FPersonOpf := nil; // owned by the session, freed with it
  FreeAndNil(FSess);
  if FCon <> nil then
  begin
    FCon.Disconnect;
    FCon.Free;
    FCon := nil;
  end;
end;

function TTestSession.PersonOpf: TPersonSessionOpf;
begin
  // one OPF per entity class per session: create it lazily so the
  // transaction callbacks reuse the cached instance
  if FPersonOpf = nil then
    FPersonOpf := TPersonSessionOpf.Create(FSess);
  Result := FPersonOpf;
end;

procedure TTestSession.AddPersonProc;
begin
  PersonOpf.Entity.Name := 'Committed';
  PersonOpf.Add;
end;

procedure TTestSession.AddPersonAndRaiseProc;
begin
  PersonOpf.Entity.Name := 'RolledBack';
  PersonOpf.Add;
  raise Exception.Create('boom');
end;

procedure TTestSession.AssertPersonCount(AExpected: Integer);
var
  Opf: TPlainPersonOpf;
  Pers: TPlainPersonOpf.TEntities;
begin
  Opf := TPlainPersonOpf.Create(FCon, 'sessionperson');
  try
    Pers := TPlainPersonOpf.TEntities.Create;
    try
      Opf.List(Pers);
      AssertEquals(AExpected, Pers.Count);
    finally
      Pers.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSession.SeedOrdersFor(ARel: TRelPersonSessionOpf);
var
  Orders: TOrderSessionOpf;
begin
  Orders := TOrderSessionOpf.Create(FSess);
  Orders.Entity.PersonId := ARel.Entity.Id;
  Orders.Entity.Amount := 10;
  Orders.Add;
  Orders.Entity.PersonId := ARel.Entity.Id;
  Orders.Entity.Amount := 20;
  Orders.Add;
end;

procedure TTestSession.TestCreateCachesByClass;
var
  Opf: TPersonSessionOpf;
begin
  Opf := TPersonSessionOpf.Create(FSess);
  AssertSame('the session must hand out its cached OPF', Opf,
    FSess.FindOpf(TSessionPerson));
end;

procedure TTestSession.TestSecondCreateForSameClassRaises;
begin
  TPersonSessionOpf.Create(FSess);
  try
    TPersonSessionOpf.Create(FSess);
    Fail('a second OPF for one class must be refused');
  except
    on E: EdOpf do
      AssertTrue(Pos('already has a session OPF', E.Message) > 0);
  end;
end;

procedure TTestSession.TestDifferentClassesGetOwnOpfs;
var
  FirstOpf: TPersonSessionOpf;
  OrderOpf: TOrderSessionOpf;
begin
  FirstOpf := TPersonSessionOpf.Create(FSess);
  OrderOpf := TOrderSessionOpf.Create(FSess);
  AssertTrue('the classes must not share one OPF',
    Pointer(FirstOpf) <> Pointer(OrderOpf));
  AssertSame(FirstOpf, FSess.FindOpf(TSessionPerson));
  AssertSame(OrderOpf, FSess.FindOpf(TSessionOrder));
end;

procedure TTestSession.TestSessionWithoutConnectionRaises;
var
  Sess: TdSQLdbSession;
begin
  Sess := TdSQLdbSession.Create(nil);
  try
    try
      Sess.StartTransaction;
      Fail('a connectionless session must refuse the transaction calls');
    except
      on E: EdOpf do
        AssertTrue(Pos('destroyed', E.Message) > 0);
    end;
  finally
    Sess.Free;
  end;
end;

procedure TTestSession.TestSessionFreedBeforeConnection;
var
  Opf: TPersonSessionOpf;
begin
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Entity.Name := 'Alive';
  Opf.Add;
  // the session dies first: it frees its OPFs and leaves the connection
  // untouched for the next unit of work
  FreeAndNil(FSess);
  AssertPersonCount(1);
end;

procedure TTestSession.TestOpfFreedEarlyDropsFromCache;
var
  Opf: TPersonSessionOpf;
begin
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Free;
  AssertNull('the cache must drop an OPF freed early', FSess.FindOpf(TSessionPerson));
end;

procedure TTestSession.TestConnectionDeathInvalidatesSession;
var
  Raised: Boolean;
begin
  TPersonSessionOpf.Create(FSess);
  // the connection dies while the session (and its cached OPF) live on:
  // the session must drop the OPFs and answer every later call instead
  // of touching the dead connection (this is the no-double-free case)
  FCon.Free;
  FCon := nil;

  Raised := False;
  try
    FSess.FindOpf(TSessionPerson);
  except
    on E: EdOpf do
      Raised := Pos('destroyed', E.Message) > 0;
  end;
  AssertTrue('FindOpf must raise after the connection died', Raised);

  Raised := False;
  try
    FSess.StartTransaction;
  except
    on E: EdOpf do
      Raised := Pos('destroyed', E.Message) > 0;
  end;
  AssertTrue('StartTransaction must raise after the connection died', Raised);

  Raised := False;
  try
    TPersonSessionOpf.Create(FSess);
  except
    on E: EdOpf do
      Raised := True;
  end;
  AssertTrue('a new session OPF must be refused after the connection died',
    Raised);

  FSess.Free; // must not crash with an empty cache
  FSess := nil;
end;

procedure TTestSession.TestConnectionPropertyRaisesAfterDeath;
var
  Raised: Boolean;
begin
  // the Connection property is checked like the rest of the session: a
  // dead session must not hand out the dangling connector reference
  FCon.Free;
  FCon := nil;
  Raised := False;
  try
    FSess.Connection.StartTransaction;
  except
    on E: EdOpf do
      Raised := Pos('destroyed', E.Message) > 0;
  end;
  AssertTrue('Connection must raise after the connection died', Raised);
end;

procedure TTestSession.TestTransactionCommitAndRollback;
begin
  FSess.StartTransaction;
  AssertTrue(FSess.InTransaction);
  PersonOpf.Entity.Name := 'Kept';
  PersonOpf.Add;
  FSess.Commit;
  AssertFalse(FSess.InTransaction);
  AssertPersonCount(1);

  FSess.StartTransaction;
  PersonOpf.Entity.Name := 'Dropped';
  PersonOpf.Add;
  FSess.Rollback;
  AssertPersonCount(1);
end;

procedure TTestSession.TestRunInTransactionCommitAndRollback;
begin
  FSess.RunInTransaction(@AddPersonProc);
  AssertFalse('a joined-free scope commits', FSess.InTransaction);
  AssertPersonCount(1);

  try
    FSess.RunInTransaction(@AddPersonAndRaiseProc);
    Fail('the callback error must leave RunInTransaction');
  except
    on E: Exception do
      AssertEquals('boom', E.Message);
  end;
  AssertPersonCount(1);
end;

procedure TTestSession.TestConnectionDestroyedBeforeStandaloneOpf;
var
  Opf: TPlainPersonOpf;
begin
  // the OPF owns its query now (TdGOpf.Create with the connection as the
  // component owner): a connection destroyed before the OPF destroys the
  // OPF, which frees its own query - the order below used to leave FQuery
  // dangling in the OPF destructor and double-free it
  Opf := TPlainPersonOpf.Create(FCon, 'sessionperson');
  Opf.Entity.Name := 'OrderMatters';
  Opf.Add;
  FCon.Free;
  FCon := nil;
  // Opf was a connection child: the connection destroyed it above, there
  // is nothing to free here
end;

procedure TTestSession.TestTwoSessionsOneConnection;
var
  Sess2: TdSQLdbSession;
  Opf1, Opf2: TPersonSessionOpf;
begin
  Sess2 := TdSQLdbSession.Create(FCon);
  try
    Opf1 := TPersonSessionOpf.Create(FSess);
    Opf2 := TPersonSessionOpf.Create(Sess2);
    AssertTrue('two sessions must not share one OPF', Opf1 <> Opf2);
    Opf2.Entity.Name := 'Second';
    Opf2.Add;
  finally
    Sess2.Free; // frees its OPF, the connection lives on
  end;
  AssertPersonCount(1);
end;

procedure TTestSession.TestSessionOpfRoundtrip;
var
  Opf: TPersonSessionOpf;
  Pers: TPersonSessionOpf.TEntities;
  Crit: TdCriteria;
begin
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Entity.Name := 'Waldir';
  Opf.Add;
  AssertTrue('the database key lands in the entity', Opf.Entity.Id > 0);

  Crit := TdCriteria.Create;
  try
    Crit.Eq('name', 'Waldir');
    AssertTrue(Opf.Find(Crit));
    AssertEquals('Waldir', Opf.Entity.Name);
  finally
    Crit.Free;
  end;

  Crit := TdCriteria.Create;
  Pers := TPersonSessionOpf.TEntities.Create;
  try
    Crit.Like('name', 'wal%').OrderBy('id', False);
    AssertTrue(Opf.List(Pers, Crit));
    AssertEquals(1, Pers.Count);
  finally
    Crit.Free;
    Pers.Free;
  end;
end;

procedure TTestSession.TestRelationalSessionOpfLoadsRelation;
var
  Rel: TRelPersonSessionOpf;
begin
  Rel := TRelPersonSessionOpf.Create(FSess);
  Rel.Entity.Name := 'Waldir';
  Rel.Add;
  SeedOrdersFor(Rel);

  Rel.LoadRelation('Orders');
  AssertTrue(Rel.Entity.IsRelationLoaded('Orders'));
  AssertEquals(2, TObjectList(Rel.GetRelatedObject('Orders')).Count);
end;

procedure TTestSession.TestGetRelatedObjectListIsCopyView;
var
  Rel: TRelPersonSessionOpf;
  View: TObjectList;
  Cached: TObject;
begin
  Rel := TRelPersonSessionOpf.Create(FSess);
  Rel.Entity.Name := 'Waldir';
  Rel.Add;
  SeedOrdersFor(Rel);
  View := Rel.GetRelatedObjectList('Orders');
  try
    AssertEquals(2, View.Count);
  finally
    View.Free; // the view dies, the entity's own cache does not
  end;
  Cached := Rel.GetRelatedObject('Orders');
  AssertTrue('the entity still owns its loaded list', Cached is TObjectList);
  AssertEquals(2, TObjectList(Cached).Count);
end;

procedure TTestSession.TestUnloadRelationFreesCachedValue;
var
  Rel: TRelPersonSessionOpf;
begin
  Rel := TRelPersonSessionOpf.Create(FSess);
  Rel.Entity.Name := 'Waldir';
  Rel.Add;
  SeedOrdersFor(Rel);
  Rel.LoadRelation('Orders');
  AssertTrue(Rel.Entity.GetRelationValue('Orders') <> nil);

  // the entity owns the cached value: unloading frees it (references
  // taken before become invalid) and the next load queries again
  Rel.Entity.UnloadRelation('Orders');
  AssertNull('unload must drop the cached list',
    Rel.Entity.GetRelationValue('Orders'));
  Rel.LoadRelation('Orders');
  AssertEquals(2, TObjectList(Rel.GetRelatedObject('Orders')).Count);
end;

initialization
  RegisterTest(TTestSession);
end.
