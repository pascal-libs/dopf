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

  { TNoKeyBroker - the SQLdb query broker with the generated-key
    read-back of a broker that cannot report it (an unsupported driver,
    a custom broker): 0. The query forwards the read-back to its broker }
  TNoKeyBroker = class(TdSQLdbQueryBroker)
  public
    function GetLastInsertId: Int64; override;
  end;

  TNoKeyQuery = class(specialize TdGQuery<TNoKeyBroker, TdSQLdbConnector>)
  end;

  { TNoKeyPersonOpf - the person's session OPF over TNoKeyQuery: what
    TdGSQLdbSessionOpf sets up, built by hand - the session OPF classes
    of the broker are fixed specializations }
  TNoKeyPersonOpf = class(specialize TdGEntityOpf<TdSQLdbConnector, TNoKeyQuery,
    TSessionPerson>)
  public
    constructor Create(ASession: TdSQLdbSession); reintroduce;
  end;

  { TSessionTag - a row keyed by a string, where the empty string is a
    key like any other }
  TSessionTag = class(TObject)
  private
    FCode: string;
    FName: string;
  published
    property Code: string read FCode write FCode;
    property Name: string read FName write FName;
  end;

  TTagSessionOpf = specialize TdGSQLdbSessionOpf<TSessionTag>;

  { TSessionComp - a row with a composite key }
  TSessionComp = class(TObject)
  private
    FId: Int64;
    FCode: string;
    FName: string;
  published
    property Id: Int64 read FId write FId;
    property Code: string read FCode write FCode;
    property Name: string read FName write FName;
  end;

  TCompSessionOpf = specialize TdGSQLdbSessionOpf<TSessionComp>;
  // a standalone (session-less) one for the assertions
  TPlainCompOpf = specialize TdGSQLdbEntityOpf<TSessionComp>;

  TTestSession = class(TTestCase)
  private
    FCon: TdSQLdbConnector;
    FSess: TdSQLdbSession;
    FPersonOpf: TPersonSessionOpf;
    // the rows RemoveTwoWithDirectCommitBetween deletes
    FDeletedFirst, FDeletedSecond: TSessionPerson;
    function PersonOpf: TPersonSessionOpf;
    procedure AddPersonProc;
    procedure AddPersonAndRaiseProc;
    procedure AssertPersonCount(AExpected: Integer);
    procedure SeedOrdersFor(ARel: TRelPersonSessionOpf);
    // How many person rows the session's identity map tracks
    function TrackedPersons: Integer;
    // Creates the tag table (a string primary key) and closes the
    // transaction the DDL opened
    procedure CreateTagTable;
    function TrackedTags: Integer;
    // Creates the composite-key table (the database supplies the second
    // key column when the insert leaves it out) and closes the
    // transaction the DDL opened
    procedure CreateCompTable;
    function TrackedComps: Integer;
    procedure AssertCompCount(AExpected: Integer);
    // The tracked instance of the person row with the id, nil when the
    // row is not tracked
    function TrackedPerson(AId: Int64): TSessionPerson;
    // The RunInTransaction body of the transaction-stamp test of a
    // failing scope: deletes FDeletedFirst, commits through the
    // connection directly, deletes FDeletedSecond, then fails
    procedure RemoveTwoWithDirectCommitBetween;
    // deletes FDeletedFirst, commits through the connection directly,
    // then fails with no transaction open
    procedure RemoveCommitDirectlyAndRaise;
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
    procedure TestRollbackRaisesAfterConnectionDeath;
    procedure TestTransactionCommitAndRollback;
    procedure TestRunInTransactionCommitAndRollback;
    procedure TestConnectionDestroyedBeforeStandaloneOpf;
    procedure TestTwoSessionsOneConnection;
    procedure TestSessionOpfRoundtrip;
    procedure TestRelationalSessionOpfLoadsRelation;
    procedure TestGetRelatedObjectListIsCopyView;
    procedure TestUnloadRelationFreesCachedValue;
    // the identity map (stage 13)
    procedure TestListReturnsSameInstance;
    procedure TestFindListOverloadReturnsSameInstance;
    procedure TestSingleEntityFindKeepsOneTrackedInstance;
    procedure TestAddRegistersTrackedInstance;
    procedure TestAddWithUnknownKeyDoesNotTrack;
    procedure TestCompositeInsertWithoutKeysIsNotTracked;
    procedure TestEmptyStringKeyIsAnIdentity;
    procedure TestRollbackRestoresReplacedRowInstance;
    procedure TestRollbackDoesNotRestoreCommittedEviction;
    procedure TestRollbackRestoresOnlyItsOwnTransaction;
    procedure TestFlushSeesTransactionEndedAtTransactionObject;
    procedure TestFailingScopeRestoresOnlyItsLastTransaction;
    procedure TestScopeRollbackLeavesWhatItsBodyCommitted;
    procedure TestRemoveEvictsTrackedInstance;
    procedure TestSessionListDoesNotOwnItsEntities;
    procedure TestPlainOpfStaysUntracked;
    procedure TestRelationChildrenSurviveUnloadAsSameInstances;
    procedure TestBatchChildrenSurviveUnloadAsSameInstances;
    procedure TestLoadWithParentsAndChildrenSameAcrossLoads;
    procedure TestApplyWithoutWorkOrTransactionRaises;
  end;

implementation

uses
  dUtils; // dFrameKeyComponent: the framed key of a row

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
  // opt out of the strict transaction default: these tests cover the
  // session, not transactions
  FCon.StrictTransactions := False;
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

procedure TTestSession.TestRollbackRaisesAfterConnectionDeath;
var
  Raised: Boolean;
begin
  // Rollback reconciles the journals around the connection's rollback:
  // it must refuse a dead session before it touches either, like every
  // other session call
  FCon.Free;
  FCon := nil;
  Raised := False;
  try
    FSess.Rollback;
  except
    on E: EdOpf do
      Raised := Pos('destroyed', E.Message) > 0;
  end;
  AssertTrue('Rollback must raise after the connection died', Raised);
end;

procedure TTestSession.TestApplyWithoutWorkOrTransactionRaises;
var
  Raised: Boolean;
begin
  // Apply is Flush + Commit: with nothing to flush and no transaction
  // active it is an explicit error, not a silent no-op
  Raised := False;
  try
    FSess.Apply;
  except
    on E: EdOpf do
      Raised := Pos('nothing to commit', E.Message) > 0;
  end;
  AssertTrue('Apply must refuse an empty session with no transaction', Raised);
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

function TTestSession.TrackedPersons: Integer;
var
  Map: IdOpfIdentityMap;
begin
  Map := FSess.IdentityMap;
  Result := Map.TrackedCount(TSessionPerson);
end;

function TTestSession.TrackedPerson(AId: Int64): TSessionPerson;
begin
  // the key of a row with one integer primary key: its value, framed
  Result := TSessionPerson(FSess.IdentityMap.FindInstance(TSessionPerson,
    dFrameKeyComponent(IntToStr(AId))));
end;

procedure TTestSession.TestListReturnsSameInstance;
var
  Opf: TPersonSessionOpf;
  L1, L2: TPersonSessionOpf.TEntities;
begin
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Entity.Name := 'Waldir';
  Opf.Add;
  L1 := TPersonSessionOpf.TEntities.Create;
  L2 := TPersonSessionOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(L1));
    AssertTrue(Opf.List(L2));
    // one row = one instance per session, whichever load resolved it
    AssertSame('two loads of one row hand out one instance', L1[0], L2[0]);
    AssertEquals(1, TrackedPersons);
  finally
    L2.Free;
    L1.Free;
  end;
end;

procedure TTestSession.TestFindListOverloadReturnsSameInstance;
var
  Opf: TPersonSessionOpf;
  L1, L2: TPersonSessionOpf.TEntities;
  Crit: TdCriteria;
begin
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Entity.Name := 'Waldir';
  Opf.Add;
  Crit := TdCriteria.Create;
  L1 := TPersonSessionOpf.TEntities.Create;
  L2 := TPersonSessionOpf.TEntities.Create;
  try
    Crit.Eq('name', 'Waldir');
    AssertTrue(Opf.Find(L1, Crit));
    AssertTrue(Opf.Find(L2, Crit));
    AssertSame('the list-filling Find goes through the map too',
      L1[0], L2[0]);
    AssertEquals(1, TrackedPersons);
  finally
    L2.Free;
    L1.Free;
    Crit.Free;
  end;
end;

procedure TTestSession.TestSingleEntityFindKeepsOneTrackedInstance;
var
  Opf: TPersonSessionOpf;
  L: TPersonSessionOpf.TEntities;
  Crit: TdCriteria;
begin
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Entity.Name := 'Waldir';
  Opf.Add;
  AssertEquals('Add tracks the inserted row', 1, TrackedPersons);
  Crit := TdCriteria.Create;
  try
    Crit.Eq('name', 'Waldir');
    L := TPersonSessionOpf.TEntities.Create;
    try
      AssertTrue(Opf.List(L));
      AssertEquals('the List re-resolves the tracked row', 1, TrackedPersons);
      // the single-entity Find fills the OPF's Entity (its contract
      // stays) and keeps the tracked instance - no twin appears
      AssertTrue(Opf.Find(Crit));
      AssertEquals('Waldir', Opf.Entity.Name);
      AssertEquals('the single-entity Find adds no second instance',
        1, TrackedPersons);
    finally
      L.Free;
    end;
  finally
    Crit.Free;
  end;
end;

procedure TTestSession.TestAddRegistersTrackedInstance;
var
  Opf: TPersonSessionOpf;
  L: TPersonSessionOpf.TEntities;
begin
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Entity.Name := 'Waldir';
  Opf.Add;
  AssertEquals('the inserted row is tracked right after Add', 1, TrackedPersons);
  // loads after the Add resolve to the stub the Add tracked and refill it
  L := TPersonSessionOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(L));
    AssertEquals('the loaded row is the tracked stub, refilled', 1, TrackedPersons);
    AssertEquals('Waldir', L[0].Name);
  finally
    L.Free;
  end;
end;

{ TNoKeyBroker }

function TNoKeyBroker.GetLastInsertId: Int64;
begin
  Result := 0;
end;

{ TNoKeyPersonOpf }

constructor TNoKeyPersonOpf.Create(ASession: TdSQLdbSession);
begin
  ASession.RequireConnection;
  inherited Create(nil, ASession.Connection, 'sessionperson');
  IdentityMap := ASession.IdentityMap;
  WorkQueue := ASession.WorkQueue;
  ASession.AddOpf(TSessionPerson, Self);
end;

{ TTestSession }

procedure TTestSession.TestAddWithUnknownKeyDoesNotTrack;
var
  Opf: TNoKeyPersonOpf;
begin
  // codex review round 11: the insert omitted the primary key and the
  // broker cannot report the generated one. The entity keeps its stale
  // key (0) - a stub tracked under it is never found by a load of the
  // row, and a row that really carries that key would resolve to it
  Opf := TNoKeyPersonOpf.Create(FSess);
  Opf.Entity.Name := 'Waldir';
  Opf.Add;
  AssertPersonCount(1);
  AssertEquals('no key was reported: the entity keeps its own', 0,
    Opf.Entity.Id);
  AssertEquals('a row of unknown key is not tracked', 0, TrackedPersons);
  // a row whose key the insert carried is tracked as usual - even one
  // that carries the key the other entity is left with
  Opf.Entity.Name := 'Manual';
  Opf.Add(False);
  AssertEquals('the row with a known key is tracked', 1, TrackedPersons);
end;

procedure TTestSession.CreateTagTable;
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table sessiontag (code varchar(40) not null primary key, ' +
      'name varchar(100))';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
end;

function TTestSession.TrackedTags: Integer;
begin
  Result := FSess.IdentityMap.TrackedCount(TSessionTag);
end;

procedure TTestSession.CreateCompTable;
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table sessioncomp (id integer, code varchar(10) not null ' +
      'default ''gen'', name varchar(100), primary key (id, code))';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
end;

function TTestSession.TrackedComps: Integer;
begin
  Result := FSess.IdentityMap.TrackedCount(TSessionComp);
end;

procedure TTestSession.AssertCompCount(AExpected: Integer);
var
  Opf: TPlainCompOpf;
  Comps: TPlainCompOpf.TEntities;
begin
  Opf := TPlainCompOpf.Create(FCon, 'sessioncomp');
  try
    Comps := TPlainCompOpf.TEntities.Create;
    try
      Opf.List(Comps);
      AssertEquals(AExpected, Comps.Count);
    finally
      Comps.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSession.TestCompositeInsertWithoutKeysIsNotTracked;
var
  Opf: TCompSessionOpf;
begin
  // codex review round 14: the insert omitted a COMPOSITE primary key.
  // The read-back reports one generated number, but the other key
  // columns were omitted just the same, and what the database put there
  // is not in the entity. The complete key is not known, so the row
  // must not be tracked under half of it
  CreateCompTable;
  Opf := TCompSessionOpf.Create(FSess);
  // the key is (id, code) - an OPF starts with the default key 'id'
  Opf.Table.PrimaryKeys.Clear;
  Opf.Table.PrimaryKeys.Add('id');
  Opf.Table.PrimaryKeys.Add('code');
  Opf.Entity.Name := 'Waldir';
  Opf.Add; // the key columns are left out
  AssertCompCount(1);
  AssertEquals('the entity kept its second key column as it was', '',
    Opf.Entity.Code);
  AssertEquals('a row of a half-known composite key is not tracked', 0,
    TrackedComps);
  // with the complete key carried by the INSERT it is known - and tracked
  Opf.Entity.Id := 7;
  Opf.Entity.Code := 'seven';
  Opf.Entity.Name := 'Renat';
  Opf.Add(False);
  AssertCompCount(2);
  AssertEquals('the row with its complete key is tracked', 1, TrackedComps);
end;

procedure TTestSession.TestEmptyStringKeyIsAnIdentity;
var
  Opf: TTagSessionOpf;
  L, L2: TTagSessionOpf.TEntities;
  First: TSessionTag;
begin
  // codex review round 12: the key of the row is the empty string - a
  // value like any other for a string primary key, and the one the
  // row-based key of a load identifies the row by. Read off the entity
  // it looked like "no key": Add did not track the row and Remove did
  // not evict it, so a re-inserted row resolved to the instance that
  // was removed before
  CreateTagTable;
  Opf := TTagSessionOpf.Create(FSess);
  // the key is the code - an OPF starts with the default primary key 'id'
  Opf.Table.PrimaryKeys.Clear;
  Opf.Table.PrimaryKeys.Add('code');
  Opf.Entity.Name := 'Waldir';
  Opf.Add(False); // a string key is the caller's: the INSERT carries it
  AssertEquals('the row of the empty key is tracked right after Add', 1,
    TrackedTags);
  L := TTagSessionOpf.TEntities.Create;
  L2 := TTagSessionOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(L));
    AssertEquals(1, L.Count);
    First := L[0];
    AssertEquals('Waldir', First.Name);
    Opf.Remove(First);
    AssertEquals('Remove evicts the entry of the empty key', 0, TrackedTags);
    // the row comes back under the same key: its load must not resolve
    // to the instance that was removed
    Opf.Entity.Name := 'Renat';
    Opf.Add(False);
    AssertEquals('the re-inserted row is tracked as its own', 1,
      TrackedTags);
    AssertTrue(Opf.List(L2));
    AssertEquals(1, L2.Count);
    AssertTrue('a fresh instance for the re-inserted row', L2[0] <> First);
    AssertEquals('Renat', L2[0].Name);
  finally
    L2.Free;
    L.Free;
  end;
end;

procedure TTestSession.TestRollbackRestoresReplacedRowInstance;
var
  Opf: TPersonSessionOpf;
  L, L2: TPersonSessionOpf.TEntities;
  First, Replacement: TSessionPerson;
begin
  // codex review round 13: inside a transaction that rolls back, a
  // tracked row is deleted and another row takes its key. The insert
  // tracks a stub there; the rollback brings the original row back, and
  // the instance the caller held for it has to be its instance again -
  // the stub was tracked after the eviction, for a row the rollback undoes
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Entity.Name := 'Waldir';
  Opf.Add;
  FSess.Commit;
  L := TPersonSessionOpf.TEntities.Create;
  L2 := TPersonSessionOpf.TEntities.Create;
  Replacement := TSessionPerson.Create;
  try
    AssertTrue(Opf.List(L));
    First := L[0];
    FSess.StartTransaction;
    Opf.Remove(First);
    AssertEquals('the deleted row is evicted', 0, TrackedPersons);
    Replacement.Id := First.Id;
    Replacement.Name := 'Renat';
    Opf.Add(Replacement, False); // the same key, carried by the INSERT
    AssertEquals('the new row is tracked under the key', 1, TrackedPersons);
    // deleted and replaced once more: only the first eviction of a key
    // holds the instance the transaction started with
    Opf.Remove(Replacement);
    Opf.Add(Replacement, False);
    FSess.Rollback;
    AssertEquals('one row is tracked again', 1, TrackedPersons);
    AssertTrue(Opf.List(L2));
    AssertEquals(1, L2.Count);
    AssertTrue('the restored row is the instance the caller held',
      L2[0] = First);
    AssertEquals('Waldir', L2[0].Name);
  finally
    Replacement.Free; // the caller's object, never the map's
    L2.Free;
    L.Free;
  end;
end;

procedure TTestSession.TestRollbackDoesNotRestoreCommittedEviction;
var
  Opf: TPersonSessionOpf;
  L, L2: TPersonSessionOpf.TEntities;
  X, Y: TSessionPerson;
begin
  // codex review round 14: a delete committed through the connection
  // directly does not tell the session. The rollback of a LATER
  // transaction, made through the session, must not bring that
  // eviction back: the row is gone for good, and a row inserted under
  // its key afterwards must not resolve to the instance of the
  // removed one
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Entity.Name := 'Waldir';
  Opf.Add;
  FSess.Commit;
  L := TPersonSessionOpf.TEntities.Create;
  L2 := TPersonSessionOpf.TEntities.Create;
  Y := TSessionPerson.Create;
  try
    AssertTrue(Opf.List(L));
    X := L[0];
    FSess.StartTransaction;
    Opf.Remove(X);
    AssertNull('the deleted row is evicted', TrackedPerson(X.Id));
    FSess.Connection.Commit; // directly: the session is not told
    // the next transaction opens by itself, and the session rolls it
    // back
    Opf.Entity.Name := 'Renat';
    Opf.Add;
    FSess.Rollback;
    AssertPersonCount(0);
    AssertNull('the eviction of the committed delete is not restored',
      TrackedPerson(X.Id));
    // the freed key gets a new row: an instance of its own
    Y.Id := X.Id;
    Y.Name := 'Renat';
    Opf.Add(Y, False);
    AssertTrue(Opf.List(L2));
    AssertEquals(1, L2.Count);
    AssertTrue('the new row under the key is not the removed row''s instance',
      L2[0] <> X);
    AssertEquals('Renat', L2[0].Name);
  finally
    Y.Free; // the caller's object, never the map's
    L2.Free;
    L.Free;
  end;
end;

procedure TTestSession.TestRollbackRestoresOnlyItsOwnTransaction;
var
  Opf: TPersonSessionOpf;
  L: TPersonSessionOpf.TEntities;
  X, Z: TSessionPerson;
begin
  // the transaction the session rolls back is not the one the journal
  // started with: the first delete was committed through the
  // connection directly, and the second delete opened the NEXT
  // transaction by its own statement - one is active when the session
  // rolls back, so a look for "no transaction active" cannot tell the
  // ended one apart. The journal records carry the transaction they
  // were made in: the rollback brings back the row of its own
  // transaction alone
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Entity.Name := 'Waldir';
  Opf.Add;
  Opf.Entity.Name := 'Renat';
  Opf.Add;
  FSess.Commit;
  L := TPersonSessionOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(L));
    AssertEquals(2, L.Count);
    X := L[0];
    Z := L[1];
    FSess.StartTransaction;
    Opf.Remove(X);
    FSess.Connection.Commit; // directly
    AssertFalse(FSess.InTransaction);
    Opf.Remove(Z); // its DELETE opens the next transaction
    AssertTrue(FSess.InTransaction);
    FSess.Rollback;
    AssertPersonCount(1);
    AssertNotNull('the row of the rolled-back transaction is tracked again',
      TrackedPerson(Z.Id));
    AssertNull('the row of the committed one is not', TrackedPerson(X.Id));
  finally
    L.Free;
  end;
end;

procedure TTestSession.TestFlushSeesTransactionEndedAtTransactionObject;
var
  Opf: TPersonSessionOpf;
  L: TPersonSessionOpf.TEntities;
  X: TSessionPerson;
  Ended: Integer;
begin
  // a transaction ended at the transaction object itself tells the
  // connection nothing either. The session looks before it acts - at
  // Flush here, its first call since - so the end counts there, and
  // the record of the committed delete is retired before any rollback
  // can restore it
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Entity.Name := 'Waldir';
  Opf.Add;
  FSess.Commit;
  L := TPersonSessionOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(L));
    X := L[0];
    FSess.StartTransaction;
    Opf.Remove(X);
    Ended := FCon.TransactionsEnded;
    TSQLTransaction(FCon.Broker.Transaction).Commit;
    AssertEquals('the connection has not looked since', Ended,
      FCon.TransactionsEnded);
    FSess.Flush;
    AssertEquals('the session''s look counts the end', Ended + 1,
      FCon.TransactionsEnded);
    // the next transaction, rolled back through the session
    Opf.Entity.Name := 'Renat';
    Opf.Add;
    FSess.Rollback;
    AssertPersonCount(0);
    AssertNull('the eviction of the committed delete is not restored',
      TrackedPerson(X.Id));
  finally
    L.Free;
  end;
end;

procedure TTestSession.RemoveTwoWithDirectCommitBetween;
begin
  PersonOpf.Remove(FDeletedFirst);
  FSess.Connection.Commit; // directly: the first transaction is over
  PersonOpf.Remove(FDeletedSecond);
  raise Exception.Create('boom');
end;

procedure TTestSession.TestFailingScopeRestoresOnlyItsLastTransaction;
var
  L: TPersonSessionOpf.TEntities;
begin
  // a scope that commits through the connection directly and goes on
  // leaves the journal records of that transaction behind - the scope
  // is still running, no session call retires them. It fails in its
  // NEXT transaction: that one is rolled back and its records come
  // back. The records of the one committed before are older than the
  // transaction just ended, and stay gone
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  PersonOpf.Entity.Name := 'Renat';
  PersonOpf.Add;
  FSess.Commit;
  L := TPersonSessionOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    FDeletedFirst := L[0];
    FDeletedSecond := L[1];
    try
      FSess.RunInTransaction(@RemoveTwoWithDirectCommitBetween);
      Fail('the callback error must leave RunInTransaction');
    except
      on E: Exception do
        AssertEquals('boom', E.Message);
    end;
    AssertPersonCount(1);
    AssertNotNull('the row of the rolled-back transaction is tracked again',
      TrackedPerson(FDeletedSecond.Id));
    AssertNull('the row of the committed one is not',
      TrackedPerson(FDeletedFirst.Id));
  finally
    L.Free;
  end;
end;

procedure TTestSession.RemoveCommitDirectlyAndRaise;
begin
  PersonOpf.Remove(FDeletedFirst);
  FSess.Connection.Commit; // directly: the transaction is over
  raise Exception.Create('boom');
end;

procedure TTestSession.TestScopeRollbackLeavesWhatItsBodyCommitted;
var
  L: TPersonSessionOpf.TEntities;
begin
  // the body of the failing scope committed its transaction itself,
  // through the connection directly, and failed with none open: the
  // scope rolls nothing back then, and nothing of that transaction may
  // come back - a failing scope puts back the transaction it ends
  // alone. The body's own commit is invisible from outside the scope,
  // so the session watches whether a transaction was still open when
  // the body failed
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Commit;
  L := TPersonSessionOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    FDeletedFirst := L[0];
    try
      FSess.RunInTransaction(@RemoveCommitDirectlyAndRaise);
      Fail('the callback error must leave RunInTransaction');
    except
      on E: Exception do
        AssertEquals('boom', E.Message);
    end;
    AssertPersonCount(0);
    AssertNull('the eviction of the committed delete is not restored',
      TrackedPerson(FDeletedFirst.Id));
  finally
    L.Free;
  end;
end;

procedure TTestSession.TestRemoveEvictsTrackedInstance;
var
  Opf: TPersonSessionOpf;
  L: TPersonSessionOpf.TEntities;
  FirstInstance: TSessionPerson;
begin
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Entity.Name := 'Waldir';
  Opf.Add;
  L := TPersonSessionOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(L));
    FirstInstance := L[0];
    AssertEquals(1, TrackedPersons);
    Opf.Remove(FirstInstance);
    AssertEquals('Remove evicts the lookup entry', 0, TrackedPersons);
    // the instance itself survives - the session owns it until the
    // session dies, so references taken before stay live
    AssertEquals('Waldir', FirstInstance.Name);
  finally
    L.Free;
  end;
end;

procedure TTestSession.TestSessionListDoesNotOwnItsEntities;
var
  Opf: TPersonSessionOpf;
  L: TPersonSessionOpf.TEntities;
begin
  Opf := TPersonSessionOpf.Create(FSess);
  Opf.Entity.Name := 'Waldir';
  Opf.Add;
  L := TPersonSessionOpf.TEntities.Create;
  try
    AssertTrue(Opf.List(L));
    // the session owns every instance it handed out: the list must not
    // free them with itself (it came in owning, the List turned it off)
    AssertFalse('a session List fills a non-owning list', L.FreeObjects);
  finally
    L.Free; // the instance survives; the session frees it at TearDown
  end;
end;

procedure TTestSession.TestPlainOpfStaysUntracked;
var
  Opf: TPlainPersonOpf;
  SessOpf: TPersonSessionOpf;
  L1, L2: TPlainPersonOpf.TEntities;
begin
  // a session OPF puts one row in, the plain OPF over the connection
  // stays in the immediate world: fresh instances per load, owning lists
  SessOpf := TPersonSessionOpf.Create(FSess);
  SessOpf.Entity.Name := 'Waldir';
  SessOpf.Add;
  Opf := TPlainPersonOpf.Create(FCon, 'sessionperson');
  try
    L1 := TPlainPersonOpf.TEntities.Create;
    L2 := TPlainPersonOpf.TEntities.Create;
    try
      AssertTrue(Opf.List(L1));
      AssertTrue(Opf.List(L2));
      AssertTrue('a plain OPF fills owning lists', L1.FreeObjects);
      AssertNotSame('a plain OPF creates fresh instances per load',
        L1[0], L2[0]);
      AssertEquals('only the session OPF tracks', 1, TrackedPersons);
    finally
      L2.Free;
      L1.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSession.TestRelationChildrenSurviveUnloadAsSameInstances;
var
  Rel: TRelPersonSessionOpf;
  FirstChild1, FirstChild2: TObject;
begin
  Rel := TRelPersonSessionOpf.Create(FSess);
  Rel.Entity.Name := 'Waldir';
  Rel.Add;
  SeedOrdersFor(Rel);

  Rel.LoadRelation('Orders');
  FirstChild1 := TObjectList(Rel.GetRelatedObject('Orders'))[0];
  FirstChild2 := TObjectList(Rel.GetRelatedObject('Orders'))[1];
  // the map owns the children: unloading frees the list only, the
  // children stay alive in the session
  Rel.Entity.UnloadRelation('Orders');
  AssertTrue('the entity dropped the unloaded list',
    Rel.Entity.GetRelationValue('Orders') = nil);
  Rel.LoadRelation('Orders');
  AssertEquals(2, TObjectList(Rel.GetRelatedObject('Orders')).Count);
  // one row = one instance: the reloaded list holds the same children
  AssertSame('the child rows resolve to the tracked instances',
    FirstChild1, TObjectList(Rel.GetRelatedObject('Orders'))[0]);
  AssertSame(FirstChild2, TObjectList(Rel.GetRelatedObject('Orders'))[1]);
end;

procedure TTestSession.TestBatchChildrenSurviveUnloadAsSameInstances;
var
  Rel: TRelPersonSessionOpf;
  Owners1, Owners2: TRelPersonSessionOpf.TEntities;
  FirstChild: TObject;
  Crit: TdCriteria;
begin
  Rel := TRelPersonSessionOpf.Create(FSess);
  Rel.Entity.Name := 'Waldir';
  Rel.Add;
  SeedOrdersFor(Rel);
  Owners1 := TRelPersonSessionOpf.TEntities.Create;
  Owners2 := TRelPersonSessionOpf.TEntities.Create;
  Crit := TdCriteria.Create;
  try
    Crit.Eq('name', 'Waldir');
    AssertTrue(Rel.List(Owners1, Crit));
    AssertTrue(Rel.List(Owners2, Crit));
    AssertSame('owners resolve through the map too', Owners1[0], Owners2[0]);
    Rel.LoadRelationForList(Owners1, 'Orders');
    FirstChild := TObjectList(Rel.GetRelatedObjectForEntity(
      Owners1[0], 'Orders'))[0];
    // forget the owner's loaded list and batch-load it again: the child
    // rows resolve back to the tracked instances
    Owners1[0].UnloadRelation('Orders');
    Rel.LoadRelationForList(Owners2, 'Orders');
    AssertSame('batch children resolve to the tracked instances',
      FirstChild, TObjectList(Rel.GetRelatedObjectForEntity(
      Owners2[0], 'Orders'))[0]);
  finally
    Crit.Free;
    Owners2.Free;
    Owners1.Free;
  end;
end;

procedure TTestSession.TestLoadWithParentsAndChildrenSameAcrossLoads;
var
  Rel: TRelPersonSessionOpf;
  L1, L2: TRelPersonSessionOpf.TEntities;
begin
  Rel := TRelPersonSessionOpf.Create(FSess);
  Rel.Entity.Name := 'Waldir';
  Rel.Add;
  SeedOrdersFor(Rel);
  L1 := TRelPersonSessionOpf.TEntities.Create;
  L2 := TRelPersonSessionOpf.TEntities.Create;
  try
    AssertTrue(Rel.LoadWith(L1, ['Orders']));
    AssertTrue(Rel.LoadWith(L2, ['Orders']));
    AssertEquals(1, L1.Count);
    AssertSame('the eager parents resolve through the map', L1[0], L2[0]);
    AssertEquals(2, TObjectList(TdRelationalEntity(L1[0]).GetRelationValue('Orders')).Count);
    AssertSame('the eager children resolve through the map',
      TObject(TObjectList(TdRelationalEntity(L1[0]).GetRelationValue('Orders'))[0]),
      TObjectList(TdRelationalEntity(L2[0]).GetRelationValue('Orders'))[0]);
  finally
    L2.Free;
    L1.Free;
  end;
end;

initialization
  RegisterTest(TTestSession);
end.
