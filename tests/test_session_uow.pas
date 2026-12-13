unit test_session_uow;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpf, dSQLdbBroker, dOpfSession, dOpfRelations,
  dSqlBuilder, sqlite3conn, sqldb, Classes, SysUtils, Contnrs;

type
  { TUowPlainNote - a plain (non-relational) to-many target: the lazy
    relation loader must not demand relational metadata from it }
  TUowPlainNote = class(TPersistent)
  private
    FId: Int64;
    FPersonId: Int64;
    FNote: string;
  published
    property Id: Int64 read FId write FId;
    property PersonId: Int64 read FPersonId write FPersonId;
    property Note: string read FNote write FNote;
  end;

  { TUowPerson - the unit-of-work fixture person }
  TUowPerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
    FAmount: Double;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property Amount: Double read FAmount write FAmount;
  end;

  TPersonUowOpf = specialize TdGSQLdbSessionOpf<TUowPerson>;
  // a standalone (session-less) person OPF for the assertions
  TPlainUowPersonOpf = specialize TdGSQLdbEntityOpf<TUowPerson>;

  { TUowOrder - a second fixture entity, so the freeing test can queue
    work through two session OPFs of different classes }
  TUowOrder = class(TdRelationalEntity)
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

  TOrderUowOpf = specialize TdGSQLdbSessionOpf<TUowOrder>;
  // the relational session OPF: the lazy relation loader for the person
  TUowPersonRelOpf = specialize TdGSQLdbRelationalSessionOpf<TUowPerson>;

  { EUowCallback - raised by the write-event handlers of the tests, a
    class of their own so the tests can tell the callback error from
    any other one }
  EUowCallback = class(Exception);

  { TTestSessionUow - the deferred writes: the session work queue,
    Flush/Apply/Rollback and the value-based dirty check }
  TTestSessionUow = class(TTestCase)
  private
    FCon: TdSQLdbConnector;
    FSess: TdSQLdbSession;
    FPersonOpf: TPersonUowOpf;
    FQueries: TStringList; // every logged statement, in order
    FQueryCount: Integer;
    FCallbackCalls: Integer; // calls of RaiseOnce so far
    FTracked: TPersonUowOpf.TEntities; // the loaded rows of the scope tests
    function PersonOpf: TPersonUowOpf;
    procedure CountQuery(const AType: TdLogType; const AMsg: string);
    // Counts every statement from here on and keeps its text (FQueries)
    // for the order assertions
    procedure StartCounting;
    procedure StopCounting;
    function ExecutedCount: Integer;
    function SqlCount(const AVerb: string): Integer;
    // Index of the first statement containing AVerb (-1 without)
    function SqlIndex(const AVerb: string): Integer;
    procedure AssertPersonCount(AExpected: Integer;
      const AMsg: string = '');
    // How many person rows the session's identity map tracks
    function TrackedPersons: Integer;
    // The OnUpdating/OnUpdated handler of the callback tests: raises
    // EUowCallback on its first call only, so a retry gets through
    procedure RaiseOnce(Sender: TObject);
    // The RunInTransaction bodies of the eviction tests and their
    // lookup in FTracked
    procedure RemoveTrackedAndRaise;
    procedure RemoveFirstTracked;
    function FindTracked(const AName: string): TUowPerson;
  public
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDeferredAddWritesNothingUntilFlush;
    procedure TestFlushInsertWritesRowAndSetsPk;
    procedure TestTrackedUnchangedNoUpdate;
    procedure TestTrackedDirtyExactlyOneUpdate;
    procedure TestSessionUpdateOneShot;
    procedure TestUpdateAfterInsertStaysInsert;
    procedure TestDeleteFromQueue;
    procedure TestInsertBeforeDeleteOrder;
    procedure TestApplyFlushesAndCommits;
    procedure TestRollbackClearsQueueWithoutWriting;
    procedure TestRepeatedTrackNoDuplicate;
    procedure TestCompatFlushKeepsImplicitTransaction;
    procedure TestStrictFlushRequiresExplicitTransaction;
    procedure TestRegisterWithoutOpfRaisesBeforeQueueing;
    procedure TestImmediateDefaultUntouched;
    procedure TestFreeingOpfDropsItsQueuedWork;
    procedure TestTrackKeepsQueuedInsert;
    procedure TestTrackKeepsQueuedDelete;
    procedure TestSearchWithoutKeysSkipsIdentitySync;
    procedure TestRollbackRestoresEvictedRow;
    procedure TestFlushKeepsEnqueueOrder;
    procedure TestDirtyUpdateExcludesPrimaryKeys;
    procedure TestPlainRelationTargetLoadsLazily;
    procedure TestNilEntityRegistrationRaisesEdOpf;
    procedure TestCallbackErrorAfterInsertDoesNotReplay;
    procedure TestCallbackErrorAfterUpdateDoesNotReplay;
    procedure TestCallbackErrorAfterDeleteDoesNotReplay;
    procedure TestCallbackErrorBeforeInsertKeepsItQueued;
    procedure TestRunInTransactionRestoresEvictedRow;
    procedure TestRunInTransactionRetiresEvictionsOnCommit;
  end;

implementation

procedure TUowPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  // a to-many to a plain (non-relational) target: the lazy loader must
  // load it without relational metadata (see the plain-target test)
  HasMany('Notes', TUowPlainNote, 'uownotes', 'personid', 'id');
end;

procedure TUowOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // no relations of its own
end;

procedure TTestSessionUow.SetUp;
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
      'create table uowperson (id integer primary key autoincrement, ' +
      'name varchar(100), amount double)';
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
  FQueries := TStringList.Create;
  FQueryCount := 0;
end;

procedure TTestSessionUow.TearDown;
begin
  StopCounting;
  FQueries.Free;
  FPersonOpf := nil; // owned by the session, freed with it
  FreeAndNil(FSess);
  if FCon <> nil then
  begin
    FCon.Disconnect;
    FCon.Free;
    FCon := nil;
  end;
end;

function TTestSessionUow.PersonOpf: TPersonUowOpf;
begin
  // one OPF per entity class per session, created lazily
  if FPersonOpf = nil then
    FPersonOpf := TPersonUowOpf.Create(FSess);
  Result := FPersonOpf;
end;

procedure TTestSessionUow.CountQuery(const AType: TdLogType;
  const AMsg: string);
begin
  // TdGQuery.Open/Execute log every statement through the connection
  // logger right before it runs, so counting ltSQL records counts
  // queries without touching production code
  if AType = ltSQL then
    if (Pos('Trying Query.Open:', AMsg) > 0) or
      (Pos('Trying Query.Execute:', AMsg) > 0) then
    begin
      Inc(FQueryCount);
      FQueries.Add(AMsg);
    end;
end;

procedure TTestSessionUow.StartCounting;
begin
  FQueries.Clear;
  FQueryCount := 0;
  FCon.Logger.OnLogging := @CountQuery;
  FCon.Logger.Active := True;
end;

procedure TTestSessionUow.StopCounting;
begin
  if FCon <> nil then
  begin
    FCon.Logger.Active := False;
    FCon.Logger.OnLogging := nil;
  end;
end;

function TTestSessionUow.ExecutedCount: Integer;
begin
  Result := FQueryCount;
end;

function TTestSessionUow.SqlCount(const AVerb: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FQueries.Count - 1 do
    if Pos(AVerb, FQueries[I]) > 0 then
      Inc(Result);
end;

function TTestSessionUow.SqlIndex(const AVerb: string): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to FQueries.Count - 1 do
    if Pos(AVerb, FQueries[I]) > 0 then
      Exit(I);
end;

procedure TTestSessionUow.AssertPersonCount(AExpected: Integer;
  const AMsg: string);
var
  Opf: TPlainUowPersonOpf;
  Pers: TPlainUowPersonOpf.TEntities;
begin
  Opf := TPlainUowPersonOpf.Create(FCon, 'uowperson');
  try
    Pers := TPlainUowPersonOpf.TEntities.Create;
    try
      Opf.List(Pers);
      if AMsg <> '' then
        AssertEquals(AMsg, AExpected, Pers.Count)
      else
        AssertEquals(AExpected, Pers.Count);
    finally
      Pers.Free;
    end;
  finally
    Opf.Free;
  end;
end;

function TTestSessionUow.TrackedPersons: Integer;
var
  Map: IdOpfIdentityMap;
begin
  Map := FSess.IdentityMap;
  Result := Map.TrackedCount(TUowPerson);
end;

procedure TTestSessionUow.RaiseOnce(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 1 then
    raise EUowCallback.Create('the write event handler refuses');
end;

procedure TTestSessionUow.RemoveTrackedAndRaise;
begin
  PersonOpf.Remove(FindTracked('Waldir'));
  // the eviction happened inside the scope (an assertion failing here
  // is not the scope's EUowCallback: the test reports an error)
  AssertEquals('the delete evicted the row inside the scope', 0,
    TrackedPersons);
  raise EUowCallback.Create('abort the scope');
end;

procedure TTestSessionUow.RemoveFirstTracked;
begin
  PersonOpf.Remove(FindTracked('Waldir'));
end;

function TTestSessionUow.FindTracked(const AName: string): TUowPerson;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Pred(FTracked.Count) do
    if FTracked[I].Name = AName then
      Exit(FTracked[I]);
end;

procedure TTestSessionUow.TestDeferredAddWritesNothingUntilFlush;
begin
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  AssertEquals('the work is queued', 1, FSess.PendingCount);
  AssertEquals('no SQL ran yet', 0, ExecutedCount);
  AssertPersonCount(0, 'the row is not in the database');
end;

procedure TTestSessionUow.TestFlushInsertWritesRowAndSetsPk;
begin
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  StartCounting;
  FSess.Flush;
  AssertEquals('one INSERT executed', 1, SqlCount('INSERT'));
  // the generated key lands in the queued instance
  AssertTrue('the DB key lands in the queued entity', PersonOpf.Entity.Id > 0);
  AssertEquals('the inserted row is tracked in the identity map', 1,
    TrackedPersons);
  AssertPersonCount(1, 'the row is in the database');
end;

procedure TTestSessionUow.TestTrackedUnchangedNoUpdate;
var
  L: TPersonUowOpf.TEntities;
begin
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Deferred := True;
  L := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    FSess.Track(L[0]);
    StartCounting;
    FSess.Flush;
    AssertEquals('an unchanged tracked entity writes nothing', 0,
      SqlCount('UPDATE'));
    AssertEquals('no statement at all', 0, ExecutedCount);
  finally
    L.Free;
  end;
end;

procedure TTestSessionUow.TestTrackedDirtyExactlyOneUpdate;
var
  L, R: TPersonUowOpf.TEntities;
  Opf: TPlainUowPersonOpf;
begin
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Deferred := True;
  L := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    // register first, then edit: the registration takes the snapshot
    FSess.Track(L[0]);
    L[0].Name := 'Changed';
    StartCounting;
    FSess.Flush;
    AssertEquals('the dirty entity is one UPDATE', 1, SqlCount('UPDATE'));
    StopCounting;
    AssertPersonCount(1, 'the change reached the database');
    Opf := TPlainUowPersonOpf.Create(FCon, 'uowperson');
    R := TPlainUowPersonOpf.TEntities.Create;
    try
      AssertTrue(Opf.List(R));
      AssertEquals('a plain reload sees the new name', 'Changed',
        R[0].Name);
    finally
      R.Free;
      Opf.Free;
    end;
    StartCounting;
    FSess.Flush;
    AssertEquals('the second flush writes nothing more', 0,
      SqlCount('UPDATE'));
  finally
    L.Free;
  end;
end;

procedure TTestSessionUow.TestSessionUpdateOneShot;
var
  L: TPersonUowOpf.TEntities;
begin
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Deferred := True;
  L := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    FSess.Update(L[0]);
    L[0].Name := 'ViaUpdate';
    StartCounting;
    FSess.Flush;
    AssertEquals('the registered update is one UPDATE', 1,
      SqlCount('UPDATE'));
  finally
    L.Free;
  end;
end;

procedure TTestSessionUow.TestUpdateAfterInsertStaysInsert;
begin
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  // an update of a row this session has not inserted yet stays an
  // insert: the flush would run the UPDATE against a missing row
  FSess.Update(PersonOpf.Entity);
  PersonOpf.Entity.Amount := 42;
  StartCounting;
  FSess.Flush;
  AssertEquals('the insert stays the only write', 1, SqlCount('INSERT'));
  AssertEquals('no UPDATE against the missing row', 0, SqlCount('UPDATE'));
  AssertEquals('one entry per entity', 1, FSess.PendingCount);
  AssertPersonCount(1, 'the row is in the database with its values');
end;

procedure TTestSessionUow.TestDeleteFromQueue;
var
  L: TPersonUowOpf.TEntities;
begin
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Deferred := True;
  L := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    FSess.Delete(L[0]);
    AssertEquals('the delete is queued', 1, FSess.PendingCount);
    StartCounting;
    FSess.Flush;
    AssertEquals('one DELETE executed', 1, SqlCount('DELETE'));
    AssertPersonCount(0, 'the row is gone');
    AssertEquals('the executed entry left the queue', 0, FSess.PendingCount);
  finally
    L.Free;
  end;
end;

procedure TTestSessionUow.TestInsertBeforeDeleteOrder;
var
  L: TPersonUowOpf.TEntities;
begin
  PersonOpf.Entity.Name := 'Old';
  PersonOpf.Add;
  FSess.Deferred := True;
  L := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    FSess.Delete(L[0]);
    PersonOpf.Entity.Name := 'New';
    PersonOpf.Add;
    StartCounting;
    FSess.Flush;
    // the phases run inserts before deletes, whatever the queue order
    AssertTrue('the insert ran', SqlIndex('INSERT') >= 0);
    AssertTrue('the delete ran', SqlIndex('DELETE') >= 0);
    AssertTrue('the INSERT ran before the DELETE',
      SqlIndex('INSERT') < SqlIndex('DELETE'));
  finally
    L.Free;
  end;
end;

procedure TTestSessionUow.TestApplyFlushesAndCommits;
begin
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  StartCounting;
  FSess.Apply;
  AssertEquals('Apply flushed the queue', 1, SqlCount('INSERT'));
  AssertFalse('Apply committed', FSess.InTransaction);
  AssertPersonCount(1, 'the committed row is in the database');
end;

procedure TTestSessionUow.TestRollbackClearsQueueWithoutWriting;
begin
  FSess.StartTransaction;
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  AssertEquals('the work is queued', 1, FSess.PendingCount);
  StartCounting;
  FSess.Rollback;
  AssertEquals('the rollback cleared the queue', 0, FSess.PendingCount);
  AssertEquals('nothing was written', 0, ExecutedCount);
  AssertPersonCount(0, 'nothing reached the database');
end;

procedure TTestSessionUow.TestRepeatedTrackNoDuplicate;
var
  L: TPersonUowOpf.TEntities;
begin
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Deferred := True;
  L := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    FSess.Track(L[0]);
    FSess.Track(L[0]);
    AssertEquals('one entry per entity', 1, FSess.PendingCount);
    L[0].Name := 'Twice';
    StartCounting;
    FSess.Flush;
    AssertEquals('one UPDATE despite the repeated track', 1,
      SqlCount('UPDATE'));
  finally
    L.Free;
  end;
end;

procedure TTestSessionUow.TestCompatFlushKeepsImplicitTransaction;
begin
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  AssertFalse(FSess.InTransaction);
  FSess.Flush;
  AssertTrue('the implicit transaction carries the flush',
    FSess.InTransaction);
end;

procedure TTestSessionUow.TestStrictFlushRequiresExplicitTransaction;
begin
  FCon.StrictTransactions := True;
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  try
    FSess.Flush;
    Fail('strict mode must refuse the flush without a transaction');
  except
    on E: EdQuery do
      AssertTrue(Pos('explicit transaction', E.Message) > 0);
  end;
  AssertEquals('the queue survives the refused flush', 1,
    FSess.PendingCount);
  FSess.StartTransaction;
  StartCounting;
  FSess.Flush;
  AssertEquals('the flush succeeds inside the transaction', 1,
    SqlCount('INSERT'));
  FSess.Commit;
  AssertPersonCount(1, 'the committed row is in the database');
end;

procedure TTestSessionUow.TestRegisterWithoutOpfRaisesBeforeQueueing;
var
  E: TUowPerson;
begin
  // an entity of a class with no cached session OPF has no write
  // executor: the registration refuses before anything is queued
  E := TUowPerson.Create;
  try
    try
      FSess.Insert(E);
      Fail('the registration must refuse a class without a session OPF');
    except
      on EdOpf do
        AssertTrue('nothing was queued', FSess.PendingCount = 0);
    end;
    // after the OPF exists the same registration goes through
    PersonOpf;
    FSess.Insert(E);
    AssertEquals('the work is queued', 1, FSess.PendingCount);
    StartCounting;
    FSess.Flush;
    AssertEquals('the flush inserted the entity', 1, SqlCount('INSERT'));
    AssertTrue('the DB key landed in the queued instance', E.Id > 0);
  finally
    // the caller's object: the map owns its stub twin, not this one
    E.Free;
  end;
end;

procedure TTestSessionUow.TestImmediateDefaultUntouched;
begin
  // without Deferred the session OPF writes right away, as before
  PersonOpf.Entity.Name := 'Waldir';
  StartCounting;
  PersonOpf.Add;
  AssertEquals('the immediate Add wrote the row at once', 1,
    SqlCount('INSERT'));
  AssertEquals('the immediate Add queues nothing', 0, FSess.PendingCount);
  AssertPersonCount(1);
end;

procedure TTestSessionUow.TestFreeingOpfDropsItsQueuedWork;
var
  Q: TdSQLdbQuery;
  OrderOpf: TOrderUowOpf;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  // queue one write through the person OPF and one through the order OPF
  PersonOpf.Entity.Name := 'Doomed';
  PersonOpf.Add;
  OrderOpf := TOrderUowOpf.Create(FSess);
  OrderOpf.Entity.PersonId := 1;
  OrderOpf.Entity.Amount := 10;
  OrderOpf.Add;
  AssertEquals('both writes are queued', 2, FSess.PendingCount);
  // a session OPF freed early takes its queued work with it: the entries
  // call the OPF's own write methods and must not outlive it
  FPersonOpf.Free;
  FPersonOpf := nil;
  AssertEquals('the dying OPF dropped its queued entry', 1,
    FSess.PendingCount);
  StartCounting;
  FSess.Flush;
  AssertEquals('the surviving OPF wrote once', 1, SqlCount('INSERT'));
  AssertTrue('the survivor is the order INSERT',
    Pos('uoworder', FQueries[SqlIndex('INSERT')]) > 0);
  AssertPersonCount(0, 'the person row never reached the database');
end;

procedure TTestSessionUow.TestTrackKeepsQueuedInsert;
var
  E: TUowPerson;
begin
  // tracking an entity that already has a queued insert keeps the
  // insert: the flush runs the INSERT, not the tracker's UPDATE
  FSess.Deferred := True;
  E := TUowPerson.Create;
  try
    E.Name := 'Waldir';
    PersonOpf; // the class must have its session OPF by registration time
    FSess.Insert(E);
    FSess.Track(E);
    StartCounting;
    FSess.Flush;
    AssertEquals('the queued insert ran', 1, SqlCount('INSERT'));
    AssertEquals('no UPDATE ran for the inserted entity', 0,
      SqlCount('UPDATE'));
    AssertTrue('the DB key landed in the queued instance', E.Id > 0);
    AssertPersonCount(1, 'the row is in the database');
  finally
    // the caller's object: the map owns its stub twin, not this one
    E.Free;
  end;
end;

procedure TTestSessionUow.TestTrackKeepsQueuedDelete;
var
  L: TPersonUowOpf.TEntities;
begin
  // tracking an entity that already has a queued delete keeps the
  // delete: the flush runs the DELETE, not the tracker's UPDATE
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Deferred := True;
  L := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    FSess.Delete(L[0]);
    FSess.Track(L[0]);
    StartCounting;
    FSess.Flush;
    AssertEquals('the queued delete ran', 1, SqlCount('DELETE'));
    AssertEquals('no UPDATE ran for the deleted entity', 0,
      SqlCount('UPDATE'));
    AssertPersonCount(0, 'the row is gone');
  finally
    L.Free;
  end;
end;

procedure TTestSessionUow.TestSearchWithoutKeysSkipsIdentitySync;
var
  E: TUowPerson;
  L: TPersonUowOpf.TEntities;
begin
  // a raw SQL that projects no primary keys fills the caller entity but
  // must not sync the identity map: the entity keeps its stale key, and
  // syncing by it would refill the tracked instance of a different row
  // with these values
  PersonOpf.Entity.Name := 'First';
  PersonOpf.Add;
  PersonOpf.Entity.Name := 'Second';
  PersonOpf.Add;
  E := TUowPerson.Create;
  try
    E.Id := 1;
    AssertTrue('row 1 loaded', PersonOpf.Get(E));
    L := TPersonUowOpf.TEntities.Create;
    try
      AssertTrue('the tracked instance is listed', PersonOpf.List(L));
      AssertEquals('First', L[0].Name);
      AssertTrue('the search filled the caller entity',
        PersonOpf.Search(E, L, nil,
          'select name, amount from uowperson where id = 2'));
      AssertEquals('Second', E.Name);
      // the tracked instance of row 1 kept its own values
      AssertEquals('the tracked instance kept its values', 'First',
        L[0].Name);
    finally
      L.Free;
    end;
  finally
    E.Free;
  end;
end;

procedure TTestSessionUow.TestRollbackRestoresEvictedRow;
var
  L: TPersonUowOpf.TEntities;
  E: TUowPerson;
begin
  // a rolled-back delete brings its row back: the evicted lookup entry
  // must come back with it, or a reload would create a second live
  // instance for the restored row
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Commit; // the insert stands on its own (the rollback must not undo it)
  FSess.StartTransaction;
  L := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    PersonOpf.Remove(L[0]); // the immediate delete evicts the row
    AssertEquals('the delete evicted the row', 0, TrackedPersons);
    FSess.Rollback;
    AssertEquals('the rollback restored the entry', 1, TrackedPersons);
    // the restored instance resolves the reloaded row (no second instance)
    E := TUowPerson.Create;
    try
      E.Id := 1;
      AssertTrue('the restored row loads', PersonOpf.Get(E));
      AssertEquals('Waldir', E.Name);
      AssertEquals('still one instance per row', 1, TrackedPersons);
    finally
      E.Free;
    end;
  finally
    L.Free;
  end;
end;

procedure TTestSessionUow.TestFlushKeepsEnqueueOrder;
var
  Q: TdSQLdbQuery;
  E: TUowPerson;
  OrderOpf: TOrderUowOpf;
  I, SecondIns: Integer;
begin
  // the flush runs each phase in enqueue order: a parent queued before
  // its child inserts first (with the foreign key enforced, the child
  // insert only passes after the parent row exists)
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer references uowperson(id), amount double)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'pragma foreign_keys = on';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  PersonOpf;
  E := TUowPerson.Create;
  try
    E.Name := 'Parent';
    FSess.Insert(E); // queued first: the parent of the order below
    OrderOpf := TOrderUowOpf.Create(FSess);
    OrderOpf.Entity.PersonId := 1; // the parent's key at flush time
    OrderOpf.Entity.Amount := 5;
    OrderOpf.Add;
    StartCounting;
    FSess.Flush;
    AssertEquals('both inserts ran', 2, SqlCount('INSERT'));
    SecondIns := -1;
    for I := SqlIndex('INSERT') + 1 to FQueries.Count - 1 do
      if Pos('INSERT', FQueries[I]) > 0 then
      begin
        SecondIns := I;
        Break;
      end;
    AssertTrue('the parent insert ran first',
      Pos('uowperson', FQueries[SqlIndex('INSERT')]) > 0);
    AssertTrue('the child insert ran second',
      Pos('uoworder', FQueries[SecondIns]) > 0);
    AssertTrue('the parent key landed in the entity', E.Id > 0);
  finally
    E.Free;
  end;
end;

procedure TTestSessionUow.TestDirtyUpdateExcludesPrimaryKeys;
var
  L: TPersonUowOpf.TEntities;
  U, SetPart: string;
begin
  // the dirty update writes changes only: the key columns stay out of
  // the SET clause (generated or immutable identity columns refuse the
  // ordinary dirty update on strict databases)
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Deferred := True;
  L := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    FSess.Track(L[0]);
    L[0].Name := 'Changed';
    StartCounting;
    FSess.Flush;
    AssertEquals('one dirty update', 1, SqlCount('UPDATE'));
    U := UpperCase(FQueries[SqlIndex('UPDATE')]);
    SetPart := Copy(U, Pos(' SET ', U) + 5,
      Pos(' WHERE', U) - Pos(' SET ', U) - 5);
    AssertTrue('no key column in the SET clause', Pos('ID', SetPart) = 0);
  finally
    L.Free;
  end;
end;

procedure TTestSessionUow.TestPlainRelationTargetLoadsLazily;
var
  Q: TdSQLdbQuery;
  RelOpf: TUowPersonRelOpf;
  P: TUowPerson;
  Notes: TObjectList;
begin
  // a to-many relation to a plain (non-relational) target loads through
  // a session OPF: the lazy loader leaves plain children unidentified
  // instead of demanding relational metadata from them
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uownotes (id integer primary key autoincrement, ' +
      'personid integer, note varchar(100))';
    Q.Execute;
    Q.SQL.Text := 'insert into uownotes (personid, note) values (1, ''a'')';
    Q.Execute;
    Q.SQL.Text := 'insert into uownotes (personid, note) values (1, ''b'')';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  RelOpf := TUowPersonRelOpf.Create(FSess);
  P := TUowPerson.Create;
  try
    P.Id := 1;
    RelOpf.LoadRelationForEntity(P, 'Notes');
    Notes := TObjectList(P.GetRelationValue('Notes'));
    AssertNotNull('the notes list', Notes);
    AssertEquals('both plain children loaded', 2, Notes.Count);
    AssertEquals('a', TUowPlainNote(Notes[0]).Note);
    AssertEquals('b', TUowPlainNote(Notes[1]).Note);
  finally
    P.Free;
  end;
end;

procedure TTestSessionUow.TestNilEntityRegistrationRaisesEdOpf;
var
  Raised: Boolean;

  procedure ExpectEdOpf(const AWhat: string);
  begin
    Raised := False;
    try
      if AWhat = 'Track' then
        FSess.Track(nil)
      else if AWhat = 'Insert' then
        FSess.Insert(nil)
      else if AWhat = 'Update' then
        FSess.Update(nil)
      else
        FSess.Delete(nil);
    except
      on EdOpf do
        Raised := True;
    end;
    AssertTrue(AWhat + ' refused a nil entity with EdOpf', Raised);
  end;

begin
  // a nil entity is an EdOpf from the registration, not an access
  // violation from reading the class of nothing (the OPF must exist,
  // so the nil check is what the registration reaches first)
  PersonOpf;
  ExpectEdOpf('Track');
  ExpectEdOpf('Insert');
  ExpectEdOpf('Update');
  ExpectEdOpf('Delete');
end;

procedure TTestSessionUow.TestCallbackErrorAfterInsertDoesNotReplay;
var
  Raised: Boolean;
begin
  // codex review round 6: OnUpdated raises on the first insert, AFTER
  // its statement ran. The error surfaces from Flush, but the queued
  // insert counts as done - a retry must not insert the row a second
  // time (with a generated key that would be a second row)
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.OnUpdated := @RaiseOnce;
  FCallbackCalls := 0;
  PersonOpf.Add;
  StartCounting;
  Raised := False;
  try
    FSess.Flush;
  except
    on E: EUowCallback do
      Raised := True;
  end;
  AssertTrue('the callback error surfaced from Flush', Raised);
  AssertEquals('one INSERT ran', 1, SqlCount('INSERT'));
  AssertTrue('the DB key landed in the entity', PersonOpf.Entity.Id > 0);
  AssertEquals('the insert became a membership', 1, FSess.PendingCount);
  AssertEquals('the inserted row is tracked', 1, TrackedPersons);
  // the retry: nothing is left to write
  FSess.Flush;
  AssertEquals('the retry ran no second INSERT', 1, SqlCount('INSERT'));
  AssertPersonCount(1, 'exactly one row is in the database');
end;

procedure TTestSessionUow.TestCallbackErrorAfterUpdateDoesNotReplay;
var
  L: TPersonUowOpf.TEntities;
  Raised: Boolean;
begin
  // deferred: the same rule for the dirty update - OnUpdated raising
  // after the UPDATE leaves nothing to write for the retry
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Deferred := True;
  L := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    FSess.Track(L[0]);
    L[0].Name := 'Changed';
    PersonOpf.OnUpdated := @RaiseOnce;
    FCallbackCalls := 0;
    StartCounting;
    Raised := False;
    try
      FSess.Flush;
    except
      on E: EUowCallback do
        Raised := True;
    end;
    AssertTrue('the callback error surfaced from Flush', Raised);
    AssertEquals('one UPDATE ran', 1, SqlCount('UPDATE'));
    AssertEquals('the update became a membership', 1, FSess.PendingCount);
    FSess.Flush;
    AssertEquals('the retry ran no second UPDATE', 1, SqlCount('UPDATE'));
  finally
    L.Free;
  end;
end;

procedure TTestSessionUow.TestCallbackErrorAfterDeleteDoesNotReplay;
var
  L: TPersonUowOpf.TEntities;
  Raised: Boolean;
begin
  // deferred: and for the delete - the row is gone when OnUpdated
  // raises, the entry leaves the queue and the map entry goes
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Deferred := True;
  L := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    FSess.Delete(L[0]);
    PersonOpf.OnUpdated := @RaiseOnce;
    FCallbackCalls := 0;
    StartCounting;
    Raised := False;
    try
      FSess.Flush;
    except
      on E: EUowCallback do
        Raised := True;
    end;
    AssertTrue('the callback error surfaced from Flush', Raised);
    AssertEquals('one DELETE ran', 1, SqlCount('DELETE'));
    AssertEquals('the delete left the queue', 0, FSess.PendingCount);
    AssertEquals('the deleted row is evicted', 0, TrackedPersons);
    FSess.Flush;
    AssertEquals('the retry ran no second DELETE', 1, SqlCount('DELETE'));
    AssertPersonCount(0, 'the row is gone');
  finally
    L.Free;
  end;
end;

procedure TTestSessionUow.TestCallbackErrorBeforeInsertKeepsItQueued;
var
  Raised: Boolean;
begin
  // OnUpdating raises BEFORE the statement: nothing was written, so the
  // insert stays queued and the retry runs it
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.OnUpdating := @RaiseOnce;
  FCallbackCalls := 0;
  PersonOpf.Add;
  StartCounting;
  Raised := False;
  try
    FSess.Flush;
  except
    on E: EUowCallback do
      Raised := True;
  end;
  AssertTrue('the callback error surfaced from Flush', Raised);
  AssertEquals('nothing was written', 0, ExecutedCount);
  AssertEquals('the insert stays queued', 1, FSess.PendingCount);
  FSess.Flush;
  AssertEquals('the retry ran the insert', 1, SqlCount('INSERT'));
  AssertPersonCount(1, 'the row is in the database');
end;

procedure TTestSessionUow.TestRunInTransactionRestoresEvictedRow;
begin
  // codex review round 7: a delete inside RunInTransaction whose body
  // fails rolls back with its transaction - the evicted lookup entry
  // must come back with the row, like after the session's Rollback
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Commit;
  FTracked := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(FTracked));
    AssertEquals('the row is tracked', 1, TrackedPersons);
    try
      FSess.RunInTransaction(@RemoveTrackedAndRaise);
      Fail('the scope must re-raise the body''s error');
    except
      on E: EUowCallback do
        ; // the scope rolled back and re-raised: checked below
    end;
    AssertEquals('the rollback restored the entry', 1, TrackedPersons);
    AssertPersonCount(1, 'the row is back');
  finally
    FreeAndNil(FTracked);
  end;
end;

procedure TTestSessionUow.TestRunInTransactionRetiresEvictionsOnCommit;
var
  L: TPersonUowOpf.TEntities;
begin
  // a scope with a transaction of its own commits it - its evictions
  // are final, a later rollback restores only its own delete
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  PersonOpf.Entity.Name := 'Renat';
  PersonOpf.Add;
  FSess.Commit;
  FTracked := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(FTracked));
    AssertEquals('both rows are tracked', 2, TrackedPersons);
    // close the SELECT's transaction: the scope runs one of its own
    FSess.Commit;
    AssertFalse(FSess.InTransaction);
    FSess.RunInTransaction(@RemoveFirstTracked);
    AssertFalse('the scope committed its transaction', FSess.InTransaction);
    AssertEquals('the deleted row is not tracked anymore', 1,
      TrackedPersons);
    AssertPersonCount(1, 'one row is left');
    FSess.StartTransaction;
    PersonOpf.Remove(FindTracked('Renat'));
    AssertEquals(0, TrackedPersons);
    FSess.Rollback;
    AssertEquals('the rolled-back delete is restored', 1, TrackedPersons);
    L := TPersonUowOpf.TEntities.Create;
    try
      AssertTrue(PersonOpf.List(L));
      AssertEquals('one row loads', 1, L.Count);
      AssertTrue('the restored row resolves to its original instance',
        L[0] = FindTracked('Renat'));
    finally
      L.Free;
    end;
  finally
    FreeAndNil(FTracked);
  end;
end;

initialization
  RegisterTest(TTestSessionUow);
end.
