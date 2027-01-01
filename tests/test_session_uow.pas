unit test_session_uow;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpf, dSQLdbBroker, dOpfSession, dOpfRelations,
  dSqlBuilder, dNullable, sqlite3conn, sqldb, Classes, SysUtils, Contnrs;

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
  // a standalone (session-less) order OPF for the assertions
  TPlainUowOrderOpf = specialize TdGSQLdbEntityOpf<TUowOrder>;
  // the relational session OPF: the lazy relation loader for the person
  TUowPersonRelOpf = specialize TdGSQLdbRelationalSessionOpf<TUowPerson>;
  // the relational session OPF of the order (the deferred BelongsTo test)
  TUowOrderRelOpf = specialize TdGSQLdbRelationalSessionOpf<TUowOrder>;

  { TUowTag - the BelongsToMany target of the deferred link-sync test }
  TUowTag = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TUowLine - the HasMany child of the tracked-child ordering test: the
    child the test tracks BEFORE its owner's save queues the owner }
  TUowLine = class(TdRelationalEntity)
  private
    FId: Int64;
    FInvoiceId: Int64;
    FQty: Int64;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property InvoiceId: Int64 read FInvoiceId write FInvoiceId;
    property Qty: Int64 read FQty write FQty;
  end;

  TLineUowOpf = specialize TdGSQLdbSessionOpf<TUowLine>;

  { TUowInvoice - the owner of the tracked-child ordering test: it
    carries both shapes the test needs, a BelongsTo target (an existing
    person) and the HasMany lines (one tracked before the save). Its own
    fixture, not the order's: the person cascade recurses into every
    relation of the rows it deletes, and an extra relation on the order
    would send the cascade tests after a table they never create }
  TUowInvoice = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
    FTotal: Double;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: Int64 read FPersonId write FPersonId;
    property Total: Double read FTotal write FTotal;
  end;

  TInvoiceUowOpf = specialize TdGSQLdbRelationalSessionOpf<TUowInvoice>;

  { TUowStaff - the shared target class of the two-tables refusal test:
    the shop's two relations name it through DIFFERENT tables }
  TUowStaff = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TUowShop - the owner of the two-tables refusal test: Manager and
    Cleaner are two declarations of the same target class, one per
    table - the shape whose columns can coincide and hide a write that
    went into the wrong one }
  TUowShop = class(TdRelationalEntity)
  private
    FId: Int64;
    FTitle: string;
    FManagerId: Int64;
    FCleanerId: Int64;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Title: string read FTitle write FTitle;
    property ManagerId: Int64 read FManagerId write FManagerId;
    property CleanerId: Int64 read FCleanerId write FCleanerId;
  end;

  TShopUowOpf = specialize TdGSQLdbRelationalSessionOpf<TUowShop>;

  { TUowBareOrder - the HasMany target WITHOUT the foreign-key property:
    the bare person's declaration names personid, the class publishes no
    such property - the shape whose save used to write the child row
    without its owner key }
  TUowBareOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FAmount: Double;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Amount: Double read FAmount write FAmount;
  end;

  { TUowBarePerson - the owner of the deferred missing-key refusal test }
  TUowBarePerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  TBarePersonUowOpf = specialize TdGSQLdbRelationalSessionOpf<TUowBarePerson>;

  { TUowNullableOrder - the BelongsTo owner whose reference property is a
    nullable wrapper: the saved target's key lands in the wrapper's
    Value, and a rollback takes it back out of the wrapper }
  TUowNullableOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: TdNullableInt;
    FAmount: Double;
    function GetPersonId: TdNullableInt;
    procedure SetPersonId(AValue: TdNullableInt);
  public
    destructor Destroy; override;
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: TdNullableInt read GetPersonId write SetPersonId;
    property Amount: Double read FAmount write FAmount;
  end;

  TNullableOrderUowOpf = specialize TdGSQLdbRelationalSessionOpf<TUowNullableOrder>;

  { TUowReadOnlyOrder - the BelongsTo owner whose reference property
    publishes no setter: the deferred save refuses before it queues }
  TUowReadOnlyOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
    FAmount: Double;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: Int64 read FPersonId;
    property Amount: Double read FAmount write FAmount;
  end;

  TReadOnlyOrderUowOpf = specialize TdGSQLdbRelationalSessionOpf<TUowReadOnlyOrder>;

  { TUowNullWrapOrder - the BelongsTo owner whose nullable reference
    holds no wrapper object: the deferred save refuses before it queues }
  TUowNullWrapOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: TdNullableInt;
    FAmount: Double;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: TdNullableInt read FPersonId write FPersonId;
    property Amount: Double read FAmount write FAmount;
  end;

  TNullWrapOrderUowOpf = specialize TdGSQLdbRelationalSessionOpf<TUowNullWrapOrder>;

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
    FCallbackCalls: Integer; // calls of the "once" handlers so far
    FPendingEntity: TObject; // the queued insert DeletePendingOnce deletes
    FFreeOpf: TObject; // the session OPF FreeOrderOpfOnce frees
    // the invoice OPF the failing scope of the executed-insert hand-over
    // test frees between its flush and its rollback
    FScopeInvoiceOpf: TInvoiceUowOpf;
    // the nullable rollback test's witnesses: the probed owner and what
    // its wrapper and row held right after the flush inside the scope
    FProbeOrder: TUowNullableOrder;
    FProbeWrapperHasKey: Boolean;
    FProbeWrapperValue: Int64;
    FProbeRowPersonId: Int64;
    FTracked: TPersonUowOpf.TEntities; // the loaded rows of the scope tests
    // the rows FlushCommitDirectFlushAndRaise flushes on either side
    // of its direct commit
    FScopeFirst, FScopeSecond: TUowPerson;
    // the entities TrackNewAndRemoveOldOnce acts on: the fresh person it
    // tracks (an entry of the next Flush) and the tracked one whose
    // delete queues behind that fresh entry
    FEventNew, FEventOld: TUowPerson;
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
    // How many order rows the database holds
    procedure AssertOrderCount(AExpected: Integer; const AMsg: string = '');
    // How many person rows the session's identity map tracks
    function TrackedPersons: Integer;
    // The row AId as the database holds it, through a session-less OPF
    procedure LoadPersonFromDb(AId: Int64; out AName: string;
      out AAmount: Double);
    // The first column of ASql's first row as an integer (the row-count
    // and pair assertions of the relation tests)
    function DbScalar(const ASql: string): Int64;
    // The OnUpdating/OnUpdated handlers of the callback tests - each
    // acts on its FIRST call only, so the statements it causes get
    // through: RaiseOnce raises EUowCallback; the others touch the
    // queue or the entity the way a real handler might
    procedure RaiseOnce(Sender: TObject);
    // queues a delete of the entity the event was fired for
    procedure DeleteSenderOnce(Sender: TObject);
    // queues a delete of FPendingEntity, a queued insert that did not
    // run yet
    procedure DeletePendingOnce(Sender: TObject);
    // frees FFreeOpf, a session OPF with a queued entry of its own
    procedure FreeOrderOpfOnce(Sender: TObject);
    // on its SECOND call (the OnUpdated of the second queued delete)
    // queues a delete of the tracked 'First' row again - its delete
    // has already run by then
    procedure ReDeleteFirstOnSecondCall(Sender: TObject);
    // on its first call tracks FEventNew (an entry of the next Flush)
    // and deletes FEventOld - whose delete queues BEHIND the fresh
    // entry, and the running Flush must still reach it
    procedure TrackNewAndRemoveOldOnce(Sender: TObject);
    // renames the entity the event was fired for
    procedure TouchSenderOnce(Sender: TObject);
    // changes the amount of the entity the event was fired for
    procedure AmountSenderOnce(Sender: TObject);
    // rolls the session back
    procedure RollbackOnce(Sender: TObject);
    // flushes the session again, from inside the flush that fired it
    procedure FlushOnce(Sender: TObject);
    // The RunInTransaction bodies of the eviction tests and their
    // lookup in FTracked
    procedure RemoveTrackedAndRaise;
    procedure RemoveFirstTracked;
    function FindTracked(const AName: string): TUowPerson;
    // The RunInTransaction bodies of the rollback tests of the queue:
    // what the scope does before it ends
    procedure JustFlush;
    procedure FlushAndRaise;
    // the nullable rollback test's scope body: flushes, records what the
    // flush put into the probed owner's wrapper and into its row (the
    // witness the rollback assertions compare against), then aborts
    procedure FlushProbeAndRaise;
    // flushes, frees the invoice OPF of the hand-over test, then fails:
    // the OPF dies inside the transaction its flush wrote into
    procedure FlushFreeInvoiceOpfAndRaise;
    // flushes the queued insert of FScopeFirst, commits through the
    // connection directly, queues and flushes the insert of
    // FScopeSecond, then fails
    procedure FlushCommitDirectFlushAndRaise;
    procedure RaiseOnly;
    // flushes, then queues a delete of the OPF's entity, then fails
    procedure FlushDeleteEntityAndRaise;
    // flushes, then registers an update of the tracked 'Waldir' row,
    // then fails
    procedure FlushUpdateWaldirAndRaise;
    // flushes, edits the OPF's entity, flushes again, then fails
    procedure FlushEditAndFlushAndRaise;
    // Runs a scope that must fail with EUowCallback (it rolled back and
    // re-raised); anything else gets out
    procedure RunFailingScope(AProc: TdTransactionProc);
    // the OnUpdated handler that starts a transaction scope on its first
    // call, from inside the flush that fired it
    procedure ScopeOnce(Sender: TObject);
    // the OnUpdating/OnUpdated handler that raises EUowCallback on its
    // SECOND call only: the first statement gets through, the second
    // fails before it runs
    procedure RaiseOnSecondCall(Sender: TObject);
    // the OnUpdated handler that commits through the connection
    // directly on its first call
    procedure CommitOnce(Sender: TObject);
    // flushes the queued insert of FScopeFirst, commits through the
    // connection directly, then fails
    procedure FlushCommitDirectAndRaise;
    // inserts at once, applies through the session - which ends the
    // transaction of the scope - then fails
    procedure ApplyAndRaise;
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
    procedure TestCallbackDeleteDuringInsertRunsDelete;
    procedure TestCallbackDeleteDuringInsertFromOnUpdating;
    procedure TestCallbackDeleteOfPendingInsertDropsIt;
    procedure TestCallbackFreeingAnotherOpfKeepsWalk;
    procedure TestReDeleteOfExecutedDeleteIsIgnored;
    procedure TestRollbackInsideWriteEventIsRefused;
    procedure TestFlushInsideWriteEventIsRefused;
    procedure TestCallbackChangeAfterUpdateWaitsForNextFlush;
    procedure TestCallbackChangeAfterInsertIsWrittenBySameFlush;
    procedure TestEditAfterFlushedInsertUpdates;
    procedure TestRunInTransactionRestoresEvictedRow;
    procedure TestRunInTransactionRetiresEvictionsOnCommit;
    procedure TestRunInTransactionAfterReadCommits;
    procedure TestJoinedScopeLeavesEvictionToOwner;
    procedure TestSaveWithRelationsFollowsDeferred;
    procedure TestSaveWithRelationsUpdateFollowsDeferred;
    procedure TestSaveWithRelationsImmediateByDefault;
    procedure TestSaveDeferredInsert;
    procedure TestSaveDeferredUpdate;
    procedure TestFreeingRelationalOpfDropsItsQueuedWork;
    procedure TestDeferredSaveWithRelationsWritesChildrenAtFlush;
    procedure TestDeferredBelongsToChildKeyReachesOwnerAtFlush;
    procedure TestDeferredLinkSyncRunsAfterChildInserts;
    procedure TestDeferredCascadeQueuesChildrenThenOwner;
    procedure TestDeferredCascadeRegisteredOwnerDeletesChildrenFirst;
    procedure TestDeferredSaveWritesUnchangedChildForeignKey;
    procedure TestDeferredBelongsToExistingTargetReachesTrackedOwner;
    procedure TestDeferredBelongsToTargetBeforeQueuedInsert;
    procedure TestScopeRollbackRequeuesCascadeInDeleteOrder;
    procedure TestSharedBelongsToTargetReachesBothOwners;
    procedure TestSaveFlushThenCascadeKeepsDeleteOrder;
    procedure TestFlushedPairsDieWithTheirFlush;
    procedure TestSharedTargetAcrossTwoOpfsServesBothOwners;
    procedure TestFreedEntryOwnerHandsSharedTargetOver;
    procedure TestFreedPairOwnerPurgesItsPairs;
    procedure TestFreedSharedValueOutlivesItsFirstOwner;
    procedure TestFreedOpfHandsExecutedInsertToSurvivor;
    procedure TestSharedChildThroughTwoTablesRefuses;
    procedure TestDeferredMissingChildKeyPropertyRefuses;
    procedure TestDeferredTypoLocalKeyRefuses;
    procedure TestDeferredReadOnlyReferenceRefuses;
    procedure TestDeferredNilWrapperReferenceRefuses;
    procedure TestDeferredNullableReferenceThenRollback;
    procedure TestTrackedChildKeepsTargetBeforeOwner;
    procedure TestEventQueuedDeleteBehindNewEntryRuns;
    procedure TestScopeRollbackRestoresFlushedInsert;
    procedure TestScopeRollbackRestoresFlushedRelationWrite;
    procedure TestScopeRollbackRestoresFlushedUpdate;
    procedure TestScopeRollbackRequeuesFlushedDelete;
    procedure TestScopeRollbackKeepsUnflushedWork;
    procedure TestScopeRollbackRestoresWritesBeforeFailedFlush;
    procedure TestJoinedScopeRollbackRestoresEarlierFlush;
    procedure TestScopeRollbackKeepsLaterDelete;
    procedure TestScopeRollbackDropsDeleteOfReregisteredEntity;
    procedure TestRunInTransactionInsideWriteEventIsRefused;
    procedure TestScopeRollbackLeavesDirectlyCommittedWork;
    procedure TestScopeRollbackLeavesWorkFlushedAfterDirectCommit;
    procedure TestJoinedScopeRollbackLeavesDirectlyCommittedWork;
    procedure TestFailingScopeRequeuesOnlyItsLastTransaction;
    procedure TestScopeRollbackLeavesWorkCommittedFromWriteEvent;
    procedure TestScopeRollbackLeavesWhatItsBodyCommitted;
    procedure TestScopeLeavesWhatItsBodyApplied;
    procedure TestScopeRollbackRestoresInsertBeforeItsUpdate;
    procedure TestFreeingOpfDropsItsExecutedWork;
    procedure TestSharedListElementOutlivesItsFirstList;
    procedure TestRollbackClearsPropagatedReference;
  end;

implementation

procedure TUowPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  // a to-many to a plain (non-relational) target: the lazy loader must
  // load it without relational metadata (see the plain-target test)
  HasMany('Notes', TUowPlainNote, 'uownotes', 'personid', 'id');
  // the relations the deferred SaveWithRelations tests write: relational
  // children that carry the owner key, and a BelongsToMany whose link
  // table is synced at Flush
  HasMany('Orders', TUowOrder, 'uoworder', 'personid', 'id');
  BelongsToMany('Tags', TUowTag, 'uowtags', 'uowpersontags', 'tagid', 'personid', 'id');
end;

procedure TUowOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // the deferred BelongsTo test saves an order whose Person value is a
  // brand-new person: the child row goes first and its generated key
  // reaches the order's personid
  BelongsTo('Person', TUowPerson, 'uowperson', 'id', 'personid');
end;

{ TUowLine - the HasMany child of the tracked-child ordering test }
procedure TUowLine.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the invoice names this relation from its side
end;

{ TUowInvoice - the owner of the tracked-child ordering test }
procedure TUowInvoice.ConfigureRelations(ARelations: TdRelationList);
begin
  // the pair the test orders: an existing BelongsTo target whose write
  // must run before the invoice's, and a HasMany child the test tracks
  // before the save queues the invoice
  BelongsTo('Person', TUowPerson, 'uowperson', 'id', 'personid');
  HasMany('Lines', TUowLine, 'uowline', 'invoiceid', 'id');
end;

{ TUowTag - the BelongsToMany target of the deferred link-sync test }
procedure TUowTag.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the person names this relation from its side
end;

{ TUowStaff - the shared target class of the two-tables refusal test }
procedure TUowStaff.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the shop names this class from its side
end;

{ TUowShop - its two relations share the target class through two tables }
procedure TUowShop.ConfigureRelations(ARelations: TdRelationList);
begin
  BelongsTo('Manager', TUowStaff, 'uowstaff', 'id', 'managerid');
  BelongsTo('Cleaner', TUowStaff, 'uowstaffer', 'id', 'cleanerid');
end;

{ TUowBareOrder - the HasMany target without the foreign-key property }
procedure TUowBareOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the bare person names this relation from its side
end;

{ TUowBarePerson - the owner of the deferred missing-key refusal test }
procedure TUowBarePerson.ConfigureRelations(ARelations: TdRelationList);
begin
  // the HasMany whose target publishes no personid property: the save
  // refuses before it queues anything
  HasMany('Orders', TUowBareOrder, 'uowbareorder', 'personid', 'id');
  // the HasMany whose local key names 'idx': the owner publishes no such
  // property, the read would come back empty and the children would go
  // out without their owner key - the deferred typo'd-source refusal
  HasMany('ExtraOrders', TUowBareOrder, 'uowbareorder', 'personid', 'idx');
end;

{ TUowNullableOrder }

procedure TUowNullableOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // the deferred BelongsTo test saves an order whose Person value is a
  // brand-new person: the target's generated key reaches the order's
  // nullable personid wrapper, and a rollback takes it back out
  BelongsTo('Person', TUowPerson, 'uowperson', 'id', 'personid');
end;

function TUowNullableOrder.GetPersonId: TdNullableInt;
begin
  // the lazy getter of the ownership contract: the entity creates its
  // wrapper on first access
  if FPersonId = nil then
    FPersonId := TdNullableInt.Create;
  Result := FPersonId;
end;

procedure TUowNullableOrder.SetPersonId(AValue: TdNullableInt);
begin
  if FPersonId = AValue then
    Exit; // assigning the current wrapper back must not free it
  FPersonId.Free;
  FPersonId := AValue;
end;

destructor TUowNullableOrder.Destroy;
begin
  FPersonId.Free; // the entity owns its wrapper
  inherited Destroy;
end;

{ TUowReadOnlyOrder }

procedure TUowReadOnlyOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // the reference property publishes no setter: the propagation writes
  // the saved target's key into it, so the deferred save refuses before
  // it queues anything
  BelongsTo('Person', TUowPerson, 'uowperson', 'id', 'personid');
end;

{ TUowNullWrapOrder }

procedure TUowNullWrapOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // the nullable reference whose instance holds no wrapper object: the
  // key has nowhere to land, the deferred save refuses before it queues
  BelongsTo('Person', TUowPerson, 'uowperson', 'id', 'personid');
end;

procedure TTestSessionUow.SetUp;
var
  Q: TdSQLdbQuery;
begin
  FCon := TdSQLdbConnector.Create(nil);
  FCon.Driver := 'sqlite3';
  FCon.Database := ':memory:';
  // opt out of the strict transaction default: these tests cover the
  // unit of work, not transactions
  FCon.StrictTransactions := False;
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

procedure TTestSessionUow.AssertOrderCount(AExpected: Integer;
  const AMsg: string);
var
  Opf: TPlainUowOrderOpf;
  Orders: TPlainUowOrderOpf.TEntities;
begin
  Opf := TPlainUowOrderOpf.Create(FCon, 'uoworder');
  try
    Orders := TPlainUowOrderOpf.TEntities.Create;
    try
      Opf.List(Orders);
      if AMsg <> '' then
        AssertEquals(AMsg, AExpected, Orders.Count)
      else
        AssertEquals(AExpected, Orders.Count);
    finally
      Orders.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSessionUow.RaiseOnce(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 1 then
    raise EUowCallback.Create('the write event handler refuses');
end;

procedure TTestSessionUow.DeleteSenderOnce(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 1 then
    FSess.Delete(Sender);
end;

procedure TTestSessionUow.DeletePendingOnce(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 1 then
    FSess.Delete(FPendingEntity);
end;

procedure TTestSessionUow.FreeOrderOpfOnce(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 1 then
    FFreeOpf.Free;
end;

procedure TTestSessionUow.ReDeleteFirstOnSecondCall(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 2 then
    FSess.Delete(FindTracked('First'));
end;

procedure TTestSessionUow.TrackNewAndRemoveOldOnce(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 1 then
  begin
    FSess.Track(FEventNew);
    FSess.Delete(FEventOld);
  end;
end;

procedure TTestSessionUow.TouchSenderOnce(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 1 then
    TUowPerson(Sender).Name := 'Touched';
end;

procedure TTestSessionUow.AmountSenderOnce(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 1 then
    TUowPerson(Sender).Amount := 42;
end;

procedure TTestSessionUow.RollbackOnce(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 1 then
    FSess.Rollback;
end;

procedure TTestSessionUow.FlushOnce(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 1 then
    FSess.Flush;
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

procedure TTestSessionUow.LoadPersonFromDb(AId: Int64; out AName: string;
  out AAmount: Double);
var
  Opf: TPlainUowPersonOpf;
begin
  AName := '';
  AAmount := 0;
  Opf := TPlainUowPersonOpf.Create(FCon, 'uowperson');
  try
    Opf.Entity.Id := AId;
    if Opf.Get(Opf.Entity) then
    begin
      AName := Opf.Entity.Name;
      AAmount := Opf.Entity.Amount;
    end;
  finally
    Opf.Free;
  end;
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

procedure TTestSessionUow.TestCallbackDeleteDuringInsertRunsDelete;
begin
  // codex review round 7: the OnUpdated handler of a deferred insert
  // queues a delete of the entity it was fired for. The INSERT already
  // ran, so this is not the "unwritten insert" case that drops the
  // entry (the flush walk sits on its index): the delete replaces the
  // operation and the delete phase of the same flush removes the row
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.OnUpdated := @DeleteSenderOnce;
  FCallbackCalls := 0;
  PersonOpf.Add;
  StartCounting;
  FSess.Flush;
  AssertEquals('one INSERT ran', 1, SqlCount('INSERT'));
  AssertEquals('one DELETE ran', 1, SqlCount('DELETE'));
  AssertTrue('the insert ran before the delete',
    SqlIndex('INSERT') < SqlIndex('DELETE'));
  AssertPersonCount(0, 'the row is gone again');
  AssertEquals('nothing stays queued', 0, FSess.PendingCount);
end;

procedure TTestSessionUow.TestCallbackDeleteDuringInsertFromOnUpdating;
begin
  // deferred: the same from OnUpdating, BEFORE the statement - the
  // insert is already running, so it completes and the delete phase
  // undoes it (an insert and a delete, no row left)
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.OnUpdating := @DeleteSenderOnce;
  FCallbackCalls := 0;
  PersonOpf.Add;
  StartCounting;
  FSess.Flush;
  AssertEquals('one INSERT ran', 1, SqlCount('INSERT'));
  AssertEquals('one DELETE ran', 1, SqlCount('DELETE'));
  AssertTrue('the insert ran before the delete',
    SqlIndex('INSERT') < SqlIndex('DELETE'));
  AssertPersonCount(0, 'the row is gone again');
  AssertEquals('nothing stays queued', 0, FSess.PendingCount);
end;

procedure TTestSessionUow.TestCallbackDeleteOfPendingInsertDropsIt;
var
  A, B, C: TUowPerson;
begin
  // deferred: the handler of the first insert deletes a SECOND queued
  // insert, which did not run yet - that entry goes in the middle of
  // the walk (its row never reached the database). The rest shifts
  // down: the third insert must still run, exactly once
  FSess.Deferred := True;
  PersonOpf; // the class must have its session OPF by registration time
  A := TUowPerson.Create;
  B := TUowPerson.Create;
  C := TUowPerson.Create;
  try
    A.Name := 'A';
    B.Name := 'B';
    C.Name := 'C';
    FSess.Insert(A);
    FSess.Insert(B);
    FSess.Insert(C);
    FPendingEntity := B;
    PersonOpf.OnUpdated := @DeletePendingOnce;
    FCallbackCalls := 0;
    StartCounting;
    FSess.Flush;
    AssertEquals('the inserts of A and C ran', 2, SqlCount('INSERT'));
    AssertEquals('no DELETE ran: B never reached the database', 0,
      SqlCount('DELETE'));
    AssertTrue('A is in', A.Id > 0);
    AssertTrue('C is in', C.Id > 0);
    AssertEquals(Int64(0), B.Id);
    AssertEquals('two memberships stay queued', 2, FSess.PendingCount);
    AssertPersonCount(2, 'A and C are in the database');
  finally
    C.Free;
    B.Free;
    A.Free;
  end;
end;

procedure TTestSessionUow.TestCallbackFreeingAnotherOpfKeepsWalk;
var
  Q: TdSQLdbQuery;
  OrderOpf: TOrderUowOpf;
  A, C: TUowPerson;
begin
  // deferred: the OnUpdated handler of one insert frees another session
  // OPF, which drops its own (already executed) entry BELOW the walk.
  // The rest shifts down, and the walk must not skip what moved into
  // the slot it just left: the third insert still runs in this flush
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
  PersonOpf; // the class must have its session OPF by registration time
  OrderOpf := TOrderUowOpf.Create(FSess);
  OrderOpf.Entity.PersonId := 1;
  OrderOpf.Entity.Amount := 5;
  OrderOpf.Add;
  A := TUowPerson.Create;
  C := TUowPerson.Create;
  try
    A.Name := 'A';
    C.Name := 'C';
    FSess.Insert(A);
    FSess.Insert(C);
    FFreeOpf := OrderOpf;
    PersonOpf.OnUpdated := @FreeOrderOpfOnce;
    FCallbackCalls := 0;
    StartCounting;
    FSess.Flush;
    AssertEquals('the order and both persons were inserted', 3,
      SqlCount('INSERT'));
    AssertTrue('A is in', A.Id > 0);
    AssertTrue('C is in too: the walk did not skip it', C.Id > 0);
    AssertEquals('the two memberships stay, the order''s went with its OPF',
      2, FSess.PendingCount);
    AssertPersonCount(2, 'A and C are in the database');
  finally
    C.Free;
    A.Free;
  end;
end;

procedure TTestSessionUow.TestReDeleteOfExecutedDeleteIsIgnored;
begin
  // deferred: two queued deletes run in one flush. The second one's
  // OnUpdated handler asks for the FIRST delete again - its entry has
  // run already and only waits for the removal pass. The repeated
  // request changes nothing: it must not keep the entry for a second run
  PersonOpf.Entity.Name := 'First';
  PersonOpf.Add;
  PersonOpf.Entity.Name := 'Second';
  PersonOpf.Add;
  FSess.Deferred := True;
  FTracked := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(FTracked));
    FSess.Delete(FindTracked('First'));
    FSess.Delete(FindTracked('Second'));
    PersonOpf.OnUpdated := @ReDeleteFirstOnSecondCall;
    FCallbackCalls := 0;
    StartCounting;
    FSess.Flush;
    AssertEquals('both deletes ran once', 2, SqlCount('DELETE'));
    AssertEquals('both entries left the queue', 0, FSess.PendingCount);
    FSess.Flush;
    AssertEquals('nothing ran on the retry', 2, ExecutedCount);
    AssertPersonCount(0, 'both rows are gone');
  finally
    FreeAndNil(FTracked);
  end;
end;

procedure TTestSessionUow.TestRollbackInsideWriteEventIsRefused;
var
  Raised: Boolean;
begin
  // deferred: a handler calling the session's Rollback would clear the
  // queue - and with it the entry whose executor is still running. The
  // clear is refused before anything is freed, and the refusal surfaces
  // like any other handler error
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.OnUpdated := @RollbackOnce;
  FCallbackCalls := 0;
  PersonOpf.Add;
  Raised := False;
  try
    FSess.Flush;
  except
    on E: EdOpf do
    begin
      Raised := True;
      AssertTrue('the refusal names the cause',
        Pos('cannot be cleared', E.Message) > 0);
    end;
  end;
  AssertTrue('the rollback was refused', Raised);
  AssertTrue('the transaction survived the handler', FSess.InTransaction);
  AssertEquals('the insert counts as done: a membership stays', 1,
    FSess.PendingCount);
  AssertPersonCount(1, 'the row is in the database');
end;

procedure TTestSessionUow.TestFlushInsideWriteEventIsRefused;
var
  Raised: Boolean;
begin
  // deferred: a handler flushing the session from inside the flush that
  // fired it would run the queue under the running statement - and the
  // entry of that statement still reads as a pending insert, so its
  // INSERT would run a second time. The re-entrant flush is refused
  // before anything is touched, and the refusal surfaces like any other
  // handler error
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.OnUpdated := @FlushOnce;
  FCallbackCalls := 0;
  PersonOpf.Add;
  StartCounting;
  Raised := False;
  try
    FSess.Flush;
  except
    on E: EdOpf do
    begin
      Raised := True;
      AssertTrue('the refusal names the cause',
        Pos('cannot be flushed', E.Message) > 0);
    end;
  end;
  AssertTrue('the re-entrant flush was refused', Raised);
  AssertEquals('one INSERT ran', 1, SqlCount('INSERT'));
  AssertEquals('the insert counts as done: a membership stays', 1,
    FSess.PendingCount);
  AssertPersonCount(1, 'exactly one row is in the database');
end;

procedure TTestSessionUow.TestCallbackChangeAfterUpdateWaitsForNextFlush;
var
  L: TPersonUowOpf.TEntities;
  DbName: string;
  DbAmount: Double;
begin
  // codex review round 7: the OnUpdated handler of a deferred update
  // renames the entity AFTER the statement. That change is not in the
  // row, so the membership is not clean: the next flush writes it
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Deferred := True;
  L := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(L));
    FSess.Track(L[0]);
    L[0].Name := 'Changed';
    PersonOpf.OnUpdated := @TouchSenderOnce;
    FCallbackCalls := 0;
    StartCounting;
    FSess.Flush;
    AssertEquals('one UPDATE ran', 1, SqlCount('UPDATE'));
    LoadPersonFromDb(L[0].Id, DbName, DbAmount);
    AssertEquals('the statement wrote the value it was given', 'Changed',
      DbName);
    AssertEquals('the membership stays queued: the change is dirt', 1,
      FSess.PendingCount);
    FSess.Flush;
    AssertEquals('the next flush wrote the handler change', 2,
      SqlCount('UPDATE'));
    LoadPersonFromDb(L[0].Id, DbName, DbAmount);
    AssertEquals('Touched', DbName);
    FSess.Flush;
    AssertEquals('nothing is left to write', 2, SqlCount('UPDATE'));
  finally
    L.Free;
  end;
end;

procedure TTestSessionUow.TestCallbackChangeAfterInsertIsWrittenBySameFlush;
var
  DbName: string;
  DbAmount: Double;
begin
  // deferred: the same for an insert. The insert phase runs before the
  // dirty check, so the handler's change is written by the same flush
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.OnUpdated := @AmountSenderOnce;
  FCallbackCalls := 0;
  PersonOpf.Add;
  StartCounting;
  FSess.Flush;
  AssertEquals('one INSERT ran', 1, SqlCount('INSERT'));
  AssertTrue('the update followed the insert',
    SqlIndex('INSERT') < SqlIndex('UPDATE'));
  AssertEquals('the same flush wrote the handler change', 1,
    SqlCount('UPDATE'));
  // before the session-less load below: its SELECT counts as a statement
  FSess.Flush;
  AssertEquals('nothing is left to write', 2, ExecutedCount);
  LoadPersonFromDb(PersonOpf.Entity.Id, DbName, DbAmount);
  AssertEquals('Waldir', DbName);
  AssertTrue('the row carries the changed amount', Abs(DbAmount - 42) < 1E-9);
end;

procedure TTestSessionUow.TestEditAfterFlushedInsertUpdates;
var
  DbName: string;
  DbAmount: Double;
begin
  // an entity edited after its deferred insert was flushed is dirt at
  // the next flush, and its row exists: the change is an UPDATE. The
  // membership must have left the insert executor behind - running it
  // again inserted the row a second time
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Flush;
  StartCounting;
  PersonOpf.Entity.Name := 'Later';
  FSess.Flush;
  AssertEquals('no second INSERT', 0, SqlCount('INSERT'));
  AssertEquals('the change is an UPDATE', 1, SqlCount('UPDATE'));
  LoadPersonFromDb(PersonOpf.Entity.Id, DbName, DbAmount);
  AssertEquals('Later', DbName);
  AssertPersonCount(1, 'still one row');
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
  // deferred: a scope with a transaction of its own commits it - its
  // evictions are final, a later rollback restores only its own delete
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

procedure TTestSessionUow.TestSaveWithRelationsFollowsDeferred;
var
  RelOpf: TUowPersonRelOpf;
begin
  // codex review round 9: the relation engine behind a session's
  // relational OPF is an OPF of its own. It received the identity map but
  // not the work queue, so SaveWithRelations - an Add/Modify on the
  // engine - wrote at once while the session was deferred
  FSess.Deferred := True;
  RelOpf := TUowPersonRelOpf.Create(FSess);
  RelOpf.Entity.Name := 'Waldir';
  StartCounting;
  RelOpf.SaveWithRelations;
  AssertEquals('no SQL ran yet', 0, ExecutedCount);
  AssertEquals('the work is queued', 1, FSess.PendingCount);
  AssertPersonCount(0, 'the row is not in the database');
  FSess.Flush;
  AssertEquals('one INSERT on flush', 1, SqlCount('INSERT'));
  AssertTrue('the DB key lands in the queued entity', RelOpf.Entity.Id > 0);
  AssertEquals('the inserted row is tracked in the identity map', 1,
    TrackedPersons);
  AssertPersonCount(1, 'the row is in the database');
end;

procedure TTestSessionUow.TestSaveWithRelationsUpdateFollowsDeferred;
var
  Q: TdSQLdbQuery;
  RelOpf: TUowPersonRelOpf;
  DbName: string;
  DbAmount: Double;
begin
  // the update branch of SaveWithRelations (a set key) queues the same
  // way and lives by the rule of a queued Update: the registration takes
  // the snapshot, what changes after it is the dirt the flush writes
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'insert into uowperson (id, name) values (1, ''Waldir'')';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  RelOpf := TUowPersonRelOpf.Create(FSess);
  RelOpf.Entity.Id := 1;
  StartCounting;
  RelOpf.SaveWithRelations;
  AssertEquals('no SQL ran yet', 0, ExecutedCount);
  AssertEquals('the work is queued', 1, FSess.PendingCount);
  RelOpf.Entity.Name := 'Later';
  FSess.Flush;
  AssertEquals('one UPDATE on flush', 1, SqlCount('UPDATE'));
  AssertEquals('no INSERT ran', 0, SqlCount('INSERT'));
  LoadPersonFromDb(1, DbName, DbAmount);
  AssertEquals('Later', DbName);
  AssertPersonCount(1, 'still one row');
end;

procedure TTestSessionUow.TestSaveWithRelationsImmediateByDefault;
var
  RelOpf: TUowPersonRelOpf;
begin
  // the queue reaches the engine, but outside the deferred mode nothing
  // changes for it: the write runs at once and nothing is queued
  RelOpf := TUowPersonRelOpf.Create(FSess);
  RelOpf.Entity.Name := 'Waldir';
  StartCounting;
  RelOpf.SaveWithRelations;
  AssertEquals('the INSERT ran at once', 1, SqlCount('INSERT'));
  AssertEquals('nothing is queued', 0, FSess.PendingCount);
  AssertTrue('the DB key is in the entity', RelOpf.Entity.Id > 0);
  AssertPersonCount(1);
end;

procedure TTestSessionUow.TestSaveDeferredInsert;
begin
  // the Save decision lands in the queue: a zero key is an insert - the
  // same queued path an Add takes, nothing runs until the Flush, the
  // generated key lands in the queued entity, the row is tracked
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  StartCounting;
  PersonOpf.Save;
  AssertEquals('no SQL ran yet', 0, ExecutedCount);
  AssertEquals('the work is queued', 1, FSess.PendingCount);
  AssertPersonCount(0, 'the row is not in the database');
  FSess.Flush;
  AssertEquals('one INSERT on flush', 1, SqlCount('INSERT'));
  AssertTrue('the DB key lands in the queued entity', PersonOpf.Entity.Id > 0);
  AssertEquals('the inserted row is tracked in the identity map', 1,
    TrackedPersons);
  AssertPersonCount(1, 'the row is in the database');
end;

procedure TTestSessionUow.TestSaveDeferredUpdate;
var
  Q: TdSQLdbQuery;
  DbName: string;
  DbAmount: Double;
begin
  // a set key is an update: the same queue path as SaveWithRelations'
  // update branch, the flush writes the dirt measured from registration
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'insert into uowperson (id, name) values (1, ''Waldir'')';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  PersonOpf.Entity.Id := 1;
  StartCounting;
  PersonOpf.Save;
  AssertEquals('no SQL ran yet', 0, ExecutedCount);
  AssertEquals('the work is queued', 1, FSess.PendingCount);
  PersonOpf.Entity.Name := 'Later';
  FSess.Flush;
  AssertEquals('one UPDATE on flush', 1, SqlCount('UPDATE'));
  AssertEquals('no INSERT ran', 0, SqlCount('INSERT'));
  LoadPersonFromDb(1, DbName, DbAmount);
  AssertEquals('Later', DbName);
  AssertPersonCount(1, 'still one row');
end;

procedure TTestSessionUow.TestFreeingRelationalOpfDropsItsQueuedWork;
var
  RelOpf: TUowPersonRelOpf;
begin
  // the entry SaveWithRelations queued is owned by the relation engine,
  // and the engine dies with its facade: freeing the OPF early drops the
  // write with it, like it does for any session OPF
  FSess.Deferred := True;
  RelOpf := TUowPersonRelOpf.Create(FSess);
  RelOpf.Entity.Name := 'Doomed';
  RelOpf.SaveWithRelations;
  AssertEquals('the work is queued', 1, FSess.PendingCount);
  RelOpf.Free;
  AssertEquals('the dying OPF dropped its queued entry', 0,
    FSess.PendingCount);
  StartCounting;
  FSess.Flush;
  AssertEquals('nothing is left to write', 0, ExecutedCount);
  AssertPersonCount(0, 'the row never reached the database');
end;

{ The scopes of the rollback tests }

procedure TTestSessionUow.JustFlush;
begin
  FSess.Flush;
end;

procedure TTestSessionUow.FlushAndRaise;
begin
  FSess.Flush;
  raise EUowCallback.Create('abort the scope');
end;

procedure TTestSessionUow.FlushProbeAndRaise;
begin
  FSess.Flush;
  // the witness, read before the rollback can take anything back: the
  // wrapper's state and value, and the key the owner's row carries
  FProbeWrapperHasKey := FProbeOrder.PersonId.HasValue;
  if FProbeWrapperHasKey then
    FProbeWrapperValue := FProbeOrder.PersonId.Value
  else
    FProbeWrapperValue := 0;
  FProbeRowPersonId := DbScalar('select personid from uownullableorder');
  raise EUowCallback.Create('abort the scope');
end;

procedure TTestSessionUow.FlushFreeInvoiceOpfAndRaise;
begin
  FSess.Flush;
  // the invoice OPF dies inside the transaction its flush just wrote
  // into: its executed person insert must survive the scope's rollback
  // through the surviving OPF's target (the record hand-over). The
  // entity is detached first - the person it holds is the order's
  // relation value too, and the test frees the entities at the end
  FScopeInvoiceOpf.Entity := nil;
  FScopeInvoiceOpf.Free;
  FScopeInvoiceOpf := nil;
  raise EUowCallback.Create('abort the scope');
end;

procedure TTestSessionUow.FlushCommitDirectFlushAndRaise;
begin
  FSess.Flush; // the insert of FScopeFirst: the transaction the commit ends
  FCon.Commit;  // directly
  FScopeSecond.Name := 'Renat';
  FSess.Insert(FScopeSecond);
  FSess.Flush; // the transaction the failure rolls back
  raise EUowCallback.Create('abort the scope');
end;

procedure TTestSessionUow.FlushCommitDirectAndRaise;
begin
  FSess.Flush; // the insert of FScopeFirst
  FCon.Commit;  // directly: that transaction is over
  raise EUowCallback.Create('abort the scope');
end;

procedure TTestSessionUow.RaiseOnly;
begin
  raise EUowCallback.Create('abort the scope');
end;

procedure TTestSessionUow.FlushDeleteEntityAndRaise;
begin
  FSess.Flush;
  FSess.Delete(PersonOpf.Entity);
  raise EUowCallback.Create('abort the scope');
end;

procedure TTestSessionUow.FlushUpdateWaldirAndRaise;
begin
  FSess.Flush;
  FSess.Update(FindTracked('Waldir'));
  raise EUowCallback.Create('abort the scope');
end;

procedure TTestSessionUow.FlushEditAndFlushAndRaise;
begin
  FSess.Flush;
  PersonOpf.Entity.Name := 'Later';
  FSess.Flush;
  raise EUowCallback.Create('abort the scope');
end;

procedure TTestSessionUow.RunFailingScope(AProc: TdTransactionProc);
begin
  try
    FSess.RunInTransaction(AProc);
    Fail('the scope must re-raise the body''s error');
  except
    on E: EUowCallback do
      ; // the scope rolled back and re-raised: checked by the caller
  end;
end;

procedure TTestSessionUow.ScopeOnce(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 1 then
    FSess.RunInTransaction(@RaiseOnly);
end;

procedure TTestSessionUow.RaiseOnSecondCall(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 2 then
    raise EUowCallback.Create('the write event handler refuses');
end;

procedure TTestSessionUow.CommitOnce(Sender: TObject);
begin
  Inc(FCallbackCalls);
  if FCallbackCalls = 1 then
    FCon.Commit; // directly: the transaction of the statement is over
end;

{ A scope that rolls back }

function TTestSessionUow.DbScalar(const ASql: string): Int64;
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := ASql;
    Q.Open;
    Result := Q.Fields[0].AsLargeInt;
  finally
    Q.Free;
  end;
end;

procedure TTestSessionUow.TestDeferredSaveWithRelationsWritesChildrenAtFlush;
var
  RelOpf: TUowPersonRelOpf;
  Orders: TObjectList;
  Order: TUowOrder;
  Q: TdSQLdbQuery;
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
  RelOpf := TUowPersonRelOpf.Create(FSess);
  RelOpf.Entity.Name := 'With Children';
  Orders := TObjectList.Create(True);
  Order := TUowOrder.Create;
  Order.Amount := 42.5;
  Orders.Add(Order);
  Order := TUowOrder.Create;
  Order.Amount := 11.0;
  Orders.Add(Order);
  RelOpf.Entity.SetRelationValue('Orders', Orders);
  StartCounting;
  RelOpf.SaveWithRelations;
  AssertEquals('no SQL ran while deferred', 0, ExecutedCount);
  AssertOrderCount(0, 'nothing is in the database yet');
  FSess.Flush;
  // the person INSERT ran before the children INSERTs: their personid
  // carries the key the person row got on its own insert
  AssertTrue('person insert before children',
    SqlIndex('INSERT INTO uowperson') < SqlIndex('INSERT INTO uoworder'));
  AssertTrue('the DB key lands in the queued entity', RelOpf.Entity.Id > 0);
  AssertOrderCount(2, 'both children are in the database');
  AssertEquals('a child carries the owner key', RelOpf.Entity.Id,
    DbScalar('select personid from uoworder where amount > 40'));
  AssertEquals('no further statements', 3, SqlCount('INSERT INTO'));
end;

procedure TTestSessionUow.TestDeferredBelongsToChildKeyReachesOwnerAtFlush;
var
  OrderOpf: TUowOrderRelOpf;
  Person: TUowPerson;
  Q: TdSQLdbQuery;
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
  OrderOpf := TUowOrderRelOpf.Create(FSess);
  OrderOpf.Entity.Amount := 5.0;
  Person := TUowPerson.Create;
  Person.Name := 'Parent';
  // the BelongsTo value rides the relation storage, not a published
  // property - SetRelationValue is how the loaders put it there too
  OrderOpf.Entity.SetRelationValue('Person', Person);
  StartCounting;
  OrderOpf.SaveWithRelations;
  AssertEquals('no SQL ran while deferred', 0, ExecutedCount);
  AssertPersonCount(0, 'nothing is in the database yet');
  FSess.Flush;
  // the child person INSERT ran before the owner order INSERT: the
  // order's personid carries the person's generated key
  AssertTrue('person insert before order',
    SqlIndex('INSERT INTO uowperson') < SqlIndex('INSERT INTO uoworder'));
  AssertTrue('the person row got a key', Person.Id > 0);
  AssertEquals('one order row', 1, DbScalar('select count(*) from uoworder'));
  AssertEquals('the order row references the person key', Person.Id,
    DbScalar('select personid from uoworder'));
end;

procedure TTestSessionUow.TestDeferredLinkSyncRunsAfterChildInserts;
var
  RelOpf: TUowPersonRelOpf;
  Tags: TObjectList;
  Tag: TUowTag;
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'create table uowtags (id integer primary key, name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowpersontags (personid integer not null, ' +
      'tagid integer not null, primary key (personid, tagid))';
    Q.Execute;
    Q.SQL.Text := 'insert into uowtags (id, name) values (1, ''a''), (2, ''b'')';
    Q.Execute;
    // two pre-existing pairs of owner row 1: the loaded list keeps the
    // first, the sync removes the second at Flush
    Q.SQL.Text :=
      'insert into uowpersontags (personid, tagid) values (1, 1), (1, 2)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  RelOpf := TUowPersonRelOpf.Create(FSess);
  RelOpf.Entity.Name := 'Tagged';
  Tags := TObjectList.Create(True);
  Tag := TUowTag.Create;
  Tag.Id := 1;
  Tag.Name := 'a';
  Tags.Add(Tag);
  RelOpf.Entity.SetRelationValue('Tags', Tags);
  StartCounting;
  RelOpf.SaveWithRelations;
  AssertEquals('no SQL ran while deferred', 0, ExecutedCount);
  FSess.Flush;
  // the sync rides the delete phase: its statements run after the
  // person's INSERT of the same Flush
  AssertTrue('link sync after the owner insert',
    SqlIndex('INSERT INTO uowperson') < SqlIndex('delete from uowpersontags'));
  // the surplus pair went, the kept pair and the target rows stay
  AssertEquals('one pair left', 1,
    DbScalar('select count(*) from uowpersontags'));
  AssertEquals('the kept pair is tag 1', 1,
    DbScalar('select count(*) from uowpersontags where tagid = 1'));
  AssertEquals('the target rows are untouched', 2,
    DbScalar('select count(*) from uowtags'));
end;

procedure TTestSessionUow.TestDeferredCascadeQueuesChildrenThenOwner;
var
  RelOpf: TUowPersonRelOpf;
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
    // the person's BelongsToMany relation: the cascade clears its link
    // rows, the target rows live on
    Q.SQL.Text := 'create table uowtags (id integer primary key, name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowpersontags (personid integer not null, ' +
      'tagid integer not null, primary key (personid, tagid))';
    Q.Execute;
    Q.SQL.Text := 'insert into uowtags (id, name) values (1, ''a'')';
    Q.Execute;
    Q.SQL.Text :=
      'insert into uowpersontags (personid, tagid) values (1, 1)';
    Q.Execute;
    Q.SQL.Text := 'insert into uowperson (id, name) values (1, ''Cascaded'')';
    Q.Execute;
    Q.SQL.Text :=
      'insert into uoworder (id, personid, amount) values (1, 1, 10), (2, 1, 20)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  RelOpf := TUowPersonRelOpf.Create(FSess);
  RelOpf.Entity.Id := 1;
  StartCounting;
  RelOpf.DeleteWithCascade;
  // the cascade walk loads the children at once (the database is what a
  // cascade deletes by) - one SELECT ran - but no write went out: the
  // deletes queue like every deferred write
  AssertEquals('the children were loaded', 1, SqlCount('SELECT'));
  AssertEquals('no writes ran while deferred', 0,
    SqlCount('DELETE FROM') + SqlCount('INSERT INTO') + SqlCount('UPDATE'));
  AssertEquals('the owner row is still there', 1,
    DbScalar('select count(*) from uowperson'));
  AssertEquals('the children are still there', 2,
    DbScalar('select count(*) from uoworder'));
  FSess.Flush;
  // the children's deletes ran before the owner's: the delete phase
  // keeps the enqueue order, and the walk enqueued deepest first
  AssertTrue('children delete before owner',
    SqlIndex('DELETE FROM uoworder') < SqlIndex('DELETE FROM uowperson'));
  AssertEquals('the owner row is gone', 0,
    DbScalar('select count(*) from uowperson'));
  AssertEquals('the children are gone', 0,
    DbScalar('select count(*) from uoworder'));
  // the person's link rows went with the person, the tag row lives on
  AssertEquals('the link rows are gone', 0,
    DbScalar('select count(*) from uowpersontags'));
  AssertEquals('the tag row lives on', 1,
    DbScalar('select count(*) from uowtags'));
end;

procedure TTestSessionUow.TestDeferredCascadeRegisteredOwnerDeletesChildrenFirst;
var
  RelOpf: TUowPersonRelOpf;
  Raw: TSQLConnector;
  Q: TdSQLdbQuery;
begin
  // the review's scenario: the owner was registered before the cascade
  // queued the children - a Track stands in for every read that left a
  // registration behind. The queue used to keep the registration order,
  // so the owner's DELETE ran first and the children's deletes broke on
  // the foreign keys. The delete order is the order the deletes were
  // requested in now, and the enforced foreign keys turn a wrong order
  // into a failed Flush instead of a hidden wrong result. Enforcement
  // comes from the connection's Params (SQLdb applies the pragma at
  // connect time, outside any transaction - a pragma sent as a statement
  // is a no-op, for every statement of the broker runs inside the
  // auto-started transaction)
  Raw := FCon.Broker.Connection as TSQLConnector;
  FCon.Disconnect;
  Raw.Params.Add('foreign_keys=ON');
  FCon.Connect;
  Q := TdSQLdbQuery.Create(FCon);
  try
    // the reconnect above opened a fresh in-memory database: the
    // fixture tables of SetUp are gone, the schema comes back here
    Q.SQL.Text :=
      'create table uowperson (id integer primary key autoincrement, ' +
      'name varchar(100), amount double)';
    Q.Execute;
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer not null references uowperson(id), amount double)';
    Q.Execute;
    Q.SQL.Text := 'create table uowtags (id integer primary key, name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowpersontags (personid integer not null, ' +
      'tagid integer not null, primary key (personid, tagid))';
    Q.Execute;
    Q.SQL.Text := 'insert into uowtags (id, name) values (1, ''a'')';
    Q.Execute;
    Q.SQL.Text := 'insert into uowperson (id, name) values (1, ''Cascaded'')';
    Q.Execute;
    Q.SQL.Text :=
      'insert into uoworder (id, personid, amount) values (1, 1, 10), (2, 1, 20)';
    Q.Execute;
    Q.SQL.Text := 'insert into uowpersontags (personid, tagid) values (1, 1)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  AssertEquals('the foreign keys are enforced', 1,
    DbScalar('PRAGMA foreign_keys'));
  FSess.Deferred := True;
  RelOpf := TUowPersonRelOpf.Create(FSess);
  RelOpf.Entity.Id := 1;
  // the registration that predates the cascade
  FSess.Track(RelOpf.Entity);
  StartCounting;
  RelOpf.DeleteWithCascade;
  // the cascade walk loads the children at once, no write went out: the
  // deletes queue like every deferred write
  AssertEquals('no writes ran while deferred', 0,
    SqlCount('DELETE FROM') + SqlCount('INSERT INTO') + SqlCount('UPDATE'));
  FSess.Flush;
  AssertTrue('children delete before owner',
    SqlIndex('DELETE FROM uoworder') < SqlIndex('DELETE FROM uowperson'));
  AssertEquals('the owner row is gone', 0,
    DbScalar('select count(*) from uowperson'));
  AssertEquals('the children are gone', 0,
    DbScalar('select count(*) from uoworder'));
  // the link rows went before the owner too (they clear the way), the
  // tag row lives on
  AssertEquals('the link rows are gone', 0,
    DbScalar('select count(*) from uowpersontags'));
  AssertEquals('the tag row lives on', 1,
    DbScalar('select count(*) from uowtags'));
end;

procedure TTestSessionUow.TestDeferredSaveWritesUnchangedChildForeignKey;
var
  RelOpf: TUowPersonRelOpf;
  Orders: TObjectList;
  Order: TUowOrder;
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
    Q.SQL.Text := 'insert into uowperson (id, name) values (1, ''Owner'')';
    Q.Execute;
    // an existing child row: its key is set (an update, not an insert),
    // its foreign key is not, and its amount is one the entity below
    // overrides before the save
    Q.SQL.Text :=
      'insert into uoworder (id, personid, amount) values (5, NULL, 10)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  RelOpf := TUowPersonRelOpf.Create(FSess);
  RelOpf.Entity.Id := 1;
  Order := TUowOrder.Create;
  Order.Id := 5;
  Order.Amount := 99;
  Orders := TObjectList.Create(True);
  Orders.Add(Order);
  RelOpf.Entity.SetRelationValue('Orders', Orders);
  RelOpf.SaveWithRelations;
  FSess.Flush;
  // the child was queued as an update whose values matched the snapshot
  // the queue took: the dirty check used to skip it, and the owner key
  // never reached the row. The related writes are forced now - the
  // executor's propagation fills the key, and the edit made before the
  // call is written with it
  AssertEquals('the child carries the owner key', 1,
    DbScalar('select personid from uoworder where id = 5'));
  AssertEquals('the child carries the pre-call edit', 99,
    DbScalar('select amount from uoworder where id = 5'));
end;

procedure TTestSessionUow.TestDeferredBelongsToExistingTargetReachesTrackedOwner;
var
  OrderOpf: TUowOrderRelOpf;
  Person: TUowPerson;
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
    // both rows exist: the order's reference is what the save must fill
    Q.SQL.Text := 'insert into uowperson (id, name) values (1, ''Parent'')';
    Q.Execute;
    Q.SQL.Text :=
      'insert into uoworder (id, personid, amount) values (7, NULL, 5)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  OrderOpf := TUowOrderRelOpf.Create(FSess);
  OrderOpf.Entity.Id := 7;
  OrderOpf.Entity.Amount := 5;
  // the owner was registered before the save: its entry sits ahead of
  // the BelongsTo target's. The queue moves the target's entry ahead of
  // it, so the key the target's write propagates lands in the same
  // Flush's update of the owner - an unchanged target used to be
  // skipped by the dirty check and the reference stayed empty
  FSess.Track(OrderOpf.Entity);
  Person := TUowPerson.Create;
  Person.Id := 1;
  Person.Name := 'Parent';
  OrderOpf.Entity.SetRelationValue('Person', Person);
  OrderOpf.SaveWithRelations;
  FSess.Flush;
  AssertEquals('the order references the person', 1,
    DbScalar('select personid from uoworder where id = 7'));
end;

procedure TTestSessionUow.TestDeferredBelongsToTargetBeforeQueuedInsert;
var
  OrderOpf: TUowOrderRelOpf;
  Person: TUowPerson;
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
    Q.SQL.Text := 'insert into uowperson (id, name) values (1, ''Parent'')';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  OrderOpf := TUowOrderRelOpf.Create(FSess);
  OrderOpf.Entity.Amount := 5.0;
  // the owner INSERT was queued before the save: the BelongsTo target's
  // entry moves ahead of it, so the key its write propagates reaches the
  // owner's entity before the owner's own dirty check runs - the insert
  // wrote no reference (the key was not in yet), the same Flush's update
  // of the fresh membership carries it
  OrderOpf.Add;
  Person := TUowPerson.Create;
  Person.Id := 1;
  Person.Name := 'Parent';
  OrderOpf.Entity.SetRelationValue('Person', Person);
  OrderOpf.SaveWithRelations;
  FSess.Flush;
  AssertTrue('the order row got a key', OrderOpf.Entity.Id > 0);
  AssertEquals('the order references the person', 1,
    DbScalar('select personid from uoworder where id = ' +
      IntToStr(OrderOpf.Entity.Id)));
end;

procedure TTestSessionUow.TestScopeRollbackRequeuesCascadeInDeleteOrder;
var
  RelOpf: TUowPersonRelOpf;
  Raw: TSQLConnector;
  Q: TdSQLdbQuery;
begin
  // the rollback on top of the reviewed cascade order: the cascade's
  // Flush runs in a scope that fails - the deletes are undone and the
  // rolled-back entries come back to the queue. The restore used to
  // follow the creation sequence the entries kept through the moves
  // (the owner was registered first, so its Seq is the lowest): the
  // owner was queued ahead of its children again, and the re-run broke
  // on the enforced foreign keys. The restore now follows the order the
  // deletes ran in - children and link rows first, owner last
  Raw := FCon.Broker.Connection as TSQLConnector;
  FCon.Disconnect;
  Raw.Params.Add('foreign_keys=ON');
  FCon.Connect;
  Q := TdSQLdbQuery.Create(FCon);
  try
    // the reconnect above opened a fresh in-memory database: the
    // fixture tables of SetUp are gone, the schema comes back here
    Q.SQL.Text :=
      'create table uowperson (id integer primary key autoincrement, ' +
      'name varchar(100), amount double)';
    Q.Execute;
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer not null references uowperson(id), amount double)';
    Q.Execute;
    Q.SQL.Text := 'create table uowtags (id integer primary key, name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowpersontags (personid integer not null, ' +
      'tagid integer not null, primary key (personid, tagid))';
    Q.Execute;
    Q.SQL.Text := 'insert into uowtags (id, name) values (1, ''a'')';
    Q.Execute;
    Q.SQL.Text := 'insert into uowperson (id, name) values (1, ''Cascaded'')';
    Q.Execute;
    Q.SQL.Text :=
      'insert into uoworder (id, personid, amount) values (1, 1, 10), (2, 1, 20)';
    Q.Execute;
    Q.SQL.Text := 'insert into uowpersontags (personid, tagid) values (1, 1)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  AssertEquals('the foreign keys are enforced', 1,
    DbScalar('PRAGMA foreign_keys'));
  FSess.Deferred := True;
  RelOpf := TUowPersonRelOpf.Create(FSess);
  RelOpf.Entity.Id := 1;
  // the registration that predates the cascade
  FSess.Track(RelOpf.Entity);
  RelOpf.DeleteWithCascade;
  // the deletes queue like every deferred write; the scope's Flush runs
  // them, its failure rolls them back and puts them back into the queue
  RunFailingScope(@FlushAndRaise);
  // the two children, the link clear and the owner
  AssertEquals('the rollback put the cascade back into the queue', 4,
    FSess.PendingCount);
  AssertEquals('the rows are back', 3,
    DbScalar('select count(*) from uowperson') +
    DbScalar('select count(*) from uoworder'));
  StartCounting;
  FSess.RunInTransaction(@JustFlush);
  // the re-run keeps the delete order the first run had
  AssertTrue('children delete before owner on the re-run',
    SqlIndex('DELETE FROM uoworder') < SqlIndex('DELETE FROM uowperson'));
  AssertTrue('the link rows clear before the owner too',
    SqlIndex('DELETE FROM uowpersontags') < SqlIndex('DELETE FROM uowperson'));
  AssertEquals('the owner row is gone', 0,
    DbScalar('select count(*) from uowperson'));
  AssertEquals('the children are gone', 0,
    DbScalar('select count(*) from uoworder'));
end;

procedure TTestSessionUow.TestSharedBelongsToTargetReachesBothOwners;
var
  OrderOpf: TUowOrderRelOpf;
  Order1, Order2: TUowOrder;
  Person: TUowPerson;
  Q: TdSQLdbQuery;
  P1, P2: Int64;
begin
  // two orders share ONE person instance, each order saved with
  // relations before the Flush: the queue holds one entry for the
  // person (one entry per entity), and the second call's executor used
  // to REPLACE the first call's - only the second order's reference was
  // propagated, the first order's row was written with an empty one.
  // The first target serves both calls now, each adding its owner to
  // the propagations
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
  OrderOpf := TUowOrderRelOpf.Create(FSess);
  Person := TUowPerson.Create;
  Person.Name := 'Shared';
  OrderOpf.Entity.Amount := 1;
  OrderOpf.Entity.SetRelationValue('Person', Person);
  OrderOpf.SaveWithRelations;
  Order2 := TUowOrder.Create;
  Order2.Amount := 2;
  Order2.SetRelationValue('Person', Person);
  // the constructor entity the assignment replaces stays reachable: it
  // holds the shared person in its relation values, and the swap takes
  // no ownership of it (it leaked before)
  Order1 := OrderOpf.Entity;
  OrderOpf.Entity := Order2;
  OrderOpf.SaveWithRelations;
  FSess.Flush;
  AssertEquals('the shared person was inserted once', 1,
    DbScalar('select count(*) from uowperson'));
  P1 := DbScalar('select personid from uoworder where amount = 1');
  P2 := DbScalar('select personid from uoworder where amount = 2');
  AssertTrue('the first order carries the key', P1 > 0);
  AssertTrue('the second order carries the key', P2 > 0);
  AssertEquals('both orders reference the same row', P1, P2);
  // the replaced entity is freed here: its slot releases the person,
  // and the session's teardown - freeing the OPF with Order2 - holds
  // the person to that release
  Order1.Free;
end;

procedure TTestSessionUow.TestSaveFlushThenCascadeKeepsDeleteOrder;
var
  RelOpf: TUowPersonRelOpf;
  OrderOpf: TOrderUowOpf;
  Order1, Order2: TUowOrder;
  Person2: TUowPerson;
  Orders, Orders2: TObjectList;
  Found: TOrderUowOpf.TEntities;
  Raw: TSQLConnector;
  Q: TdSQLdbQuery;
  Base, I, IdxOrder, IdxTags, IdxPerson: Integer;
begin
  // the review's scenario: a save over an owner and its existing
  // children flushed, THEN the cascade. The save had registered the
  // "child after owner" pairs on the entries, and nothing removed them
  // after their flush ran - the sort carried them into the delete
  // flush, the owner's delete ran first and broke on the foreign keys.
  // The pairs belong to the save's flush: its statements consumed them
  // (the journal keeps them for a rollback), and a delete transition
  // drops what is left - the delete order is the order the deletes
  // were requested in. Enforcement comes from the connection's Params
  // (see the cascade test above): a pragma sent as a statement is a
  // no-op inside the transaction every broker statement runs in
  Raw := FCon.Broker.Connection as TSQLConnector;
  FCon.Disconnect;
  Raw.Params.Add('foreign_keys=ON');
  FCon.Connect;
  Q := TdSQLdbQuery.Create(FCon);
  try
    // the reconnect above opened a fresh in-memory database: the
    // fixture tables of SetUp are gone, the schema comes back here
    Q.SQL.Text :=
      'create table uowperson (id integer primary key autoincrement, ' +
      'name varchar(100), amount double)';
    Q.Execute;
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer references uowperson(id), amount double)';
    Q.Execute;
    Q.SQL.Text := 'create table uowtags (id integer primary key, name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowpersontags (personid integer not null, ' +
      'tagid integer not null, primary key (personid, tagid))';
    Q.Execute;
    Q.SQL.Text := 'insert into uowtags (id, name) values (1, ''a'')';
    Q.Execute;
    Q.SQL.Text := 'insert into uowpersontags (personid, tagid) values (1, 1)';
    Q.Execute;
    Q.SQL.Text := 'insert into uowperson (id, name) values (1, ''Cascaded'')';
    Q.Execute;
    Q.SQL.Text :=
      'insert into uoworder (id, personid, amount) values (1, NULL, 10), (2, NULL, 20)';
    Q.Execute;
    // a second owner with its children already linked: the same-batch
    // phase below saves and cascades it without a Flush in between
    Q.SQL.Text := 'insert into uowperson (id, name) values (2, ''Cascaded2'')';
    Q.Execute;
    Q.SQL.Text :=
      'insert into uoworder (id, personid, amount) values (3, 2, 30), (4, 2, 40)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  AssertEquals('the foreign keys are enforced', 1,
    DbScalar('PRAGMA foreign_keys'));
  FSess.Deferred := True;
  // the owner and its existing children are known to the session: each
  // carries an entry of its own
  OrderOpf := TOrderUowOpf.Create(FSess);
  Order1 := TUowOrder.Create;
  Order1.Id := 1;
  Order1.Amount := 10;
  Order2 := TUowOrder.Create;
  Order2.Id := 2;
  Order2.Amount := 20;
  FSess.Track(Order1);
  FSess.Track(Order2);
  RelOpf := TUowPersonRelOpf.Create(FSess);
  RelOpf.Entity.Id := 1;
  RelOpf.Entity.Name := 'Cascaded';
  // the entity owns its relation values: the list goes with it, the
  // orders stay with the identity map that tracks them
  Orders := TObjectList.Create(False);
  Orders.Add(Order1);
  Orders.Add(Order2);
  RelOpf.Entity.SetRelationValue('Orders', Orders);
  StartCounting;
  RelOpf.SaveWithRelations;
  FSess.Flush;
  // the save's flush wrote the owner and the children, the owner's key
  // in their foreign keys
  AssertEquals('the children carry the owner key', 2,
    DbScalar('select count(*) from uoworder where personid = 1'));
  // whatever the save registered on the entries may not order the
  // deletes of this one
  RelOpf.DeleteWithCascade;
  FSess.Flush;
  AssertTrue('children delete before owner',
    SqlIndex('DELETE FROM uoworder') < SqlIndex('DELETE FROM uowperson'));
  AssertTrue('the link rows clear before the owner too',
    SqlIndex('DELETE FROM uowpersontags') < SqlIndex('DELETE FROM uowperson'));
  AssertEquals('the owner row is gone', 0,
    DbScalar('select count(*) from uowperson where id = 1'));
  AssertEquals('the children are gone', 0,
    DbScalar('select count(*) from uoworder where personid = 1'));
  AssertEquals('the link rows are gone', 0,
    DbScalar('select count(*) from uowpersontags'));
  AssertEquals('the tag row lives on', 1,
    DbScalar('select count(*) from uowtags'));
  // the same batch: the save and the cascade queued before any Flush.
  // The loaded children carry the save's registrations - "child after
  // owner" - and unremoved they order the owner's delete ahead of their
  // statements, against the foreign keys. The delete transition drops
  // what the save left on the entry: the children's deletes here ARE
  // their save entries - the cascade resolves its rows to the tracked
  // instances the session OPF loaded
  Person2 := TUowPerson.Create;
  Person2.Id := 2;
  Person2.Name := 'Cascaded2';
  Found := TOrderUowOpf.TEntities.Create;
  try
    AssertTrue('the orders load', OrderOpf.List(Found));
    Orders2 := TObjectList.Create(False);
    for I := 0 to Pred(Found.Count) do
      if Found[I].PersonId = 2 then
        Orders2.Add(Found[I]);
    AssertEquals('the second owner children loaded', 2, Orders2.Count);
    Person2.SetRelationValue('Orders', Orders2);
    RelOpf.Entity := Person2;
    RelOpf.SaveWithRelations;
    RelOpf.DeleteWithCascade;
    Base := FQueries.Count;
    FSess.Flush;
    // this batch's deletes only: the children go first, the link rows
    // clear before the owner too
    IdxOrder := -1;
    IdxTags := -1;
    IdxPerson := -1;
    for I := Base to FQueries.Count - 1 do
    begin
      if (IdxOrder < 0) and (Pos('DELETE FROM uoworder', FQueries[I]) > 0) then
        IdxOrder := I;
      if (IdxTags < 0) and (Pos('DELETE FROM uowpersontags', FQueries[I]) > 0) then
        IdxTags := I;
      if (IdxPerson < 0) and (Pos('DELETE FROM uowperson WHERE', FQueries[I]) > 0) then
        IdxPerson := I;
    end;
    AssertTrue('the batch deletes the children', IdxOrder >= 0);
    AssertTrue('the batch deletes the owner', IdxPerson >= 0);
    AssertTrue('children delete before owner in the same batch',
      IdxOrder < IdxPerson);
    AssertTrue('the link rows clear before the owner too', IdxTags < IdxPerson);
    AssertEquals('the second owner row is gone', 0,
      DbScalar('select count(*) from uowperson where id = 2'));
    AssertEquals('its children are gone', 0,
      DbScalar('select count(*) from uoworder where personid = 2'));
  finally
    Found.Free;
  end;
end;

procedure TTestSessionUow.TestFlushedPairsDieWithTheirFlush;
var
  OrderOpf: TUowOrderRelOpf;
  Order1, Order2: TUowOrder;
  Person: TUowPerson;
  Q: TdSQLdbQuery;
begin
  // the review's use-after-free: the write target of the shared person
  // kept the propagation pairs of every past save - the first order's
  // pair stayed on it after its flush ran, and a later statement of the
  // same entry read the (possibly freed) first order through it. The
  // pairs live on the person's work entry now and die with the
  // statement that consumed them: the second save's flush carries only
  // the second order's pair. The first order loses its in-memory
  // reference before the second save - what a rollback or a reload
  // would leave behind - and the stale pair would fill it again (the
  // propagation writes into unset properties only), nothing may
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
  OrderOpf := TUowOrderRelOpf.Create(FSess);
  Person := TUowPerson.Create;
  Person.Name := 'Shared';
  Order1 := OrderOpf.Entity;
  Order1.Amount := 1;
  Order1.SetRelationValue('Person', Person);
  OrderOpf.SaveWithRelations;
  FSess.Flush;
  AssertTrue('the first order carries the key', Order1.PersonId > 0);
  Order1.PersonId := 0;
  // the swap detaches the first order from the OPF (the Entity setter
  // takes no ownership of the old one): it stays with the test, and its
  // relation values keep the person - the shared instance the second
  // save queues under the same entry
  Order2 := TUowOrder.Create;
  Order2.Amount := 2;
  Order2.SetRelationValue('Person', Person);
  OrderOpf.Entity := Order2;
  OrderOpf.SaveWithRelations;
  FSess.Flush;
  AssertEquals('the second order carries the key',
    DbScalar('select personid from uoworder where amount = 2'),
    DbScalar('select id from uowperson where name = ''Shared'''));
  // the first order's reference stays unset: its pair died with the
  // first flush. The entity is freed here - the Entity swap detached it
  // (it leaked before): the shared person is its relation value too,
  // and the order's death is the release that leaves the person to the
  // second order, freed with the session's OPF at the teardown
  AssertEquals('the flushed pair did not come back', 0, Order1.PersonId);
  Order1.Free;
end;

procedure TTestSessionUow.TestSharedTargetAcrossTwoOpfsServesBothOwners;
var
  OrderOpf: TUowOrderRelOpf;
  InvoiceOpf: TInvoiceUowOpf;
  Order: TUowOrder;
  Person: TUowPerson;
  Q: TdSQLdbQuery;
  P1, P2: Int64;
begin
  // the review's cross-OPF loss: every relational OPF owns its write
  // targets, so two OPFs saving two owners over ONE person built two
  // targets, and the second save replaced the first's executor on the
  // person's one entry - the first owner's row was written with no
  // reference. The pairs live on the person's ENTRY now: both calls
  // append to the one context, and the one executor of the flush
  // serves both owners. The order instance stays with the test (the
  // Entity swap detaches it) - its relation values keep the person
  // alive, and the invoice's entity is the one that frees it
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowinvoice (id integer primary key autoincrement, ' +
      'personid integer, total double)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  Person := TUowPerson.Create;
  Person.Name := 'Shared';
  Order := TUowOrder.Create;
  Order.Amount := 1;
  Order.SetRelationValue('Person', Person);
  OrderOpf := TUowOrderRelOpf.Create(FSess);
  OrderOpf.Entity := Order;
  OrderOpf.SaveWithRelations;
  InvoiceOpf := TInvoiceUowOpf.Create(FSess);
  InvoiceOpf.Entity.Total := 50;
  InvoiceOpf.Entity.SetRelationValue('Person', Person);
  InvoiceOpf.SaveWithRelations;
  FSess.Flush;
  AssertEquals('the shared person was inserted once', 1,
    DbScalar('select count(*) from uowperson'));
  P1 := DbScalar('select personid from uoworder where amount = 1');
  P2 := DbScalar('select personid from uowinvoice where total = 50');
  AssertTrue('the order carries the key', P1 > 0);
  AssertTrue('the invoice carries the key', P2 > 0);
  AssertEquals('both owners reference the same row', P1, P2);
  // the OPF gives its slot back. The order instance was leaked before
  // (the Entity swap detaches it) - and the shared person is its
  // relation value, so it is freed here: its slot releases, and the
  // invoice's entity - the session frees it at the teardown - holds
  // the person to the end
  OrderOpf.Entity := nil;
  Order.Free;
end;

procedure TTestSessionUow.TestFreedEntryOwnerHandsSharedTargetOver;
var
  OrderOpf: TUowOrderRelOpf;
  InvoiceOpf: TInvoiceUowOpf;
  Order: TUowOrder;
  Invoice2: TUowInvoice;
  Person: TUowPerson;
  Q: TdSQLdbQuery;
  P: Int64;
begin
  // the review's freed-OPF shape, the one that queued the shared entry
  // last: the entry's owner dies before the Flush, and the whole entry
  // used to go with it - the surviving OPF's pending reference write
  // was silently lost (the person was never inserted, the order's row
  // was written with an empty reference). The pairs remember the write
  // target that added them: the dying OPF's pairs leave the entry, and
  // the entry hands its statement over to the target the surviving pair
  // names - the person write runs, the order gets its key. The invoice
  // is detached from its OPF first: the entity owns the person in its
  // relation values, and its death would free the person the flush
  // still has to write
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowinvoice (id integer primary key autoincrement, ' +
      'personid integer, total double)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  Person := TUowPerson.Create;
  Person.Name := 'Shared';
  Order := TUowOrder.Create;
  Order.Amount := 1;
  Order.SetRelationValue('Person', Person);
  OrderOpf := TUowOrderRelOpf.Create(FSess);
  OrderOpf.Entity := Order;
  OrderOpf.SaveWithRelations;
  Invoice2 := TUowInvoice.Create;
  Invoice2.Total := 50;
  Invoice2.SetRelationValue('Person', Person);
  InvoiceOpf := TInvoiceUowOpf.Create(FSess);
  InvoiceOpf.Entity := Invoice2;
  InvoiceOpf.SaveWithRelations;
  // the invoice queued the person's entry last: its target owns it
  InvoiceOpf.Entity := nil;
  InvoiceOpf.Free;
  FSess.Flush;
  AssertEquals('the shared person was inserted once', 1,
    DbScalar('select count(*) from uowperson'));
  P := DbScalar('select personid from uoworder where amount = 1');
  AssertTrue('the order carries the key', P > 0);
  AssertEquals('the key is the person row', P,
    DbScalar('select id from uowperson where name = ''Shared'''));
  AssertEquals('the handed-over write reached the owner in memory', P,
    Order.PersonId);
  AssertEquals('the freed OPF took its invoice row with it', 0,
    DbScalar('select count(*) from uowinvoice'));
  // the detached entities are freed here, in the order of their
  // retention: the person is held by the invoice and by the order (the
  // surviving one), so the invoice's death leaves it alive and the
  // order's - its last holder's - frees it. Nothing leaks
  OrderOpf.Entity := nil;
  Invoice2.Free;
  Order.Free;
end;

procedure TTestSessionUow.TestFreedPairOwnerPurgesItsPairs;
var
  OrderOpf: TUowOrderRelOpf;
  InvoiceOpf: TInvoiceUowOpf;
  Invoice2: TUowInvoice;
  Order: TUowOrder;
  Person: TUowPerson;
  Q: TdSQLdbQuery;
  P: Int64;
begin
  // the review's freed-OPF shape, the one that queued the shared entry
  // first: the entry itself survives (the invoice owns it now), but the
  // first OPF's pair stayed on it - the flush read the first order
  // through it and wrote its key into the reference of an entity whose
  // own write died with the OPF. The pairs remember the target that
  // added them: a retired target's pairs leave every entry they sit on,
  // and nothing of the dead OPF's save may reach the flush. The order
  // is detached from its OPF before the free - the entity owns the
  // person in its relation values, and its death would free the person
  // the flush still has to write (the pair staleness the fix removes is
  // the same either way: the pair references an owner whose OPF is
  // gone, its write is gone with the OPF, nothing may read it)
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowinvoice (id integer primary key autoincrement, ' +
      'personid integer, total double)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  Person := TUowPerson.Create;
  Person.Name := 'Shared';
  Order := TUowOrder.Create;
  Order.Amount := 1;
  Order.SetRelationValue('Person', Person);
  OrderOpf := TUowOrderRelOpf.Create(FSess);
  OrderOpf.Entity := Order;
  OrderOpf.SaveWithRelations;
  Invoice2 := TUowInvoice.Create;
  Invoice2.Total := 50;
  Invoice2.SetRelationValue('Person', Person);
  InvoiceOpf := TInvoiceUowOpf.Create(FSess);
  InvoiceOpf.Entity := Invoice2;
  InvoiceOpf.SaveWithRelations;
  // the first OPF dies with its queued write; its pair must not stay on
  // the person's entry
  OrderOpf.Entity := nil;
  OrderOpf.Free;
  FSess.Flush;
  AssertEquals('the shared person was inserted once', 1,
    DbScalar('select count(*) from uowperson'));
  P := DbScalar('select id from uowperson where name = ''Shared''');
  AssertEquals('the invoice carries the key',
    DbScalar('select personid from uowinvoice where total = 50'), P);
  AssertEquals('the freed OPF took its order row with it', 0,
    DbScalar('select count(*) from uoworder'));
  // the purged pair never propagated into the detached first order: its
  // write died with its OPF, and a stale pair would fill the reference
  // the flush must leave alone (the propagation writes into unset
  // properties only, so the value would survive to the end of the test)
  AssertEquals('the retired pair left nothing behind', 0, Order.PersonId);
  // the detached first order is freed here (it leaked before): the
  // shared person is its relation value too, and its death is the
  // release that leaves the person to the invoice - freed with the
  // session's OPF at the teardown
  Order.Free;
end;

procedure TTestSessionUow.TestFreedSharedValueOutlivesItsFirstOwner;
var
  OrderOpf: TUowOrderRelOpf;
  InvoiceOpf: TInvoiceUowOpf;
  Order: TUowOrder;
  Invoice: TUowInvoice;
  Person: TUowPerson;
  Q: TdSQLdbQuery;
  P: Int64;
begin
  // the review's literal shape: TWO entities carry ONE person in their
  // relation values, and the first of them dies before the Flush. The
  // relation values own their objects, so the first death used to free
  // the person outright - the second holder kept a dangling value, and
  // the flush still to write the shared child read freed memory. The
  // values are retained now: the person lives until its LAST holder
  // dies, and the flush writes it whole
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowinvoice (id integer primary key autoincrement, ' +
      'personid integer, total double)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  Person := TUowPerson.Create;
  Person.Name := 'Shared';
  Order := TUowOrder.Create;
  Order.Amount := 1;
  Order.SetRelationValue('Person', Person);
  OrderOpf := TUowOrderRelOpf.Create(FSess);
  OrderOpf.Entity := Order;
  OrderOpf.SaveWithRelations;
  Invoice := TUowInvoice.Create;
  Invoice.Total := 50;
  Invoice.SetRelationValue('Person', Person);
  InvoiceOpf := TInvoiceUowOpf.Create(FSess);
  InvoiceOpf.Entity := Invoice;
  InvoiceOpf.SaveWithRelations;
  // the first owner dies before the Flush: its slot releases the
  // person, the invoice's slot keeps it alive - and the flush writes
  // the values, not the freed memory
  OrderOpf.Entity := nil;
  OrderOpf.Free;
  Order.Free;
  FSess.Flush;
  AssertEquals('the shared person was inserted once', 1,
    DbScalar('select count(*) from uowperson'));
  P := DbScalar('select personid from uowinvoice where total = 50');
  AssertTrue('the surviving invoice carries the key', P > 0);
  AssertEquals('the key is the person row the flush wrote', P,
    DbScalar('select id from uowperson where name = ''Shared'''));
  AssertEquals('the freed OPF took its order row with it', 0,
    DbScalar('select count(*) from uoworder'));
  // the person dies here, with its last holder - nothing leaks
  InvoiceOpf.Entity := nil;
  InvoiceOpf.Free;
  Invoice.Free;
end;

procedure TTestSessionUow.TestFreedOpfHandsExecutedInsertToSurvivor;
var
  OrderOpf: TUowOrderRelOpf;
  Order: TUowOrder;
  Invoice: TUowInvoice;
  Person: TUowPerson;
  Q: TdSQLdbQuery;
  P: Int64;
begin
  // the review's rollback shape: two OPFs save the shared person, the
  // invoice's one last - its target owns the entry and its executor
  // runs the insert. The flush runs inside a transaction scope, then
  // the invoice OPF dies before the scope's rollback. The journal
  // record of the person's insert used to drop with the dead target
  // even though its context still carried the surviving OPF's pair:
  // the rollback had nothing to restore, the retry never repeated the
  // insert, and the surviving order carried the rolled-back row's key.
  // The record hands itself over now: the rollback re-arms the insert
  // through the surviving target and the retry repeats it
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowinvoice (id integer primary key autoincrement, ' +
      'personid integer, total double)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  Person := TUowPerson.Create;
  Person.Name := 'Shared';
  Order := TUowOrder.Create;
  Order.Amount := 1;
  Order.SetRelationValue('Person', Person);
  OrderOpf := TUowOrderRelOpf.Create(FSess);
  OrderOpf.Entity := Order;
  OrderOpf.SaveWithRelations;
  Invoice := TUowInvoice.Create;
  Invoice.Total := 50;
  Invoice.SetRelationValue('Person', Person);
  FScopeInvoiceOpf := TInvoiceUowOpf.Create(FSess);
  FScopeInvoiceOpf.Entity := Invoice;
  FScopeInvoiceOpf.SaveWithRelations;
  // the flush inside the scope runs the person insert through the
  // invoice's executor; the invoice OPF dies before the rollback
  RunFailingScope(@FlushFreeInvoiceOpfAndRaise);
  AssertEquals('the rollback undid the person row', 0,
    DbScalar('select count(*) from uowperson'));
  AssertEquals('the rollback undid the order row', 0,
    DbScalar('select count(*) from uoworder'));
  // the handed-over record is pending again: the person's insert AND
  // the order's (the freed OPF's own invoice insert is gone with it)
  AssertEquals('the person insert is queued again', 2, FSess.PendingCount);
  StartCounting;
  FSess.RunInTransaction(@JustFlush);
  AssertEquals('the retry repeats the person insert', 1,
    SqlCount('INSERT INTO uowperson'));
  AssertEquals('the retry skips the dead OPF''s invoice insert', 0,
    SqlCount('INSERT INTO uowinvoice'));
  P := DbScalar('select id from uowperson where name = ''Shared''');
  AssertTrue('the person row is there again', P > 0);
  AssertEquals('the order row is written again', 1,
    DbScalar('select count(*) from uoworder where amount = 1'));
  // the queue's memberships keep the entities to the session's end;
  // the person dies with its last holder here
  OrderOpf.Entity := nil;
  OrderOpf.Free;
  Order.Free;
  Invoice.Free;
end;

procedure TTestSessionUow.TestSharedChildThroughTwoTablesRefuses;
var
  ShopOpf: TShopUowOpf;
  Staff: TUowStaff;
  Raised: Boolean;
  Q: TdSQLdbQuery;
begin
  // the review's second reuse shape: ONE staff instance is saved
  // through TWO relations of the shop whose declarations name different
  // tables. The write target used to be looked up by the child's
  // ADDRESS, so the second relation reused the first one's target, and
  // the queue's one entry served it: the second statement went into the
  // first relation's table - silently, whenever the columns matched.
  // The target is the relation declaration's now, and the pending-table
  // check refuses the second save. The check walks the whole graph
  // BEFORE the call queues anything: the refusal used to fire mid-walk,
  // with the manager's write and the shop's own save already in the
  // queue - the next Flush wrote half the graph of a failed call.
  // Relations onto the same table keep sharing the entry, the way the
  // shared-target tests above run
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uowstaff (id integer primary key autoincrement, ' +
      'name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowstaffer (id integer primary key autoincrement, ' +
      'name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowshop (id integer primary key autoincrement, ' +
      'title varchar(100), managerid integer, cleanerid integer)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  ShopOpf := TShopUowOpf.Create(FSess);
  Staff := TUowStaff.Create;
  try
    Staff.Name := 'Both';
    ShopOpf.Entity.Title := 'Corner';
    ShopOpf.Entity.SetRelationValue('Manager', Staff);
    // the same instance as the manager's: the cleaner's save is the one
    // that must refuse
    ShopOpf.Entity.SetRelationValue('Cleaner', Staff);
    Raised := False;
    try
      ShopOpf.SaveWithRelations;
    except
      on E: EdOpf do
      begin
        Raised := True;
        AssertTrue('the refusal names the conflicting table',
          (Pos('uowstaffer', E.Message) > 0) and
          (Pos('already queues', E.Message) > 0));
      end;
    end;
    AssertTrue('the second relation refused', Raised);
    // nothing of the refused call registered - not the manager's write,
    // not the shop's own save: the refusal fired before the walk queued
    // anything, and the Flush has nothing of this save to run
    StartCounting;
    FSess.Flush;
    AssertEquals('the refused call queued nothing', 0,
      SqlCount('INSERT INTO uowstaff ('));
    AssertEquals('the refused table got nothing', 0,
      SqlCount('INSERT INTO uowstaffer ('));
    AssertEquals('the manager table stayed empty', 0,
      DbScalar('select count(*) from uowstaff'));
    AssertEquals('the refused table is empty', 0,
      DbScalar('select count(*) from uowstaffer'));
    AssertEquals('the shop row never queued', 0,
      DbScalar('select count(*) from uowshop'));
  finally
    // the OPF frees the entity it still owns: the staff dies with it,
    // at its LAST relation-value slot - the entity carries it under two
    // names, both release, the object frees once (its death used to
    // free that instance twice, so the entity stayed alive here)
    ShopOpf.Free;
  end;
end;

procedure TTestSessionUow.TestDeferredMissingChildKeyPropertyRefuses;
var
  BareOpf: TBarePersonUowOpf;
  Orders: TObjectList;
  Order: TUowBareOrder;
  Raised: Boolean;
  Q: TdSQLdbQuery;
begin
  // the review round that followed the table refusal: the target class
  // publishes no personid property, so the owner's key has nowhere to
  // go - the propagation used to exit silently and the child row went
  // out without its key (an enforced foreign key fails the INSERT,
  // nothing enforced leaves an orphan). The pre-graph walk refuses the
  // save BEFORE anything of it is declared or queued, in the deferred
  // mode too: the Flush has nothing of the refused call to run
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uowbareperson (id integer primary key autoincrement, ' +
      'name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowbareorder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  BareOpf := TBarePersonUowOpf.Create(FSess);
  try
    BareOpf.Entity.Name := 'Bare';
    Orders := TObjectList.Create(True);
    Order := TUowBareOrder.Create;
    Order.Amount := 42.5;
    Orders.Add(Order);
    BareOpf.Entity.SetRelationValue('Orders', Orders);
    Raised := False;
    try
      BareOpf.SaveWithRelations;
    except
      on E: EdOpf do
      begin
        Raised := True;
        AssertTrue('the refusal names the class, the property and the relation',
          (Pos('TUowBareOrder', E.Message) > 0) and
          (Pos('personid', E.Message) > 0) and
          (Pos('Orders', E.Message) > 0));
      end;
    end;
    AssertTrue('the missing foreign-key property refused', Raised);
    // nothing of the refused call registered - not the owner's save,
    // not the child's write: the Flush runs nothing of this save
    StartCounting;
    FSess.Flush;
    AssertEquals('the refused call queued nothing', 0,
      SqlCount('INSERT INTO uowbareperson'));
    AssertEquals('the refused call queued nothing', 0,
      SqlCount('INSERT INTO uowbareorder'));
    AssertEquals('the owner table stayed empty', 0,
      DbScalar('select count(*) from uowbareperson'));
    AssertEquals('the child table stayed empty', 0,
      DbScalar('select count(*) from uowbareorder'));
  finally
    BareOpf.Free;
  end;
end;

procedure TTestSessionUow.TestDeferredTypoLocalKeyRefuses;
var
  BareOpf: TBarePersonUowOpf;
  Orders: TObjectList;
  Order: TUowBareOrder;
  Raised: Boolean;
  Q: TdSQLdbQuery;
begin
  // the deferred twin of the typo'd-source refusal: the HasMany's local
  // key names 'idx', the owner publishes no such property - the read
  // would come back empty and the children would go out without their
  // owner key. The walk refuses before anything of the call queues
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uowbareperson (id integer primary key autoincrement, ' +
      'name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowbareorder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  BareOpf := TBarePersonUowOpf.Create(FSess);
  try
    BareOpf.Entity.Name := 'Bare';
    Orders := TObjectList.Create(True);
    Order := TUowBareOrder.Create;
    Order.Amount := 42.5;
    Orders.Add(Order);
    BareOpf.Entity.SetRelationValue('ExtraOrders', Orders);
    Raised := False;
    try
      BareOpf.SaveWithRelations;
    except
      on E: EdOpf do
      begin
        Raised := True;
        AssertTrue('the refusal names the class, the property and the relation',
          (Pos('TUowBarePerson', E.Message) > 0) and
          (Pos('idx', E.Message) > 0) and
          (Pos('ExtraOrders', E.Message) > 0));
      end;
    end;
    AssertTrue('the typo''d local key refused', Raised);
    StartCounting;
    FSess.Flush;
    AssertEquals('the refused call queued nothing', 0,
      SqlCount('INSERT INTO uowbareperson'));
    AssertEquals('the refused call queued nothing', 0,
      SqlCount('INSERT INTO uowbareorder'));
    AssertEquals('the owner table stayed empty', 0,
      DbScalar('select count(*) from uowbareperson'));
    AssertEquals('the child table stayed empty', 0,
      DbScalar('select count(*) from uowbareorder'));
  finally
    BareOpf.Free;
  end;
end;

procedure TTestSessionUow.TestDeferredReadOnlyReferenceRefuses;
var
  RoOpf: TReadOnlyOrderUowOpf;
  Raised: Boolean;
  Q: TdSQLdbQuery;
begin
  // the deferred twin of the read-only refusal: the owner's reference
  // property publishes no setter, the propagation would raise
  // EPropertyError on it when the saved target's key lands - after the
  // target's insert went out. The walk refuses before anything queues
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
  RoOpf := TReadOnlyOrderUowOpf.Create(FSess);
  try
    RoOpf.Entity.Amount := 1;
    RoOpf.Entity.SetRelationValue('Person', TUowPerson.Create);
    Raised := False;
    try
      RoOpf.SaveWithRelations;
    except
      on E: EdOpf do
      begin
        Raised := True;
        AssertTrue('the refusal names the class, the property and the relation',
          (Pos('TUowReadOnlyOrder', E.Message) > 0) and
          (Pos('personid', E.Message) > 0) and
          (Pos('read-only', E.Message) > 0));
      end;
    end;
    AssertTrue('the read-only reference refused', Raised);
    StartCounting;
    FSess.Flush;
    AssertEquals('the refused call queued nothing', 0,
      SqlCount('INSERT INTO uowperson'));
    AssertEquals('the refused call queued nothing', 0,
      SqlCount('INSERT INTO uoworder'));
    AssertEquals('the target table stayed empty', 0,
      DbScalar('select count(*) from uowperson'));
    AssertEquals('the owner table stayed empty', 0,
      DbScalar('select count(*) from uoworder'));
  finally
    RoOpf.Free;
  end;
end;

procedure TTestSessionUow.TestDeferredNilWrapperReferenceRefuses;
var
  WrapOpf: TNullWrapOrderUowOpf;
  Raised: Boolean;
  Q: TdSQLdbQuery;
begin
  // the deferred twin of the nil-wrapper refusal: the nullable reference
  // holds no wrapper object, the key has nowhere to land - the walk
  // refuses before anything queues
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
  WrapOpf := TNullWrapOrderUowOpf.Create(FSess);
  try
    WrapOpf.Entity.Amount := 1;
    WrapOpf.Entity.SetRelationValue('Person', TUowPerson.Create);
    Raised := False;
    try
      WrapOpf.SaveWithRelations;
    except
      on E: EdOpf do
      begin
        Raised := True;
        AssertTrue('the refusal names the class, the property and the relation',
          (Pos('TUowNullWrapOrder', E.Message) > 0) and
          (Pos('personid', E.Message) > 0) and
          (Pos('wrapper', E.Message) > 0));
      end;
    end;
    AssertTrue('the nil wrapper refused', Raised);
    StartCounting;
    FSess.Flush;
    AssertEquals('the refused call queued nothing', 0,
      SqlCount('INSERT INTO uowperson'));
    AssertEquals('the refused call queued nothing', 0,
      SqlCount('INSERT INTO uoworder'));
    AssertEquals('the target table stayed empty', 0,
      DbScalar('select count(*) from uowperson'));
    AssertEquals('the owner table stayed empty', 0,
      DbScalar('select count(*) from uoworder'));
  finally
    WrapOpf.Free;
  end;
end;

procedure TTestSessionUow.TestDeferredNullableReferenceThenRollback;
var
  NOpf: TNullableOrderUowOpf;
  Order: TUowNullableOrder;
  Person: TUowPerson;
  Ctor: TUowNullableOrder; // the constructor entity the assignment replaces
  P: Int64;
  Q: TdSQLdbQuery;
begin
  // the review's test gap: the saved target's key lands in the OWNER's
  // nullable reference (the BelongsTo side of the nullable write), the
  // flush commits, and a scope's rollback takes the key back out of the
  // wrapper (the nullable branch of ClearReference) - the retry
  // re-propagates the new key. Without the clear the wrapper would keep
  // the rolled-back row's key, and the retry would write a dangling
  // reference
  Q := TdSQLdbQuery.Create(FCon);
  try
    // the owner's table is the class's own name (the registry's
    // fallback), the nullable order's - not the plain order's
    Q.SQL.Text :=
      'create table uownullableorder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  Person := TUowPerson.Create;
  Person.Name := 'Nullable Target';
  Order := TUowNullableOrder.Create;
  Order.Amount := 1;
  Order.SetRelationValue('Person', Person);
  NOpf := TNullableOrderUowOpf.Create(FSess);
  Ctor := NOpf.Entity; // the swap below takes no ownership of it
  NOpf.Entity := Order;
  AssertFalse('the reference wrapper is unset before the save',
    Order.PersonId.HasValue);
  NOpf.SaveWithRelations;
  // the scope flushes, the body records what the flush wrote into the
  // wrapper and the row, then aborts: the rollback takes both rows back
  FProbeOrder := Order;
  FProbeWrapperHasKey := False;
  FProbeWrapperValue := 0;
  FProbeRowPersonId := 0;
  RunFailingScope(@FlushProbeAndRaise);
  // the witnesses first: the key WAS in the wrapper and in the row before
  // the rollback - otherwise the clear below proves nothing
  AssertTrue('the flush landed the key in the owner''s nullable wrapper',
    FProbeWrapperHasKey);
  AssertTrue('the wrapper carried a real key', FProbeWrapperValue > 0);
  AssertEquals('the owner''s row carried the wrapper''s key',
    FProbeWrapperValue, FProbeRowPersonId);
  AssertEquals('the rollback undid the person row', 0,
    DbScalar('select count(*) from uowperson'));
  AssertEquals('the rollback undid the order row', 0,
    DbScalar('select count(*) from uownullableorder'));
  AssertFalse('the rollback cleared the propagated key out of the wrapper',
    Order.PersonId.HasValue);
  // the restored statements are pending again: the retry repeats both
  // writes, and the target's new key re-propagates into the wrapper
  AssertEquals('the writes are queued again', 2, FSess.PendingCount);
  FSess.RunInTransaction(@JustFlush);
  P := DbScalar('select id from uowperson where name = ''Nullable Target''');
  AssertTrue('the person row is there again', P > 0);
  AssertEquals('the order row carries the retried person''s key', P,
    DbScalar('select personid from uownullableorder'));
  AssertTrue('the wrapper holds the retried key', Order.PersonId.HasValue);
  AssertEquals('the wrapper carries the retried key', P, Order.PersonId.Value);
  // the memberships keep the entities to the session's end; the person
  // dies with its last holder here
  NOpf.Entity := nil;
  Ctor.Free;
  Order.Free;
  FProbeOrder := nil;
end;

procedure TTestSessionUow.TestTrackedChildKeepsTargetBeforeOwner;
var
  InvoiceOpf: TInvoiceUowOpf;
  Person: TUowPerson;
  Line: TUowLine;
  Lines: TObjectList;
  Q: TdSQLdbQuery;
begin
  // the review's ordering shape: the to-many child was tracked BEFORE
  // the save queued its owner's write, and the owner's BelongsTo target
  // is an existing row. The queue holds [child, target, owner] by the
  // time the save is done, and the owner-before-child move used to put
  // the owner at the child's place - jumping it over the target: the
  // owner's dirty check ran before the target's write had propagated
  // the key into it, found no change and skipped the update - the
  // reference never landed. The pairs are dependencies now: the target
  // updates first, the owner's update runs on the key it propagated,
  // the child goes last
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uowinvoice (id integer primary key autoincrement, ' +
      'personid integer, total double)';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowline (id integer primary key autoincrement, ' +
      'invoiceid integer, qty integer)';
    Q.Execute;
    Q.SQL.Text := 'insert into uowperson (id, name) values (1, ''Parent'')';
    Q.Execute;
    Q.SQL.Text :=
      'insert into uowinvoice (id, personid, total) values (7, NULL, 50)';
    Q.Execute;
    Q.SQL.Text :=
      'insert into uowline (id, invoiceid, qty) values (20, NULL, 3)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  // the child is registered first: its entry sits ahead of everything
  // the save creates
  TLineUowOpf.Create(FSess);
  Line := TUowLine.Create;
  Line.Id := 20;
  Line.Qty := 3;
  FSess.Track(Line);
  InvoiceOpf := TInvoiceUowOpf.Create(FSess);
  InvoiceOpf.Entity.Id := 7;
  InvoiceOpf.Entity.Total := 50;
  Person := TUowPerson.Create;
  Person.Id := 1;
  Person.Name := 'Parent';
  InvoiceOpf.Entity.SetRelationValue('Person', Person);
  // the entity owns its relation values (FRelationValues.OwnsObjects):
  // the list and the line stay with the invoice, freed when the session
  // frees the OPF's entity
  Lines := TObjectList.Create(False);
  Lines.Add(Line);
  InvoiceOpf.Entity.SetRelationValue('Lines', Lines);
  InvoiceOpf.SaveWithRelations;
  FSess.Flush;
  AssertEquals('the invoice references the person', 1,
    DbScalar('select personid from uowinvoice where id = 7'));
  AssertEquals('the line carries the owner key', 7,
    DbScalar('select invoiceid from uowline where id = 20'));
end;

procedure TTestSessionUow.TestEventQueuedDeleteBehindNewEntryRuns;
var
  Q: TdSQLdbQuery;
begin
  // a write event that tracks a NEW entity and then requests the delete
  // of an OLD tracked one: the delete moves its entry to the end of the
  // queue - BEHIND the fresh entry, which the running Flush must skip
  // (it belongs to the next one). The walk used to stop at the first
  // such entry: the old delete never ran in this Flush, no error said
  // so, and an Apply would have committed without it. The walk skips
  // the next-flush entries now and reaches the delete
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'insert into uowperson (name) values (''Keeper''), (''Gone'')';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  FTracked := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(FTracked));
    // the first tracked row: dirty, its update fires the event
    FSess.Track(FTracked[0]);
    FTracked[0].Name := 'Changed';
    // the second tracked row: dirty too, but its event handler deletes it
    FSess.Track(FTracked[1]);
    FTracked[1].Name := 'Gone';
    FEventOld := FTracked[1];
    FEventNew := TUowPerson.Create;
    FEventNew.Name := 'Fresh';
    PersonOpf.OnUpdated := @TrackNewAndRemoveOldOnce;
    FCallbackCalls := 0;
    StartCounting;
    FSess.Flush;
    AssertEquals('the delete of the old row ran in this Flush', 1,
      SqlCount('DELETE'));
    AssertEquals('the old row is gone', 1,
      DbScalar('select count(*) from uowperson'));
    // the fresh person is a membership of the next Flush, the first row
    // a clean one after its update
    AssertEquals('the new person stays queued', 2, FSess.PendingCount);
  finally
    PersonOpf.OnUpdated := nil;
    FreeAndNil(FTracked);
  end;
end;

procedure TTestSessionUow.TestScopeRollbackRestoresFlushedInsert;
begin
  // codex review round 10: a scope that flushes and then fails rolls
  // its transaction back, the INSERT included. The flush had already
  // turned the entry into a clean membership, so a retry found nothing
  // to write and the row was lost. The rolled-back operation is
  // pending again
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  RunFailingScope(@FlushAndRaise);
  AssertPersonCount(0, 'the rollback undid the row');
  AssertEquals('the rolled-back insert is queued again', 1,
    FSess.PendingCount);
  StartCounting;
  FSess.RunInTransaction(@JustFlush);
  AssertEquals('the retry runs the INSERT', 1, SqlCount('INSERT'));
  AssertPersonCount(1, 'the row is in the database now');
  AssertTrue('the DB key lands in the queued entity', PersonOpf.Entity.Id > 0);
end;

procedure TTestSessionUow.TestScopeRollbackRestoresFlushedRelationWrite;
var
  OrderOpf: TUowOrderRelOpf;
  Person: TUowPerson;
  Q: TdSQLdbQuery;
begin
  // the relation-write shape of the scope rollback: the BelongsTo
  // child's insert carried the key hand-offs (the write context), and
  // the rollback's restore ADOPTED the context into the entry - the
  // entry had none of its own. The record freed the adopted context at
  // the journal's clear: the retry's propagation read freed memory, and
  // the retry died inside the executor. A context the entry adopts is
  // the entry's from then on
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
  OrderOpf := TUowOrderRelOpf.Create(FSess);
  Person := TUowPerson.Create;
  Person.Name := 'Parent';
  OrderOpf.Entity.Amount := 5;
  OrderOpf.Entity.SetRelationValue('Person', Person);
  OrderOpf.SaveWithRelations;
  RunFailingScope(@FlushAndRaise);
  AssertPersonCount(0, 'the rollback undid the person row');
  StartCounting;
  FSess.RunInTransaction(@JustFlush);
  AssertEquals('the retry repeats the person insert', 1,
    SqlCount('INSERT INTO uowperson'));
  AssertTrue('the person row is there again',
    DbScalar('select count(*) from uowperson where name = ''Parent''') = 1);
  AssertEquals('the order row is written again', 1,
    DbScalar('select count(*) from uoworder where amount = 5'));
end;

procedure TTestSessionUow.TestScopeRollbackRestoresFlushedUpdate;
var
  DbName: string;
  DbAmount: Double;
begin
  // the UPDATE is undone with the scope's transaction: the row carries
  // its old values again while the entity still carries the change, so
  // the registration is pending again and the retry writes it
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Commit;
  FSess.Deferred := True;
  FTracked := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(FTracked));
    FSess.Update(FTracked[0]);
    FTracked[0].Name := 'Later';
    RunFailingScope(@FlushAndRaise);
    LoadPersonFromDb(FTracked[0].Id, DbName, DbAmount);
    AssertEquals('the rollback undid the change', 'Waldir', DbName);
    AssertEquals('the rolled-back update is queued again', 1,
      FSess.PendingCount);
    StartCounting;
    FSess.RunInTransaction(@JustFlush);
    AssertEquals('the retry runs the UPDATE', 1, SqlCount('UPDATE'));
    AssertEquals('and nothing else', 1, ExecutedCount);
    LoadPersonFromDb(FTracked[0].Id, DbName, DbAmount);
    AssertEquals('Later', DbName);
    AssertPersonCount(1, 'still one row');
  finally
    FreeAndNil(FTracked);
  end;
end;

procedure TTestSessionUow.TestScopeRollbackRequeuesFlushedDelete;
begin
  // the DELETE is undone as well: the row is back, and so is its
  // lookup entry (the eviction journal) - and the delete itself is
  // queued again, the retry removes the row
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Commit;
  FSess.Deferred := True;
  FTracked := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(FTracked));
    FSess.Delete(FTracked[0]);
    RunFailingScope(@FlushAndRaise);
    AssertEquals('the rolled-back delete is queued again', 1,
      FSess.PendingCount);
    AssertEquals('the row is tracked again', 1, TrackedPersons);
    AssertPersonCount(1, 'the row is back');
    StartCounting;
    FSess.RunInTransaction(@JustFlush);
    AssertEquals('the retry runs the DELETE', 1, SqlCount('DELETE'));
    AssertPersonCount(0, 'the row is gone');
    AssertEquals('the executed delete left the queue', 0,
      FSess.PendingCount);
  finally
    FreeAndNil(FTracked);
  end;
end;

procedure TTestSessionUow.TestScopeRollbackKeepsUnflushedWork;
begin
  // a scope that fails without flushing wrote nothing: its rollback
  // undoes nothing of the queue, the pending work is still there
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  RunFailingScope(@RaiseOnly);
  AssertEquals('the unflushed insert is still queued', 1,
    FSess.PendingCount);
  StartCounting;
  FSess.RunInTransaction(@JustFlush);
  AssertEquals('the INSERT runs', 1, SqlCount('INSERT'));
  AssertPersonCount(1);
end;

procedure TTestSessionUow.TestScopeRollbackRestoresWritesBeforeFailedFlush;
var
  E1, E2, E3: TUowPerson;
begin
  // the usual shape of the failure: the scope is the flush itself and a
  // statement in the middle of it fails. The transaction rolls back
  // with the statements that ran before it, so those are pending again
  // as well - a retry of the scope writes the whole queue
  FSess.Deferred := True;
  PersonOpf; // the class must have its session OPF by registration time
  E1 := TUowPerson.Create;
  E2 := TUowPerson.Create;
  E3 := TUowPerson.Create;
  try
    E1.Name := 'First';
    E2.Name := 'Second';
    E3.Name := 'Third';
    FSess.Insert(E1);
    FSess.Insert(E2);
    FSess.Insert(E3);
    // the second statement (E2's insert) fails before it runs
    FPersonOpf.OnUpdating := @RaiseOnSecondCall;
    RunFailingScope(@JustFlush);
    FPersonOpf.OnUpdating := nil;
    AssertPersonCount(0, 'the rollback undid the first insert');
    AssertEquals('all three inserts are pending again', 3,
      FSess.PendingCount);
    StartCounting;
    FSess.RunInTransaction(@JustFlush);
    AssertEquals('the retry writes the whole queue', 3, SqlCount('INSERT'));
    AssertPersonCount(3);
    AssertTrue('E1 has its key', E1.Id > 0);
    AssertTrue('E2 has its key', E2.Id > 0);
    AssertTrue('E3 has its key', E3.Id > 0);
  finally
    // the caller's objects: the map owns their stub twins, not these
    E3.Free;
    E2.Free;
    E1.Free;
  end;
end;

procedure TTestSessionUow.TestJoinedScopeRollbackRestoresEarlierFlush;
begin
  // a scope that joins rolls back the whole ambient transaction, the
  // work flushed into it before the scope included: that is pending
  // again too
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Flush; // into the implicit transaction, outside any scope
  AssertTrue('the implicit transaction is open', FSess.InTransaction);
  AssertPersonCount(1, 'the row is written, not committed');
  RunFailingScope(@RaiseOnly);
  AssertPersonCount(0, 'the rollback undid the earlier flush');
  AssertEquals('its insert is pending again', 1, FSess.PendingCount);
  StartCounting;
  FSess.RunInTransaction(@JustFlush);
  AssertEquals('the INSERT runs again', 1, SqlCount('INSERT'));
  AssertPersonCount(1);
end;

procedure TTestSessionUow.TestScopeRollbackKeepsLaterDelete;
begin
  // a delete queued after the statement that wrote the entity stands:
  // the rolled-back insert leaves it nothing to delete, and the entity
  // is not written again
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  RunFailingScope(@FlushDeleteEntityAndRaise);
  AssertEquals('the delete is queued', 1, FSess.PendingCount);
  StartCounting;
  FSess.RunInTransaction(@JustFlush);
  AssertEquals('the entity is not inserted again', 0, SqlCount('INSERT'));
  AssertEquals('the delete runs', 1, SqlCount('DELETE'));
  AssertPersonCount(0);
  AssertEquals('nothing is left queued', 0, FSess.PendingCount);
end;

procedure TTestSessionUow.TestScopeRollbackDropsDeleteOfReregisteredEntity;
begin
  // the other way round: the scope ran a delete, and the entity was
  // registered again after it. That later registration stands - the
  // delete the rollback would re-queue gives way to it
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Commit;
  FSess.Deferred := True;
  FTracked := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(FTracked));
    FSess.Delete(FTracked[0]);
    RunFailingScope(@FlushUpdateWaldirAndRaise);
    AssertEquals('only the later registration is queued', 1,
      FSess.PendingCount);
    AssertEquals('the row is tracked again', 1, TrackedPersons);
    StartCounting;
    FSess.RunInTransaction(@JustFlush);
    AssertEquals('nothing changed, nothing is written', 0, ExecutedCount);
    AssertPersonCount(1, 'the row is back and stays');
  finally
    FreeAndNil(FTracked);
  end;
end;

procedure TTestSessionUow.TestRunInTransactionInsideWriteEventIsRefused;
begin
  // a scope started from a write event joins the transaction the
  // running flush writes into (statements already ran), and a failing
  // one rolls it back under the flush: the rows written so far are
  // gone while their entries close as executed. Refused before anything
  // runs, like Rollback and a second Flush from there; the error
  // surfaces like any other handler error
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FPersonOpf.OnUpdated := @ScopeOnce;
  try
    FSess.Flush;
    Fail('the scope inside the write event must be refused');
  except
    on E: EdOpf do
      AssertTrue('the refusal names the write event: ' + E.Message,
        Pos('write event', E.Message) > 0);
  end;
  AssertPersonCount(1,
    'the statement ran and its row is still there: no transaction was ' +
    'rolled back');
  // the refusal came from OnUpdated, after the statement: the write
  // counts as done, the entry is the membership of the inserted row -
  // not a pending insert
  AssertEquals('the inserted entity is a member of the queue', 1,
    FSess.PendingCount);
  StartCounting;
  FSess.Flush;
  AssertEquals('its INSERT is not replayed', 0, SqlCount('INSERT'));
end;

procedure TTestSessionUow.TestScopeRollbackLeavesDirectlyCommittedWork;
var
  A, B: TUowPerson;
begin
  // a commit through the connection directly does not tell the session.
  // The scope that then starts a transaction of its own finds none
  // active: what the journal still holds ran in one that ended, and is
  // not this scope's to put back - only its own rolled-back write is
  FSess.Deferred := True;
  PersonOpf; // the class must have its session OPF by registration time
  A := TUowPerson.Create;
  B := TUowPerson.Create;
  try
    A.Name := 'Waldir';
    FSess.Insert(A);
    FSess.Flush;
    FCon.Commit; // directly
    B.Name := 'Renat';
    FSess.Insert(B);
    RunFailingScope(@FlushAndRaise);
    AssertPersonCount(1, 'only the committed row is left');
    StartCounting;
    FSess.RunInTransaction(@JustFlush);
    AssertEquals('the committed row is not written again', 1,
      SqlCount('INSERT'));
    AssertPersonCount(2, 'Waldir and Renat');
  finally
    B.Free;
    A.Free;
  end;
end;

procedure TTestSessionUow.TestScopeRollbackLeavesWorkFlushedAfterDirectCommit;
var
  A, B: TUowPerson;
begin
  // the same with a scope that joins: the transaction it rolls back is
  // the one the flush after the direct commit started, and the records
  // of the ended one must be gone by then. Flush finds no transaction
  // active at its start and retires them there
  FSess.Deferred := True;
  PersonOpf; // see above
  A := TUowPerson.Create;
  B := TUowPerson.Create;
  try
    A.Name := 'Waldir';
    FSess.Insert(A);
    FSess.Flush;
    FCon.Commit; // directly
    B.Name := 'Renat';
    FSess.Insert(B);
    FSess.Flush; // starts the transaction the scope joins
    AssertTrue('the implicit transaction is open', FSess.InTransaction);
    RunFailingScope(@RaiseOnly);
    AssertPersonCount(1, 'only the committed row is left');
    StartCounting;
    FSess.RunInTransaction(@JustFlush);
    AssertEquals('the committed row is not written again', 1,
      SqlCount('INSERT'));
    AssertPersonCount(2, 'Waldir and Renat');
  finally
    B.Free;
    A.Free;
  end;
end;

procedure TTestSessionUow.TestJoinedScopeRollbackLeavesDirectlyCommittedWork;
var
  A: TUowPerson;
  Q: TdSQLdbQuery;
begin
  // the next transaction is opened by a statement of the caller's own,
  // not by a flush: no session call finds "no transaction active" in
  // between, so nothing retires the records of the committed one. The
  // scope joins that transaction and fails: only the records of the
  // transaction it rolls back may become pending again
  FSess.Deferred := True;
  PersonOpf; // the class must have its session OPF by registration time
  A := TUowPerson.Create;
  Q := TdSQLdbQuery.Create(FCon);
  try
    A.Name := 'Waldir';
    FSess.Insert(A);
    FSess.Flush;
    FCon.Commit; // directly
    Q.SQL.Text := 'select count(*) from uowperson';
    Q.Open; // opens the transaction the scope joins
    AssertTrue('the transaction of the statement is open', FSess.InTransaction);
    RunFailingScope(@RaiseOnly);
    StartCounting;
    FSess.RunInTransaction(@JustFlush);
    AssertEquals('the committed row is not written again', 0,
      SqlCount('INSERT'));
    AssertPersonCount(1, 'only the committed row is left');
  finally
    Q.Free;
    A.Free;
  end;
end;

procedure TTestSessionUow.TestFailingScopeRequeuesOnlyItsLastTransaction;
begin
  // a scope that commits through the connection directly and goes on:
  // the journal records of that transaction stay behind while the
  // scope runs - no session call retires them. It fails in its next
  // transaction, which is rolled back: that one's statements are
  // pending again. The committed one's are older than the transaction
  // just ended, and are not put back
  FSess.Deferred := True;
  PersonOpf; // the class must have its session OPF by registration time
  FScopeFirst := TUowPerson.Create;
  FScopeSecond := TUowPerson.Create;
  try
    FScopeFirst.Name := 'Waldir';
    FSess.Insert(FScopeFirst);
    RunFailingScope(@FlushCommitDirectFlushAndRaise);
    AssertPersonCount(1, 'only the committed row is left');
    StartCounting;
    FSess.RunInTransaction(@JustFlush);
    AssertEquals('the committed row is not written again', 1,
      SqlCount('INSERT'));
    AssertPersonCount(2, 'Waldir and Renat');
  finally
    FScopeSecond.Free;
    FScopeFirst.Free;
  end;
end;

procedure TTestSessionUow.TestScopeRollbackLeavesWorkCommittedFromWriteEvent;
var
  A, B: TUowPerson;
begin
  // a flush inside a scope, and an OnUpdated handler of it commits
  // through the connection directly, in the middle: the statement that
  // fired it ran in the transaction it committed, the ones after it -
  // in the next, which the insert of the next queued row opens. The
  // journal holds the records of both when the scope fails, and no
  // session call came in between to retire the committed one's: the
  // scope puts back the records of the transaction it rolls back
  // alone. So each stamp is read right after its statement, before
  // the event
  FSess.Deferred := True;
  PersonOpf; // the class must have its session OPF by registration time
  A := TUowPerson.Create;
  B := TUowPerson.Create;
  try
    PersonOpf.OnUpdated := @CommitOnce;
    A.Name := 'Waldir';
    FSess.Insert(A);
    B.Name := 'Renat';
    FSess.Insert(B);
    RunFailingScope(@FlushAndRaise);
    AssertPersonCount(1, 'the first row was committed, the second not');
    StartCounting;
    FSess.RunInTransaction(@JustFlush);
    AssertEquals('the committed row is not written again', 1,
      SqlCount('INSERT'));
    AssertPersonCount(2, 'Waldir and Renat');
  finally
    PersonOpf.OnUpdated := nil;
    B.Free;
    A.Free;
  end;
end;

procedure TTestSessionUow.TestScopeRollbackLeavesWhatItsBodyCommitted;
begin
  // the body of the failing scope committed its transaction itself,
  // through the connection directly, and failed with none open: the
  // scope rolls nothing back then, and nothing of that transaction may
  // come back - a failing scope puts back the transaction it ends
  // alone. The body's own commit is invisible from outside the scope,
  // so the session watches whether a transaction was still open when
  // the body failed
  FSess.Deferred := True;
  PersonOpf; // the class must have its session OPF by registration time
  FScopeFirst := TUowPerson.Create;
  try
    FScopeFirst.Name := 'Waldir';
    FSess.Insert(FScopeFirst);
    RunFailingScope(@FlushCommitDirectAndRaise);
    AssertPersonCount(1, 'the committed row is left');
    StartCounting;
    FSess.RunInTransaction(@JustFlush);
    AssertEquals('the committed row is not written again', 0,
      SqlCount('INSERT'));
    AssertPersonCount(1, 'Waldir');
  finally
    FScopeFirst.Free;
  end;
end;

procedure TTestSessionUow.TestScopeRollbackRestoresInsertBeforeItsUpdate;
var
  DbName: string;
  DbAmount: Double;
begin
  // two statements for one entry in the transaction: the insert, then
  // the dirty update of the entity edited after it. The rollback undoes
  // both, last first, so the entry ends as the pending insert it was -
  // an update left pending would run against a row that is not there
  FSess.Deferred := True;
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  RunFailingScope(@FlushEditAndFlushAndRaise);
  AssertPersonCount(0, 'the rollback undid both statements');
  StartCounting;
  FSess.RunInTransaction(@JustFlush);
  AssertEquals('the retry inserts', 1, SqlCount('INSERT'));
  AssertEquals('and does not update', 0, SqlCount('UPDATE'));
  LoadPersonFromDb(PersonOpf.Entity.Id, DbName, DbAmount);
  AssertEquals('the insert wrote the current values', 'Later', DbName);
  AssertPersonCount(1, 'one row');
end;

procedure TTestSessionUow.TestFreeingOpfDropsItsExecutedWork;
var
  Q: TdSQLdbQuery;
  OrderOpf: TOrderUowOpf;
  E: TUowOrder;
begin
  // an executed delete is parked in the journal while its transaction
  // is open, waiting for its outcome. A rollback would put it back into
  // the queue, to call the OPF it came from: an OPF freed before must
  // take that work with it, like the work it never executed
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer, amount double)';
    Q.Execute;
    Q.SQL.Text := 'insert into uoworder (id, personid, amount) ' +
      'values (1, 1, 10)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  OrderOpf := TOrderUowOpf.Create(FSess);
  E := TUowOrder.Create;
  try
    E.Id := 1;
    FSess.Delete(E);
    FSess.StartTransaction;
    FSess.Flush; // the DELETE ran; its entry sits in the journal
    AssertOrderCount(0, 'the row is deleted in the open transaction');
    OrderOpf.Free; // the OPF dies before the transaction ends
    RunFailingScope(@RaiseOnly); // joins, and rolls everything back
    AssertOrderCount(1, 'the rollback brought the row back');
    AssertEquals('the dying OPF took its executed work with it', 0,
      FSess.PendingCount);
  finally
    E.Free;
  end;
end;

procedure TTestSessionUow.TestSharedListElementOutlivesItsFirstList;
var
  Q: TdSQLdbQuery;
  RelOpf: TUowPersonRelOpf;
  Person1, Person2: TUowPerson;
  Tag: TUowTag;
  Tags1, Tags2: TObjectList;
  Ctor: TUowPerson; // the constructor entity the Entity := assignment replaces
begin
  // the review's list-element shape: one Tag instance sits in TWO
  // holders' to-many lists, and the first holder dies. The registry
  // used to retain the LIST objects only: the first person's death
  // freed its list, the owning list freed the Tag, and the second
  // person's list kept a freed element - its death freed the Tag
  // again. A list that owns its children hands them to the registry
  // now (see dRetainRelationValue): the Tag lives until its LAST
  // holder dies, and the lists themselves are the registry's from
  // their first retain - the test frees none of them
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table uowtags (id integer primary key, name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table uowpersontags (personid integer not null, ' +
      'tagid integer not null, primary key (personid, tagid))';
    Q.Execute;
    Q.SQL.Text := 'insert into uowtags (id, name) values (1, ''shared'')';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  FSess.Deferred := True;
  Tag := TUowTag.Create;
  Tag.Id := 1;
  Tag.Name := 'shared';
  Tags1 := TObjectList.Create; // the owning list a caller would build
  Tags1.Add(Tag);
  Tags2 := TObjectList.Create;
  Tags2.Add(Tag);
  Person1 := TUowPerson.Create;
  Person1.Name := 'first';
  Person1.SetRelationValue('Tags', Tags1);
  Person2 := TUowPerson.Create;
  Person2.Name := 'second';
  Person2.SetRelationValue('Tags', Tags2);
  RelOpf := TUowPersonRelOpf.Create(FSess);
  Ctor := RelOpf.Entity; // the swap below takes no ownership of it
  RelOpf.Entity := Person1;
  RelOpf.SaveWithRelations;
  RelOpf.Entity := Person2;
  RelOpf.SaveWithRelations;
  FSess.RunInTransaction(@JustFlush);
  AssertEquals('both link rows were written', 2,
    DbScalar('select count(*) from uowpersontags'));
  AssertEquals('the tag row lives on, written once', 1,
    DbScalar('select count(*) from uowtags'));
  // the holders die: the first death releases its list (and the
  // elements its entry took over stay alive through the second list's
  // entry), the second death is the Tag's last release - freed once,
  // or heaptrc reports the double
  RelOpf.Entity := nil;
  Ctor.Free;
  Person1.Free;
  Person2.Free;
  AssertEquals('the rows stand after both holders died', 2,
    DbScalar('select count(*) from uowpersontags'));
end;

procedure TTestSessionUow.TestRollbackClearsPropagatedReference;
var
  Raw: TSQLConnector;
  Q: TdSQLdbQuery;
  RelOpf: TUowOrderRelOpf;
  Order: TUowOrder;
  Person: TUowPerson;
  Ctor: TUowOrder; // the constructor entity the Entity := assignment replaces
  P: Int64;
begin
  // the review's rollback gap: the Flush propagated the saved person's
  // key into the order's unset personid, then the scope rolled back -
  // the rows went, the KEY STAYED on the order. The retry repeated the
  // person insert (a new key), the propagation filled nothing (the
  // reference was set), and the order's row carried the rolled-back
  // row's key: with the foreign keys enforced the retry fails loudly,
  // without them it writes a dangling reference. The rollback clears
  // the fills now, the retry re-propagates the new key
  Raw := FCon.Broker.Connection as TSQLConnector;
  FCon.Disconnect;
  Raw.Params.Add('foreign_keys=ON');
  FCon.Connect;
  Q := TdSQLdbQuery.Create(FCon);
  try
    // the reconnect opened a fresh in-memory database: the fixture
    // tables of SetUp are gone, the schema comes back here
    Q.SQL.Text :=
      'create table uowperson (id integer primary key autoincrement, ' +
      'name varchar(100), amount double)';
    Q.Execute;
    Q.SQL.Text :=
      'create table uoworder (id integer primary key autoincrement, ' +
      'personid integer not null references uowperson(id), amount double)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if FCon.InTransaction then
    FCon.Commit;
  AssertEquals('the foreign keys are enforced', 1,
    DbScalar('PRAGMA foreign_keys'));
  FSess.Deferred := True;
  Person := TUowPerson.Create;
  Person.Name := 'Shared';
  Order := TUowOrder.Create;
  Order.Amount := 1;
  Order.SetRelationValue('Person', Person);
  RelOpf := TUowOrderRelOpf.Create(FSess);
  Ctor := RelOpf.Entity; // the swap below takes no ownership of it
  RelOpf.Entity := Order;
  RelOpf.SaveWithRelations;
  // the flush runs inside a scope that fails: the person's and the
  // order's rows are written, then the rollback takes them back
  RunFailingScope(@FlushAndRaise);
  AssertEquals('the rollback undid the person row', 0,
    DbScalar('select count(*) from uowperson'));
  AssertEquals('the rollback undid the order row', 0,
    DbScalar('select count(*) from uoworder'));
  AssertEquals('the rollback cleared the propagated reference', 0,
    Order.PersonId);
  // the restored statements are pending again: the retry repeats both
  // writes, and the person's new key re-propagates into the order
  AssertEquals('the writes are queued again', 2, FSess.PendingCount);
  FSess.RunInTransaction(@JustFlush);
  P := DbScalar('select id from uowperson where name = ''Shared''');
  AssertTrue('the person row is there again', P > 0);
  AssertEquals('the order row carries the retried person''s key', P,
    DbScalar('select personid from uoworder'));
  AssertEquals('the reference holds the retried key', P, Order.PersonId);
  // the memberships keep the entities to the session's end; the person
  // dies with its last holder here
  RelOpf.Entity := nil;
  Ctor.Free;
  Order.Free;
end;

procedure TTestSessionUow.ApplyAndRaise;
begin
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  FSess.Apply; // ends the transaction the scope is responsible for
  raise EUowCallback.Create('abort the scope');
end;

{ A scope over an implicit transaction, and one over an explicit one }

procedure TTestSessionUow.TestRunInTransactionAfterReadCommits;
var
  L: TPersonUowOpf.TEntities;
begin
  // the trap of dOPF 4.0 at the session: a read left SQLdb's implicit
  // transaction open - nobody's. The scope joined it and left it open on
  // success, as if an owner would commit it, and took itself for a joined
  // scope: nothing was committed and the eviction stayed restorable. The
  // scope adopts the implicit transaction and commits it, the journals
  // follow as for a transaction of its own: the eviction is final
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  PersonOpf.Entity.Name := 'Renat';
  PersonOpf.Add;
  FSess.Commit;
  FTracked := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(FTracked));
    AssertEquals('both rows are tracked', 2, TrackedPersons);
    AssertTrue('the read left the implicit transaction open',
      FSess.InTransaction);
    AssertFalse(FSess.Connection.ExplicitTransaction);
    FSess.RunInTransaction(@RemoveFirstTracked);
    AssertFalse('the scope committed the transaction it adopted',
      FSess.InTransaction);
    AssertEquals('the deleted row is not tracked anymore', 1,
      TrackedPersons);
    AssertPersonCount(1, 'one row is left');
    // the eviction is final: a later rollback restores only its own delete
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

procedure TTestSessionUow.TestJoinedScopeLeavesEvictionToOwner;
begin
  // an explicit transaction has an owner: the scope joins it, and the
  // outcome of its delete is the owner's - back on the owner's rollback,
  // final on the owner's commit
  PersonOpf.Entity.Name := 'Waldir';
  PersonOpf.Add;
  PersonOpf.Entity.Name := 'Renat';
  PersonOpf.Add;
  FSess.Commit;
  FTracked := TPersonUowOpf.TEntities.Create;
  try
    AssertTrue(PersonOpf.List(FTracked));
    AssertEquals('both rows are tracked', 2, TrackedPersons);
    FSess.Commit; // close the read's transaction: the owner opens its own
    FSess.StartTransaction;
    FSess.RunInTransaction(@RemoveFirstTracked);
    AssertTrue('the scope left the transaction to its owner',
      FSess.InTransaction);
    AssertTrue(FSess.Connection.ExplicitTransaction);
    AssertEquals('the row is deleted, not final yet', 1, TrackedPersons);
    FSess.Rollback; // the owner rolls back
    AssertEquals('the eviction comes back with the owner''s rollback', 2,
      TrackedPersons);
    AssertPersonCount(2);
    FSess.StartTransaction;
    FSess.RunInTransaction(@RemoveFirstTracked);
    FSess.Commit; // the owner commits
    AssertEquals('the eviction is final after the owner''s commit', 1,
      TrackedPersons);
    AssertPersonCount(1);
  finally
    FreeAndNil(FTracked);
  end;
end;

procedure TTestSessionUow.TestScopeLeavesWhatItsBodyApplied;
begin
  // the README FAQ: an Apply inside the scope - the session's is Flush +
  // Commit - ends the transaction the scope is responsible for. The
  // scope's rollback after the failure then has nothing to undo, and
  // nothing is put back into the queue
  RunFailingScope(@ApplyAndRaise);
  AssertPersonCount(1, 'what the Apply committed is committed for good');
  AssertEquals('nothing is queued again', 0, FSess.PendingCount);
end;

initialization
  RegisterTest(TTestSessionUow);
end.
