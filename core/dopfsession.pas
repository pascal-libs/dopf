(*
  Copyright (C) 2025 Renat Suleymanov

  See the file LICENSE.txt, included in this distribution,
  for details about the copyright.

  This library is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
*)

unit dOpfSession;
{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, FGL, dClasses, dOpf;

type
  { TdIdentityMap - the identity map of a session (IdOpfIdentityMap): one
    live instance per database row per session, keyed by entity class plus
    the framed primary-key tuple of the row (dFrameKeyComponent). Two
    structures carry the contract:

    - the lookup: per entity class a sorted, case-sensitive key list whose
      Objects are the instances - Find is a binary search and a second
      Track of one key is caught as the invariant break it is;
    - the storage: an owning list of every tracked instance, freed when
      the session dies. Eviction removes a lookup entry only - the
      instance stays in the storage, so references handed out before keep
      pointing at a live object.

    The map is a component on purpose: TComponent's interface refcounting
    is disabled, so the OPFs can hold it as an IdOpfIdentityMap reference
    while the session alone owns its lifetime. }
  TdIdentityMap = class(TdComponent, IdOpfIdentityMap)
  private type
    // The lookup of one entity class. Fields only - the constructor and
    // the key list setup live in TdIdentityMap.EntryOf
    TClassEntry = class
      EntityClass: TClass;
      Keys: TStringList; // sorted + exact; Objects[I] = tracked instance
    end;
    TClassEntries = specialize TFPGObjectList<TClassEntry>;
    TInstances = specialize TFPGObjectList<TObject>;
  private
    FEntries: TClassEntries;  // one lookup per entity class, owns the lists
    FStorage: TInstances;     // owns every tracked instance until session end
    // The lookup of AClass or nil; with ACreate it is created on first
    // use (sorted, case-sensitive, duplicates refused at the list level)
    function EntryOf(AClass: TClass; ACreate: Boolean): TClassEntry;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    function FindInstance(AClass: TClass; const AKey: string): TObject;
    procedure TrackInstance(AClass: TClass; const AKey: string;
      AInstance: TObject);
    procedure TrackUnidentified(AInstance: TObject);
    procedure EvictInstance(AClass: TClass; const AKey: string);
    function TrackedCount(AClass: TClass): Integer;
  end;

  { TdWorkKind - what a queued unit of work carries: the persistent
    dirty-check membership (wkTrack, written at Flush when the values
    differ from the snapshot) and the one-shot operations (wkInsert /
    wkUpdate / wkDelete, executed at Flush and then demoted - insert and
    update into a fresh wkTrack with a new snapshot, delete into nothing). }
  TdWorkKind = (wkTrack, wkInsert, wkUpdate, wkDelete);

  { TdWorkEntry - one queued unit of work: the entity instance (not owned
    - the identity map owns every tracked instance, entries only refer to
    them), its class (the session resolves the executing OPF by it at
    Flush) and the values snapshot the dirty check compares against. The
    flags carry the Add/Modify/Remove arguments captured at enqueue time. }
  TdWorkEntry = class
    Kind: TdWorkKind;
    EntityClass: TClass;
    Entity: TObject;
    // published values at dirty-check registration ('' until the dirty
    // check fills it in, see Flush); a delete entry keeps none
    Snapshot: string;
    IgnorePK: Boolean;    // the Add/Modify AIgnorePrimaryKeys flag
    IgnoreProps: Boolean; // the Remove AIgnoreProperties flag
  end;

  { TdWorkTargetFunc - the executor lookup Flush is given: the session
    resolves an entity class to the cached session OPF's IdOpfWorkTarget. }
  TdWorkTargetFunc = function(AClass: TClass): IdOpfWorkTarget of object;

  { TdUnitOfWork - the session's deferred-write queue (IdOpfWorkQueue):
    the write half of the unit of work, living next to the identity map.
    One entry per entity instance: an explicit operation (insert / update
    / delete) replaces a pending one, Track only fills a gap (it must not
    cancel a queued write), and delete of a still-unwritten insert drops
    the entry - the row never reached the database. Flush executes the
    queue in phases, inserts before updates before deletes, and is given
    the OPF resolver by the session (the entries name entity classes, the
    session owns the cached OPFs). }
  TdUnitOfWork = class(TdComponent, IdOpfWorkQueue)
  private
    FEntries: specialize TFPGObjectList<TdWorkEntry>; // owns the entries
    FDeferred: Boolean;
    // The entry of AEntity or nil; with ACreate the (tracked, empty
    // snapshot) entry is added when no operation is queued for it yet
    function EntryOf(AEntity: TObject; AClass: TClass;
      ACreate: Boolean): TdWorkEntry;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    function GetDeferred: Boolean;
    procedure SetDeferred(AValue: Boolean);
    procedure EnqueueTrack(AEntity: TObject; AClass: TClass);
    procedure EnqueueInsert(AEntity: TObject; AClass: TClass;
      AIgnorePK: Boolean);
    procedure EnqueueUpdate(AEntity: TObject; AClass: TClass;
      AIgnorePK: Boolean);
    procedure EnqueueDelete(AEntity: TObject; AClass: TClass;
      AIgnoreProps: Boolean);
    // Drops every entry (session Rollback: the database work is undone,
    // the queue must not replay it); the entity instances stay with the
    // identity map
    procedure Clear;
    // Executes the queue in phases: the queued inserts, then the
    // dirty-checked entities (only those whose current values differ
    // from their registration snapshot), then the deletes. A phase sees
    // the entries queued before it started - work enqueued by the events
    // of a flushed write waits for the next Flush. A failed statement
    // aborts the Flush; the queue keeps what did not run yet
    procedure Flush(AResolve: TdWorkTargetFunc);
    // How many entities are queued (tracked memberships included - tests,
    // diagnostics)
    function PendingCount: Integer;
    property Deferred: Boolean read FDeferred write FDeferred;
  end;

  { TdGSession - the unit of work: one owner of the OPF instances a piece
    of business code needs, plus the transaction scope they run in.

    Create it over a TdGConnection specialization (TdSQLdbConnector for
    the SQLdb broker) and reach the typed OPF through the broker's
    session OPF class - FPC 3.2.2 has no generic methods and no way to
    repeat a class-constrained generic routine forward, so the typed
    entry point is a specialization alias of TdGSQLdbSessionOpf
    (in dSQLdbBroker), constructed from the session:

      type
        TPersonOpf = specialize TdGSQLdbSessionOpf<TPerson>;
      ...
      Sess := TdSQLdbSession.Create(Con);
      try
        pers := TPersonOpf.Create(Sess);
        pers.Entity.Name := 'Waldir';
        pers.Add;
        Sess.Commit;
      finally
        Sess.Free; // frees every OPF it handed out
      end;

    Ownership (the contract in force, documented in the README):

    - The session is the ONLY owner of the OPFs it hands out: it frees
      them when it dies, no matter what happened to the connection first.
      The OPFs are created ownerless (never registered as connection
      children), so a connection destroyed before the session cannot
      free them behind the session's back either.
    - The connection itself is NOT owned: the session watches it through
      a free notification. When the connection dies the cached OPFs are
      dropped with it (they reference the dead connection) and every
      later call on the session raises EdOpf - a dead session answers,
      it does not dangle.
    - An OPF freed early by the caller is dropped from the cache through
      the same notification; the cache never holds a freed object.

    The session also carries the identity map (TdIdentityMap below): one
    OPF per entity class per session is the single place a session can
    route "the entity of key K" through, and the OPFs receive the map in
    their constructors (see the broker's session OPF classes), so every
    load of one row resolves to one instance until the session dies. }
  generic TdGSession<TConnection> = class(TdComponent)
  private type
    // Non-owning on purpose: every cached OPF notifies the session of its
    // death (opRemove), so the session must never free an object through
    // the list while that object is inside its own destructor. All frees
    // happen by hand, with the entry removed from the list first.
    TOpfs = specialize TFPGObjectList<TComponent>;
  private
    FConnection: TConnection;
    // False once the connection reported its destruction (or was nil from
    // the start): the session is dead then and every call raises
    FConnectionValid: Boolean;
    FClasses: TList; // the entity class of FOpfs[I], by identity
    FOpfs: TOpfs;    // the cached OPFs, owned here
    // The identity map: every row loaded or added through this session's
    // OPFs resolves to one tracked instance, owned here until the session
    // dies (freed after the OPFs, whose interface references die with
    // them). The OPFs receive it in their constructors, see the broker's
    // session OPF classes
    FIdentityMap: TdIdentityMap;
    // The deferred-write queue: while Deferred is on, the session OPFs
    // enqueue their Add/Modify/Remove calls here instead of running SQL,
    // and Flush/Apply replay the queue (in phases, dirty-checked). The
    // OPFs receive it in their constructors next to the identity map.
    // Unflushed work is discarded when the session dies, like the writes
    // of an uncommitted transaction
    FWork: TdUnitOfWork;
    function IndexOfOpf(AClass: TClass): Integer;
    function GetConnection: TConnection;
    // FPC converts object->interface in an assignment only, not in a
    // property read specifier, so the queue leaves through this getter
    function GetWorkQueue: IdOpfWorkQueue;
    function GetDeferred: Boolean;
    procedure SetDeferred(AValue: Boolean);
    function GetPendingCount: Integer;
    // The TdUnitOfWork.Flush resolver: the cached session OPF of AClass
    // as the write executor, or an EdOpf error naming the class
    function FindWorkTarget(AClass: TClass): IdOpfWorkTarget;
    // Removes the cache entry of Index and frees its OPF; the entry goes
    // out before the object dies, so the opRemove notification the dying
    // OPF sends finds an empty slot instead of a live entry to free again
    procedure DropOpf(AIndex: Integer);
  public
    // The session owns itself (the component owner is nil): free it when
    // the unit of work ends, the connection may live on for the next one
    constructor Create(AConnection: TConnection); reintroduce;
    destructor Destroy; override;
    procedure Notification(AComponent: TComponent;
      AOperation: TOperation); override;
    // The cached OPF of AClass or nil - the lookup behind the broker's
    // typed accessor routines (public so those routines, living in other
    // units, can build on it)
    function FindOpf(AClass: TClass): TComponent;
    // Takes ownership of AOpf as the OPF of AClass; raises EdOpf when the
    // class is already cached
    procedure AddOpf(AClass: TClass; AOpf: TComponent);
    // Raises EdOpf when the session's connection is gone (or never was).
    // Public because the broker's session OPF constructors call it FIRST,
    // before they touch Connection - a dead session must answer, not
    // build an OPF over a dangling connection
    procedure RequireConnection;
    procedure StartTransaction;
    procedure Commit;
    procedure Rollback;
    function InTransaction: Boolean;
    procedure RunInTransaction(AProc: TdTransactionProc);
    // The deferred writes: an entity registered here is written at Flush,
    // not at call time. Track turns the dirty check on for it (a snapshot
    // of its published values is taken NOW - register first, then edit);
    // Insert/Update/Delete queue the one-shot operations (a deferred
    // session OPF does the same on its Add/Modify/Remove calls). The
    // entity's class must have a session OPF by Flush time
    procedure Track(AEntity: TObject);
    procedure Insert(AEntity: TObject);
    procedure Update(AEntity: TObject);
    procedure Delete(AEntity: TObject);
    // Executes the queue: inserts, then the dirty-checked entities (only
    // those whose values differ from their registration snapshot), then
    // the deletes. Flush runs no transaction management of its own - the
    // transaction model of the connection applies unchanged (an implicit
    // transaction carries the writes, StrictTransactions still requires
    // the explicit one)
    procedure Flush;
    // Flush + Commit: replays the queue and commits the transaction.
    // Nothing flushed and no transaction active is an EdOpf error, not a
    // silent no-op
    procedure Apply;
    // Checked: after the connection died this raises like every other
    // call, the dangling reference never leaks out of the session
    property Connection: TConnection read GetConnection;
    // The session's identity map: one live instance per database row per
    // session (see TdIdentityMap). The broker's session OPF constructors
    // hand it to every OPF they create; loads return tracked instances,
    // the session owns them until it dies
    property IdentityMap: TdIdentityMap read FIdentityMap;
    // The session's work queue as the OPFs see it: the broker's session
    // OPF constructors hand it to every OPF they create next to the
    // identity map
    property WorkQueue: IdOpfWorkQueue read GetWorkQueue;
    // While True, the session OPFs defer their Add/Modify/Remove calls
    // into the queue (Flush/Apply replay them); False keeps the vanilla
    // immediate writes. Checked at every write call, so flipping it
    // takes effect for every session OPF at once
    property Deferred: Boolean read GetDeferred write SetDeferred;
    // How many entities are queued (tracked memberships included - tests,
    // diagnostics)
    property PendingCount: Integer read GetPendingCount;
  end;

implementation

uses
  dUtils; // the values snapshots of the dirty check

{ TdIdentityMap }

constructor TdIdentityMap.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FEntries := TClassEntries.Create(True);
  FStorage := TInstances.Create(True);
end;

destructor TdIdentityMap.Destroy;
var
  I: Integer;
begin
  // the entries own their key lists but have no destructor of their own
  // (fields only), so the lists go here; the entries themselves and the
  // tracked instances are freed by the two owning lists
  for I := 0 to FEntries.Count - 1 do
    FEntries[I].Keys.Free;
  FEntries.Free;
  FStorage.Free;
  inherited Destroy;
end;

function TdIdentityMap.EntryOf(AClass: TClass; ACreate: Boolean): TClassEntry;
var
  I: Integer;
  Entry: TClassEntry;
begin
  for I := 0 to FEntries.Count - 1 do
    if FEntries[I].EntityClass = AClass then
      Exit(FEntries[I]);
  if not ACreate then
    Exit(nil);
  // a first track of the class builds its lookup: sorted and exact
  // (keys compare case-sensitively, like SQLite TEXT / PostgreSQL),
  // dupError at the list level backs the one-instance-per-row invariant
  Entry := TClassEntry.Create;
  Entry.EntityClass := AClass;
  Entry.Keys := TStringList.Create;
  Entry.Keys.CaseSensitive := True;
  Entry.Keys.Sorted := True;
  Entry.Keys.Duplicates := dupError;
  FEntries.Add(Entry);
  Result := Entry;
end;

function TdIdentityMap.FindInstance(AClass: TClass;
  const AKey: string): TObject;
var
  Entry: TClassEntry;
  Idx: Integer;
begin
  Result := nil;
  Entry := EntryOf(AClass, False);
  if (Entry <> nil) and Entry.Keys.Find(AKey, Idx) then
    Result := Entry.Keys.Objects[Idx];
end;

procedure TdIdentityMap.TrackInstance(AClass: TClass; const AKey: string;
  AInstance: TObject);
var
  Entry: TClassEntry;
begin
  if AInstance = nil then
    raise EdOpf.Create('Identity map must not track nil.');
  if AKey = '' then
  begin
    // defensive: callers resolve the key before tracking - an empty one
    // means the row had no identity
    TrackUnidentified(AInstance);
    Exit;
  end;
  if FindInstance(AClass, AKey) <> nil then
    raise EdOpf.CreateFmt(
      'Identity map already tracks %s key "%s": one instance per row.',
      [AClass.ClassName, AKey]);
  Entry := EntryOf(AClass, True);
  Entry.Keys.AddObject(AKey, AInstance);
  FStorage.Add(AInstance);
end;

procedure TdIdentityMap.TrackUnidentified(AInstance: TObject);
begin
  if AInstance = nil then
    raise EdOpf.Create('Identity map must not track nil.');
  FStorage.Add(AInstance);
end;

procedure TdIdentityMap.EvictInstance(AClass: TClass; const AKey: string);
var
  Entry: TClassEntry;
  Idx: Integer;
begin
  Entry := EntryOf(AClass, False);
  if (Entry <> nil) and Entry.Keys.Find(AKey, Idx) then
    // only the lookup entry goes: the instance stays in the storage
    // until the session dies, references handed out keep pointing at it
    Entry.Keys.Delete(Idx);
end;

function TdIdentityMap.TrackedCount(AClass: TClass): Integer;
var
  Entry: TClassEntry;
begin
  Entry := EntryOf(AClass, False);
  if Entry = nil then
    Result := 0
  else
    Result := Entry.Keys.Count;
end;

{ TdUnitOfWork }

constructor TdUnitOfWork.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FEntries := specialize TFPGObjectList<TdWorkEntry>.Create(True);
end;

destructor TdUnitOfWork.Destroy;
begin
  FEntries.Free; // owns the entries; the entities stay with the map
  inherited Destroy;
end;

function TdUnitOfWork.EntryOf(AEntity: TObject; AClass: TClass;
  ACreate: Boolean): TdWorkEntry;
var
  I: Integer;
begin
  for I := 0 to FEntries.Count - 1 do
    if FEntries[I].Entity = AEntity then
      Exit(FEntries[I]);
  if not ACreate then
    Exit(nil);
  Result := TdWorkEntry.Create;
  Result.Kind := wkTrack;
  Result.Entity := AEntity;
  Result.EntityClass := AClass;
  // the values snapshot lands here with the dirty check (Flush), a
  // delete entry keeps none
  Result.Snapshot := '';
  FEntries.Add(Result);
end;

function TdUnitOfWork.GetDeferred: Boolean;
begin
  Result := FDeferred;
end;

procedure TdUnitOfWork.SetDeferred(AValue: Boolean);
begin
  FDeferred := AValue;
end;

procedure TdUnitOfWork.EnqueueTrack(AEntity: TObject; AClass: TClass);
var
  E: TdWorkEntry;
begin
  if AEntity = nil then
    raise EdOpf.Create('Track: the entity is not assigned.');
  // tracking only fills a gap: an entry with a pending operation keeps
  // it (a queued write must not be cancelled by a later Track)
  E := EntryOf(AEntity, AClass, True);
  // a new membership snapshots the values NOW: what changes after this
  // call is the dirt the flush writes (register first, then edit). An
  // insert entry re-snapshots at its execution, an explicit update keeps
  // its own baseline, so only a fresh membership takes one here
  if E.Snapshot = '' then
    E.Snapshot := dSnapshotValues(AEntity);
end;

procedure TdUnitOfWork.EnqueueInsert(AEntity: TObject; AClass: TClass;
  AIgnorePK: Boolean);
var
  E: TdWorkEntry;
begin
  if AEntity = nil then
    raise EdOpf.Create('Insert: the entity is not assigned.');
  E := EntryOf(AEntity, AClass, True);
  E.Kind := wkInsert;
  E.IgnorePK := AIgnorePK;
  E.IgnoreProps := False;
  // no snapshot at enqueue time: the flush re-snapshots after the row
  // is in (the generated primary key included)
end;

procedure TdUnitOfWork.EnqueueUpdate(AEntity: TObject; AClass: TClass;
  AIgnorePK: Boolean);
var
  E: TdWorkEntry;
begin
  if AEntity = nil then
    raise EdOpf.Create('Update: the entity is not assigned.');
  E := EntryOf(AEntity, AClass, True);
  // an update of a row this session has not inserted yet stays an
  // insert: the flush would run the UPDATE against a missing row, while
  // the insert already carries the current values
  if E.Kind = wkInsert then
    Exit;
  E.Kind := wkUpdate;
  E.IgnorePK := AIgnorePK;
  E.IgnoreProps := False;
  // a fresh registration snapshots the values now (register first, then
  // edit); an existing membership keeps its baseline snapshot, so the
  // dirt measured at the flush is the dirt since it was first registered
  if E.Snapshot = '' then
    E.Snapshot := dSnapshotValues(AEntity);
end;

procedure TdUnitOfWork.EnqueueDelete(AEntity: TObject; AClass: TClass;
  AIgnoreProps: Boolean);
var
  I: Integer;
  E: TdWorkEntry;
begin
  if AEntity = nil then
    raise EdOpf.Create('Delete: the entity is not assigned.');
  E := EntryOf(AEntity, AClass, False);
  if E = nil then
  begin
    // a delete of a row this session has not inserted is a no-op:
    // nothing to queue, nothing to remember
    Exit;
  end;
  if E.Kind = wkInsert then
  begin
    // insert-then-delete of the same new entity: the row never reached
    // the database, the whole entry goes
    I := FEntries.IndexOf(E);
    FEntries.Delete(I);
    Exit;
  end;
  E.Kind := wkDelete;
  E.IgnoreProps := AIgnoreProps;
  // a delete carries no values baseline
  E.Snapshot := '';
end;

procedure TdUnitOfWork.Clear;
begin
  // the entries are owned; the entity instances they reference stay
  // with the identity map
  FEntries.Clear;
end;

procedure TdUnitOfWork.Flush(AResolve: TdWorkTargetFunc);
var
  E: TdWorkEntry;
  I, N: Integer;
  Phase: array of TdWorkEntry;
  Target: IdOpfWorkTarget;
begin
  if not Assigned(AResolve) then
    raise EdOpf.Create('Flush: the OPF resolver is not assigned.');

  // every phase executes the entries queued before it started (captured
  // into Phase first): work enqueued by the events of a flushed write
  // belongs to the next Flush

  // inserts first: the later phases see their rows, and each inserted
  // entity joins the dirty-check set with its values as they are now
  // (the generated primary key included)
  N := 0;
  SetLength(Phase, FEntries.Count);
  for I := 0 to FEntries.Count - 1 do
    if FEntries[I].Kind = wkInsert then
    begin
      Phase[N] := FEntries[I];
      Inc(N);
    end;
  SetLength(Phase, N);
  for I := 0 to N - 1 do
  begin
    E := Phase[I];
    Target := AResolve(E.EntityClass);
    Target.ExecuteInsert(E.Entity, E.IgnorePK);
    E.Kind := wkTrack;
    E.Snapshot := dSnapshotValues(E.Entity);
  end;

  // the dirty-check phase: tracked memberships and explicit updates
  // write only when the values differ from the registration snapshot -
  // an unchanged entity produces no UPDATE, a refill from an identical
  // row never looks like a change
  N := 0;
  SetLength(Phase, FEntries.Count);
  for I := 0 to FEntries.Count - 1 do
    if FEntries[I].Kind in [wkTrack, wkUpdate] then
    begin
      Phase[N] := FEntries[I];
      Inc(N);
    end;
  SetLength(Phase, N);
  for I := 0 to N - 1 do
  begin
    E := Phase[I];
    if dSnapshotValues(E.Entity) <> E.Snapshot then
    begin
      Target := AResolve(E.EntityClass);
      Target.ExecuteUpdate(E.Entity, E.IgnorePK);
      // clean again: the row now matches what the entity carries
      E.Snapshot := dSnapshotValues(E.Entity);
    end;
    // a one-shot update demotes to the persistent membership, which
    // keeps watching for later changes
    E.Kind := wkTrack;
  end;

  // deletes last: a queued insert that was deleted above already left
  // the queue, so every entry here names a row that exists (or existed)
  N := 0;
  SetLength(Phase, FEntries.Count);
  for I := 0 to FEntries.Count - 1 do
    if FEntries[I].Kind = wkDelete then
    begin
      Phase[N] := FEntries[I];
      Inc(N);
    end;
  SetLength(Phase, N);
  for I := 0 to N - 1 do
  begin
    E := Phase[I];
    Target := AResolve(E.EntityClass);
    Target.ExecuteDelete(E.Entity, E.IgnoreProps);
    // executed: the entry leaves the queue (the instance stays with the
    // identity map until the session dies)
    FEntries.Delete(FEntries.IndexOf(E));
  end;
end;

function TdUnitOfWork.PendingCount: Integer;
begin
  Result := FEntries.Count;
end;

{ TdGSession }

constructor TdGSession.Create(AConnection: TConnection);
begin
  inherited Create(nil);
  FConnection := AConnection;
  FConnectionValid := FConnection <> nil;
  if FConnectionValid then
    TComponent(FConnection).FreeNotification(Self);
  FClasses := TList.Create;
  FOpfs := TOpfs.Create(False); // frees are managed by hand, see DropOpf
  // ownerless: the session is the only owner and frees it in the
  // destructor, after the OPFs whose interface references die with them
  FIdentityMap := TdIdentityMap.Create(nil);
  // the work queue goes with the identity map: the OPFs receive both in
  // their constructors, the session frees it last (unflushed work dies
  // with the session, like the writes of an uncommitted transaction)
  FWork := TdUnitOfWork.Create(nil);
end;

destructor TdGSession.Destroy;
var
  I: Integer;
begin
  // free the cached OPFs entry by entry (DropOpf), never through the
  // list's own destructor: the dying OPF's opRemove notification would
  // otherwise mutate the list mid-iteration
  for I := FOpfs.Count - 1 downto 0 do
    DropOpf(I);
  FOpfs.Free;
  FClasses.Free;
  // after the OPFs: the tracked instances outlive the OPFs by design
  // (references handed out stay valid until the session itself dies)
  FIdentityMap.Free;
  // last: the queue only references entities the identity map owns
  FWork.Free;
  inherited Destroy;
end;

procedure TdGSession.DropOpf(AIndex: Integer);
var
  Opf: TComponent;
begin
  Opf := FOpfs[AIndex];
  FOpfs.Delete(AIndex); // the list is non-owning: only the entry goes
  FClasses.Delete(AIndex);
  // the destructor notifies the session (opRemove), and the per-OPF
  // branch of Notification finds nothing in the cache anymore
  Opf.Free;
end;

procedure TdGSession.Notification(AComponent: TComponent;
  AOperation: TOperation);
var
  Index: Integer;
begin
  inherited Notification(AComponent, AOperation);
  if AOperation <> opRemove then
    Exit;
  if FConnectionValid and (AComponent = TComponent(FConnection)) then
  begin
    // the connection is gone and every cached OPF references it: free
    // them all. This runs inside the connection's destructor, before it
    // destroys its own children - and the cached OPFs are not its
    // children (they are ownerless), so freeing them here is safe
    FConnectionValid := False;
    while FOpfs.Count > 0 do
      DropOpf(FOpfs.Count - 1);
    Exit;
  end;
  // a cached OPF freed early by the caller: drop the cache entry only.
  // The object is already inside its destructor - freeing it here again
  // would be the reentrant double free the non-owning list exists for
  Index := FOpfs.IndexOf(AComponent);
  if Index >= 0 then
  begin
    FOpfs.Delete(Index);
    FClasses.Delete(Index);
  end;
end;

function TdGSession.IndexOfOpf(AClass: TClass): Integer;
begin
  Result := FClasses.IndexOf(Pointer(AClass));
end;

procedure TdGSession.RequireConnection;
begin
  if not FConnectionValid then
    raise EdOpf.Create(
      'The session connection has been destroyed: the session is dead.');
end;

function TdGSession.GetConnection: TConnection;
begin
  RequireConnection;
  Result := FConnection;
end;

function TdGSession.FindOpf(AClass: TClass): TComponent;
var
  Index: Integer;
begin
  RequireConnection;
  Index := IndexOfOpf(AClass);
  if Index >= 0 then
    Result := FOpfs[Index]
  else
    Result := nil;
end;

procedure TdGSession.AddOpf(AClass: TClass; AOpf: TComponent);
begin
  RequireConnection;
  if IndexOfOpf(AClass) >= 0 then
    raise EdOpf.CreateFmt(
      'Class "%s" already has a session OPF.', [AClass.ClassName]);
  if AOpf = nil then
    raise EdOpf.Create('AddOpf: the OPF is not assigned.');
  FClasses.Add(Pointer(AClass));
  FOpfs.Add(AOpf);
  AOpf.FreeNotification(Self);
end;

procedure TdGSession.StartTransaction;
begin
  RequireConnection;
  FConnection.StartTransaction;
end;

procedure TdGSession.Commit;
begin
  RequireConnection;
  FConnection.Commit;
end;

procedure TdGSession.Rollback;
begin
  RequireConnection;
  // the queued work must not replay after the database rolled back:
  // the queue clears even when the rollback itself fails below
  FWork.Clear;
  FConnection.Rollback;
end;

function TdGSession.GetWorkQueue: IdOpfWorkQueue;
begin
  Result := FWork;
end;

function TdGSession.GetDeferred: Boolean;
begin
  Result := FWork.Deferred;
end;

procedure TdGSession.SetDeferred(AValue: Boolean);
begin
  FWork.Deferred := AValue;
end;

function TdGSession.GetPendingCount: Integer;
begin
  Result := FWork.PendingCount;
end;

function TdGSession.FindWorkTarget(AClass: TClass): IdOpfWorkTarget;
var
  Opf: TComponent;
begin
  RequireConnection;
  Opf := FindOpf(AClass);
  // a class without a cached session OPF has no executor: say so before
  // the first statement runs instead of failing half-way through
  if (Opf = nil) or not Supports(Opf, IdOpfWorkTarget, Result) then
    raise EdOpf.CreateFmt(
      'The session has no OPF for class "%s" - create the class''s ' +
      'session OPF before flushing its entities.', [AClass.ClassName]);
end;

procedure TdGSession.Flush;
begin
  RequireConnection;
  // the cast is not cosmetic: FPC 3.2.2 refuses @FindWorkTarget plain -
  // a method pointer whose result is an interface builds an anonymous
  // procedural type it then calls incompatible with the named one
  FWork.Flush(TdWorkTargetFunc(@FindWorkTarget));
end;

procedure TdGSession.Apply;
begin
  RequireConnection;
  Flush;
  // the flush wrote inside the connection's transaction; with nothing
  // flushed and none active there is nothing to commit - an explicit
  // error, not a silent no-op (the transaction contract of stage 2)
  if not InTransaction then
    raise EdOpf.Create(
      'Apply: nothing to commit - the flush wrote nothing and no ' +
      'transaction is active.');
  Commit;
end;

procedure TdGSession.Track(AEntity: TObject);
begin
  RequireConnection;
  FWork.EnqueueTrack(AEntity, AEntity.ClassType);
end;

procedure TdGSession.Insert(AEntity: TObject);
begin
  RequireConnection;
  FWork.EnqueueInsert(AEntity, AEntity.ClassType, True);
end;

procedure TdGSession.Update(AEntity: TObject);
begin
  RequireConnection;
  FWork.EnqueueUpdate(AEntity, AEntity.ClassType, True);
end;

procedure TdGSession.Delete(AEntity: TObject);
begin
  RequireConnection;
  FWork.EnqueueDelete(AEntity, AEntity.ClassType, True);
end;

function TdGSession.InTransaction: Boolean;
begin
  RequireConnection;
  Result := FConnection.InTransaction;
end;

procedure TdGSession.RunInTransaction(AProc: TdTransactionProc);
begin
  RequireConnection;
  FConnection.RunInTransaction(AProc);
end;

end.
