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
    function IndexOfOpf(AClass: TClass): Integer;
    function GetConnection: TConnection;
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
    // Checked: after the connection died this raises like every other
    // call, the dangling reference never leaks out of the session
    property Connection: TConnection read GetConnection;
    // The session's identity map: one live instance per database row per
    // session (see TdIdentityMap). The broker's session OPF constructors
    // hand it to every OPF they create; loads return tracked instances,
    // the session owns them until it dies
    property IdentityMap: TdIdentityMap read FIdentityMap;
  end;

implementation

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
  FConnection.Rollback;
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
