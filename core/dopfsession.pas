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

    This cache is also the base for the identity map (roadmap stage 13):
    one OPF per entity class per session is the single place a session
    can route "the entity of key K" through. }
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
  end;

implementation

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
