(*
  Duall Sistemas, Object Persistence SQLdb Broker

  Copyright (C) 2014 Silvio Clecio

  See the file LICENSE.txt, included in this distribution,
  for details about the copyright.

  This library is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
*)

unit dsqldbbroker;

{$i dopf.inc}

interface

uses
  dOpf, dOpfSession, dOpfRelations, dOpfTableRegistry,
  Classes, SysUtils, SQLdb, DB;

type

  { TdSQLdbConnectionBroker }

  TdSQLdbConnectionBroker = class(TdConnectionBroker)
  private
    FCon: TSQLConnector;
  protected
    function GetConnection: TObject; override;
    function GetTransaction: TObject; override;
    function GetConnected: Boolean; override;
    function GetDatabase: string; override;
    function GetDriver: string; override;
    function GetHost: string; override;
    function GetPassword: string; override;
    function GetPort: Integer; override;
    function GetUser: string; override;
    function GetConnectorType: string; override;
    procedure SetConnected(const AValue: Boolean); override;
    procedure SetDatabase(const AValue: string); override;
    procedure SetDriver(const AValue: string); override;
    procedure SetHost(const AValue: string); override;
    procedure SetPassword(const AValue: string); override;
    procedure SetPort(const AValue: Integer); override;
    procedure SetUser(const AValue: string); override;
    procedure SetConnectorType(const AValue: String); override;
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure Connect; override;
    procedure Disconnect; override;
    procedure StartTransaction; override;
    procedure Commit; override;
    procedure CommitRetaining; override;
    procedure Rollback; override;
    procedure RollbackRetaining; override;
    function InTransaction: Boolean; override;
  end;

  { TdSQLdbConnector }

  TdSQLdbConnector = class(specialize TdGConnection<TdSQLdbConnectionBroker, TdLogger>)
  end;

  { TdSQLdbQueryBroker }

  TdSQLdbQueryBroker = class(TdQueryBroker)
  private
    FNulls: Boolean;
    FUseUtf8: Boolean;
    FCon: TSQLConnector;
    FQuery: TSQLQuery;
  protected
    function GetActive: Boolean; override;
    function GetBOF: Boolean; override;
    function GetConnection: TObject; override;
    function GetDataSet: TDataSet; override;
    function GetDataSource: TDataSource; override;
    function GetEOF: Boolean; override;
    function GetFieldDefs: TFieldDefs; override;
    function GetFields: TFields; override;
    function GetModified: Boolean; override;
    function GetParams: TParams; override;
    function GetPosition: Int64; override;
    function GetSQL: TStrings; override;
    function GetState: TDataSetState; override;
    function GetNulls: Boolean; override;
    function GetUseUtf8: Boolean; override;
    procedure SetActive(const AValue: Boolean); override;
    procedure SetConnection(AValue: TObject); override;
    procedure SetDataSource(AValue: TDataSource); override;
    procedure SetPosition(const AValue: Int64); override;
    procedure SetNulls(const AValue: Boolean); override;
    procedure SetUseUtf8(const AValue: Boolean); override;
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure ApplyUpdates; override;
    procedure CancelUpdates; override;
    procedure Apply; override;
    procedure ApplyRetaining; override;
    procedure Undo; override;
    procedure UndoRetaining; override;
    procedure Commit; override;
    procedure Rollback; override;
    procedure Append; override;
    procedure Insert; override;
    procedure Edit; override;
    procedure Cancel; override;
    procedure Delete; override;
    procedure Open; override;
    procedure Close; override;
    procedure Refresh; override;
    procedure First; override;
    procedure Prior; override;
    procedure Next; override;
    procedure Last; override;
    procedure Post; override;
    procedure Execute; override;
    function RowsAffected: Int64; override;
    class function LastInsertIdSql(const AConnectorType: string): string;
    function GetLastInsertId: Int64; override;
    // LIMIT/OFFSET of the criteria pagination, classified by the
    // ConnectorType like LastInsertIdSql: the standard clause for the
    // *sqlite*, *mysql*, *mariadb* and *postgres* types, an EdQuery for
    // the rest - their pagination syntax differs and Search takes the
    // explicit SQL instead
    class procedure CheckLimitClauseSupported(const AConnectorType: string);
    function LimitClause(const ACount, AOffset: Integer): string; override;
    function Locate(const AKeyFields: string;const AKeyValues: Variant;
      const AOptions: TLocateOptions = []): Boolean; override;
    function Param(const AName: string): TParam; override;
    function Field(const AName: string): TField; override;
    function FieldDef(const AName: string): TFieldDef; override;
    function Count: Int64; override;
    function IsEmpty: Boolean; override;
    function GetBookmark: TBookmark; override;
    procedure GotoBookmark(ABookmark: TBookmark); override;
  end;

  { TdSQLdbQuery }

  TdSQLdbQuery = class(specialize TdGQuery<TdSQLdbQueryBroker, TdSQLdbConnector>)
  end;

  { TdGSQLdbEntityQuery }

  generic TdGSQLdbEntityQuery<T1, T2> = class(specialize TdGEntityQuery<TdSQLdbQueryBroker, T1, T2>)
  end;

  { TdGSQLdbOpf }

  generic TdGSQLdbOpf<T: TObject> = class(specialize TdGOpf<TdSQLdbConnector, TdSQLdbQuery, T>)
  end;

  { TdGSQLdbEntityOpf }

  generic TdGSQLdbEntityOpf<T: TObject> = class(specialize TdGEntityOpf<TdSQLdbConnector, TdSQLdbQuery, T>)
  end;

  { TdSQLdbSession - the SQLdb unit of work: one owner of the OPF
    instances of its scope plus the transaction they run in, see
    TdGSession in dOpfSession for the contract }

  TdSQLdbSession = specialize TdGSession<TdSQLdbConnector>;

  { TdGSQLdbSessionOpf - the entity OPF of a session: created from the
    session, owned and cached by it, bound to the session's connection.

    FPC 3.2.2 cannot take this class' place with a TdSession.Opf<TPerson>
    method (generic methods are not supported) nor with a generic
    accessor routine carrying a class constraint (such a forward cannot
    be repeated in the implementation, the forward stays unsolved), so
    the typed entry point is the library's usual specialization alias:

      type
        TPersonOpf = specialize TdGSQLdbSessionOpf<TPerson>;
      ...
        pers := TPersonOpf.Create(Sess);
        pers.Entity.Name := 'Waldir';
        pers.Add;
        Sess.Commit;
        Sess.Free; // frees the OPF

    The table name comes from TdTableRegistry (the class name without
    the leading letter when the class is unregistered). The session is
    the only owner; the first Create of a class caches the OPF and a
    second one for the same class raises EdOpf - one OPF per entity
    class per session. }
  generic TdGSQLdbSessionOpf<T: TObject> = class(specialize TdGSQLdbEntityOpf<T>)
  public
    constructor Create(ASession: TdSQLdbSession); reintroduce;
  end;

  { TdGSQLdbRelationalSessionOpf - the relational flavor of the session
    OPF: the same contract over TdGRelationalEntityOpf, so LoadRelation,
    LoadWith and friends work inside the session's unit of work }
  generic TdGSQLdbRelationalSessionOpf<T: TdRelationalEntity> = class(specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, T>)
  public
    constructor Create(ASession: TdSQLdbSession); reintroduce;
  end;

implementation

var
  // fcl-db loads, initialises and releases the client library of a driver
  // (e.g. libmysqlclient) through unsynchronised process-global state: in
  // FPC 3.2.2 TryInitialiseMysql raises the reference count before the
  // function-pointer table is filled and before mysql_library_init runs,
  // while DoReleaseMysql at count zero calls mysql_library_end + dlclose
  // under the feet of threads still calling through those pointers. Two
  // connectors of one process switching Connected in parallel (a real
  // production incident: an AccessViolation with the instruction pointer
  // in anonymous memory while two threads connected to MySQL at once) can
  // therefore corrupt memory, so every connection transition of this
  // broker is serialised process-wide.
  ConnectionLock: TRTLCriticalSection;

procedure EnsureConnected(ACon: TSQLConnector);
begin
  // SQLdb also opens a never-connected database on its own: MaybeConnect
  // fires from TSQLTransaction.StartTransaction and from statement
  // Prepare (query Open/ExecSQL/Active := True), outside ConnectionLock.
  // That first open initialises the client library exactly like Connect,
  // so it has to pass the lock as well (Codex re-review, PR #12). The
  // fast path skips the lock once the connection is up: with
  // KeepConnection it stays up for its whole life, so only the first
  // open of each connector pays for the serialisation.
  if ACon.Connected then
    Exit;
  EnterCriticalSection(ConnectionLock);
  try
    if not ACon.Connected then
      ACon.Connected := True;
  finally
    LeaveCriticalSection(ConnectionLock);
  end;
end;

{ TdSQLdbConnectionBroker }

constructor TdSQLdbConnectionBroker.Create;
begin
  inherited Create;
  FCon := TSQLConnector.Create(nil);
  FCon.Transaction := TSQLTransaction.Create(FCon);
  // Keep the physical link open when the last transaction ends. Without
  // it fcl-db closes the connection on the final commit/rollback and
  // MaybeConnect reopens it on the next statement, so every recreation
  // cycles the unsynchronised client library load/init/unload described
  // above; with it the cycle disappears for the whole connection life.
  FCon.KeepConnection := True;
end;

destructor TdSQLdbConnectionBroker.Destroy;
begin
  // TSQLConnection.Destroy (fcl-db 3.2.2) sets Connected := False for a
  // still-open connection, which runs the same client library teardown
  // as Disconnect; without the lock it could race a parallel transition
  // of another broker of the process (Codex review, PR #12).
  EnterCriticalSection(ConnectionLock);
  try
    FreeAndNil(FCon);
  finally
    LeaveCriticalSection(ConnectionLock);
  end;
  inherited Destroy;
end;

procedure TdSQLdbConnectionBroker.Connect;
begin
  // both directions of the transition run the client library
  // load/init/unload machinery, hence the process-wide lock
  EnterCriticalSection(ConnectionLock);
  try
    FCon.Connected := True;
  finally
    LeaveCriticalSection(ConnectionLock);
  end;
end;

procedure TdSQLdbConnectionBroker.Disconnect;
begin
  EnterCriticalSection(ConnectionLock);
  try
    FCon.Connected := False;
  finally
    LeaveCriticalSection(ConnectionLock);
  end;
end;

procedure TdSQLdbConnectionBroker.StartTransaction;
begin
  EnsureConnected(FCon);
  FCon.Transaction.StartTransaction;
end;

procedure TdSQLdbConnectionBroker.Commit;
begin
  FCon.Transaction.Commit;
end;

procedure TdSQLdbConnectionBroker.CommitRetaining;
begin
  FCon.Transaction.CommitRetaining;
end;

procedure TdSQLdbConnectionBroker.Rollback;
begin
  FCon.Transaction.Rollback;
end;

procedure TdSQLdbConnectionBroker.RollbackRetaining;
begin
  FCon.Transaction.RollbackRetaining;
end;

function TdSQLdbConnectionBroker.InTransaction: Boolean;
begin
  Result := FCon.Transaction.Active;
end;

function TdSQLdbConnectionBroker.GetConnection: TObject;
begin
  Result := FCon;
end;

function TdSQLdbConnectionBroker.GetTransaction: TObject;
begin
  Result := FCon.Transaction;
end;

function TdSQLdbConnectionBroker.GetConnected: Boolean;
begin
  Result := FCon.Connected;
end;

function TdSQLdbConnectionBroker.GetDatabase: string;
begin
  Result := FCon.DatabaseName;
end;

function TdSQLdbConnectionBroker.GetDriver: string;
begin
  Result := FCon.ConnectorType;
end;

function TdSQLdbConnectionBroker.GetHost: string;
begin
  Result := FCon.HostName;
end;

function TdSQLdbConnectionBroker.GetPassword: string;
begin
  Result := FCon.Password;
end;

function TdSQLdbConnectionBroker.GetPort: Integer;
begin
  Result := StrToIntDef(FCon.Params.Values['port'], 0);
end;

function TdSQLdbConnectionBroker.GetUser: string;
begin
  Result := FCon.UserName;
end;

function TdSQLdbConnectionBroker.GetConnectorType: string;
begin
  Result := FCon.ConnectorType;
end;

procedure TdSQLdbConnectionBroker.SetConnected(const AValue: Boolean);
begin
  // the Connected property is the other entry point to the same
  // transition as Connect/Disconnect and needs the same serialisation
  EnterCriticalSection(ConnectionLock);
  try
    FCon.Connected := AValue;
  finally
    LeaveCriticalSection(ConnectionLock);
  end;
end;

procedure TdSQLdbConnectionBroker.SetDatabase(const AValue: string);
begin
  FCon.DatabaseName := AValue;
end;

procedure TdSQLdbConnectionBroker.SetDriver(const AValue: string);
begin
  FCon.ConnectorType := AValue;
end;

procedure TdSQLdbConnectionBroker.SetHost(const AValue: string);
begin
  FCon.HostName := AValue;
end;

procedure TdSQLdbConnectionBroker.SetPassword(const AValue: string);
begin
  FCon.Password := AValue;
end;

procedure TdSQLdbConnectionBroker.SetPort(const AValue: Integer);
begin
  FCon.Params.Values['port'] := IntToStr(AValue);
end;

procedure TdSQLdbConnectionBroker.SetUser(const AValue: string);
begin
  FCon.UserName := AValue;
end;

procedure TdSQLdbConnectionBroker.SetConnectorType(const AValue: String);
begin
  FCon.ConnectorType := AValue;
end;

{ TdSQLdbQueryBroker }

constructor TdSQLdbQueryBroker.Create;
begin
  inherited Create;
  FQuery := TSQLQuery.Create(nil);
end;

destructor TdSQLdbQueryBroker.Destroy;
begin
  FreeAndNil(FQuery);
  inherited Destroy;
end;

function TdSQLdbQueryBroker.GetActive: Boolean;
begin
  Result := FQuery.Active;
end;

function TdSQLdbQueryBroker.GetBOF: Boolean;
begin
  Result := FQuery.BOF;
end;

function TdSQLdbQueryBroker.GetConnection: TObject;
begin
  Result := FCon;
end;

function TdSQLdbQueryBroker.GetDataSet: TDataSet;
begin
  Result := FQuery;
end;

function TdSQLdbQueryBroker.GetDataSource: TDataSource;
begin
  Result := FQuery.DataSource;
end;

function TdSQLdbQueryBroker.GetEOF: Boolean;
begin
  Result := FQuery.EOF;
end;

function TdSQLdbQueryBroker.GetFieldDefs: TFieldDefs;
begin
  Result := FQuery.FieldDefs;
end;

function TdSQLdbQueryBroker.GetFields: TFields;
begin
  Result := FQuery.Fields;
end;

function TdSQLdbQueryBroker.GetModified: Boolean;
begin
  Result := FQuery.Modified;
end;

function TdSQLdbQueryBroker.GetParams: TParams;
begin
  Result := FQuery.Params;
end;

function TdSQLdbQueryBroker.GetPosition: Int64;
begin
  Result := FQuery.RecNo;
end;

function TdSQLdbQueryBroker.GetSQL: TStrings;
begin
  Result := FQuery.SQL;
end;

function TdSQLdbQueryBroker.GetState: TDataSetState;
begin
  Result := FQuery.State;
end;

function TdSQLdbQueryBroker.GetNulls: Boolean;
begin
  Result := FNulls;
end;

function TdSQLdbQueryBroker.GetUseUtf8: Boolean;
begin
  Result := FUseUtf8;
end;

procedure TdSQLdbQueryBroker.SetActive(const AValue: Boolean);
begin
  // Active := True prepares the statement, which MaybeConnects; without
  // a database the query must keep failing the way it did before
  if AValue and Assigned(FCon) then
    EnsureConnected(FCon);
  FQuery.Active := AValue;
end;

procedure TdSQLdbQueryBroker.SetConnection(AValue: TObject);
begin
  if Assigned(AValue) and (AValue is TSQLConnector) then
  begin
    FCon := AValue as TSQLConnector;
    FQuery.DataBase := FCon;
    FQuery.Transaction := FCon.Transaction;
  end
  else
  begin
    FCon := nil;
    FQuery.Transaction := nil;
    FQuery.DataBase := nil;
  end;
end;

procedure TdSQLdbQueryBroker.SetDataSource(AValue: TDataSource);
begin
  FQuery.DataSource := AValue;
end;

procedure TdSQLdbQueryBroker.SetPosition(const AValue: Int64);
begin
  FQuery.RecNo := AValue;
end;

procedure TdSQLdbQueryBroker.SetNulls(const AValue: Boolean);
begin
  FNulls := AValue;
end;

procedure TdSQLdbQueryBroker.SetUseUtf8(const AValue: Boolean);
begin
  FUseUtf8 := AValue;
end;

procedure TdSQLdbQueryBroker.ApplyUpdates;
begin
  FQuery.ApplyUpdates(0);
end;

procedure TdSQLdbQueryBroker.CancelUpdates;
begin
  FQuery.CancelUpdates;
end;

procedure TdSQLdbQueryBroker.Apply;
begin
  if Assigned(FCon) and FCon.Transaction.Active then
    try
      if FQuery.Modified then
        FQuery.ApplyUpdates(0);
      FCon.Transaction.Commit;
    except
      FCon.Transaction.Rollback;
      raise;
    end;
end;

procedure TdSQLdbQueryBroker.ApplyRetaining;
begin
  if Assigned(FCon) and FCon.Transaction.Active then
  try
    if FQuery.Modified then
      FQuery.ApplyUpdates(0);
    FCon.Transaction.CommitRetaining;
  except
    FCon.Transaction.RollbackRetaining;
    raise;
  end;
end;

procedure TdSQLdbQueryBroker.Undo;
begin
  if Assigned(FCon) and FCon.Transaction.Active then
  begin
    if FQuery.Modified then
      FQuery.CancelUpdates;
    FCon.Transaction.Rollback;
  end;
end;

procedure TdSQLdbQueryBroker.UndoRetaining;
begin
  if Assigned(FCon) and FCon.Transaction.Active then
  begin
    if FQuery.Modified then
      FQuery.CancelUpdates;
    FCon.Transaction.RollbackRetaining;
  end;
end;

procedure TdSQLdbQueryBroker.Commit;
begin
  if Assigned(FCon) and FCon.Transaction.Active then
    try
      FCon.Transaction.Commit;
    except
      FCon.Transaction.Rollback;
      raise;
    end;
end;

procedure TdSQLdbQueryBroker.Rollback;
begin
  if Assigned(FCon) and FCon.Transaction.Active then
    FCon.Transaction.Rollback;
end;

procedure TdSQLdbQueryBroker.Append;
begin
  FQuery.Append;
end;

procedure TdSQLdbQueryBroker.Insert;
begin
  FQuery.Insert;
end;

procedure TdSQLdbQueryBroker.Edit;
begin
  FQuery.Edit;
end;

procedure TdSQLdbQueryBroker.Cancel;
begin
  FQuery.Cancel;
end;

procedure TdSQLdbQueryBroker.Delete;
begin
  FQuery.Delete;
end;

procedure TdSQLdbQueryBroker.Open;
begin
  // Prepare inside Open may open the connection (MaybeConnect)
  if Assigned(FCon) then
    EnsureConnected(FCon);
  FQuery.Open;
end;

procedure TdSQLdbQueryBroker.Close;
begin
  FQuery.Close;
end;

procedure TdSQLdbQueryBroker.Refresh;
begin
  FQuery.Refresh;
end;

procedure TdSQLdbQueryBroker.First;
begin
  FQuery.First;
end;

procedure TdSQLdbQueryBroker.Prior;
begin
  FQuery.Prior;
end;

procedure TdSQLdbQueryBroker.Next;
begin
  FQuery.Next;
end;

procedure TdSQLdbQueryBroker.Last;
begin
  FQuery.Last;
end;

procedure TdSQLdbQueryBroker.Post;
begin
  FQuery.Post;
end;

procedure TdSQLdbQueryBroker.Execute;
begin
  // ExecSQL prepares the statement, which MaybeConnects
  if Assigned(FCon) then
    EnsureConnected(FCon);
  FQuery.ExecSQL;
end;

function TdSQLdbQueryBroker.RowsAffected: Int64;
begin
  Result := FQuery.RowsAffected;
end;

class function TdSQLdbQueryBroker.LastInsertIdSql(
  const AConnectorType: string): string;
var
  T: string;
begin
  // The registered ConnectorType of fcl-db is driver dependent and MySQL
  // even carries the server version ("MySQL 5.7"), so classify by keyword.
  // An empty result means the driver has no statement to report the key.
  T := LowerCase(AConnectorType);
  if Pos('sqlite', T) > 0 then
    Result := 'select last_insert_rowid()'
  else if (Pos('mysql', T) > 0) or (Pos('mariadb', T) > 0) then
    Result := 'select LAST_INSERT_ID()'
  else if Pos('postgres', T) > 0 then
    Result := 'select lastval()'
  else
    Result := '';
end;

function TdSQLdbQueryBroker.GetLastInsertId: Int64;
var
  Stmt: string;
  Q: TSQLQuery;
begin
  // Runs on the same connection and transaction as the just executed
  // INSERT, so it sees the row TdGOpf.Add inserted.
  Result := 0;
  if not Assigned(FCon) or not FCon.Connected then
    Exit;
  Stmt := LastInsertIdSql(FCon.ConnectorType);
  if Stmt = '' then
    Exit;
  Q := TSQLQuery.Create(nil);
  try
    try
      Q.DataBase := FCon;
      Q.Transaction := FCon.Transaction;
      Q.SQL.Text := Stmt;
      Q.Open;
      if not Q.EOF then
        Result := Q.Fields[0].AsLargeInt;
      Q.Close;
    except
      // PostgreSQL lastval() raises when the insert touched no sequence:
      // report "no key" like the other drivers instead of failing a
      // successful insert.
      on E: EDatabaseError do
        if Pos('lastval', Stmt) > 0 then
          Result := 0
        else
          raise;
    end;
  finally
    Q.Free;
  end;
end;

class procedure TdSQLdbQueryBroker.CheckLimitClauseSupported(
  const AConnectorType: string);
var
  T: string;
begin
  // The registered ConnectorType of fcl-db is driver dependent and MySQL
  // reports several spellings (mysql, mysql50, mariadb, ...), so the
  // classification is by substring, like LastInsertIdSql does
  T := LowerCase(AConnectorType);
  if not ((Pos('sqlite', T) > 0) or (Pos('mysql', T) > 0) or
    (Pos('mariadb', T) > 0) or (Pos('postgres', T) > 0)) then
    raise EdQuery.CreateFmt(
      'Criteria pagination is not supported for connector type "%s" - ' +
      'use Search with an explicit SQL statement.', [AConnectorType]);
end;

function TdSQLdbQueryBroker.LimitClause(const ACount, AOffset: Integer): string;
begin
  if not Assigned(FCon) then
    raise EdQuery.Create('LimitClause requires an assigned connection.');
  CheckLimitClauseSupported(FCon.ConnectorType);
  Result := inherited LimitClause(ACount, AOffset);
end;

function TdSQLdbQueryBroker.Locate(const AKeyFields: string;
  const AKeyValues: Variant; const AOptions: TLocateOptions): Boolean;
begin
  Result := FQuery.Locate(AKeyFields, AKeyValues, AOptions);
end;

function TdSQLdbQueryBroker.Param(const AName: string): TParam;
begin
  Result := FQuery.Params.ParamByName(AName);
end;

function TdSQLdbQueryBroker.Field(const AName: string): TField;
begin
  Result := FQuery.Fields.FieldByName(AName);
end;

function TdSQLdbQueryBroker.FieldDef(const AName: string): TFieldDef;
begin
  Result := FQuery.FieldDefs.Find(AName);
end;

function TdSQLdbQueryBroker.Count: Int64;
begin
  Result := FQuery.RecordCount;
end;

function TdSQLdbQueryBroker.IsEmpty: Boolean;
begin
  Result := FQuery.IsEmpty;
end;

function TdSQLdbQueryBroker.GetBookmark: TBookmark;
begin
  Result := FQuery.GetBookmark;
end;

procedure TdSQLdbQueryBroker.GotoBookmark(ABookmark: TBookmark);
begin
  FQuery.GotoBookmark(ABookmark);
end;

{ TdGSQLdbSessionOpf }

constructor TdGSQLdbSessionOpf.Create(ASession: TdSQLdbSession);
begin
  // the session answers first (raises EdOpf when its connection is
  // gone), so the constructor never builds an OPF over a dead connection
  ASession.RequireConnection;
  // ownerless: the session is the only owner and frees the OPF when the
  // unit of work ends. AddOpf raises EdOpf when the class already holds
  // one - one OPF per entity class per session
  inherited Create(nil, ASession.Connection, TdTableRegistry.GetTableName(T));
  // the session's identity map tracks every row this OPF loads, adds or
  // removes - one instance per row per session
  IdentityMap := ASession.IdentityMap;
  // the session's work queue takes the deferred Add/Modify/Remove calls
  // while the session is in deferred mode
  WorkQueue := ASession.WorkQueue;
  ASession.AddOpf(T, Self);
end;

{ TdGSQLdbRelationalSessionOpf }

constructor TdGSQLdbRelationalSessionOpf.Create(ASession: TdSQLdbSession);
begin
  ASession.RequireConnection;
  inherited Create(nil, ASession.Connection, TdTableRegistry.GetTableName(T));
  // the session's identity map tracks every row this OPF loads, adds or
  // removes - one instance per row per session
  IdentityMap := ASession.IdentityMap;
  // the session's work queue takes the deferred Add/Modify/Remove calls
  // while the session is in deferred mode
  WorkQueue := ASession.WorkQueue;
  ASession.AddOpf(T, Self);
end;

initialization
  InitCriticalSection(ConnectionLock);

finalization
  DoneCriticalSection(ConnectionLock);

end.

