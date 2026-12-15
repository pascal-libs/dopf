unit test_dopf;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dopf, Classes;

type
  TTestDOpf = class(TTestCase)
  public
    procedure NoopProc;
    procedure RaisingProc;
    // Evaluates AValue - a read of a base broker - inside the caller's
    // try block: the read raises EdNotImplemented, an answer fails
    procedure MustRaise(const AMember: string; const {%H-}AValue);
  published
    procedure TestConnectionBrokerConnect;
    procedure TestConnectionBrokerStubsRaiseNotImplemented;
    procedure TestQueryBrokerStubsRaiseNotImplemented;
    procedure TestPassiveTransactionLookToleratesMissingInTransaction;
    procedure TestGConnectionCreate;
    procedure TestLoggerActivateAfterFileName;
    procedure TestGQueryNilOwner;
    procedure TestGQueryOwnerConnection;
    procedure TestGQueryInvalidOwner;
    procedure TestOpfEntityQueryKeepsEntity;
    procedure TestApplyWithoutTransactionIgnored;
    procedure TestApplyStrictWithoutTransactionRaises;
    procedure TestApplyStrictRequiresExplicitTransaction;
    procedure TestApplyUpdatesStrictRequiresExplicitTransaction;
    procedure TestPostDeleteStrictRequireExplicitTransaction;
    procedure TestPostDeleteWithoutConnection;
    procedure TestApplyWithTransactionCallsBroker;
    procedure TestExecuteStrictRequiresExplicitTransaction;
    procedure TestExplicitTransactionLifecycle;
    procedure TestStartTransactionAdoptsAmbient;
    procedure TestCommitIfActive;
    procedure TestRunInTransactionCommits;
    procedure TestRunInTransactionRollsBackOnException;
    procedure TestRunInTransactionCommitsImplicitTransaction;
    procedure TestRunInTransactionAdoptedRollsBackOnException;
    procedure TestRunInTransactionJoinsActiveTransaction;
    procedure TestRunInTransactionJoinRollsBackOnException;
    procedure TestNestedRunInTransactionCommitsOnce;
    procedure TestRunInTransactionRequiresProc;
  end;

implementation

uses
  SysUtils
  ;

type
  TMyConnection = class(specialize TdGConnection<TdConnectionBroker, TdLogger>);

  { TMyConnBroker }

  TMyConnBroker = class(TdConnectionBroker)
  public
    InTx: Boolean;
    StartCount: Integer;
    CommitCount: Integer;
    RollbackCount: Integer;
    procedure StartTransaction; override;
    procedure Commit; override;
    procedure Rollback; override;
    function InTransaction: Boolean; override;
  protected
    function GetConnection: TObject; override;
  end;

  { TMyQueryBroker }

  TMyQueryBroker = class(TdQueryBroker)
  public
    ApplyCount: Integer;
    procedure Apply; override;
  protected
    function GetConnection: TObject; override;
    procedure SetConnection(AValue: TObject); override;
  end;

  TMyQueryConnection = class(specialize TdGConnection<TMyConnBroker, TdLogger>);
  TMyQuery = class(specialize TdGQuery<TMyQueryBroker, TMyQueryConnection>);

  { TMyWritingQueryBroker / TMyWritingQuery - the write of the scope tests:
    Post is counted and runs no SQL. The strict guard in front of it is
    the point - the write gets through only inside an explicit transaction }
  TMyWritingQueryBroker = class(TMyQueryBroker)
  public
    PostCount: Integer;
    procedure Post; override;
  end;

  TMyWritingQuery = class(specialize TdGQuery<TMyWritingQueryBroker,
    TMyQueryConnection>);

  { TScopeBodies - the bodies of the scope tests. A RunInTransaction body
    is a method of an object: these carry the connection and the write
    query of their test as fields }
  TScopeBodies = class
  public
    Connection: TMyQueryConnection;
    WriteQuery: TMyWritingQuery;
    // What InnerScope saw when the inner scope returned: whether the
    // transaction was still open
    InnerLeftOpen: Boolean;
    // The write query is created for AConnection and freed with the body
    constructor Create(AConnection: TMyQueryConnection);
    destructor Destroy; override;
    procedure Write;
    procedure WriteAndRaise;
    procedure InnerScope;
  end;

  { The entity-query flavor an OPF may be built over: the regression
    fixture for the owner/connection split keeping FEntity initialized }
  TMyEntity = class(TObject)
  public
    Name: string;
  end;

  TMyEntityQuery = specialize TdGEntityQuery<TMyQueryBroker, TMyQueryConnection, TMyEntity>;
  TMyEntityOpf = specialize TdGOpf<TMyQueryConnection, TMyEntityQuery, TMyEntity>;

  { TBareQuery / TBareOpf - a query and an OPF over TMyConnection, which
    runs on the bare TdConnectionBroker: what their creation runs into
    when GetConnection is left out }
  TBareQuery = class(specialize TdGQuery<TdQueryBroker, TMyConnection>);
  TBareOpf = class(specialize TdGOpf<TMyConnection, TBareQuery, TMyEntity>);

var
  GBrokerConnection: TObject;
  GBrokerConnectionSet: Boolean;

function TMyConnBroker.GetConnection: TObject;
begin
  Result := Self;
end;

procedure TMyConnBroker.StartTransaction;
begin
  Inc(StartCount);
  InTx := True;
end;

procedure TMyConnBroker.Commit;
begin
  Inc(CommitCount);
  InTx := False;
end;

procedure TMyConnBroker.Rollback;
begin
  Inc(RollbackCount);
  InTx := False;
end;

function TMyConnBroker.InTransaction: Boolean;
begin
  Result := InTx;
end;

function TMyQueryBroker.GetConnection: TObject;
begin
  Result := GBrokerConnection;
end;

procedure TMyQueryBroker.SetConnection(AValue: TObject);
begin
  GBrokerConnection := AValue;
  GBrokerConnectionSet := True;
end;

procedure TMyQueryBroker.Apply;
begin
  Inc(ApplyCount);
end;

procedure TMyWritingQueryBroker.Post;
begin
  Inc(PostCount);
end;

procedure TTestDOpf.TestConnectionBrokerConnect;
var
  B: TdConnectionBroker;
begin
  B := TdConnectionBroker.Create;
  try
    try
      B.Connect;
      Fail('Expected exception');
    except
      on E: EdNotImplemented do ;
    end;
  finally
    B.Free;
  end;
end;

procedure TTestDOpf.MustRaise(const AMember: string; const {%H-}AValue);
begin
  // Reached only when AValue - a read of a base broker - answered: the
  // contract says the read raises EdNotImplemented before
  Fail('Expected exception: ' + AMember);
end;

procedure TTestDOpf.TestConnectionBrokerStubsRaiseNotImplemented;
var
  C: TMyConnection;
  B: TdConnectionBroker;
begin
  // The base connection broker is abstract by convention: every member
  // raises EdNotImplemented (the README's Custom brokers section), so an
  // adapter overrides everything its paths call. TMyConnection runs on
  // the bare TdConnectionBroker
  C := TMyConnection.Create(nil);
  try
    B := C.Broker;
    // the query takes Connection over when it is created with a connection
    try
      MustRaise('Connection', B.Connection);
    except
      on E: EdNotImplemented do ;
    end;
    // ... so neither a query nor an OPF can be built over a connection
    // whose broker leaves GetConnection out
    try
      MustRaise('query creation', TBareQuery.Create(C));
    except
      on E: EdNotImplemented do ;
    end;
    try
      MustRaise('OPF creation', TBareOpf.Create(C, 't'));
    except
      on E: EdNotImplemented do ;
    end;
    // a settings property forwards to a getter and a setter
    try
      B.Driver := 'x';
      Fail('Expected exception: Driver');
    except
      on E: EdNotImplemented do ;
    end;
    try
      MustRaise('Driver', B.Driver);
    except
      on E: EdNotImplemented do ;
    end;
    try
      B.Connect;
      Fail('Expected exception: Connect');
    except
      on E: EdNotImplemented do ;
    end;
    try
      B.Disconnect;
      Fail('Expected exception: Disconnect');
    except
      on E: EdNotImplemented do ;
    end;
    try
      B.StartTransaction;
      Fail('Expected exception: StartTransaction');
    except
      on E: EdNotImplemented do ;
    end;
    try
      MustRaise('InTransaction', B.InTransaction);
    except
      on E: EdNotImplemented do ;
    end;
    try
      B.Commit;
      Fail('Expected exception: Commit');
    except
      on E: EdNotImplemented do ;
    end;
    try
      B.Rollback;
      Fail('Expected exception: Rollback');
    except
      on E: EdNotImplemented do ;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestQueryBrokerStubsRaiseNotImplemented;
var
  B: TdQueryBroker;
begin
  // The base query broker is abstract by convention as well: everything
  // raises EdNotImplemented but the two members with a real default
  // (GetLastInsertId and LimitClause, see TTestLastInsertId and
  // TTestCriteria). The members listed are the ones the plain OPF paths
  // call (the README's Custom brokers section)
  B := TdQueryBroker.Create;
  try
    // construction: the query hands the connection over
    try
      B.Connection := nil;
      Fail('Expected exception: Connection');
    except
      on E: EdNotImplemented do ;
    end;
    // every statement
    try
      MustRaise('SQL', B.SQL);
    except
      on E: EdNotImplemented do ;
    end;
    try
      B.Close;
      Fail('Expected exception: Close');
    except
      on E: EdNotImplemented do ;
    end;
    try
      MustRaise('Params', B.Params);
    except
      on E: EdNotImplemented do ;
    end;
    try
      MustRaise('UseUtf8', B.UseUtf8);
    except
      on E: EdNotImplemented do ;
    end;
    // the writes
    try
      B.Execute;
      Fail('Expected exception: Execute');
    except
      on E: EdNotImplemented do ;
    end;
    // the reads
    try
      B.Open;
      Fail('Expected exception: Open');
    except
      on E: EdNotImplemented do ;
    end;
    try
      MustRaise('Count', B.Count);
    except
      on E: EdNotImplemented do ;
    end;
    try
      B.First;
      Fail('Expected exception: First');
    except
      on E: EdNotImplemented do ;
    end;
    try
      MustRaise('EOF', B.EOF);
    except
      on E: EdNotImplemented do ;
    end;
    try
      B.Next;
      Fail('Expected exception: Next');
    except
      on E: EdNotImplemented do ;
    end;
    try
      MustRaise('Fields', B.Fields);
    except
      on E: EdNotImplemented do ;
    end;
    // Opf.Apply / Opf.Commit / Opf.Rollback / Opf.Discard
    try
      B.Apply;
      Fail('Expected exception: Apply');
    except
      on E: EdNotImplemented do ;
    end;
    try
      B.Commit;
      Fail('Expected exception: Commit');
    except
      on E: EdNotImplemented do ;
    end;
    try
      B.Rollback;
      Fail('Expected exception: Rollback');
    except
      on E: EdNotImplemented do ;
    end;
    try
      B.Undo;
      Fail('Expected exception: Undo');
    except
      on E: EdNotImplemented do ;
    end;
  finally
    B.Free;
  end;
end;

procedure TTestDOpf.TestPassiveTransactionLookToleratesMissingInTransaction;
var
  C: TMyConnection;
begin
  // TMyConnection runs over the bare TdConnectionBroker, which has no
  // InTransaction. The passive transaction look of a connection
  // (NoteTransactionState) is the one place that tolerates the missing
  // member: it catches EdNotImplemented and counts nothing from then on.
  // Asked for directly - InTransaction itself, StartTransaction - the
  // same missing member still raises
  C := TMyConnection.Create(nil);
  try
    C.NoteTransactionState;
    C.NoteTransactionState;
    AssertEquals('nothing is counted without InTransaction', 0,
      C.TransactionsEnded);
    try
      C.InTransaction;
      Fail('Expected exception: InTransaction');
    except
      on E: EdNotImplemented do ;
    end;
    try
      C.StartTransaction;
      Fail('Expected exception: StartTransaction');
    except
      on E: EdNotImplemented do ;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestGConnectionCreate;
var
  C: TMyConnection;
begin
  C := TMyConnection.Create(nil);
  try
    AssertTrue(Assigned(C.Broker));
    AssertTrue(Assigned(C.Logger));
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestLoggerActivateAfterFileName;
const
  LogName = 'dopf_test_logger.log';
var
  L: TdLogger;
  F, Path: string;
  SL: TStringList;
begin
  // The logger appends the current date to the file name: name_YYYYMMDD.log.
  F := ChangeFileExt(LogName, '_' + FormatDateTime('yyyymmdd', Date) +
    ExtractFileExt(LogName));
  Path := ExtractFilePath(ParamStr(0)) + F;
  DeleteFile(Path);
  L := TdLogger.Create('');
  try
    L.Directory := ExtractFilePath(ParamStr(0));
    L.FileName := LogName;
    L.Active := True;
    L.Log(ltCustom, 'logger test message');
  finally
    L.Free;
  end;
  SL := TStringList.Create;
  try
    SL.LoadFromFile(Path);
    AssertTrue(Pos('logger test message', SL.Text) > 0);
  finally
    SL.Free;
    DeleteFile(Path);
  end;
end;

procedure TTestDOpf.TestGQueryNilOwner;
var
  Q: TMyQuery;
begin
  GBrokerConnection := nil;
  GBrokerConnectionSet := False;
  Q := TMyQuery.Create(nil);
  try
    AssertTrue(Assigned(Q.Broker));
    AssertTrue(Q.Connection = nil);
    AssertFalse(GBrokerConnectionSet);
  finally
    Q.Free;
  end;
end;

procedure TTestDOpf.TestGQueryOwnerConnection;
var
  C: TMyQueryConnection;
  Q: TMyQuery;
begin
  GBrokerConnection := nil;
  GBrokerConnectionSet := False;
  C := TMyQueryConnection.Create(nil);
  try
    Q := TMyQuery.Create(C);
    try
      AssertTrue(Q.Connection = C);
      AssertTrue(GBrokerConnectionSet);
      AssertTrue(GBrokerConnection = C.Broker);
    finally
      Q.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestGQueryInvalidOwner;
var
  O: TComponent;
begin
  GBrokerConnection := nil;
  GBrokerConnectionSet := False;
  O := TComponent.Create(nil);
  try
    try
      TMyQuery.Create(O);
      Fail('Expected exception');
    except
      on E: EdQuery do
        AssertTrue(Pos('Invalid connection class', E.Message) > 0);
    end;
  finally
    O.Free;
  end;
end;

procedure TTestDOpf.TestOpfEntityQueryKeepsEntity;
var
  Con: TMyQueryConnection;
  Opf: TMyEntityOpf;
begin
  GBrokerConnection := nil;
  GBrokerConnectionSet := False;
  Con := TMyQueryConnection.Create(nil);
  try
    Opf := TMyEntityOpf.Create(Con, 'myentity');
    try
      // the OPF builds its query through the owner/connection split: the
      // entity-query descendant must still run its constructor, keeping
      // its Entity initialized (a static bind to the base TdGQuery
      // overload left it nil)
      AssertTrue('the entity-query Entity must be initialized',
        Opf.Query.Entity <> nil);
    finally
      Opf.Free;
    end;
  finally
    Con.Free;
  end;
end;

procedure TTestDOpf.NoopProc;
begin
end;

procedure TTestDOpf.RaisingProc;
begin
  raise Exception.Create('boom');
end;

procedure TTestDOpf.TestApplyWithoutTransactionIgnored;
var
  C: TMyQueryConnection;
  Q: TMyQuery;
begin
  GBrokerConnection := nil;
  GBrokerConnectionSet := False;
  C := TMyQueryConnection.Create(nil);
  try
    C.StrictTransactions := False; // the compatibility mode under test
    Q := TMyQuery.Create(C);
    try
      AssertFalse(C.InTransaction);
      Q.Apply; // compatibility mode: ignored, no exception
      AssertTrue(Q.Broker.ApplyCount = 0);
    finally
      Q.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestApplyStrictWithoutTransactionRaises;
var
  C: TMyQueryConnection;
  Q: TMyQuery;
begin
  GBrokerConnection := nil;
  GBrokerConnectionSet := False;
  C := TMyQueryConnection.Create(nil);
  try
    C.StrictTransactions := True;
    Q := TMyQuery.Create(C);
    try
      try
        Q.Apply;
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('requires an active transaction', E.Message) > 0);
      end;
      AssertTrue(Q.Broker.ApplyCount = 0);
    finally
      Q.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestApplyStrictRequiresExplicitTransaction;
var
  C: TMyQueryConnection;
  Q: TMyQuery;
begin
  GBrokerConnection := nil;
  GBrokerConnectionSet := False;
  C := TMyQueryConnection.Create(nil);
  try
    C.Broker.InTx := True; // implicit transaction (a read auto-started it)
    C.StrictTransactions := True;
    Q := TMyQuery.Create(C);
    try
      try
        Q.Apply;
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('explicit transaction', E.Message) > 0);
      end;
      AssertTrue(Q.Broker.ApplyCount = 0);
      C.StartTransaction; // adopts the implicit transaction
      Q.Apply;
      AssertTrue(Q.Broker.ApplyCount = 1);
    finally
      Q.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestApplyUpdatesStrictRequiresExplicitTransaction;
var
  C: TMyQueryConnection;
  Q: TMyQuery;
begin
  GBrokerConnection := nil;
  GBrokerConnectionSet := False;
  C := TMyQueryConnection.Create(nil);
  try
    C.StrictTransactions := True;
    Q := TMyQuery.Create(C);
    try
      try
        Q.ApplyUpdates;
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('explicit transaction', E.Message) > 0);
      end;
    finally
      Q.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestPostDeleteStrictRequireExplicitTransaction;
var
  C: TMyQueryConnection;
  Q: TMyQuery;
begin
  GBrokerConnection := nil;
  GBrokerConnectionSet := False;
  C := TMyQueryConnection.Create(nil);
  try
    C.StrictTransactions := True;
    Q := TMyQuery.Create(C);
    try
      try
        Q.Post;
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('explicit transaction', E.Message) > 0);
      end;
      try
        Q.Delete;
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('explicit transaction', E.Message) > 0);
      end;
    finally
      Q.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestPostDeleteWithoutConnection;
var
  Q: TMyQuery;
begin
  GBrokerConnection := nil;
  GBrokerConnectionSet := False;
  Q := TMyQuery.Create(nil);
  try
    // no access violation from the strict-mode guard without a connection
    try
      Q.Post;
      Fail('Expected exception');
    except
      on E: EdNotImplemented do ;
    end;
    try
      Q.Delete;
      Fail('Expected exception');
    except
      on E: EdNotImplemented do ;
    end;
  finally
    Q.Free;
  end;
end;

procedure TTestDOpf.TestApplyWithTransactionCallsBroker;
var
  C: TMyQueryConnection;
  Q: TMyQuery;
begin
  GBrokerConnection := nil;
  GBrokerConnectionSet := False;
  C := TMyQueryConnection.Create(nil);
  try
    C.StrictTransactions := False; // Apply commits the implicit transaction
    C.Broker.InTx := True;
    Q := TMyQuery.Create(C);
    try
      Q.Apply;
      AssertTrue(Q.Broker.ApplyCount = 1);
    finally
      Q.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestRunInTransactionCommits;
var
  C: TMyQueryConnection;
begin
  C := TMyQueryConnection.Create(nil);
  try
    C.RunInTransaction(@NoopProc);
    AssertTrue(C.Broker.StartCount = 1);
    AssertTrue(C.Broker.CommitCount = 1);
    AssertTrue(C.Broker.RollbackCount = 0);
    AssertFalse(C.InTransaction);
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestRunInTransactionRollsBackOnException;
var
  C: TMyQueryConnection;
begin
  C := TMyQueryConnection.Create(nil);
  try
    try
      C.RunInTransaction(@RaisingProc);
      Fail('Expected exception');
    except
      on E: Exception do
        AssertTrue(E.Message = 'boom');
    end;
    AssertTrue(C.Broker.StartCount = 1);
    AssertTrue(C.Broker.RollbackCount = 1);
    AssertTrue(C.Broker.CommitCount = 0);
    AssertFalse(C.InTransaction);
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestExecuteStrictRequiresExplicitTransaction;
var
  C: TMyQueryConnection;
  Q: TMyQuery;
begin
  GBrokerConnection := nil;
  GBrokerConnectionSet := False;
  C := TMyQueryConnection.Create(nil);
  try
    C.StrictTransactions := True;
    Q := TMyQuery.Create(C);
    try
      try
        Q.Execute;
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('explicit transaction', E.Message) > 0);
      end;
    finally
      Q.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestExplicitTransactionLifecycle;
var
  C: TMyQueryConnection;
begin
  C := TMyQueryConnection.Create(nil);
  try
    AssertFalse(C.ExplicitTransaction);
    C.StartTransaction;
    AssertTrue(C.ExplicitTransaction);
    // the transaction may end elsewhere (e.g. Query.Apply): the flag follows
    C.Broker.InTx := False;
    AssertFalse(C.ExplicitTransaction);
    C.StartTransaction;
    AssertTrue(C.ExplicitTransaction);
    C.Commit;
    AssertFalse(C.ExplicitTransaction);
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestStartTransactionAdoptsAmbient;
var
  C: TMyQueryConnection;
begin
  C := TMyQueryConnection.Create(nil);
  try
    C.Broker.InTx := True; // ambient transaction (auto-started by SQLdb)
    C.StartTransaction;    // adopts it instead of failing
    AssertTrue(C.Broker.StartCount = 0); // no second Begin
    AssertTrue(C.ExplicitTransaction);
    // a second explicit start is a clear error
    try
      C.StartTransaction;
      Fail('Expected exception');
    except
      on E: EdConnection do
        AssertTrue(Pos('already active', E.Message) > 0);
    end;
    C.Rollback;
    AssertFalse(C.ExplicitTransaction);
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestCommitIfActive;
var
  C: TMyQueryConnection;
begin
  C := TMyQueryConnection.Create(nil);
  try
    C.CommitIfActive; // no transaction: a no-op, no exception
    AssertTrue(C.Broker.CommitCount = 0);
    C.Broker.InTx := True;
    C.CommitIfActive;
    AssertTrue(C.Broker.CommitCount = 1);
    AssertFalse(C.InTransaction);
  finally
    C.Free;
  end;
end;

{ TScopeBodies }

constructor TScopeBodies.Create(AConnection: TMyQueryConnection);
begin
  inherited Create;
  Connection := AConnection;
  WriteQuery := TMyWritingQuery.Create(AConnection);
end;

destructor TScopeBodies.Destroy;
begin
  WriteQuery.Free;
  inherited Destroy;
end;

procedure TScopeBodies.Write;
begin
  WriteQuery.Post; // the write: past the strict guard
end;

procedure TScopeBodies.WriteAndRaise;
begin
  Write;
  raise Exception.Create('boom');
end;

procedure TScopeBodies.InnerScope;
begin
  // the inner scope joins the transaction of the outer one
  Connection.RunInTransaction(@Write);
  // whether it left the transaction to its owner - the test asserts it
  // (an assertion is the test's to raise)
  InnerLeftOpen := Connection.InTransaction;
  Write; // the outer goes on writing in it
end;

{ The scopes }

procedure TTestDOpf.TestRunInTransactionCommitsImplicitTransaction;
var
  C: TMyQueryConnection;
  Bodies: TScopeBodies;
begin
  // The trap of dOPF 4.0: a read left SQLdb's implicit transaction open.
  // It is nobody's - but the scope joined it and declared it explicit, so
  // its write went through the strict guard, and on success it left the
  // transaction open as if an owner would commit it. There was no owner:
  // the write was never committed. The scope adopts an implicit
  // transaction, like StartTransaction does, and commits it itself
  C := TMyQueryConnection.Create(nil);
  try
    GBrokerConnection := nil;
    GBrokerConnectionSet := False;
    C.Broker.InTx := True; // as a read left it: implicit, nobody's
    AssertTrue(C.InTransaction);
    AssertFalse(C.ExplicitTransaction);
    Bodies := TScopeBodies.Create(C);
    try
      try
        Bodies.WriteQuery.Post; // outside a scope the strict guard stops it
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('explicit transaction', E.Message) > 0);
      end;
      C.RunInTransaction(@Bodies.Write);
      AssertTrue('the write went through the strict guard',
        Bodies.WriteQuery.Broker.PostCount = 1);
      AssertTrue('no second Begin: the transaction was adopted',
        C.Broker.StartCount = 0);
      AssertTrue('the scope committed what it adopted',
        C.Broker.CommitCount = 1);
      AssertTrue(C.Broker.RollbackCount = 0);
      AssertFalse('nothing is left open', C.InTransaction);
      AssertFalse(C.ExplicitTransaction);
    finally
      Bodies.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestRunInTransactionAdoptedRollsBackOnException;
var
  C: TMyQueryConnection;
  Bodies: TScopeBodies;
begin
  // the adopted transaction is the scope's to roll back, as a started one
  C := TMyQueryConnection.Create(nil);
  try
    GBrokerConnection := nil;
    GBrokerConnectionSet := False;
    C.Broker.InTx := True; // implicit, nobody's
    Bodies := TScopeBodies.Create(C);
    try
      try
        C.RunInTransaction(@Bodies.WriteAndRaise);
        Fail('Expected exception');
      except
        on E: Exception do
          AssertTrue(E.Message = 'boom');
      end;
      AssertTrue(Bodies.WriteQuery.Broker.PostCount = 1);
      AssertTrue(C.Broker.StartCount = 0); // adopted
      AssertTrue(C.Broker.RollbackCount = 1); // the whole transaction
      AssertTrue(C.Broker.CommitCount = 0);
      AssertFalse(C.InTransaction);
      AssertFalse(C.ExplicitTransaction);
    finally
      Bodies.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestRunInTransactionJoinsActiveTransaction;
var
  C: TMyQueryConnection;
begin
  // An explicit transaction has an owner: the scope joins it and leaves
  // it open on success - the owner commits
  C := TMyQueryConnection.Create(nil);
  try
    C.StartTransaction;
    C.RunInTransaction(@NoopProc);
    AssertTrue(C.Broker.StartCount = 1);  // the owner's, no second one
    AssertTrue(C.Broker.CommitCount = 0); // the owner commits
    AssertTrue(C.Broker.RollbackCount = 0);
    AssertTrue(C.InTransaction); // still open
    AssertTrue(C.ExplicitTransaction); // and the owner's to end
    C.Commit;
    AssertTrue(C.Broker.CommitCount = 1);
    AssertFalse(C.InTransaction);
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestRunInTransactionJoinRollsBackOnException;
var
  C: TMyQueryConnection;
begin
  C := TMyQueryConnection.Create(nil);
  try
    C.StartTransaction; // an explicit one: joined
    try
      C.RunInTransaction(@RaisingProc);
      Fail('Expected exception');
    except
      on E: Exception do
        AssertTrue(E.Message = 'boom');
    end;
    AssertTrue(C.Broker.RollbackCount = 1); // the whole transaction
    AssertTrue(C.Broker.CommitCount = 0);
    AssertFalse(C.InTransaction);
    AssertFalse(C.ExplicitTransaction);
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestNestedRunInTransactionCommitsOnce;
var
  C: TMyQueryConnection;
  Bodies: TScopeBodies;
begin
  // the transaction of the outer scope - started or adopted - is
  // explicit: the inner scope joins it as any other and commits nothing
  // itself
  C := TMyQueryConnection.Create(nil);
  try
    GBrokerConnection := nil;
    GBrokerConnectionSet := False;
    Bodies := TScopeBodies.Create(C);
    try
      C.Broker.InTx := True; // the outer adopts the implicit transaction
      C.RunInTransaction(@Bodies.InnerScope);
      AssertTrue('the inner scope left the transaction to its owner',
        Bodies.InnerLeftOpen);
      AssertTrue('both scopes wrote', Bodies.WriteQuery.Broker.PostCount = 2);
      AssertTrue(C.Broker.StartCount = 0); // adopted, never started
      AssertTrue('the outer scope committed once', C.Broker.CommitCount = 1);
      AssertTrue(C.Broker.RollbackCount = 0);
      AssertFalse(C.InTransaction);
    finally
      Bodies.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TTestDOpf.TestRunInTransactionRequiresProc;
var
  C: TMyQueryConnection;
begin
  C := TMyQueryConnection.Create(nil);
  try
    try
      C.RunInTransaction(nil);
      Fail('Expected exception');
    except
      on E: EdConnection do
        AssertTrue(Pos('not assigned', E.Message) > 0);
    end;
    AssertTrue(C.Broker.StartCount = 0);
  finally
    C.Free;
  end;
end;

initialization
  RegisterTest(TTestDOpf);
end.
