(*
  Duall Sistemas, Object Persistence Classes

  Copyright (C) 2014 Silvio Clecio

  See the file LICENSE.txt, included in this distribution,
  for details about the copyright.

  This library is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
*)

unit dOpf;

{$i dopf.inc}

interface

uses
  dClasses, dSqlBuilder, dUtils, Classes, SysUtils, DB, FGL;

type
  EdNotImplemented = class(EdException);

  EdConnection = class(EdException);

  EdQuery = class(EdException);

  EdOpf = class(EdException);

  TdOpfUpdateKind = (ukAdd, ukModify, ukRemove);

  TdTransactionProc = procedure of object;

  TdLogType = (ltTransaction, ltSQL, ltConnection, ltErrors, ltCustom);

  TdLogFilter = set of TdLogType;

  TdLoggingEvent = procedure(const AType: TdLogType; const AMsg: string) of object;

  { TdLogger }

  TdLogger = class(TdObject)
  private
    FActive: Boolean;
    FDirectory: string;
    FFileName: TFileName;
    FFilter: TdLogFilter;
    FOnLogging: TdLoggingEvent;
    FOverwrite: Boolean;
    FStream: TFileStream;
    procedure OpenStream;
    procedure SetActive(AValue: Boolean);
    procedure SetFileName(AValue: TFileName);
  protected
    property Stream: TFileStream read FStream write FStream;
  public
    constructor Create(const AFileName: TFileName); overload; virtual;
    destructor Destroy; override;
    procedure Log(const AType: TdLogType; AMsg: string);
    procedure LogFmt(const AType: TdLogType; const AMsg: string;
      const AArgs: array of const);
  published
    property Active: Boolean read FActive write SetActive;
    property Directory: string read FDirectory write FDirectory;
    property Filter: TdLogFilter read FFilter write FFilter;
    property FileName: TFileName read FFileName write SetFileName;
    property Overwrite: Boolean read FOverwrite write FOverwrite;
    property OnLogging: TdLoggingEvent read FOnLogging write FOnLogging;
  end;

  { TdConnectionBroker }

  TdConnectionBroker = class(TdObject)
  protected
    function GetConnection: TObject; virtual;
    function GetTransaction: TObject; virtual;
    function GetConnected: Boolean; virtual;
    function GetDatabase: string; virtual;
    function GetDriver: string; virtual;
    function GetHost: string; virtual;
    function GetPassword: string; virtual;
    function GetPort: Integer; virtual;
    function GetUser: string; virtual;
    function GetConnectorType: string; virtual;
    procedure SetConnected(const AValue: Boolean); virtual;
    procedure SetDatabase(const AValue: string); virtual;
    procedure SetDriver(const AValue: string); virtual;
    procedure SetHost(const AValue: string); virtual;
    procedure SetPassword(const AValue: string); virtual;
    procedure SetPort(const AValue: Integer); virtual;
    procedure SetUser(const AValue: string); virtual;
    procedure SetConnectorType(const AValue: string); virtual;
  public
    constructor Create; virtual;
    procedure Connect; virtual;
    procedure Disconnect; virtual;
    procedure StartTransaction; virtual;
    procedure Commit; virtual;
    procedure CommitRetaining; virtual;
    procedure Rollback; virtual;
    procedure RollbackRetaining; virtual;
    function InTransaction: Boolean; virtual;
    property Connection: TObject read GetConnection;
    property Transaction: TObject read GetTransaction;
    property Connected: Boolean read GetConnected write SetConnected;
  published
    property Driver: string read GetDriver write SetDriver;
    property Database: string read GetDatabase write SetDatabase;
    property User: string read GetUser write SetUser;
    property Password: string read GetPassword write SetPassword;
    property Host: string read GetHost write SetHost;
    property Port: Integer read GetPort write SetPort;
    property ConnectorType: string read GetConnectorType write SetConnectorType;
  end;

  { TdGConnection }

  generic TdGConnection<T1, T2> = class(TdComponent)
  private
    FBroker: T1;
    FLogger: T2;
    FStrictTransactions: Boolean;
    FExplicitTransaction: Boolean;
    // The count behind TransactionsEnded - how many transactions ended
    // as far as this connection saw - and whether one was active at its
    // last look (NoteTransactionState). False once the broker turned
    // out not to implement InTransaction: nothing is known then
    FTransactionsEnded: Integer;
    FTransactionSeen: Boolean;
    FTransactionStateKnown: Boolean;
    function GetConnected: Boolean;
    function GetDatabase: string;
    function GetDriver: string;
    function GetHost: string;
    function GetPassword: string;
    function GetPort: Integer;
    function GetUser: string;
    function GetConnectorType: string;
    function GetExplicitTransaction: Boolean;
    procedure SetConnected(const AValue: Boolean);
    procedure SetDatabase(const AValue: string);
    procedure SetDriver(const AValue: string);
    procedure SetHost(const AValue: string);
    procedure SetPassword(const AValue: string);
    procedure SetPort(const AValue: Integer);
    procedure SetUser(const AValue: string);
    procedure SetConnectorType(const AValue: string);
  protected
    procedure CheckBrokerClass; virtual;
    procedure CheckBroker; virtual;
    procedure CheckLoggerClass; virtual;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Connect;
    procedure Disconnect;
    procedure StartTransaction;
    procedure Commit;
    procedure CommitIfActive;
    procedure CommitRetaining;
    procedure Rollback;
    procedure RollbackRetaining;
    function InTransaction: Boolean;
    // Takes note of the transaction state: a transaction that was
    // active at the previous look and is not anymore ended meanwhile -
    // without this connection being told, by the transaction object
    // itself - and counts as ended. The queries look before and after
    // their statements and after their transaction calls, the connection
    // looks in its own: every transaction that starts or ends through
    // them is seen. A statement that bypasses the queries between two
    // looks can end one transaction and start the next unseen. The
    // look is passive: a broker that does not implement InTransaction
    // (the base class raises for it) keeps working, nothing is counted
    // for it
    procedure NoteTransactionState;
    // How many transactions ended as far as the connection saw: the
    // number of the transaction running now (the first one is number
    // 0). A session stamps what its journals record with it, so a
    // rollback tells the records of the transaction it ends from those
    // of one that ended before
    function TransactionsEnded: Integer;
    procedure RunInTransaction(AProc: TdTransactionProc);
    property Broker: T1 read FBroker write FBroker;
    property Logger: T2 read FLogger write FLogger;
    property Connected: Boolean read GetConnected write SetConnected;
    property StrictTransactions: Boolean read FStrictTransactions
      write FStrictTransactions default True;
    // True from StartTransaction/RunInTransaction - for a transaction
    // they started or adopted - until the transaction ends.
    property ExplicitTransaction: Boolean read GetExplicitTransaction;
  published
    property Driver: string read GetDriver write SetDriver;
    property Database: string read GetDatabase write SetDatabase;
    property User: string read GetUser write SetUser;
    property Password: string read GetPassword write SetPassword;
    property Host: string read GetHost write SetHost;
    property Port: Integer read GetPort write SetPort;
    property ConnectorType:string read GetConnectorType write SetConnectorType;
  end;

  { TdQueryBroker }

  TdQueryBroker = class(TdObject)
  protected
    function GetActive: Boolean; virtual;
    function GetBOF: Boolean; virtual;
    function GetConnection: TObject; virtual;
    function GetDataSet: TDataSet; virtual;
    function GetDataSource: TDataSource; virtual;
    function GetEOF: Boolean; virtual;
    function GetFieldDefs: TFieldDefs; virtual;
    function GetFields: TFields; virtual;
    function GetModified: Boolean; virtual;
    function GetParams: TParams; virtual;
    function GetPosition: Int64; virtual;
    function GetSQL: TStrings; virtual;
    function GetState: TDataSetState; virtual;
    function GetUseUtf8: Boolean; virtual;
    procedure SetActive(const AValue: Boolean); virtual;
    procedure SetConnection(AValue: TObject); virtual;
    procedure SetDataSource(AValue: TDataSource); virtual;
    procedure SetPosition(const AValue: Int64); virtual;
    procedure SetUseUtf8(const AValue: Boolean); virtual;
  public
    constructor Create; virtual;
    procedure ApplyUpdates; virtual;
    procedure CancelUpdates; virtual;
    procedure Apply; virtual;
    procedure ApplyRetaining; virtual;
    procedure Undo; virtual;
    procedure UndoRetaining; virtual;
    procedure Commit; virtual;
    procedure Rollback; virtual;
    procedure Append; virtual;
    procedure Insert; virtual;
    procedure Edit; virtual;
    procedure Cancel; virtual;
    procedure Delete; virtual;
    procedure Open; virtual;
    procedure Close; virtual;
    procedure Refresh; virtual;
    procedure First; virtual;
    procedure Prior; virtual;
    procedure Next; virtual;
    procedure Last; virtual;
    procedure Post; virtual;
    procedure Execute; virtual;
    function RowsAffected: Int64; virtual;
    function GetLastInsertId: Int64; virtual;
    // The LIMIT/OFFSET clause of a criteria select (TdCriteria pagination).
    // Standard SQL by default; a broker of a server with a different
    // pagination syntax overrides it (see TdSQLdbQueryBroker)
    function LimitClause(const ACount, AOffset: Integer): string; virtual;
    function Locate(const AKeyFields: string;const AKeyValues: Variant;
      const AOptions: TLocateOptions = []): Boolean; virtual;
    function Param(const AName: string): TParam; virtual;
    function Field(const AName: string): TField; virtual;
    function FieldDef(const AName: string): TFieldDef; virtual;
    function Count: Int64; virtual;
    function IsEmpty: Boolean; virtual;
    function GetBookmark: TBookmark; virtual;
    procedure GotoBookmark(ABookmark: TBookmark); virtual;
    property BOF: Boolean read GetBOF;
    property EOF: Boolean read GetEOF;
    property Bookmark: TBookmark read GetBookmark write GotoBookmark;
    property Modified: Boolean read GetModified;
    property Position: Int64 read GetPosition write SetPosition;
  published
    property Active: Boolean read GetActive write SetActive;
    property SQL: TStrings read GetSQL;
    property Fields: TFields read GetFields;
    property Params: TParams read GetParams;
    property State: TDataSetState read GetState;
    property DataSet: TDataSet read GetDataSet;
    property FieldDefs: TFieldDefs read GetFieldDefs;
    property DataSource: TDataSource read GetDataSource write SetDataSource;
    property Connection: TObject read GetConnection write SetConnection;
    property UseUtf8: Boolean read GetUseUtf8 write SetUseUtf8;
  end;

  { TdGQuery }

  generic TdGQuery<T1, T2> = class(TdComponent)
  private
    FBroker: T1;
    FConnection: T2;
    function GetActive: Boolean;
    function GetBOF: Boolean;
    function GetDataSet: TDataSet;
    function GetDataSource: TDataSource;
    function GetEOF: Boolean;
    function GetFieldDefs: TFieldDefs;
    function GetFields: TFields;
    function GetModified: Boolean;
    function GetParams: TParams;
    function GetPosition: Int64;
    function GetSQL: TStrings;
    function GetState: TDataSetState;
    function GetUseUtf8: Boolean;
    procedure SetActive(const AValue: Boolean);
    procedure SetDataSource(AValue: TDataSource);
    procedure SetPosition(const AValue: Int64);
    procedure SetUseUtf8(const AValue: Boolean);
    // Lets the connection take note of the transaction state (see
    // TdGConnection.NoteTransactionState): the guards before a
    // statement call it, and so does the look after one. Without a
    // connection there is nobody to tell
    procedure NoteTransactionState;
  protected
    procedure CheckConnection; virtual;
    procedure CheckBrokerClass; virtual;
    procedure CheckBroker; virtual;
    function CheckTransaction(const AMethod: string;
      ARequireExplicit: Boolean = False): Boolean; virtual;
    procedure CheckExplicitTransaction(const AMethod: string); virtual;
    procedure CheckReadonlyStatement(const AMethod: string); virtual;
  private
    // The shared body of both constructors: broker + connection wiring.
    // A static call on purpose - no constructor chains through another
    // constructor, so an override can never initialize twice
    procedure InitQuery(AConnection: TComponent);
  public
    constructor Create(AOwner: TComponent); override;
    // The owner and the connection split apart: AOwner is the component
    // owner (nil included) and AConnection is the T2 the query talks to.
    // The OPF builds its internal query with itself as the owner, so the
    // query dies with the OPF - a connection destroyed before its OPFs can
    // never free the query behind their backs. Virtual: a TdGQuery
    // descendant the OPF is specialized over (T2) overrides it to add its
    // own state, the way TdGEntityQuery does. A descendant adding
    // constructor state mirrors it in BOTH virtual constructors - the OPF
    // constructs its query through this one, so overriding only the
    // one-argument form does not run for OPF queries
    constructor Create(AOwner, AConnection: TComponent); reintroduce; virtual; overload;
    destructor Destroy; override;
    procedure GetFields(AEntity: TObject);
    procedure SetFields(AEntity: TObject);
    procedure GetParams(AEntity: TObject);
    procedure SetParams(AEntity: TObject);
    procedure ApplyUpdates;
    procedure CancelUpdates;
    procedure Apply;
    procedure ApplyRetaining;
    procedure Undo;
    procedure UndoRetaining;
    procedure Commit;
    procedure Rollback;
    procedure Append;
    procedure Insert;
    procedure Edit;
    procedure Cancel;
    procedure Delete;
    procedure Open;
    procedure Close;
    procedure Refresh;
    procedure First;
    procedure Prior;
    procedure Next;
    procedure Last;
    procedure Post;
    procedure Execute;
    function RowsAffected: Int64;
    function GetLastInsertId: Int64;
    function Locate(const AKeyFields: string;const AKeyValues: Variant;
      const AOptions: TLocateOptions = []): Boolean;
    function Param(const AName: string): TParam;
    function Field(const AName: string): TField;
    function FieldDef(const AName: string): TFieldDef;
    function Count: Int64;
    function IsEmpty: Boolean;
    function GetBookmark: TBookmark;
    procedure GotoBookmark(ABookmark: TBookmark);
    procedure AddSql(const ASql: string);
    property Connection: T2 read FConnection write FConnection;
    property Broker: T1 read FBroker write FBroker;
    property SQL: TStrings read GetSQL;
    property Fields: TFields read GetFields;
    property FieldDefs: TFieldDefs read GetFieldDefs;
    property Params: TParams read GetParams;
    property BOF: Boolean read GetBOF;
    property EOF: Boolean read GetEOF;
    property Bookmark: TBookmark read GetBookmark write GotoBookmark;
    property Modified: Boolean read GetModified;
    property State: TDataSetState read GetState;
    property Active: Boolean read GetActive write SetActive;
    property DataSet: TDataSet read GetDataSet;
    property DataSource: TDataSource read GetDataSource write SetDataSource;
    property Position: Int64 read GetPosition write SetPosition;
    property UseUtf8: Boolean read GetUseUtf8 write SetUseUtf8;
  end;

  { TdGEntityQuery }

  generic TdGEntityQuery<T1, T2, T3> = class(specialize TdGQuery<T1, T2>)
  private
    FEntity: T3;
  protected
    function CreateEntity: T3; virtual;
    procedure FreeEntity; virtual;
  public
    constructor Create(AOwner: TComponent); override;
    // The owner/connection split of TdGQuery, mirrored here as a virtual
    // override: the OPF's static T2.Create(Self, AConnection) dispatches
    // to the most-derived two-argument constructor, so this override - or
    // the descendant's own - always runs and the Entity stays initialized
    // (the old one-argument path ran this virtual constructor)
    constructor Create(AOwner, AConnection: TComponent); overload; override;
    destructor Destroy; override;
    procedure GetFields;
    procedure SetFields;
    procedure GetParams;
    procedure SetParams;
    property Entity: T3 read FEntity write FEntity;
  end;

  { IdOpfIdentityMap - the identity map contract behind the session's
    instance cache (TdIdentityMap in dOpfSession): one live instance per
    database row per session. The OPFs see it through this interface and
    through primitive types only, so the base OPF code carries no
    dependency on the session unit (nor the session on the OPF internals -
    no unit cycle). A key is the framed primary-key tuple of one row
    (dFrameKeyComponent); an empty key means the row has no identity
    (a NULL or missing key column) and can only be tracked without a
    lookup entry. }
  IdOpfIdentityMap = interface
    // The tracked instance of the row, or nil when the row is untracked
    function FindInstance(AClass: TClass; const AKey: string): TObject;
    // Tracks AInstance under AClass+AKey; the map owns the instance from
    // here on, until the session it belongs to dies. Raises EdOpf when
    // the key is already tracked - one instance per row is the invariant
    procedure TrackInstance(AClass: TClass; const AKey: string;
      AInstance: TObject);
    // Tracks AInstance without a lookup entry (a row without identity).
    // The map still owns the instance, so the non-owning lists a session
    // OPF fills cannot leak it
    procedure TrackUnidentified(AInstance: TObject);
    // Drops the lookup entry; the instance itself stays alive in the
    // map's storage until the session dies, so references handed out
    // before keep pointing at a live object. AEpoch is the transaction
    // the delete of the row ran in (TdGConnection.TransactionsEnded,
    // read right after its statement): the map journals it, so a
    // rollback restores the entries of the transaction it ends alone
    procedure EvictInstance(AClass: TClass; const AKey: string;
      AEpoch: Integer);
    // How many rows of AClass are currently tracked (tests, diagnostics)
    function TrackedCount(AClass: TClass): Integer;
  end;

  { IdOpfWorkQueue - the deferred-write queue behind the session's unit of
    work (TdUnitOfWork in dOpfSession): the deferred counterpart of the
    identity map. The OPFs see it through this interface and through
    primitive types only, so the base OPF code carries no dependency on
    the session unit (no unit cycle). While the queue reports Deferred,
    the OPF write methods (Add/Modify/Remove) enqueue their work instead
    of executing SQL; Flush later replays the queued statements through
    the executor method pointer each entry carries (TdWorkExec below -
    an event-style method pointer, the same construct as OnClick). A
    failed statement is recorded by the executors, not raised out of
    them - see IdOpfWorkTarget.TakeFailure. }
  TdWorkExec = procedure(AEntity: TObject; AFlag: Boolean) of object;

  IdOpfWorkQueue = interface
    // True while write calls must defer into the queue; checked at every
    // write call, so flipping the session's Deferred switch takes effect
    // for every session OPF at once
    function GetDeferred: Boolean;
    // Registers AEntity for the dirty check: Flush writes the entity
    // when its current values differ from the snapshot taken here.
    // AUpdateExec is the executor the flush will run the UPDATE through
    procedure EnqueueTrack(AEntity: TObject; AClass: TClass;
      AUpdateExec: TdWorkExec; AOwner: TObject);
    // Queues an INSERT of AEntity (executed at Flush); AIgnorePK carries
    // the Add flag (the primary key may come back from the database)
    procedure EnqueueInsert(AEntity: TObject; AClass: TClass;
      AIgnorePK: Boolean; AExec: TdWorkExec; AOwner: TObject);
    // Queues an UPDATE of AEntity (executed at Flush, dirty-checked).
    // AForceWrite marks a write the flush must run even when the values
    // match the snapshot taken here: an executor can carry side effects
    // its entity's values cannot show - the related-write targets
    // propagate the foreign keys at execution time, and an unchanged
    // existing child must still be written for its key to land
    procedure EnqueueUpdate(AEntity: TObject; AClass: TClass;
      AIgnorePK: Boolean; AExec: TdWorkExec; AOwner: TObject;
      AForceWrite: Boolean);
    // Orders the pending entry of AFirst before the pending entry of
    // AThen at the next Flush: the pair becomes a dependency the flush
    // honors in its running order, whatever shape the queue's list
    // holds - a statement whose key propagation feeds another entity's
    // statement must run ahead of it, and ordering one pair cannot
    // break the order an earlier pair established. An entry missing on
    // either side (nothing queued, or already executed) registers
    // nothing: the entry the save creates later joins the queue behind
    // the entries this call made, which is the order the pair needs
    procedure OrderBefore(AFirst, AThen: TObject);
    // Queues a DELETE of AEntity (executed at Flush, never dirty-checked)
    procedure EnqueueDelete(AEntity: TObject; AClass: TClass;
      AIgnoreProps: Boolean; AExec: TdWorkExec; AOwner: TObject);
    // Drops every entry AOwner queued: a session OPF freed before Flush
    // takes its queued work with it (the entries call AOwner's write
    // methods and must not outlive it)
    procedure DropEntriesOf(AOwner: TObject);
    // The write context of AEntity's pending entry (nil when nothing is
    // queued, or its statement already consumed it): the write context
    // is where a related-write save registers the key hand-offs its
    // statement must perform - the relation declaration served and the
    // owner entity of the call. One context per entity serves every
    // call that queued it, whatever OPF made the call: the queue holds
    // one entry per entity, and a second executor replacing the first
    // would drop the first call's hand-offs if they lived anywhere
    // else. Opaque to the queue - the related-write layer creates the
    // context, appends to it and reads it back at execution (see
    // IdOpfStatementContext)
    function WriteContextOf(AEntity: TObject): TObject;
    // Attaches AContext to the pending entry of AEntity, which owns it
    // from here: the statement consumes it (the journal of the open
    // transaction keeps it for a rollback), a delete transition drops
    // it (a delete propagates no keys), the queue frees it with the
    // entry. WriteContextOf must be consulted first - the context the
    // entry already carries serves every caller, and replacing it is
    // refused
    procedure SetWriteContext(AEntity: TObject; AContext: TObject);
    // Retires a dying write target of the related-write layer (an OPF
    // freed before Flush - its targets die with it): the key hand-offs
    // AOwner registered (see WriteContextOf) leave every pending
    // entry's context and every journal record a rollback may restore,
    // and the entries AOwner queued either drop with it - like
    // DropEntriesOf drops them - or, when their context still carries
    // hand-offs another target registered, hand their pending statement
    // over to the first surviving pair's target: its executors run the
    // entry from here on, and its declaration names the table the
    // surviving pairs name too. A journal record of AOwner whose
    // context still carries surviving pairs hands itself over the same
    // way: the statement it ran (the shared child's insert) is the one
    // the surviving pairs fed from, so a rollback replays it through
    // the surviving target instead of losing the insert for good - and
    // the entry the statement closed into is re-armed to the surviving
    // executor while it waits for that rollback
    procedure RetireEntriesOf(AOwner: TObject);
  end;

  { IdOpfWorkTarget - the executor factory the session reads when a unit
    of work is registered: the session OPF hands out its write executors
    (the TObject-taking Execute* methods below), which the queue entries
    store as plain method pointers and Flush calls back. Implemented by
    TdGOpf. A failed statement is recorded by the executors, never
    raised out of them (the FPC 3.2.2 win64 unwinding cannot carry an
    exception across these frames upward, depending on code layout),
    and read back through TakeFailure after the call. }
  IdOpfWorkTarget = interface
    ['{5C0A2E6A-9B4D-4E2F-8A31-D6E4F7B90C42}']
    function InsertExecutor: TdWorkExec;
    function UpdateExecutor: TdWorkExec;
    function DeleteExecutor: TdWorkExec;
    // The failure the last executor call recorded (nil and '' when it
    // ran clean), taking it: the class of the recorded exception, its
    // message, and whether the statement itself had already run when
    // the failure happened (True: the row is written - a callback or
    // the maintenance after the statement failed - and the operation
    // must not run again; False: nothing was written)
    function TakeFailure(out AMsg: string; out AApplied: Boolean): TClass;
    // The published values of the entity as the last executor's
    // statement wrote them, taken between the statement and its
    // OnUpdated event: the dirty check measures the entity against
    // this baseline, so a change an OnUpdated handler makes is still
    // dirt for the next Flush (it was not written). '' for a delete
    // and when the statement did not run
    function WrittenSnapshot: string;
    // The transaction the last executor's statement ran in, as the
    // connection counts them (TdGConnection.TransactionsEnded), read
    // right after the statement like WrittenSnapshot - a handler of the
    // OnUpdated event that ends the transaction does not move the
    // statement into the next one. The queue journals it, so a rollback
    // restores the statements of the transaction it ends alone
    function StatementEpoch: Integer;
  end;

  { TdWorkContext - the base class of the write contexts a work entry
    carries (see IdOpfWorkQueue.WriteContextOf). The queue treats the
    context as an opaque object through its lifecycle - hand it to the
    executor's owner, consume it when the statement ran, keep it in the
    journal of the open transaction for a rollback - and names it as a
    class, not an interface: the rollback's restore is the one call that
    reaches into it, and a class stands under every {$interfaces} mode
    without an IInterface of its own }
  TdWorkContext = class(TdObject)
  public
    // A rollback restoring several statements' contexts into one
    // pending entry (an insert and the update that followed it) merges
    // instead of replacing: AppendFrom adds every hand-off of AContext
    // (a context of the same entry, of a statement that ran earlier)
    // this context does not carry yet
    procedure AppendFrom(AContext: TdWorkContext); virtual; abstract;
    // A dying write target takes its hand-offs back (see
    // IdOpfWorkQueue.RetireEntriesOf): removes the pairs AOwner
    // registered and returns the owner tag of the first pair that
    // remains - the target an entry of AOwner can hand its pending
    // statement over to; nil when nothing remains. The base class
    // carries no pairs: nothing to remove, nobody to hand over to
    function RetireOwnerPairs(AOwner: TObject): TObject; virtual;
    // A rollback of the transaction the statement wrote in takes the
    // keys the statement's propagation wrote into owners' reference
    // properties back: the rows they name are undone, and a retried
    // owner write must not carry a rolled-back row's key (with the
    // foreign keys enforced the retry fails loudly, without them it
    // writes a dangling reference). The base class wrote nothing:
    // nothing to undo
    procedure UndoPropagatedReferences; virtual;
  end;

  { IdOpfStatementContext - the hand-off of a queued statement's write
    context to its executor's owner: the work queue calls it on the
    entry's write target right before the executor runs (the context of
    the entry at that moment, nil included - a target whose earlier
    statement consumed the pairs must not re-run them at a later
    statement of the same entry). Implemented by the targets whose
    executors read the context; a target without it runs its statements
    without one. AContext is owned by the caller (the entry, or the
    journal record of the transaction being rolled back); the target
    borrows it for the one statement }
  IdOpfStatementContext = interface
    ['{F9B0A0A5-FA70-4BFF-8AA6-11F9EDBC89F1}']
    procedure SetStatementContext(AContext: TObject);
  end;

  { TdGOpf }

  generic TdGOpf<T1, T2; T3: TObject> = class(TdComponent, IdOpfWorkTarget)
  public type
    TTable = specialize TdGTable<T3>;
    TSelectBuilder = specialize TdGSelectBuilder<TTable>;
    TInsertBuilder = specialize TdGInsertBuilder<TTable>;
    TUpdateBuilder = specialize TdGUpdateBuilder<TTable>;
    TDeleteBuilder = specialize TdGDeleteBuilder<TTable>;
    TEntities = specialize TFPGObjectList<T3>;
  private
    FOnUpdated: TNotifyEvent;
    FOnUpdating: TNotifyEvent;
    FConnection: T1;
    FFieldQuote: String;
    FQuery: T2;
    FTable: TTable;
    FUpdateKind: TdOpfUpdateKind;
    // The identity map of the session this OPF belongs to, nil outside a
    // session (the broker's session OPF constructors assign it). nil means
    // vanilla behavior: every load creates fresh instances
    FIdentityMap: IdOpfIdentityMap;
    // The deferred-write queue of the session this OPF belongs to, nil
    // outside a session (the broker's session OPF constructors assign it).
    // While the queue reports Deferred, Add/Modify/Remove enqueue instead
    // of executing; nil (or Deferred=False) means vanilla immediate writes
    FWorkQueue: IdOpfWorkQueue;
    // The statement failure the deferred executors recorded instead of
    // raising it (nil when clean): the queue reads it back after every
    // executed statement (TakeFailure) and the session raises it from
    // its own frame
    FFailureClass: TClass;
    FFailureMsg: string;
    // True once the statement of the running Write* call executed. The
    // write events raise too (OnUpdating before the statement,
    // OnUpdated after it): a failure before the statement leaves
    // nothing written and the operation can run again, a failure after
    // it means the row is in (or gone) and the operation is done - the
    // queue decides by this flag
    FWriteApplied: Boolean;
    // The published values of the entity as the statement of the running
    // Write* call wrote them (dSnapshotValues, taken right after the
    // statement - before OnUpdated): what a handler changes after that
    // was not written, the queue's dirty check measures against this
    FWritten: string;
    // The transaction the statement of the running Write* call ran in
    // (FConnection.TransactionsEnded, read right after the statement -
    // before OnUpdated, like FWritten): the identity map journals an
    // eviction under it and the work queue its statement
    FStatementEpoch: Integer;
    // cached write statements: SQL of a stable table configuration does not
    // change between calls, so Add/Modify/Remove reuse it instead of
    // rebuilding it (and a builder instance) on every call
    FInsertSql: string;
    FInsertIgnorePK: Boolean;
    FInsertQuote: string;
    FInsertVersion: Integer;
    FUpdateSql: string;
    FUpdateIgnorePK: Boolean;
    FUpdateQuote: string;
    FUpdateVersion: Integer;
    FDeleteSql: string;
    FDeleteIgnoreProps: Boolean;
    FDeleteQuote: string;
    FDeleteVersion: Integer;
    // The immediate write bodies (extracted from Add/Modify/Remove so the
    // deferred diversion keeps the public methods thin): the deferred
    // Flush reaches them through the Execute* methods the queue entries
    // store as method pointers
    procedure WriteInsert(AEntity: T3;
      const AIgnorePrimaryKeys: Boolean);
    procedure WriteUpdate(AEntity: T3;
      const AIgnorePrimaryKeys: Boolean);
    procedure WriteDelete(AEntity: T3;
      const AIgnoreProperties: Boolean);
    function GetUseUtf8: Boolean;
    procedure SetUseUtf8(const AValue: Boolean);
    procedure SetTable(AValue: TTable);
    procedure InvalidateSqlCache;
    procedure CheckBuilderTableName;
    // The identity-map maintenance of the single-entity and write paths,
    // no-ops while FIdentityMap is nil: after a single-entity fill the
    // tracked instance of the row is kept in sync (refilled from the same
    // row) or a twin filled from it is tracked - the passed entity stays
    // the caller's; the identity is taken from the result row (a custom
    // SQL that projects no primary keys syncs nothing); after Add the
    // inserted row is tracked as a stub twin (the first load refills it);
    // after Remove the lookup entry goes
    procedure IdentitySyncFilled(AEntity: T3);
    procedure IdentityTrackAdded(AEntity: T3);
    procedure IdentityEvictRemoved(AEntity: T3);
    // Builds FConnection/FQuery/FTable for both constructors: the query is
    // owned by this OPF (T2.Create(Self, AConnection)), so the whole
    // statement machinery dies with the OPF no matter who owns the OPF
    procedure InitConnection(AConnection: T1; const ATableName: string);
  protected
    // Resolved field mapping for the running row loop: PopulateEntities
    // sets it before the loop and restores it afterwards, so the virtual
    // GetFields (and any override of it) fills every row through the
    // mapping built once for the result set instead of re-resolving
    // per row. nil outside row loops. Protected so relation loaders in
    // dOpfRelations can publish their own mappings to the same hook.
    FResolvedFields: TdFieldProps;
    // The framed identity key of AEntity by the table's primary keys
    // (GetKeyPropValue per component, dFrameKeyComponent framing), ''
    // while no map is set or when a key component is empty (the entity
    // has no identity). Protected so the relation loaders share it for
    // their owner entities
    function EntityKeyOf(AEntity: T3): string;
    // The framed identity key of the current result-set row by the
    // table's primary keys, '' while no map is set or when a key column
    // is missing from the result set or NULL (the row has no identity)
    function CurrentRowKey: string;
    function CreateTable: TTable; virtual;
    procedure FreeTable; virtual;
    procedure CheckEntity(AEntity: T3); virtual;
    procedure CheckEntities(AEntities: TEntities); virtual;
    procedure CheckTableName; virtual;
    function InternalFind(AEntity: T3; const ACondition: string;
      const AFillingObjectFilter: Boolean): Boolean;
    function InternalCriteriaFind(AEntity: T3; AEntities: TEntities;
      ACriteria: TdCriteria; const AFillingObjectFilter: Boolean): Boolean;
    procedure PopulateEntities(AEntities: TEntities); virtual;
    procedure DoUpdating(AEntity: T3); virtual;
    procedure DoUpdated(AEntity: T3); virtual;
  public
    // AOwner is the component owner (the connection keeps standing for it,
    // so OPFs created with this constructor die with the connection);
    // AConnection is the T1 the OPF talks to
    constructor Create(AConnection: T1;
      const ATableName: string); reintroduce; virtual; overload;
    // The owner and the connection split apart: AOwner is the component
    // owner (nil included - the caller frees the OPF, which is how the
    // session keeps the only reference), AConnection is the T1
    constructor Create(AOwner: TComponent; AConnection: T1;
      const ATableName: string); reintroduce; virtual; overload;
    destructor Destroy; override;
    procedure GetFieldNames(out AFieldNames: string); virtual;
    procedure GetConditions(out APairs: string;
      const AIgnoreProperties: Boolean = True); virtual;
    function GetConditions(
      const AIgnoreProperties: Boolean = True): string; virtual;
    procedure SetSql(const ASql: string); virtual;
    procedure SetParams(AEntity: TObject); virtual;
    procedure GetFields(AEntity: TObject); virtual;
    function Get(AEntity: T3;
      const AFillingObjectFilter: Boolean = True): Boolean; virtual;
    function Find(AEntity: T3; ACriteria: TdCriteria;
      const AFillingObjectFilter: Boolean = True): Boolean; overload; virtual;
    function Find(AEntity: T3; AEntities: TEntities;
      ACriteria: TdCriteria;
      const AFillingObjectFilter: Boolean = True): Boolean; overload; virtual;
    function Search(AEntity: T3; AEntities: TEntities;
      AParams: TObject = nil; const ASql: string = '';
      const AFillingObjectFilter: Boolean = True): Boolean; virtual;
    function List(AEntities: TEntities; AParams: TObject = nil;
      const ASql: string = ''): Boolean; overload; virtual;
    function List(AEntities: TEntities; ACriteria: TdCriteria): Boolean; overload; virtual;
    // Reads without an entity: ACriteria = nil is the whole table, the
    // same nil rule the Find/List overloads follow; a criteria contributes
    // its where only. Exists adds no LIMIT clause - the statement stays
    // portable over the dialects whose pagination the broker refuses
    function Count(ACriteria: TdCriteria = nil): Int64; virtual;
    function Exists(ACriteria: TdCriteria): Boolean; virtual;
    // One call, two statements: the where's row count lands in ATotal,
    // the paged select fills AEntities. APage and APageSize must be >= 1
    // (refused by name otherwise); a criteria that already carries a
    // Limit is refused - the page frame is the one limit of the
    // statement, never a silent override
    function Page(AEntities: TEntities; ACriteria: TdCriteria;
      const APage, APageSize: Integer; out ATotal: Int64): Boolean; virtual;
    // Save writes the entity the way SaveWithRelations writes its main
    // one: an unset key ('' or '0' on the first primary key property,
    // the key with no value a table without primary keys implies) is a
    // new row - Add inserts it and reads the generated key back - any
    // other value updates the row. Under a deferred session the decision
    // is made now and the Add/Modify it took queue as theirs
    procedure Save(AEntity: T3;
      const AIgnorePrimaryKeys: Boolean = True); virtual;
    procedure Add(AEntity: T3;
      const AIgnorePrimaryKeys: Boolean = True); virtual;
    procedure Modify(AEntity: T3;
      const AIgnorePrimaryKeys: Boolean = True); virtual;
    procedure Remove(AEntity: T3;
      const AIgnoreProperties: Boolean = True); virtual;
    // The IdOpfWorkTarget executor bodies: the unit of work's queued
    // entries call these through their TdWorkExec method pointers to run
    // the deferred statements through this OPF (the flag carries the
    // Add/Modify/Remove argument captured at enqueue time). They bypass
    // the deferred diversion (they ARE the deferred execution)
    procedure ExecuteInsert(AEntity: TObject; AIgnorePK: Boolean);
    procedure ExecuteUpdate(AEntity: TObject; AIgnorePK: Boolean);
    procedure ExecuteDelete(AEntity: TObject; AIgnoreProps: Boolean);
    // The IdOpfWorkTarget factory: this OPF's write executors as the
    // method pointers a queued entry stores
    function InsertExecutor: TdWorkExec;
    function UpdateExecutor: TdWorkExec;
    function DeleteExecutor: TdWorkExec;
    // The IdOpfWorkTarget failure report: the failure the last executor
    // call recorded, taken (nil, '' when it ran clean), with AApplied
    // telling whether its statement had already run (see the interface)
    function TakeFailure(out AMsg: string; out AApplied: Boolean): TClass;
    // The IdOpfWorkTarget baseline report: the published values as the
    // last executor's statement wrote them (see the interface)
    function WrittenSnapshot: string;
    // The IdOpfWorkTarget stamp: the transaction the last executor's
    // statement ran in (see the interface)
    function StatementEpoch: Integer;
    procedure Empty; virtual;
    procedure Commit; virtual;
    procedure Rollback; virtual;
    procedure Apply; virtual;
    procedure Discard; virtual;
    property Connection: T1 read FConnection;
    property Query: T2 read FQuery;
    // The identity map of the session this OPF belongs to (nil for OPFs
    // outside a session): when set, loads resolve rows to the tracked
    // instances (one instance per row per session), Add registers the
    // inserted row and Remove evicts it. The lists the OPF fills stop
    // owning their items - the session owns every tracked instance until
    // it dies. Written only by the session OPF constructors
    property IdentityMap: IdOpfIdentityMap read FIdentityMap write FIdentityMap;
    // The deferred-write queue of the session this OPF belongs to (nil
    // for OPFs outside a session): while it reports Deferred, Add /
    // Modify / Remove enqueue their work (Flush executes it through this
    // OPF) instead of running SQL immediately. Written only by the
    // session OPF constructors, next to IdentityMap
    property WorkQueue: IdOpfWorkQueue read FWorkQueue write FWorkQueue;
    property Table: TTable read FTable write SetTable;
    property UseUtf8: Boolean read GetUseUtf8 write SetUseUtf8;
    property UpdateKind: TdOpfUpdateKind read FUpdateKind;
    property FieldQuote: String read FFieldQuote write FFieldQuote;
    property OnUpdating: TNotifyEvent read FOnUpdating write FOnUpdating;
    property OnUpdated: TNotifyEvent read FOnUpdated write FOnUpdated;
  end;

  { TdGEntityOpf }

  generic TdGEntityOpf<T1, T2; T3: TObject> = class(specialize TdGOpf<T1, T2, T3>)
  private
    FEntity: T3;
  protected
    procedure FillEntity; virtual;
    function CreateEntity: T3; virtual;
    procedure FreeEntity; virtual;
  public
    constructor Create(AConnection: T1;
      const ATableName: string); reintroduce; overload; override;
    constructor Create(AOwner: TComponent; AConnection: T1;
      const ATableName: string); reintroduce; overload; override;
    destructor Destroy; override;
    function Get(const AFillingObjectFilter: Boolean = True): Boolean; overload;
    function Find(ACriteria: TdCriteria;
      const AFillingObjectFilter: Boolean = True): Boolean; overload;
    function Find(AEntities: TEntities; ACriteria: TdCriteria;
      const AFillingObjectFilter: Boolean = True): Boolean; overload;
    function List(AEntities: TEntities;
      AParams: TObject = nil; const ASql: string = '';
      const AFillingObjectFilter: Boolean = True): Boolean; overload;
    // reintroduce: the inherited TdGOpf.List(AEntities, AParams, ASql)
    // stays shadowed here (as it was before the criteria overload), which
    // keeps the entity-level overload group self-contained
    function List(AEntities: TEntities; ACriteria: TdCriteria): Boolean; reintroduce; overload;
    function Search(AEntities: TEntities;
      AParams: TObject = nil; const ASql: string = '';
      const AFillingObjectFilter: Boolean = True): Boolean; overload;
    procedure Add(const AIgnorePrimaryKeys: Boolean = True); overload;
    procedure Modify(const AIgnorePrimaryKeys: Boolean = True); overload;
    procedure Remove(const AIgnoreProperties: Boolean = True); overload;
    procedure Save(const AIgnorePrimaryKeys: Boolean = True); overload;
    property Entity: T3 read FEntity write FEntity;
  end;

implementation

var
  // Every TdGConnection owns its TdLogger instance, but nothing keeps two
  // connectors of one process from logging into the same file: that means
  // two TFileStream handles writing one file in parallel, which corrupts
  // the log and races inside the streams. The lock is process-wide (not
  // per instance) for exactly that case, and Log appends at the real end
  // of the file under it, because the file may have grown from the writes
  // of another logger instance since this stream last wrote.
  // The guarantee ends at the process boundary: several processes writing
  // one log file are not coordinated, and cannot be refused either — the
  // share mode that several loggers of one process need on Windows admits
  // any process, and Unix has no share modes at all. Give every process
  // its own log file (the date-suffixed names make that the natural setup).
  LoggerLock: TRTLCriticalSection;

procedure NotImplementedError;
begin
  raise EdNotImplemented.Create('Not implemented.');
end;

{ TdLogger }

constructor TdLogger.Create(const AFileName: TFileName);
begin
  inherited Create;
  SetFileName(AFileName);
  FFilter := [ltTransaction, ltSQL, ltCustom];
end;

destructor TdLogger.Destroy;
begin
  // a parallel Log of the same instance must not write into a freed stream
  EnterCriticalSection(LoggerLock);
  try
    FreeAndNil(FStream);
  finally
    LeaveCriticalSection(LoggerLock);
  end;
  inherited Destroy;
end;

procedure TdLogger.OpenStream;
var
  D: string;
  F: TFileName;
begin
  // The caller holds LoggerLock (SetActive/SetFileName), so the stream
  // swap cannot race a parallel Log of this instance.
  FreeAndNil(FStream);
  if Trim(FFileName) = '' then
    Exit;
  if FDirectory <> '' then
    D := IncludeTrailingPathDelimiter(FDirectory)
  else
    D := '';
  F := D + ChangeFileExt(FFileName, '_' + FormatDateTime('yyyymmdd', Date) +
    ExtractFileExt(FFileName));
  // fmShareDenyNone: without an explicit share mode TFileStream opens
  // exclusively (at least on Windows), so a second logger instance of the
  // same file would fail to open it altogether instead of appending
  // alongside the first one. On Unix the share flags are ignored.
  if (not FOverwrite) and FileExists(F) then
  begin
    FStream := TFileStream.Create(F, fmOpenReadWrite or fmShareDenyNone);
    FStream.Seek(FStream.Size, soBeginning);
  end
  else
    FStream := TFileStream.Create(F, fmCreate or fmShareDenyNone);
end;

procedure TdLogger.SetFileName(AValue: TFileName);
begin
  if (Trim(AValue) <> '') and (AValue <> FFileName) then
  begin
    EnterCriticalSection(LoggerLock);
    try
      FFileName := AValue;
      if FActive then
        OpenStream;
    finally
      LeaveCriticalSection(LoggerLock);
    end;
  end;
end;

procedure TdLogger.SetActive(AValue: Boolean);
begin
  if AValue <> FActive then
  begin
    // closing frees the stream a parallel Log may be writing into, and
    // opening recreates it: both go under the same lock as Log
    EnterCriticalSection(LoggerLock);
    try
      FActive := AValue;
      if FActive then
        OpenStream
      else
        FreeAndNil(FStream);
    finally
      LeaveCriticalSection(LoggerLock);
    end;
  end;
end;

procedure TdLogger.Log(const AType: TdLogType; AMsg: string);
var
  T: string;
  LE: string[Length(LineEnding)] = LineEnding;
begin
  if FActive and (AType in FFilter) then
  begin
    WriteStr(T, AType);
    Delete(T, 1, 2);
    AMsg := FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now) + ' - ' + T +
      ': ' + AMsg;
    // see LoggerLock above: the seek keeps every record an append at the
    // file's real end, so records of several logger instances sharing one
    // file interleave instead of overwriting each other
    EnterCriticalSection(LoggerLock);
    try
      if Assigned(FStream) then
      begin
        FStream.Seek(0, soEnd);
        FStream.Write(AMsg[1], Length(AMsg));
        FStream.Write(LE[1], Length(LE));
      end;
    finally
      LeaveCriticalSection(LoggerLock);
    end;
    // the event fires outside the lock: a handler must stay free to log
    // itself without deadlocking on the non-reentrant section
    if Assigned(FOnLogging) then
      FOnLogging(AType, AMsg);
  end;
end;

procedure TdLogger.LogFmt(const AType: TdLogType; const AMsg: string;
  const AArgs: array of const);
begin
  Log(AType, Format(AMsg, AArgs));
end;

{ TdWorkContext }

function TdWorkContext.RetireOwnerPairs(AOwner: TObject): TObject;
begin
  // no pairs of its own: nothing to remove, nobody to hand an entry
  // over to (the related-write context overrides this)
  Result := nil;
end;

procedure TdWorkContext.UndoPropagatedReferences;
begin
  // nothing of its own was written (the related-write context
  // overrides this)
end;

{ TdConnectionBroker }

constructor TdConnectionBroker.Create;
begin
  inherited Create;
end;

procedure TdConnectionBroker.Connect;
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.Disconnect;
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.StartTransaction;
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.Commit;
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.CommitRetaining;
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.Rollback;
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.RollbackRetaining;
begin
  NotImplementedError;
end;

function TdConnectionBroker.InTransaction: Boolean;
begin
  Result := False;
  NotImplementedError;
end;

function TdConnectionBroker.GetConnection: TObject;
begin
  Result := nil;
  NotImplementedError;
end;

function TdConnectionBroker.GetTransaction: TObject;
begin
  Result := nil;
  NotImplementedError;
end;

function TdConnectionBroker.GetConnected: Boolean;
begin
  Result := False;
  NotImplementedError;
end;

function TdConnectionBroker.GetDatabase: string;
begin
  Result := '';
  NotImplementedError;
end;

function TdConnectionBroker.GetDriver: string;
begin
  Result := '';
  NotImplementedError;
end;

function TdConnectionBroker.GetHost: string;
begin
  Result := '';
  NotImplementedError;
end;

function TdConnectionBroker.GetPassword: string;
begin
  Result := '';
  NotImplementedError;
end;

function TdConnectionBroker.GetPort: Integer;
begin
  Result := 0;
  NotImplementedError;
end;

function TdConnectionBroker.GetUser: string;
begin
  Result := '';
  NotImplementedError;
end;

function TdConnectionBroker.GetConnectorType: string;
begin
  Result := '';
  NotImplementedError;
end;

procedure TdConnectionBroker.SetConnected(const AValue: Boolean);
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.SetDatabase(const AValue: string);
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.SetDriver(const AValue: string);
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.SetHost(const AValue: string);
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.SetPassword(const AValue: string);
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.SetPort(const AValue: Integer);
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.SetUser(const AValue: string);
begin
  NotImplementedError;
end;

procedure TdConnectionBroker.SetConnectorType(const AValue: string);
begin
  NotImplementedError;
end;

{ TdGConnection }

constructor TdGConnection.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  CheckBrokerClass;
  CheckLoggerClass;
  FBroker := T1.Create;
  FLogger := T2.Create('');
  FStrictTransactions := True;
  FTransactionStateKnown := True;
end;

destructor TdGConnection.Destroy;
begin
  FBroker.Free;
  FLogger.Free;
  inherited Destroy;
end;

procedure TdGConnection.CheckBrokerClass;
begin
  if not T1.InheritsFrom(TdConnectionBroker) then
    raise EdConnection.CreateFmt('Invalid broker class: "%s".', [ShortString(T1.ClassName)]);
end;

procedure TdGConnection.CheckBroker;
begin
  if FBroker = nil then
    raise EdConnection.Create('Broker not assigned.');
end;

procedure TdGConnection.CheckLoggerClass;
begin
  if not T2.InheritsFrom(TdLogger) then
    raise EdConnection.CreateFmt('Invalid logger class: "%s".', [ShortString(T2.ClassName)]);
end;

function TdGConnection.GetConnected: Boolean;
begin
  CheckBroker;
  Result := FBroker.Connected;
end;

function TdGConnection.GetDatabase: string;
begin
  CheckBroker;
  Result := FBroker.Database;
end;

function TdGConnection.GetDriver: string;
begin
  CheckBroker;
  Result := FBroker.Driver;
end;

function TdGConnection.GetHost: string;
begin
  CheckBroker;
  Result := FBroker.Host;
end;

function TdGConnection.GetPassword: string;
begin
  CheckBroker;
  Result := FBroker.Password;
end;

function TdGConnection.GetPort: Integer;
begin
  CheckBroker;
  Result := FBroker.Port;
end;

function TdGConnection.GetUser: string;
begin
  CheckBroker;
  Result := FBroker.User;
end;

function TdGConnection.GetConnectorType: string;
begin
  CheckBroker;
  Result := FBroker.ConnectorType;
end;

procedure TdGConnection.SetConnected(const AValue: Boolean);
begin
  CheckBroker;
  FBroker.Connected := AValue;
end;

procedure TdGConnection.SetDatabase(const AValue: string);
begin
  CheckBroker;
  FBroker.Database := AValue;
end;

procedure TdGConnection.SetDriver(const AValue: string);
begin
  CheckBroker;
  FBroker.Driver := AValue;
end;

procedure TdGConnection.SetHost(const AValue: string);
begin
  CheckBroker;
  FBroker.Host := AValue;
end;

procedure TdGConnection.SetPassword(const AValue: string);
begin
  CheckBroker;
  FBroker.Password := AValue;
end;

procedure TdGConnection.SetPort(const AValue: Integer);
begin
  CheckBroker;
  FBroker.Port := AValue;
end;

procedure TdGConnection.SetUser(const AValue: string);
begin
  CheckBroker;
  FBroker.User := AValue;
end;

procedure TdGConnection.SetConnectorType(const AValue: string);
begin
  CheckBroker;
  FBroker.ConnectorType := AValue;
end;

procedure TdGConnection.Connect;
begin
  CheckBroker;
  FLogger.Log(ltConnection, 'Trying Connection.Connect');
  try
    FBroker.Connect;
  except
    on E: Exception do
    begin
      FLogger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
end;

procedure TdGConnection.Disconnect;
begin
  CheckBroker;
  FLogger.Log(ltConnection, 'Trying Connection.Disconnect');
  try
    FBroker.Disconnect;
  except
    on E: Exception do
    begin
      FLogger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
end;

procedure TdGConnection.StartTransaction;
begin
  CheckBroker;
  if ExplicitTransaction then
    raise EdConnection.Create(
      'StartTransaction: a transaction is already active.');
  if InTransaction then
  begin
    // SQLdb started the shared transaction implicitly (e.g. by a previous
    // read); it holds no work of its own, so adopt it instead of failing.
    FLogger.Log(ltTransaction, 'Connection.StartTransaction adopts the active transaction');
  end
  else
  begin
    FLogger.Log(ltTransaction, 'Trying Connection.StartTransaction');
    try
      FBroker.StartTransaction;
    except
      on E: Exception do
      begin
        FLogger.Log(ltErrors, E.Message);
        raise;
      end;
    end;
  end;
  // the transaction stands from here, started or adopted: the
  // connection sees it, so its end counts even without a statement
  // in between
  NoteTransactionState;
  FExplicitTransaction := True;
end;

procedure TdGConnection.Commit;
begin
  CheckBroker;
  FLogger.Log(ltTransaction, 'Trying Connection.Commit');
  try
    FBroker.Commit;
  except
    on E: Exception do
    begin
      FLogger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
  // the transaction is over: noted at once, so the next one counts as
  // another one even when a statement that bypasses the queries
  // starts it
  NoteTransactionState;
  FExplicitTransaction := False;
end;

procedure TdGConnection.CommitIfActive;
begin
  CheckBroker;
  if InTransaction then
    Commit;
end;

procedure TdGConnection.CommitRetaining;
begin
  CheckBroker;
  FLogger.Log(ltTransaction, 'Trying Connection.CommitRetaining');
  try
    FBroker.CommitRetaining;
  except
    on E: Exception do
    begin
      FLogger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
end;

procedure TdGConnection.Rollback;
begin
  CheckBroker;
  FLogger.Log(ltTransaction, 'Trying Connection.Rollback');
  try
    FBroker.Rollback;
  except
    on E: Exception do
    begin
      FLogger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
  // the transaction is over: noted at once, see Commit
  NoteTransactionState;
  FExplicitTransaction := False;
end;

procedure TdGConnection.RollbackRetaining;
begin
  CheckBroker;
  FLogger.Log(ltTransaction, 'Trying Connection.RollbackRetaining');
  try
    FBroker.RollbackRetaining;
  except
    on E: Exception do
    begin
      FLogger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
end;

function TdGConnection.InTransaction: Boolean;
begin
  CheckBroker;
  // this one is asked for, not just looked at (NoteTransactionState): a
  // broker without InTransaction answers with the error it always did
  Result := FBroker.InTransaction;
  // a transaction that was active at the previous look ended since
  if FTransactionSeen and not Result then
    Inc(FTransactionsEnded);
  FTransactionSeen := Result;
end;

procedure TdGConnection.NoteTransactionState;
begin
  // the look is passive: InTransaction is the broker's to implement
  // like every broker method, and a broker used for its statements
  // alone may leave it out - that must not be what makes a statement
  // fail. Nothing is known about the transaction for it then, and
  // nothing is counted: asked once, never again
  if not FTransactionStateKnown then
    Exit;
  try
    InTransaction;
  except
    on EdNotImplemented do
      FTransactionStateKnown := False;
  end;
end;

function TdGConnection.TransactionsEnded: Integer;
begin
  Result := FTransactionsEnded;
end;

function TdGConnection.GetExplicitTransaction: Boolean;
begin
  // The transaction may have ended elsewhere (e.g. Query.Apply); drop the
  // flag as soon as it is no longer active.
  if FExplicitTransaction and not InTransaction then
    FExplicitTransaction := False;
  Result := FExplicitTransaction;
end;

procedure TdGConnection.RunInTransaction(AProc: TdTransactionProc);
var
  Active, Joined: Boolean;
begin
  CheckBroker;
  if not Assigned(AProc) then
    raise EdConnection.Create(
      'RunInTransaction: the procedure is not assigned.');
  // SQLdb starts the shared transaction implicitly on the first statement,
  // so an "already active" transaction is the normal case, and who started
  // it decides what the scope does with it. An explicit one - opened by
  // StartTransaction or by an outer scope - has an owner: the scope joins
  // it and, on success, leaves it open for that owner to commit. An
  // implicit one - a read before the scope - is nobody's: the writes of
  // the scope pass the strict guard because the scope declares the
  // transaction explicit, and nobody would ever commit them. So the scope
  // adopts it, exactly like StartTransaction does, and commits it itself.
  // On error the whole transaction is rolled back either way
  Active := InTransaction;
  Joined := Active and ExplicitTransaction;
  if Joined then
    FLogger.Log(ltTransaction, 'Trying Connection.RunInTransaction (joined)')
  else
  begin
    if Active then
      FLogger.Log(ltTransaction,
        'Trying Connection.RunInTransaction (adopted)')
    else
      FLogger.Log(ltTransaction, 'Trying Connection.RunInTransaction');
    // starts a transaction, or adopts the active implicit one and makes
    // it explicit: either way the scope answers for it from here
    StartTransaction;
  end;
  try
    AProc;
    // the transaction the scope started or adopted is its own to end
    if not Joined then
      Commit;
  except
    on E: Exception do
    begin
      FLogger.Log(ltErrors, E.Message);
      if InTransaction then
        Rollback;
      raise;
    end;
  end;
end;

{ TdQueryBroker }

constructor TdQueryBroker.Create;
begin
  inherited Create;
end;

procedure TdQueryBroker.ApplyUpdates;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.CancelUpdates;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Apply;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.ApplyRetaining;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Undo;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.UndoRetaining;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Commit;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Rollback;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Append;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Insert;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Edit;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Cancel;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Delete;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Open;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Close;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Refresh;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.First;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Prior;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Next;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Last;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Post;
begin
  NotImplementedError;
end;

procedure TdQueryBroker.Execute;
begin
  NotImplementedError;
end;

function TdQueryBroker.GetLastInsertId: Int64;
begin
  // Neutral contract: a broker that cannot report a DB-generated key
  // returns 0 instead of raising, so TdGOpf.Add keeps working with any
  // custom broker - the key property is then left untouched.
  Result := 0;
end;

function TdQueryBroker.LimitClause(const ACount, AOffset: Integer): string;
begin
  // Standard SQL pagination: SQLite, MySQL/MariaDB, PostgreSQL and the
  // other LIMIT/OFFSET dialects. Servers with a different syntax get
  // their clause from a broker override (the driver knowledge lives in
  // the broker, like GetLastInsertId does)
  Result := 'LIMIT ' + IntToStr(ACount);
  if AOffset > 0 then
    Result := Result + ' OFFSET ' + IntToStr(AOffset);
end;

function TdQueryBroker.RowsAffected: Int64;
begin
  Result := 0;
  NotImplementedError;
end;

function TdQueryBroker.Locate(const AKeyFields: string;
  const AKeyValues: Variant; const AOptions: TLocateOptions): Boolean;
begin
  Result := False;
  NotImplementedError;
end;

function TdQueryBroker.Param(const AName: string): TParam;
begin
  Result := nil;
  NotImplementedError;
end;

function TdQueryBroker.Field(const AName: string): TField;
begin
  Result := nil;
  NotImplementedError;
end;

function TdQueryBroker.FieldDef(const AName: string): TFieldDef;
begin
  Result := nil;
  NotImplementedError;
end;

function TdQueryBroker.Count: Int64;
begin
  Result := 0;
  NotImplementedError;
end;

function TdQueryBroker.IsEmpty: Boolean;
begin
  Result := False;
  NotImplementedError;
end;

function TdQueryBroker.GetBookmark: TBookmark;
begin
  Result := nil;
  NotImplementedError;
end;

procedure TdQueryBroker.GotoBookmark(ABookmark: TBookmark);
begin
  NotImplementedError;
end;

function TdQueryBroker.GetConnection: TObject;
begin
  Result := nil;
  NotImplementedError;
end;

function TdQueryBroker.GetUseUtf8: Boolean;
begin
  Result := False;
  NotImplementedError;
end;

function TdQueryBroker.GetActive: Boolean;
begin
  Result := False;
  NotImplementedError;
end;

function TdQueryBroker.GetBOF: Boolean;
begin
  Result := False;
  NotImplementedError;
end;

function TdQueryBroker.GetDataSet: TDataSet;
begin
  Result := nil;
  NotImplementedError;
end;

function TdQueryBroker.GetDataSource: TDataSource;
begin
  Result := nil;
  NotImplementedError;
end;

function TdQueryBroker.GetEOF: Boolean;
begin
  Result := False;
  NotImplementedError;
end;

function TdQueryBroker.GetFieldDefs: TFieldDefs;
begin
  Result := nil;
  NotImplementedError;
end;

function TdQueryBroker.GetFields: TFields;
begin
  Result := nil;
  NotImplementedError;
end;

function TdQueryBroker.GetModified: Boolean;
begin
  Result := False;
  NotImplementedError;
end;

function TdQueryBroker.GetParams: TParams;
begin
  Result := nil;
  NotImplementedError;
end;

function TdQueryBroker.GetPosition: Int64;
begin
  Result := 0;
  NotImplementedError;
end;

function TdQueryBroker.GetSQL: TStrings;
begin
  Result := nil;
  NotImplementedError;
end;

function TdQueryBroker.GetState: TDataSetState;
begin
  Result := dsInactive;
  NotImplementedError;
end;

procedure TdQueryBroker.SetActive(const AValue: Boolean);
begin
  NotImplementedError;
end;

procedure TdQueryBroker.SetConnection(AValue: TObject);
begin
  NotImplementedError;
end;

procedure TdQueryBroker.SetDataSource(AValue: TDataSource);
begin
  NotImplementedError;
end;

procedure TdQueryBroker.SetPosition(const AValue: Int64);
begin
  NotImplementedError;
end;

procedure TdQueryBroker.SetUseUtf8(const AValue: Boolean);
begin
  NotImplementedError;
end;

{ TdGQuery }

constructor TdGQuery.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  InitQuery(AOwner);
end;

constructor TdGQuery.Create(AOwner, AConnection: TComponent);
begin
  inherited Create(AOwner);
  InitQuery(AConnection);
end;

procedure TdGQuery.InitQuery(AConnection: TComponent);
begin
  CheckBrokerClass;
  if (AConnection <> nil) and not AConnection.ClassType.InheritsFrom(T2) then
    raise EdQuery.CreateFmt('Invalid connection class: "%s".',
      [ShortString(AConnection.ClassName)]);
  FBroker := T1.Create;
  if AConnection <> nil then
  begin
    FConnection := T2(AConnection);
    FBroker.Connection := FConnection.Broker.Connection;
  end;
end;

destructor TdGQuery.Destroy;
begin
  FBroker.Free;
  inherited Destroy;
end;

procedure TdGQuery.GetFields(AEntity: TObject);
begin
  Connection.Logger.Log(ltCustom, 'Trying Query.GetFields');
  try
    dUtils.dGetFields(AEntity, Fields, UseUtf8);
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
end;

procedure TdGQuery.SetFields(AEntity: TObject);
begin
  Connection.Logger.Log(ltCustom, 'Trying Query.SetFields');
  try
    dUtils.dSetFields(AEntity, Fields, UseUtf8);
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
end;

procedure TdGQuery.GetParams(AEntity: TObject);
begin
  Connection.Logger.Log(ltCustom, 'Trying Query.GetParams');
  try
    dUtils.dGetParams(AEntity, Params, UseUtf8);
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
end;

procedure TdGQuery.SetParams(AEntity: TObject);
begin
  Connection.Logger.Log(ltCustom, 'Trying Query.SetParams');
  try
    dUtils.dSetParams(AEntity, Params, UseUtf8);
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
end;

procedure TdGQuery.CheckBrokerClass;
begin
  if not T1.InheritsFrom(TdQueryBroker) then
    raise EdQuery.CreateFmt('Invalid broker class: "%s".', [ShortString(T1.ClassName)]);
end;

procedure TdGQuery.CheckBroker;
begin
  if FBroker = nil then
    raise EdQuery.Create('Broker not assigned.');
end;

procedure TdGQuery.CheckConnection;
begin
  if FConnection = nil then
    raise EdQuery.Create('Connection not assigned.');
end;

procedure TdGQuery.NoteTransactionState;
begin
  if Connection <> nil then
    Connection.NoteTransactionState;
end;

procedure TdGQuery.CheckExplicitTransaction(const AMethod: string);
begin
  // before the statement: the connection sees whether the transaction
  // it saw active ended meanwhile, and counts that end before this
  // statement opens the next one
  NoteTransactionState;
  // a query without an owner has no strict mode to enforce
  if (Connection = nil) or not Connection.StrictTransactions or
    Connection.ExplicitTransaction then
    Exit;
  raise EdQuery.CreateFmt('"%s" requires an explicit transaction ' +
    '(Connection.StrictTransactions is enabled). Use Connection.' +
    'StartTransaction ... Apply or Connection.RunInTransaction.', [AMethod]);
end;

procedure TdGQuery.CheckReadonlyStatement(const AMethod: string);
const
  WriteVerbs: array [0..15] of string = (
    'insert', 'update', 'delete', 'replace', 'merge', 'create', 'drop',
    'alter', 'truncate', 'grant', 'revoke', 'begin', 'commit', 'rollback',
    'savepoint', 'call');
var
  S, V: string;
  Depth, I: Integer;
begin
  // before the statement: see CheckExplicitTransaction
  NoteTransactionState;
  if (Connection = nil) or not Connection.StrictTransactions or
    Connection.ExplicitTransaction then
    Exit;
  // SQLdb can open statements that return rows, and some of them write
  // (e.g. PostgreSQL "insert ... returning"); there is no full SQL parser
  // here, leading comments are skipped and the leading verb decides.
  S := LowerCase(Trim(SQL.Text));
  while True do
  begin
    if (Copy(S, 1, 2) = '--') or (Copy(S, 1, 1) = '#') then
    begin
      // line comment: up to the end of line
      I := Pos(#10, S);
      if I = 0 then
        S := ''
      else
        S := Trim(Copy(S, I + 1, MaxInt));
    end
    else if Copy(S, 1, 2) = '/*' then
    begin
      // block comment, nested the PostgreSQL way
      // (System.Delete: the class has its own parameterless Delete)
      Depth := 1;
      System.Delete(S, 1, 2);
      while (Depth > 0) and (S <> '') do
        if Copy(S, 1, 2) = '/*' then
        begin
          Inc(Depth);
          System.Delete(S, 1, 2);
        end
        else if Copy(S, 1, 2) = '*/' then
        begin
          Dec(Depth);
          System.Delete(S, 1, 2);
        end
        else
          System.Delete(S, 1, 1);
      S := Trim(S);
    end
    else
      Break;
  end;
  // take the leading verb: it may be followed by any SQL whitespace, '('
  // or an inline comment marker (PostgreSQL treats comments as whitespace)
  I := 1;
  while (I <= Length(S)) and not (S[I] in [' ', #9, #10, #13, '(',
    '-', '#', '/']) do
    Inc(I);
  V := Copy(S, 1, I - 1);
  for I := Low(WriteVerbs) to High(WriteVerbs) do
    if V = WriteVerbs[I] then
      raise EdQuery.CreateFmt('"%s" received the write statement "%s..." ' +
        'without an explicit transaction (Connection.StrictTransactions ' +
        'is enabled). Use Query.Execute inside StartTransaction ... Apply ' +
        'or Connection.RunInTransaction.', [AMethod, WriteVerbs[I]]);
end;

function TdGQuery.CheckTransaction(const AMethod: string;
  ARequireExplicit: Boolean): Boolean;
begin
  // the look before the transaction call: InTransaction takes note
  if Connection.InTransaction then
  begin
    // A read leaves the implicit transaction active; in strict mode the
    // write-flushing methods may not commit it without an explicit unit.
    if ARequireExplicit then
      CheckExplicitTransaction(AMethod);
    Exit(True);
  end;
  if Connection.StrictTransactions then
    raise EdQuery.CreateFmt(
      '"%s" requires an active transaction. Use Connection.StartTransaction ... %s ' +
      'or Connection.RunInTransaction.', [AMethod, AMethod]);
  Connection.Logger.Log(ltTransaction, Format(
    'Warning: "%s" ignored: no active transaction. ' +
    'Set Connection.StrictTransactions := True to turn this into an error.',
    [AMethod]));
  Result := False;
end;

function TdGQuery.GetActive: Boolean;
begin
  CheckBroker;
  Result := FBroker.Active;
end;

function TdGQuery.GetBOF: Boolean;
begin
  CheckBroker;
  Result := FBroker.BOF;
end;

function TdGQuery.GetDataSet: TDataSet;
begin
  CheckBroker;
  Result := FBroker.DataSet;
end;

function TdGQuery.GetDataSource: TDataSource;
begin
  CheckBroker;
  Result := FBroker.DataSource;
end;

function TdGQuery.GetEOF: Boolean;
begin
  CheckBroker;
  Result := FBroker.EOF;
end;

function TdGQuery.GetFieldDefs: TFieldDefs;
begin
  CheckBroker;
  Result := FBroker.FieldDefs;
end;

function TdGQuery.GetFields: TFields;
begin
  CheckBroker;
  Result := FBroker.Fields;
end;

function TdGQuery.GetModified: Boolean;
begin
  CheckBroker;
  Result := FBroker.Modified;
end;

function TdGQuery.GetParams: TParams;
begin
  CheckBroker;
  Result := FBroker.Params;
end;

function TdGQuery.GetPosition: Int64;
begin
  CheckBroker;
  Result := FBroker.Position;
end;

function TdGQuery.GetSQL: TStrings;
begin
  CheckBroker;
  Result := FBroker.SQL;
end;

function TdGQuery.GetState: TDataSetState;
begin
  CheckBroker;
  Result := FBroker.State;
end;

function TdGQuery.GetUseUtf8: Boolean;
begin
  CheckBroker;
  Result := FBroker.UseUtf8;
end;

procedure TdGQuery.SetActive(const AValue: Boolean);
begin
  CheckBroker;
  if AValue then
    CheckReadonlyStatement('Query.Active');
  FBroker.Active := AValue;
  // opening ran a statement: the connection sees the transaction stand
  if AValue then
    NoteTransactionState;
end;

procedure TdGQuery.SetDataSource(AValue: TDataSource);
begin
  CheckBroker;
  FBroker.DataSource := AValue;
end;

procedure TdGQuery.SetPosition(const AValue: Int64);
begin
  CheckBroker;
  FBroker.Position := AValue;
end;

procedure TdGQuery.SetUseUtf8(const AValue: Boolean);
begin
  CheckBroker;
  FBroker.UseUtf8 := AValue;
end;

procedure TdGQuery.ApplyUpdates;
begin
  CheckBroker;
  CheckConnection;
  CheckExplicitTransaction('Query.ApplyUpdates');
  Connection.Logger.Log(ltCustom, 'Trying Query.ApplyUpdates');
  try
    FBroker.ApplyUpdates;
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
end;

procedure TdGQuery.CancelUpdates;
begin
  CheckBroker;
  CheckConnection;
  Connection.Logger.Log(ltCustom, 'Trying Query.CancelUpdates');
  try
    FBroker.CancelUpdates;
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
end;

procedure TdGQuery.Apply;
begin
  CheckBroker;
  CheckConnection;
  Connection.Logger.Log(ltTransaction, 'Trying Query.Apply');
  if not CheckTransaction('Query.Apply', True) then
    Exit;
  try
    FBroker.Apply;
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
  NoteTransactionState; // the call may have ended the transaction
end;

procedure TdGQuery.ApplyRetaining;
begin
  CheckBroker;
  CheckConnection;
  Connection.Logger.Log(ltTransaction, 'Trying Query.ApplyRetaining');
  if not CheckTransaction('Query.ApplyRetaining', True) then
    Exit;
  try
    FBroker.ApplyRetaining;
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
end;

procedure TdGQuery.Undo;
begin
  CheckBroker;
  CheckConnection;
  Connection.Logger.Log(ltTransaction, 'Trying Query.Undo');
  if not CheckTransaction('Query.Undo') then
    Exit;
  try
    FBroker.Undo;
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
  NoteTransactionState; // the call may have ended the transaction
end;

procedure TdGQuery.UndoRetaining;
begin
  CheckBroker;
  CheckConnection;
  Connection.Logger.Log(ltTransaction, 'Trying Query.UndoRetaining');
  if not CheckTransaction('Query.UndoRetaining') then
    Exit;
  try
    FBroker.UndoRetaining;
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
end;

procedure TdGQuery.Commit;
begin
  CheckBroker;
  CheckConnection;
  Connection.Logger.Log(ltTransaction, 'Trying Query.Commit');
  if not CheckTransaction('Query.Commit') then
    Exit;
  try
    FBroker.Commit;
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
  NoteTransactionState; // the call may have ended the transaction
end;

procedure TdGQuery.Rollback;
begin
  CheckBroker;
  CheckConnection;
  Connection.Logger.Log(ltTransaction, 'Trying Query.Rollback');
  if not CheckTransaction('Query.Rollback') then
    Exit;
  try
    FBroker.Rollback;
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
  NoteTransactionState; // the call may have ended the transaction
end;

procedure TdGQuery.Append;
begin
  CheckBroker;
  FBroker.Append;
end;

procedure TdGQuery.Insert;
begin
  CheckBroker;
  FBroker.Insert;
end;

procedure TdGQuery.Edit;
begin
  CheckBroker;
  FBroker.Edit;
end;

procedure TdGQuery.Cancel;
begin
  CheckBroker;
  FBroker.Cancel;
end;

procedure TdGQuery.Delete;
begin
  CheckBroker;
  // same as Post: sqoAutoApplyUpdates can turn Delete into a direct write
  CheckExplicitTransaction('Query.Delete');
  FBroker.Delete;
end;

procedure TdGQuery.Open;
var
  S: string;
begin
  CheckBroker;
  CheckConnection;
  CheckReadonlyStatement('Query.Open');
  S := Trim(SQL.Text);
  dUtils.dParameterizeSQL(S, Params);
  Connection.Logger.Log(ltSQL, 'Trying Query.Open: ' + S);
  try
    FBroker.Open;
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
  // the statement may have opened a transaction: the connection sees
  // it stand
  NoteTransactionState;
end;

procedure TdGQuery.Close;
begin
  CheckBroker;
  FBroker.Close;
end;

procedure TdGQuery.Refresh;
begin
  CheckBroker;
  // TDataSet.Refresh posts pending edits first, and with SQLdb's
  // sqoAutoApplyUpdates that post writes; in strict mode such a flush
  // needs an explicit transaction, a plain re-read stays allowed
  if Modified then
    CheckExplicitTransaction('Query.Refresh');
  FBroker.Refresh;
end;

procedure TdGQuery.First;
begin
  CheckBroker;
  FBroker.First;
end;

procedure TdGQuery.Prior;
begin
  CheckBroker;
  FBroker.Prior;
end;

procedure TdGQuery.Next;
begin
  CheckBroker;
  FBroker.Next;
end;

procedure TdGQuery.Last;
begin
  CheckBroker;
  FBroker.Last;
end;

procedure TdGQuery.Post;
begin
  CheckBroker;
  // with SQLdb's sqoAutoApplyUpdates Post itself writes; in strict mode that
  // must stay inside an explicit transaction like any other write
  CheckExplicitTransaction('Query.Post');
  FBroker.Post;
end;

procedure TdGQuery.Execute;
var
  S: string;
begin
  CheckBroker;
  CheckConnection;
  CheckExplicitTransaction('Query.Execute');
  S := Trim(SQL.Text);
  dUtils.dParameterizeSQL(S, Params);
  Connection.Logger.Log(ltSQL, 'Trying Query.Execute: ' + S);
  try
    FBroker.Execute;
  except
    on E: Exception do
    begin
      Connection.Logger.Log(ltErrors, E.Message);
      raise;
    end;
  end;
  // the statement may have opened a transaction: the connection sees
  // it stand
  NoteTransactionState;
end;

function TdGQuery.RowsAffected: Int64;
begin
  CheckBroker;
  Result := FBroker.RowsAffected;
end;

function TdGQuery.GetLastInsertId: Int64;
begin
  CheckBroker;
  Result := FBroker.GetLastInsertId;
end;

function TdGQuery.Locate(const AKeyFields: string; const AKeyValues: Variant;
  const AOptions: TLocateOptions): Boolean;
begin
  CheckBroker;
  Result := FBroker.Locate(AKeyFields, AKeyValues, AOptions);
end;

function TdGQuery.Param(const AName: string): TParam;
begin
  CheckBroker;
  Result := FBroker.Param(AName);
end;

function TdGQuery.Field(const AName: string): TField;
begin
  CheckBroker;
  Result := FBroker.Field(AName);
end;

function TdGQuery.FieldDef(const AName: string): TFieldDef;
begin
  CheckBroker;
  Result := FBroker.FieldDef(AName);
end;

function TdGQuery.Count: Int64;
begin
  CheckBroker;
  Result := FBroker.Count;
end;

function TdGQuery.IsEmpty: Boolean;
begin
  CheckBroker;
  Result := FBroker.IsEmpty;
end;

function TdGQuery.GetBookmark: TBookmark;
begin
  CheckBroker;
  Result := FBroker.Bookmark;
end;

procedure TdGQuery.GotoBookmark(ABookmark: TBookmark);
begin
  CheckBroker;
  FBroker.GotoBookmark(ABookmark);
end;

procedure TdGQuery.AddSql(const ASql: string);
begin
  CheckBroker;
  CheckConnection;
  Connection.Logger.Log(ltSQL, 'Trying add SQL: ' + ASql);
  FBroker.SQL.Add(ASql);
end;

{ TdGEntityQuery }

constructor TdGEntityQuery.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FEntity := CreateEntity;
end;

constructor TdGEntityQuery.Create(AOwner, AConnection: TComponent);
begin
  inherited Create(AOwner, AConnection);
  FEntity := CreateEntity;
end;

destructor TdGEntityQuery.Destroy;
begin
  FreeEntity;
  inherited Destroy;
end;

function TdGEntityQuery.CreateEntity: T3;
begin
  Result := T3.Create;
end;

procedure TdGEntityQuery.FreeEntity;
begin
  FreeAndNil(FEntity);
end;

procedure TdGEntityQuery.GetFields;
begin
  inherited GetFields(FEntity);
end;

procedure TdGEntityQuery.SetFields;
begin
  inherited SetFields(FEntity);
end;

procedure TdGEntityQuery.GetParams;
begin
  inherited GetParams(FEntity);
end;

procedure TdGEntityQuery.SetParams;
begin
  inherited SetParams(FEntity);
end;

{ TdGOpf }

constructor TdGOpf.Create(AConnection: T1; const ATableName: string);
begin
  // the connection stays the component owner: the OPF dies with it, the
  // historical behavior of this constructor. The bodies are not chained
  // through the virtual constructor: the dispatch would land in a
  // descendant override and run TComponent.Create twice
  inherited Create(AConnection);
  InitConnection(AConnection, ATableName);
end;

constructor TdGOpf.Create(AOwner: TComponent; AConnection: T1;
  const ATableName: string);
begin
  inherited Create(AOwner);
  InitConnection(AConnection, ATableName);
end;

procedure TdGOpf.InitConnection(AConnection: T1; const ATableName: string);
begin
  FConnection := AConnection;
  // the query is owned by this OPF, not by the connection: the connection
  // can then never free the query behind a still-living OPF's back (the
  // component destruction of an owner runs LIFO, which freed the query
  // before the OPF and left FQuery dangling in its destructor)
  FQuery := T2.Create(Self, AConnection);
  FTable := CreateTable;
  FTable.Name := ATableName;
end;

destructor TdGOpf.Destroy;
begin
  // a session OPF freed before Flush takes its queued work with it: the
  // entries call this OPF's own write methods and must not outlive it
  // (the entity instances themselves stay with the session)
  if FWorkQueue <> nil then
    FWorkQueue.DropEntriesOf(Self);
  FQuery.Free;
  FreeTable;
  inherited Destroy;
end;

function TdGOpf.GetUseUtf8: Boolean;
begin
  Result := FQuery.UseUtf8;
end;

procedure TdGOpf.SetUseUtf8(const AValue: Boolean);
begin
  FQuery.UseUtf8 := AValue;
end;

function TdGOpf.CreateTable: TTable;
begin
  Result := TTable.Create;
end;

procedure TdGOpf.FreeTable;
begin
  FreeAndNil(FTable);
end;

procedure TdGOpf.SetTable(AValue: TTable);
begin
  if FTable = AValue then
    Exit;
  FTable := AValue;
  InvalidateSqlCache;
end;

procedure TdGOpf.InvalidateSqlCache;
begin
  // the cached statements belong to the current table configuration:
  // a new table invalidates all of them at once (other changes, like
  // IgnoredFields, are caught by Table.Version)
  FInsertSql := '';
  FUpdateSql := '';
  FDeleteSql := '';
end;

procedure TdGOpf.CheckBuilderTableName;
begin
  // the class-function path bypasses Build, which raised this exact
  // error for an empty table name (TdGSqlBuilder.CheckTableName)
  if Trim(Table.Name) = '' then
    raise EdSqlBuilder.Create('Table name must not be empty.');
end;

procedure TdGOpf.GetFieldNames(out AFieldNames: string);
begin
  TSelectBuilder.MakeFields(FTable, AFieldNames, True, FFieldQuote);
end;

procedure TdGOpf.GetConditions(out APairs: string;
  const AIgnoreProperties: Boolean);
begin
  TDeleteBuilder.MakeParams(FTable, APairs, AIgnoreProperties, FFieldQuote);
end;

function TdGOpf.GetConditions(const AIgnoreProperties: Boolean): string;
begin
  GetConditions(Result, AIgnoreProperties);
end;

function TdGOpf.EntityKeyOf(AEntity: T3): string;
var
  I: Integer;
  Part: string;
begin
  Result := '';
  if FIdentityMap = nil then
    Exit;
  for I := 0 to FTable.PrimaryKeys.Count - 1 do
  begin
    // a key property the entity does not carry (missing, or a nullable
    // one that is not set) means the entity has no identity. A present
    // empty string is a value like any other: it is what the row-based
    // CurrentRowKey identifies the row by, so Add and Remove have to
    // track and evict the row under the same key
    if not dKeyPropValue(AEntity, FTable.PrimaryKeys[I], Part) then
      Exit('');
    Result := Result + dFrameKeyComponent(Part);
  end;
end;

function TdGOpf.CurrentRowKey: string;
var
  I: Integer;
  Field: TField;
begin
  Result := '';
  if FIdentityMap = nil then
    Exit;
  for I := 0 to FTable.PrimaryKeys.Count - 1 do
  begin
    Field := FQuery.Fields.FindField(FTable.PrimaryKeys[I]);
    // a missing or NULL key column means the row has no identity (a raw
    // SQL Search may not even project the primary keys)
    if (Field = nil) or Field.IsNull then
      Exit('');
    Result := Result + dFrameKeyComponent(Field.AsString);
  end;
end;

procedure TdGOpf.IdentitySyncFilled(AEntity: T3);
var
  Key: string;
  Tracked: TObject;
begin
  // the identity comes from the RESULT ROW, not from the entity: a
  // caller-supplied SQL may not project the primary keys at all, and
  // then the entity keeps its stale key - syncing by it would refill
  // the tracked instance of a different row with these values. A row
  // without its keys is unidentified, like in PopulateEntities
  Key := CurrentRowKey;
  if Key = '' then
    Exit;
  Tracked := FIdentityMap.FindInstance(T3, Key);
  if Tracked <> nil then
    // row wins state: the tracked instance is refilled from the same row
    // the caller's object was just filled from
    GetFields(Tracked)
  else
  begin
    // first sight of the row: track a twin filled from it (the cursor is
    // still on the row), the passed entity stays the caller's own object
    Tracked := T3.Create;
    try
      GetFields(Tracked);
    except
      Tracked.Free;
      raise;
    end;
    FIdentityMap.TrackInstance(T3, Key, Tracked);
  end;
end;

procedure TdGOpf.IdentityTrackAdded(AEntity: T3);
var
  Key: string;
  Twin: T3;
begin
  Key := EntityKeyOf(AEntity);
  if Key = '' then
    Exit;
  if FIdentityMap.FindInstance(T3, Key) <> nil then
    Exit; // the row is already tracked (SaveWithRelations can re-add)
  // a stub is enough: the session owns it and the first load refills it
  // from its row (row wins state)
  Twin := T3.Create;
  try
    FIdentityMap.TrackInstance(T3, Key, Twin);
  except
    Twin.Free;
    raise;
  end;
end;

procedure TdGOpf.IdentityEvictRemoved(AEntity: T3);
var
  Key: string;
begin
  Key := EntityKeyOf(AEntity);
  if Key <> '' then
    // only the lookup entry goes; the instance itself stays in the map's
    // storage until the session dies, so references taken before keep
    // pointing at a live object
    FIdentityMap.EvictInstance(T3, Key, FStatementEpoch);
end;

procedure TdGOpf.CheckEntity(AEntity: T3);
begin
  if not Assigned(AEntity) then
    raise EdOpf.Create('Entity must not be nil.');
  if T3 = TObject then
    raise EdOpf.Create('Entity must not be TObject directly.');
end;

procedure TdGOpf.CheckEntities(AEntities: TEntities);
begin
  if AEntities = nil then
    raise EdOpf.Create('Entities must not be nil.');
end;

procedure TdGOpf.CheckTableName;
begin
  if Trim(FTable.Name) = '' then
    raise EdTable.Create('Table name must not be empty.');
end;

procedure TdGOpf.Empty;
begin
  CheckTableName;
  SetSql('delete from ' + FTable.Name);
  FQuery.Execute;
end;

function TdGOpf.InternalFind(AEntity: T3; const ACondition: string;
  const AFillingObjectFilter: Boolean): Boolean;
var
  FS: string = '';
begin
  // A string condition is a WHERE fragment only: the select-detection
  // heuristic is gone (typed criteria made it pointless), raw SQL keeps
  // its explicit Search entry point
  CheckTableName;
  TSelectBuilder.MakeFields(FTable, FS, True, FFieldQuote);
  SetSql('select ' + FS + ' from ' + FTable.Name);
  if ACondition <> '' then
    FQuery.SQL.Add('where ' + ACondition);
  SetParams(AEntity);
  FQuery.Open;
  Result := FQuery.Count > 0;
  if Result and AFillingObjectFilter then
  begin
    GetFields(AEntity);
    IdentitySyncFilled(AEntity);
  end;
end;

function TdGOpf.InternalCriteriaFind(AEntity: T3; AEntities: TEntities;
  ACriteria: TdCriteria; const AFillingObjectFilter: Boolean): Boolean;
var
  FS: string = '';
  Bindings: TdParamBindings;
  WhereSql, OrderSql: string;
begin
  // ACriteria = nil is the full select: BuildWhere and BuildOrderBy render
  // nothing for it, so the statement is the same bare select an empty
  // criteria produces - no where, no order by, no limit
  CheckTableName;
  if Assigned(AEntity) then
    CheckEntity(AEntity);
  if Assigned(AEntities) then
    CheckEntities(AEntities);
  TSelectBuilder.MakeFields(FTable, FS, True, FFieldQuote);
  SetSql('select ' + FS + ' from ' + FTable.Name);
  WhereSql := TdCriteriaBuilder.BuildWhere(ACriteria, FFieldQuote, Bindings);
  if WhereSql <> '' then
    FQuery.SQL.Add('where ' + WhereSql);
  OrderSql := TdCriteriaBuilder.BuildOrderBy(ACriteria, FFieldQuote);
  if OrderSql <> '' then
    FQuery.SQL.Add('order by ' + OrderSql);
  if (ACriteria <> nil) and ACriteria.HasLimit then
    FQuery.SQL.Add(FQuery.Broker.LimitClause(ACriteria.LimitCount,
      ACriteria.LimitOffset));
  // The bindings go in after the full statement text: the SQLdb engine
  // parses the named placeholders out of the SQL (the order Search uses).
  // The codec goes with them: string values are UTF-8 bytes in memory
  // (ApplyBindings decodes like dSetParams does for the entity parameters)
  TdCriteriaBuilder.ApplyBindings(Bindings, FQuery.Params, FQuery.UseUtf8);
  FQuery.Open;
  Result := FQuery.Count > 0;
  if Result then
  begin
    if Assigned(AEntity) and AFillingObjectFilter then
    begin
      GetFields(AEntity);
      IdentitySyncFilled(AEntity);
    end;
    if Assigned(AEntities) then
      PopulateEntities(AEntities);
  end;
end;

procedure TdGOpf.PopulateEntities(AEntities: TEntities);
var
  E: T3;
  Key: string;
  RP, Saved: TdFieldProps;
  Tracked: TObject;
begin
  // the field list is stable for the whole result set: resolve it against
  // the entity class once, then let the virtual GetFields fill every row
  // through that mapping - dispatch stays virtual, so GetFields overrides
  // keep working as they did before the resolved-mapping optimization
  RP := dUtils.dResolveFields(T3, FQuery.Fields);
  Saved := FResolvedFields;
  FResolvedFields := RP;
  // a session OPF hands out instances the session owns: the list must not
  // free them with itself, the identity map's storage does
  if FIdentityMap <> nil then
    AEntities.FreeObjects := False;
  try
    FQuery.First;
    while not FQuery.EOF do
    begin
      Key := CurrentRowKey;
      Tracked := nil;
      if Key <> '' then
        Tracked := FIdentityMap.FindInstance(T3, Key);
      if Tracked <> nil then
      begin
        // row wins state: the tracked instance comes back and is refilled
        // from the row - one instance per row is the identity map's
        // promise, the state stays as fresh as the last query brought it
        E := T3(Tracked);
        GetFields(E);
      end
      else
      begin
        E := T3.Create;
        GetFields(E);
        if FIdentityMap <> nil then
        begin
          if Key <> '' then
            FIdentityMap.TrackInstance(T3, Key, E)
          else
            // a row without identity (a NULL or missing key column) still
            // needs an owner: tracked without a lookup entry, it lives in
            // the map's storage like it would have lived in an owning list
            FIdentityMap.TrackUnidentified(E);
        end;
      end;
      AEntities.Add(E);
      FQuery.Next;
    end;
  finally
    FResolvedFields := Saved;
  end;
end;

procedure TdGOpf.DoUpdating(AEntity: T3);
begin
  if Assigned(FOnUpdating) then
    FOnUpdating(AEntity);
end;

procedure TdGOpf.DoUpdated(AEntity: T3);
begin
  if Assigned(FOnUpdated) then
    FOnUpdated(AEntity);
end;

procedure TdGOpf.SetSql(const ASql: string);
begin
  FQuery.Close;
  FQuery.SQL.Text := ASql;
end;

procedure TdGOpf.SetParams(AEntity: TObject);
begin
  dUtils.dSetParams(FTable.PropList, FTable.PropCount, AEntity, FQuery.Params,
    FQuery.UseUtf8);
end;

procedure TdGOpf.GetFields(AEntity: TObject);
begin
  // inside a PopulateEntities row loop the mapping is already resolved for
  // the whole result set (see FResolvedFields); outside it, resolve on the
  // fly - same behavior as before the optimization
  if FResolvedFields <> nil then
    dUtils.dGetFields(AEntity, FQuery.Fields, FResolvedFields, FQuery.UseUtf8)
  else
    dUtils.dGetFields(AEntity, FQuery.Fields, FQuery.UseUtf8);
end;

function TdGOpf.Get(AEntity: T3; const AFillingObjectFilter: Boolean): Boolean;
var
  PS: string = '';
begin
  CheckEntity(AEntity);
  TDeleteBuilder.MakeParams(FTable, PS, True, FFieldQuote);
  Result := InternalFind(AEntity, PS, AFillingObjectFilter);
end;

function TdGOpf.Find(AEntity: T3; ACriteria: TdCriteria;
  const AFillingObjectFilter: Boolean): Boolean;
begin
  Result := InternalCriteriaFind(AEntity, nil, ACriteria, AFillingObjectFilter);
end;

function TdGOpf.Find(AEntity: T3; AEntities: TEntities;
  ACriteria: TdCriteria; const AFillingObjectFilter: Boolean): Boolean;
begin
  Result := InternalCriteriaFind(AEntity, AEntities, ACriteria,
    AFillingObjectFilter);
end;

function TdGOpf.List(AEntities: TEntities; ACriteria: TdCriteria): Boolean;
begin
  // no entity to fill: List fills the list only, like the SQL overload
  Result := InternalCriteriaFind(nil, AEntities, ACriteria, False);
end;

function TdGOpf.Search(AEntity: T3; AEntities: TEntities; AParams: TObject;
  const ASql: string; const AFillingObjectFilter: Boolean): Boolean;
var
  FS: string = '';
begin
  CheckTableName;
  CheckEntity(AEntity);
  CheckEntities(AEntities);
  if ASql = '' then
  begin
    TSelectBuilder.MakeFields(FTable, FS, True, FFieldQuote);
    SetSql('select ' + FS + ' from ' + FTable.Name);
  end
  else
    SetSql(ASql);
  SetParams(AEntity);
  if Assigned(AParams) then
    dUtils.dSetParams(AParams, FQuery.Params, FQuery.UseUtf8);
  FQuery.Open;
  Result := FQuery.Count > 0;
  if Result then
  begin
    if AFillingObjectFilter then
    begin
      GetFields(AEntity);
      IdentitySyncFilled(AEntity);
    end;
    PopulateEntities(AEntities);
  end;
end;

function TdGOpf.List(AEntities: TEntities; AParams: TObject;
  const ASql: string): Boolean;
var
  FS: string = '';
begin
  CheckTableName;
  CheckEntities(AEntities);
  if ASql = '' then
  begin
    TSelectBuilder.MakeFields(FTable, FS, True, FFieldQuote);
    SetSql('select ' + FS + ' from ' + FTable.Name);
  end
  else
    SetSql(ASql);
  if Assigned(AParams) then
    dUtils.dSetParams(AParams, FQuery.Params, FQuery.UseUtf8);
  FQuery.Open;
  Result := FQuery.Count > 0;
  if Result then
    PopulateEntities(AEntities);
end;

function TdGOpf.Count(ACriteria: TdCriteria): Int64;
var
  Bindings: TdParamBindings;
  WhereSql: string;
begin
  // the nil rule of InternalCriteriaFind: no criteria, no where - the
  // statement is the whole-table count
  CheckTableName;
  SetSql('select count(*) from ' + FTable.Name);
  WhereSql := TdCriteriaBuilder.BuildWhere(ACriteria, FFieldQuote, Bindings);
  if WhereSql <> '' then
    FQuery.SQL.Add('where ' + WhereSql);
  TdCriteriaBuilder.ApplyBindings(Bindings, FQuery.Params, FQuery.UseUtf8);
  FQuery.Open;
  Result := FQuery.Fields[0].AsLargeInt;
end;

function TdGOpf.Exists(ACriteria: TdCriteria): Boolean;
var
  Bindings: TdParamBindings;
  WhereSql: string;
begin
  // 'select 1' without a limit clause: the broker's LimitClause would
  // refuse the dialects whose pagination differs, and the read answers
  // the same question through the where alone
  CheckTableName;
  SetSql('select 1 from ' + FTable.Name);
  WhereSql := TdCriteriaBuilder.BuildWhere(ACriteria, FFieldQuote, Bindings);
  if WhereSql <> '' then
    FQuery.SQL.Add('where ' + WhereSql);
  TdCriteriaBuilder.ApplyBindings(Bindings, FQuery.Params, FQuery.UseUtf8);
  FQuery.Open;
  Result := FQuery.Count > 0;
end;

function TdGOpf.Page(AEntities: TEntities; ACriteria: TdCriteria;
  const APage, APageSize: Integer; out ATotal: Int64): Boolean;
var
  FS: string = '';
  Bindings: TdParamBindings;
  WhereSql, OrderSql: string;
begin
  // the page frame is the one limit of the statement: a criteria that
  // already carries a limit is refused instead of silently overridden
  if APage < 1 then
    raise EdOpf.CreateFmt('Page index must be 1 or higher, got %d.', [APage]);
  if APageSize < 1 then
    raise EdOpf.CreateFmt('Page size must be 1 or higher, got %d.', [APageSize]);
  if (ACriteria <> nil) and ACriteria.HasLimit then
    raise EdOpf.Create(
      'The criteria already carries a limit; a Page call frames its own.');
  CheckTableName;
  CheckEntities(AEntities);
  // the where's row count first: ATotal answers "how many pages" without
  // the caller paging through the rows to find out
  SetSql('select count(*) from ' + FTable.Name);
  WhereSql := TdCriteriaBuilder.BuildWhere(ACriteria, FFieldQuote, Bindings);
  if WhereSql <> '' then
    FQuery.SQL.Add('where ' + WhereSql);
  TdCriteriaBuilder.ApplyBindings(Bindings, FQuery.Params, FQuery.UseUtf8);
  FQuery.Open;
  ATotal := FQuery.Fields[0].AsLargeInt;
  // the page itself: the same where, the criteria's order by, the page's
  // limit frame - a select without an order by has no page contract, so
  // the caller who cares about stability orders the criteria
  TSelectBuilder.MakeFields(FTable, FS, True, FFieldQuote);
  SetSql('select ' + FS + ' from ' + FTable.Name);
  if WhereSql <> '' then
    FQuery.SQL.Add('where ' + WhereSql);
  OrderSql := TdCriteriaBuilder.BuildOrderBy(ACriteria, FFieldQuote);
  if OrderSql <> '' then
    FQuery.SQL.Add('order by ' + OrderSql);
  // the bindings refill by name: the count statement's placeholders are
  // the ones this select carries
  TdCriteriaBuilder.ApplyBindings(Bindings, FQuery.Params, FQuery.UseUtf8);
  FQuery.SQL.Add(FQuery.Broker.LimitClause(APageSize,
    (APage - 1) * APageSize));
  FQuery.Open;
  Result := FQuery.Count > 0;
  if Result then
    PopulateEntities(AEntities);
end;

procedure TdGOpf.Save(AEntity: T3; const AIgnorePrimaryKeys: Boolean);
var
  K: string;
begin
  CheckEntity(AEntity);
  // the decision SaveWithRelations makes for its main entity: an unset
  // key ('' or '0' on the first primary key property) is a new row, any
  // other value updates the row - a composite key decides by its first
  // component. Add and Modify carry the deferred diversion themselves,
  // so a session queues whatever the decision took, and a table without
  // primary keys has nothing to update: it inserts
  if FTable.PrimaryKeys.Count > 0 then
  begin
    K := dUtils.GetKeyPropValue(AEntity, FTable.PrimaryKeys[0]);
    if (K = '') or (K = '0') then
      Add(AEntity, AIgnorePrimaryKeys)
    else
      Modify(AEntity, AIgnorePrimaryKeys);
  end
  else
    Add(AEntity, AIgnorePrimaryKeys);
end;

procedure TdGOpf.Add(AEntity: T3; const AIgnorePrimaryKeys: Boolean);
begin
  CheckEntity(AEntity);
  // a deferred session queues the work instead of running SQL: the
  // statement executes at Flush through this OPF (the update events and
  // the identity-map maintenance fire then, when the write really happens)
  if (FWorkQueue <> nil) and FWorkQueue.GetDeferred then
  begin
    FWorkQueue.EnqueueInsert(AEntity, T3, AIgnorePrimaryKeys,
      @ExecuteInsert, Self);
    Exit;
  end;
  WriteInsert(AEntity, AIgnorePrimaryKeys);
end;

procedure TdGOpf.Modify(AEntity: T3; const AIgnorePrimaryKeys: Boolean);
begin
  CheckEntity(AEntity);
  // deferred: see Add - the UPDATE runs at Flush, dirty-checked there
  if (FWorkQueue <> nil) and FWorkQueue.GetDeferred then
  begin
    FWorkQueue.EnqueueUpdate(AEntity, T3, AIgnorePrimaryKeys,
      @ExecuteUpdate, Self, False);
    Exit;
  end;
  WriteUpdate(AEntity, AIgnorePrimaryKeys);
end;

procedure TdGOpf.Remove(AEntity: T3; const AIgnoreProperties: Boolean);
begin
  CheckEntity(AEntity);
  // deferred: see Add - the DELETE runs at Flush, never dirty-checked
  if (FWorkQueue <> nil) and FWorkQueue.GetDeferred then
  begin
    FWorkQueue.EnqueueDelete(AEntity, T3, AIgnoreProperties,
      @ExecuteDelete, Self);
    Exit;
  end;
  WriteDelete(AEntity, AIgnoreProperties);
end;

procedure TdGOpf.WriteInsert(AEntity: T3;
  const AIgnorePrimaryKeys: Boolean);
var
  FS, PS: string;
  NewId: Int64;
  // whether the key of the new row is known: the identity map can only
  // track the row under it
  KeyKnown: Boolean;
begin
  CheckEntity(AEntity);
  FUpdateKind := ukAdd;
  DoUpdating(AEntity);
  if (FInsertSql = '') or (FInsertIgnorePK <> AIgnorePrimaryKeys) or
    (FInsertQuote <> FFieldQuote) or (FInsertVersion <> Table.Version) then
  begin
    FS := '';
    PS := '';
    if TInsertBuilder.MakeFields(Table, FS, PS, AIgnorePrimaryKeys, FFieldQuote) then
    begin
      CheckBuilderTableName;
      FInsertSql := 'INSERT INTO ' + Table.Name + ' (' + FS + ') ' +
        'VALUES (' + PS + ')';
    end
    else
      FInsertSql := '';
    FInsertIgnorePK := AIgnorePrimaryKeys;
    FInsertQuote := FFieldQuote;
    FInsertVersion := Table.Version;
  end;
  SetSql(FInsertSql);
  SetParams(AEntity);
  FQuery.Execute;
  // the transaction the statement ran in, noted before anything a
  // handler does can end it
  FStatementEpoch := FConnection.TransactionsEnded;
  // the statement ran: whatever fails below (the key read-back, the
  // OnUpdated event, the identity maintenance) leaves the row written
  FWriteApplied := True;
  // The row is in. Its key is known when the INSERT carried it. When
  // the insert omitted the primary key, the DB-generated key is read
  // back into the entity; 0 means the broker cannot report it
  // (unsupported driver or custom broker) - the value stays untouched,
  // and so the key of the row stays unknown here. The read-back is that
  // of the FIRST key column only: with a composite key the other columns
  // were omitted just the same, and what the database put there is not
  // in the entity - the complete key is unknown then as well
  KeyKnown := not AIgnorePrimaryKeys;
  if AIgnorePrimaryKeys and (FTable.PrimaryKeys.Count > 0) then
  begin
    NewId := FQuery.GetLastInsertId;
    KeyKnown := (NewId <> 0) and (FTable.PrimaryKeys.Count = 1);
    if NewId <> 0 then
      SetKeyPropValue(AEntity, FTable.PrimaryKeys[0], NewId);
  end;
  // the values as the statement wrote them (the generated key included):
  // whatever an OnUpdated handler changes below is not in the row yet
  FWritten := dSnapshotValues(AEntity);
  // The row is in: track it (as a stub twin - the first load refills
  // it), so the session keeps one instance per row - under its key, so
  // only when that is known. A stub under a stale key (the unset 0, as
  // a rule) is never found by a load of the row, and a row that really
  // carries that key would resolve to it. Before the event, not after
  // it: a raising OnUpdated handler must not leave the session's
  // bookkeeping half done
  if KeyKnown then
    IdentityTrackAdded(AEntity);
  DoUpdated(AEntity);
end;

procedure TdGOpf.WriteUpdate(AEntity: T3;
  const AIgnorePrimaryKeys: Boolean);
var
  FS, PS: string;
begin
  CheckEntity(AEntity);
  FUpdateKind := ukModify;
  DoUpdating(AEntity);
  if (FUpdateSql = '') or (FUpdateIgnorePK <> AIgnorePrimaryKeys) or
    (FUpdateQuote <> FFieldQuote) or (FUpdateVersion <> Table.Version) then
  begin
    FS := '';
    PS := '';
    if TUpdateBuilder.MakeFields(Table, FS, PS, AIgnorePrimaryKeys, FFieldQuote) then
    begin
      CheckBuilderTableName;
      FUpdateSql := 'UPDATE ' + Table.Name + ' SET ' + FS + ' WHERE ' + PS;
    end
    else
      FUpdateSql := '';
    FUpdateIgnorePK := AIgnorePrimaryKeys;
    FUpdateQuote := FFieldQuote;
    FUpdateVersion := Table.Version;
  end;
  SetSql(FUpdateSql);
  SetParams(AEntity);
  FQuery.Execute;
  FStatementEpoch := FConnection.TransactionsEnded; // see WriteInsert
  FWriteApplied := True; // the statement ran, see WriteInsert
  // the values as the statement wrote them - before OnUpdated
  FWritten := dSnapshotValues(AEntity);
  DoUpdated(AEntity);
end;

procedure TdGOpf.WriteDelete(AEntity: T3;
  const AIgnoreProperties: Boolean);
var
  PS: string;
begin
  CheckEntity(AEntity);
  FUpdateKind := ukRemove;
  DoUpdating(AEntity);
  if (FDeleteSql = '') or (FDeleteIgnoreProps <> AIgnoreProperties) or
    (FDeleteQuote <> FFieldQuote) or (FDeleteVersion <> Table.Version) then
  begin
    PS := '';
    if TDeleteBuilder.MakeParams(Table, PS, AIgnoreProperties, FFieldQuote) then
    begin
      CheckBuilderTableName;
      FDeleteSql := 'DELETE FROM ' + Table.Name + ' WHERE ' + PS;
    end
    else
      FDeleteSql := '';
    FDeleteIgnoreProps := AIgnoreProperties;
    FDeleteQuote := FFieldQuote;
    FDeleteVersion := Table.Version;
  end;
  SetSql(FDeleteSql);
  SetParams(AEntity);
  FQuery.Execute;
  FStatementEpoch := FConnection.TransactionsEnded; // see WriteInsert
  FWriteApplied := True; // the statement ran, see WriteInsert
  FWritten := ''; // a delete writes no values
  // the row is gone: drop its lookup entry, so a later load creates a
  // fresh instance instead of returning the deleted row's stale one (the
  // instance itself stays in the session's storage until the session
  // dies). Before the event, like the insert's bookkeeping
  IdentityEvictRemoved(AEntity);
  DoUpdated(AEntity);
end;

procedure TdGOpf.ExecuteInsert(AEntity: TObject; AIgnorePK: Boolean);
begin
  // the unit of work's Flush: run the deferred statement through this
  // OPF. The entity was captured under this OPF's class, so the cast is
  // safe; nil is refused like any other write. A failure is recorded,
  // not raised: the FPC 3.2.2 win64 unwinding cannot carry an exception
  // across these frames upward (layout-dependent dispatch failure),
  // so the queue reports the recorded failure instead and the session
  // raises it from its own frame
  FFailureClass := nil;
  FFailureMsg := '';
  FWriteApplied := False;
  FWritten := '';
  if AEntity = nil then
  begin
    FFailureClass := EdOpf;
    FFailureMsg := 'ExecuteInsert: entity must not be nil.';
    Exit;
  end;
  try
    WriteInsert(T3(AEntity), AIgnorePK);
  except
    on E: Exception do
    begin
      FFailureClass := E.ClassType;
      FFailureMsg := E.Message;
    end;
  end;
end;

procedure TdGOpf.ExecuteUpdate(AEntity: TObject; AIgnorePK: Boolean);
begin
  // deferred: see ExecuteInsert - failures are recorded, not raised
  FFailureClass := nil;
  FFailureMsg := '';
  FWriteApplied := False;
  FWritten := '';
  if AEntity = nil then
  begin
    FFailureClass := EdOpf;
    FFailureMsg := 'ExecuteUpdate: entity must not be nil.';
    Exit;
  end;
  try
    WriteUpdate(T3(AEntity), AIgnorePK);
  except
    on E: Exception do
    begin
      FFailureClass := E.ClassType;
      FFailureMsg := E.Message;
    end;
  end;
end;

procedure TdGOpf.ExecuteDelete(AEntity: TObject; AIgnoreProps: Boolean);
begin
  // deferred: see ExecuteInsert - failures are recorded, not raised
  FFailureClass := nil;
  FFailureMsg := '';
  FWriteApplied := False;
  FWritten := '';
  if AEntity = nil then
  begin
    FFailureClass := EdOpf;
    FFailureMsg := 'ExecuteDelete: entity must not be nil.';
    Exit;
  end;
  try
    WriteDelete(T3(AEntity), AIgnoreProps);
  except
    on E: Exception do
    begin
      FFailureClass := E.ClassType;
      FFailureMsg := E.Message;
    end;
  end;
end;

function TdGOpf.TakeFailure(out AMsg: string; out AApplied: Boolean): TClass;
begin
  Result := FFailureClass;
  AMsg := FFailureMsg;
  // the flag of the statement that just ran: True means the row was
  // written (or removed) before the failure, so the queue closes the
  // operation instead of keeping it for a retry
  AApplied := FWriteApplied;
  FFailureClass := nil;
  FFailureMsg := '';
end;

function TdGOpf.WrittenSnapshot: string;
begin
  Result := FWritten;
end;

function TdGOpf.StatementEpoch: Integer;
begin
  Result := FStatementEpoch;
end;

function TdGOpf.InsertExecutor: TdWorkExec;
begin
  Result := @ExecuteInsert;
end;

function TdGOpf.UpdateExecutor: TdWorkExec;
begin
  Result := @ExecuteUpdate;
end;

function TdGOpf.DeleteExecutor: TdWorkExec;
begin
  Result := @ExecuteDelete;
end;

procedure TdGOpf.Commit;
begin
  FQuery.Commit;
end;

procedure TdGOpf.Rollback;
begin
  FQuery.Rollback;
end;

procedure TdGOpf.Apply;
begin
  FQuery.Apply;
end;

procedure TdGOpf.Discard;
begin
  FQuery.Undo;
end;

{ TdGEntityOpf }

constructor TdGEntityOpf.Create(AConnection: T1; const ATableName: string);
begin
  inherited Create(AConnection, ATableName);
  FEntity := CreateEntity;
end;

constructor TdGEntityOpf.Create(AOwner: TComponent; AConnection: T1;
  const ATableName: string);
begin
  inherited Create(AOwner, AConnection, ATableName);
  FEntity := CreateEntity;
end;

destructor TdGEntityOpf.Destroy;
begin
  FreeEntity;
  inherited Destroy;
end;

function TdGEntityOpf.CreateEntity: T3;
begin
  Result := T3.Create;
end;

procedure TdGEntityOpf.FreeEntity;
begin
  FreeAndNil(FEntity);
end;

procedure TdGEntityOpf.FillEntity;
begin
  GetFields(FEntity);
end;

function TdGEntityOpf.Get(const AFillingObjectFilter: Boolean): Boolean;
begin
  Result := inherited Get(FEntity, AFillingObjectFilter);
end;

function TdGEntityOpf.Find(ACriteria: TdCriteria;
  const AFillingObjectFilter: Boolean): Boolean;
begin
  Result := InternalCriteriaFind(FEntity, nil, ACriteria, AFillingObjectFilter);
end;

function TdGEntityOpf.Find(AEntities: TEntities; ACriteria: TdCriteria;
  const AFillingObjectFilter: Boolean): Boolean;
begin
  Result := InternalCriteriaFind(FEntity, AEntities, ACriteria,
    AFillingObjectFilter);
end;

function TdGEntityOpf.List(AEntities: TEntities;
  ACriteria: TdCriteria): Boolean;
begin
  Result := InternalCriteriaFind(nil, AEntities, ACriteria, False);
end;

function TdGEntityOpf.List(AEntities: TEntities; AParams: TObject;
  const ASql: string; const AFillingObjectFilter: Boolean): Boolean;
begin
  Result := inherited List(AEntities, AParams, ASql);
  if Result and AFillingObjectFilter then
    GetFields(FEntity);
end;

function TdGEntityOpf.Search(AEntities: TEntities; AParams: TObject;
  const ASql: string; const AFillingObjectFilter: Boolean): Boolean;
begin
  Result := inherited Search(FEntity, AEntities, AParams, ASql,
    AFillingObjectFilter);
end;

procedure TdGEntityOpf.Add(const AIgnorePrimaryKeys: Boolean);
begin
  inherited Add(FEntity, AIgnorePrimaryKeys);
end;

procedure TdGEntityOpf.Modify(const AIgnorePrimaryKeys: Boolean);
begin
  inherited Modify(FEntity, AIgnorePrimaryKeys);
end;

procedure TdGEntityOpf.Remove(const AIgnoreProperties: Boolean);
begin
  inherited Remove(FEntity, AIgnoreProperties);
end;

procedure TdGEntityOpf.Save(const AIgnorePrimaryKeys: Boolean);
begin
  inherited Save(FEntity, AIgnorePrimaryKeys);
end;

initialization
  InitCriticalSection(LoggerLock);

finalization
  DoneCriticalSection(LoggerLock);

end.
