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
    // One evicted lookup entry: the delete is not committed yet, so a
    // rollback of the transaction it ran in brings the row back and
    // its lookup entry must come back with it (RollbackEvictions
    // re-tracks the entries, the session's Commit retires the journal
    // with CommitEvictions)
    TEvicted = class
      EntityClass: TClass;
      Key: string;
      Instance: TObject;
      // the transaction the delete ran in (the connection's count of
      // the transactions that ended before it): the records of the
      // transaction a rollback ends come back, those of transactions
      // that ended before it do not - they were committed, or rolled
      // back without the session
      Epoch: Integer;
    end;
    TEvictedList = specialize TFPGObjectList<TEvicted>;
  private
    FEntries: TClassEntries;  // one lookup per entity class, owns the lists
    FStorage: TInstances;     // owns every tracked instance until session end
    FEvicted: TEvictedList;   // evictions not retired yet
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
    procedure EvictInstance(AClass: TClass; const AKey: string;
      AEpoch: Integer);
    // The eviction journal, stamped with the transaction each delete
    // ran in (see TEvicted.Epoch):
    // - CommitEvictions: the session's Commit - the deletes are
    // permanent, the journal empties;
    // - RollbackEvictions: the transaction being rolled back brings
    // its rows back, their lookup entries with them - and the instance
    // tracked before a delete is the instance of its key again: an
    // entry tracked under that key after the eviction (the stub of an
    // insert of another row with the same key) gives way, its row
    // being undone with the transaction. The records of AFromEpoch on
    // come back, the rest goes with them: a transaction that ended
    // before is not restorable;
    // - RetireEndedEvictions: drops the records of the transactions
    // that are over (stamped before ABeforeEpoch). The session calls it
    // wherever it looks at the transaction, so the journal of a
    // transaction committed through the connection directly - which
    // does not tell the session - never outlives the next session call
    procedure CommitEvictions;
    procedure RollbackEvictions(AFromEpoch: Integer = 0);
    procedure RetireEndedEvictions(ABeforeEpoch: Integer);
    function TrackedCount(AClass: TClass): Integer;
  end;

  { TdUnitOfWork - declared below; the entries carry it as their queue
    back-pointer (the dependency purge their destructor runs) }
  TdUnitOfWork = class;

  // named, not inline: FPC 3.2.2 refuses one inline specialization used
  // both as a field type and in an expression (the same construct as
  // TdKeyPropagationList)
  TdWorkEntry = class;
  TdWorkEntryList = specialize TFPGList<TdWorkEntry>;

  { TdWorkKind - what a queued unit of work carries: the persistent
    dirty-check membership (wkTrack, written at Flush when the values
    differ from the snapshot) and the one-shot operations (wkInsert /
    wkUpdate / wkDelete, executed at Flush and then demoted - insert and
    update into a fresh wkTrack with a new snapshot, delete into nothing). }
  TdWorkKind = (wkTrack, wkInsert, wkUpdate, wkDelete);

  { TdFlushPhase - the phases of a Flush, in the order they run }
  TdFlushPhase = (fpInsert, fpDirty, fpDelete);

  { TdWorkState - a registration as the queue holds it: the operation
    with its executor and arguments, and the values baseline. A statement
    consumes its registration (the entry becomes a membership or leaves
    the queue); the journal of the open transaction keeps a copy, and a
    rollback puts it back }
  TdWorkState = record
    Kind: TdWorkKind;
    Exec: TdWorkExec;
    Owner: TObject;
    Target: IdOpfWorkTarget;
    IgnorePK: Boolean;
    IgnoreProps: Boolean;
    ForceWrite: Boolean;
    Snapshot: string;
  end;

  { TdWorkEntry - one queued unit of work: the entity instance (not owned
    - the identity map owns every tracked instance, entries only refer to
    them), its class (diagnostics and the executor lookup) and the values
    snapshot the dirty check compares against. Exec is the write executor
    captured at enqueue time - a plain method pointer, the same construct
    as an OnClick event. The flags carry the Add/Modify/Remove arguments
    captured at enqueue time. }
  TdWorkEntry = class
    Kind: TdWorkKind;
    EntityClass: TClass;
    Entity: TObject;
    // the creation order over the whole queue: a Flush runs the entries
    // created before it started, whatever happens to the list indexes
    // meanwhile (write events may remove entries, shifting the rest)
    Seq: Integer;
    // published values at dirty-check registration ('' until the dirty
    // check fills it in, see Flush); a delete entry keeps none
    Snapshot: string;
    Exec: TdWorkExec;     // the OPF's Execute* for this entry
    // the OPF the executor belongs to, for identity only (never
    // dereferenced): the OPF's destructor drops its entries, so a freed
    // OPF leaves no queued work calling into it
    Owner: TObject;
    // the OPF as the failure reporter, resolved at enqueue time: the
    // executors record a failed statement instead of raising it (the
    // FPC 3.2.2 win64 unwinding cannot carry an exception across their
    // frames), Flush reads it back through this target after the call
    Target: IdOpfWorkTarget;
    IgnorePK: Boolean;    // the Add/Modify AIgnorePrimaryKeys flag
    IgnoreProps: Boolean; // the Remove AIgnoreProperties flag
    // an update the flush must run even when the values match the
    // snapshot (the related-write entries: their executors carry the
    // foreign-key propagation, state the snapshot cannot measure).
    // Cleared when the statement ran; a rollback puts it back with the
    // registration
    ForceWrite: Boolean;
    // The delete phase marks its executed entries and hands them over
    // to their journal record in a pass after the walk (removing them
    // inside the ascending walk would shift the indexes above the walk
    // bound)
    Done: Boolean;
    // The entries whose statements must run before this entry's (the
    // related-write pairs, see IdOpfWorkQueue.OrderBefore): the Flush
    // sorts the queue by them before it runs, the list order deciding
    // the ties. References only - a dying entry is purged out of every
    // list (TdUnitOfWork.PurgeDependencies), a partner that is no
    // longer queued is skipped at the sort. The statement consumes the
    // list when it runs (the journal keeps it for a rollback, the
    // Flush that sorted by it is over), a delete transition drops it -
    // the save order says nothing about the order of deletes, and a
    // stale edge of an earlier save would reorder a later cascade
    WaitsFor: TdWorkEntryList;
    // The write context the related-write saves queued on this entry
    // (see IdOpfWorkQueue.WriteContextOf): opaque to the queue, owned
    // by the entry - its statement consumes it (the journal of the
    // open transaction keeps it for a rollback), a delete transition
    // drops it (a delete propagates no keys)
    WriteContext: TObject;
    // The queue this entry sits in (nil once the queue dies): the
    // destructor uses it to purge itself out of the others' WaitsFor
    Queue: TdUnitOfWork;
    // Reads the executor's recorded failure, if any, taking it; False
    // when the entry has no reporting target or the last statement ran
    // clean. AApplied tells whether the statement had already run when
    // the failure happened (the row is written: the operation is done)
    function TakeFailure(out AClass: TClass; out AMsg: string;
      out AApplied: Boolean): Boolean;
    // The published values of the entity as the statement that just ran
    // wrote them (the executor's report; '' without a reporting target
    // or after a delete) - the baseline of the membership to come
    function WrittenSnapshot: string;
    // The transaction the statement that just ran ran in (the
    // executor's report, see IdOpfWorkTarget.StatementEpoch; 0 without
    // a reporting target) - the stamp of the journal record
    function StatementEpoch: Integer;
    // The registration as it stands, and its restoration: the journal
    // of the open transaction (TdUnitOfWork.RollbackExecuted) puts a
    // registration back when the database undoes the statement that
    // consumed it
    function Registration: TdWorkState;
    procedure Restore(const ARegistration: TdWorkState);
    // Registers AEntry as one this entry waits for: no duplicates, the
    // list created lazily (most entries carry no dependency at all)
    procedure AddDependency(AEntry: TdWorkEntry);
    // A rollback putting the consumed state of a statement back: the
    // journal record hands over the write context and the dependency
    // list its statement took. The context merges into the one the
    // entry may already carry again (a re-registered statement's fresh
    // hand-offs must survive the restore), the dependencies join the
    // list the same way. True when the entry ADOPTED AContext (it
    // carried none): the ownership moved, and the record must not free
    // the context at its own death
    function RestoreStatementState(AContext: TObject;
      AWaitsFor: TdWorkEntryList): Boolean;
    // The entries the others wait for leave those lists behind: a
    // stale reference would order a later Flush by a dead entry
    destructor Destroy; override;
  end;

  { TdWorkOp - one statement a Flush ran while the transaction it wrote
    in is still open. The database undoing that transaction (a scope that
    rolls back) takes the row back, so the operation has to be pending
    again afterwards: the record holds the registration as it was before
    the statement ran. A delete leaves the queue when it runs - its entry
    lives on in the record until the outcome of the transaction is known:
    a rollback puts it back, a commit retires it with the record. }
  TdWorkOp = class
  public
    Entry: TdWorkEntry; // the entry the statement ran for
    Kind: TdWorkKind;   // the operation that ran
    // the registration as it was before the statement ran - taken
    // before the executor is called, a write event may replace the
    // operation while it runs
    Prev: TdWorkState;
    // the transaction the statement ran in (the executor's report,
    // TdWorkEntry.StatementEpoch): a rollback puts back the records of
    // the transaction it ends, the session retires the records of the
    // transactions that are over
    Epoch: Integer;
    // the entry left the queue at its statement (a delete): the record
    // owns it from then on
    Parked: Boolean;
    // The write context and the dependency list the entry carried when
    // its statement ran: the statement consumed both (the entry went on
    // without them, so a later statement of the same entry does not
    // re-run the keys of an earlier one), and a rollback of the
    // transaction puts them back. The record owns the context and the
    // list; the list holds references to entries, which live in the
    // queue or with their own records. The context's ownership is
    // released to the entry on a restore that adopts it (the entry had
    // none - see TdWorkEntry.RestoreStatementState): Restored marks
    // that, and the destructor leaves it alone
    Context: TObject;
    WaitsFor: TdWorkEntryList;
    // the context left with the entry at the rollback's restore: the
    // record dies without freeing it (see the Context comment)
    Restored: Boolean;
    constructor Create(AEntry: TdWorkEntry; AKind: TdWorkKind;
      const APrev: TdWorkState);
    destructor Destroy; override;
  end;

  { TdUnitOfWork - the session's deferred-write queue (IdOpfWorkQueue):
    the write half of the unit of work, living next to the identity map.
    One entry per entity instance: an explicit operation (insert / update
    / delete) replaces a pending one, Track only fills a gap (it must not
    cancel a queued write), and delete of a still-unwritten insert drops
    the entry - the row never reached the database (never while that
    insert's executor runs, see EnqueueDelete). Flush executes the
    queue in phases, inserts before updates before deletes; every entry
    carries its executor from registration, so Flush needs no lookups of
    its own. }
  TdUnitOfWork = class(TdComponent, IdOpfWorkQueue)
  private
    FEntries: specialize TFPGObjectList<TdWorkEntry>; // owns the entries
    FDeferred: Boolean;
    // The creation counter behind TdWorkEntry.Seq
    FSeq: Integer;
    // The entry whose executor runs right now (nil outside a Flush):
    // its registration methods refuse what would pull the ground from
    // under the running statement - dropping the entry itself, or
    // clearing the queue - and so does a flush started from a write
    // event of the running one
    FExecuting: TdWorkEntry;
    // The failure of the last Flush: the executors record a failed
    // write instead of raising it (an FPC 3.2.2 win64 bug breaks the
    // unwinding of exceptions that cross their frames), Flush stores
    // what they report and the session raises it from its own frame
    FFailureClass: TClass;
    FFailureMsg: string;
    // The journal: every statement its flushes ran, in order (TdWorkOp),
    // each record stamped with its transaction - the session's Commit
    // retires it, a rollback of the transaction puts its registrations
    // back, and the records of transactions that are over are retired
    // (RetireEnded). The list owns the records, and through them the
    // entries they parked
    FOps: specialize TFPGObjectList<TdWorkOp>;
    // True while the destructor frees the entry and journal lists: the
    // entries' destructors purge their dependencies from the others,
    // and the others are all going anyway - the purge is off
    FPurging: Boolean;
    // True while the journal frees its records (a commit, a retirement,
    // a rollback's final clear): the purges the dying parked entries
    // run tidy the live entries only - the journal walk of the purge
    // would read the records the very clear has freed already
    FPurgingJournal: Boolean;
    // The entry of AEntity or nil; with ACreate the (tracked, empty
    // snapshot) entry is added when no operation is queued for it yet
    function EntryOf(AEntity: TObject; AClass: TClass;
      ACreate: Boolean): TdWorkEntry;
    // Resolves AOwner to the failure-report interface of the entry
    // (nil when the owner does not implement it)
    procedure FillTarget(AEntry: TdWorkEntry; AOwner: TObject);
    // The baseline of the membership AEntry becomes after its statement
    // ran: the values as the statement wrote them (the executor's
    // report), falling back to the entity's values without a target
    function Baseline(AEntry: TdWorkEntry): string;
    // An executed delete leaves the queue without dying: its record in
    // the journal owns it from here on (a rollback puts it back)
    procedure Park(AEntry: TdWorkEntry);
    // Closes the operation AOp ran after its statement ran: a delete
    // leaves the queue into its record (or is only marked with
    // ADeferRemoval, for the removal pass after a running walk), an
    // insert or update becomes a membership on its baseline. A write
    // event may have replaced the operation meanwhile (a delete queued
    // from OnUpdated): what it queued stays, only the operation that ran
    // is closed
    procedure CloseExecuted(AOp: TdWorkOp; const ADeferRemoval: Boolean);
    // Reads the failure AEntry's executor recorded, if any, and stores
    // it for the session to raise; AApplied tells whether the statement
    // had already run when it failed. True when a failure was reported
    function CaptureFailure(AEntry: TdWorkEntry;
      out AApplied: Boolean): Boolean;
    // Runs the statement of AEntry (its operation is AKind, the flag is
    // the Add/Modify/Remove argument), journals it once it ran and
    // closes the operation when it ran clean; a recorded failure is
    // captured and left in FFailureClass for the walk to see
    procedure RunStatement(AEntry: TdWorkEntry; AKind: TdWorkKind;
      AFlag: Boolean; const ADeferRemoval: Boolean);
    // The flush order over the list order: every queued dependency
    // (the related-write pairs) is honored, everything else keeps its
    // place - stable, the smallest list position wins the ties. A
    // partner that is no longer queued does not block; a cycle of
    // dependencies breaks at the entry the list order favors (the
    // database has the last word on the keys)
    procedure SortByDependencies;
    // Removes the dead AEntry out of every WaitsFor list: the live
    // entries' and the ones the journal's records hold
    procedure PurgeDependencies(AEntry: TdWorkEntry);
    // One phase of the Flush over the entries created up to ASeq
    // (TdWorkEntry.Seq), in the order Flush sorted the queue into: what
    // the write events create meanwhile goes to the next Flush,
    // wherever in the list it sits. Stops with FFailureClass set when
    // a statement fails
    procedure RunPhase(ASeq: Integer; APhase: TdFlushPhase);
    function GetExecuting: Boolean;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    function GetDeferred: Boolean;
    procedure SetDeferred(AValue: Boolean);
    procedure EnqueueTrack(AEntity: TObject; AClass: TClass;
      AUpdateExec: TdWorkExec; AOwner: TObject);
    procedure EnqueueInsert(AEntity: TObject; AClass: TClass;
      AIgnorePK: Boolean; AExec: TdWorkExec; AOwner: TObject);
    procedure EnqueueUpdate(AEntity: TObject; AClass: TClass;
      AIgnorePK: Boolean; AExec: TdWorkExec; AOwner: TObject;
      AForceWrite: Boolean);
    procedure EnqueueDelete(AEntity: TObject; AClass: TClass;
      AIgnoreProps: Boolean; AExec: TdWorkExec; AOwner: TObject);
    // Orders the pending entry of AFirst before the pending entry of
    // AThen at the next Flush (see IdOpfWorkQueue.OrderBefore): the
    // related-write saves register their pairs as dependencies - a
    // BelongsTo target's key stands before the owner's statement and a
    // to-many child's statement runs after the owner's, whatever shape
    // the queue's list holds, and ordering one pair cannot break the
    // order an earlier pair established
    procedure OrderBefore(AFirst, AThen: TObject);
    // Drops every entry enqueued by AOwner (called by a session OPF's
    // destructor: its entries call its methods and must not outlive it)
    procedure DropEntriesOf(AOwner: TObject);
    // Retires a dying write target, see IdOpfWorkQueue: its hand-offs
    // leave the pending entries and the journal records, its records go
    // with it, and its entries either drop (like DropEntriesOf drops
    // them) or hand their pending statement over to the target a
    // surviving pair names - an entry two OPFs share survives the OPF
    // that queued it when another OPF's pairs are still on it
    procedure RetireEntriesOf(AOwner: TObject);
    // The write context of AEntity's pending entry, see IdOpfWorkQueue:
    // the related-write layer reads it to append its hand-offs, the
    // statement hand-off reads it to give it to the executor's owner
    function WriteContextOf(AEntity: TObject): TObject;
    // Attaches AContext to the pending entry of AEntity, see
    // IdOpfWorkQueue: refused when nothing is queued or the entry
    // carries a context already (the callers consult WriteContextOf and
    // append to the one it finds)
    procedure SetWriteContext(AEntity: TObject; AContext: TObject);
    // Drops every entry (session Rollback: the database work is undone,
    // the queue must not replay it); the entity instances stay with the
    // identity map. The journal goes with the queue
    procedure Clear;
    // Executes the queue in phases: the queued inserts, then the
    // dirty-checked entities (only those whose current values differ
    // from their registration snapshot), then the deletes. Each phase
    // runs the entries created before the Flush started, in the order
    // the queue was sorted into (SortByDependencies - the dependencies
    // the related-write saves registered first, the list order between
    // them), so foreign-key dependencies between queued writes hold (a
    // BelongsTo target's statement runs before its owner's, a parent
    // queued before its child inserts first). Entries the write events
    // create go to the next Flush - wherever in the list the walk meets
    // them (a delete an event requests carries its entry to the end of
    // the queue, behind entries of the next Flush, and still runs in
    // this very Flush); what an event changes on an
    // EXISTING entry takes effect in the phases still to come (a delete
    // queued from the OnUpdated of an insert runs in this very Flush).
    // A failure aborts the Flush: what did not run yet stays queued,
    // and so does the entry whose statement did not run (nothing was
    // written - the retry runs it). A failure AFTER a statement ran
    // (the OnUpdated event, the key read-back) closes that operation
    // first: the row is written and must not be written again. The
    // membership this leaves measures the entity against the values the
    // statement wrote, so a change an OnUpdated handler makes is dirt
    // for the next dirty check (it was not written)
    procedure Flush;
    // The failure of the last Flush (nil when it ran clean)
    property FailureClass: TClass read FFailureClass;
    property FailureMsg: string read FFailureMsg;
    // The transaction the flushes wrote in ended with a commit: the
    // statements are permanent, nothing is left to put back at a
    // rollback (the session's Commit, a scope of its own that
    // committed). Each record carries the transaction its statement
    // ran in (TdWorkOp.Epoch), and the session retires the records of
    // the transactions that are over as soon as it looks at one:
    // RetireEnded drops the records stamped before ABeforeEpoch, with
    // the executed deletes they hold. So the journal of a transaction
    // committed through the connection directly - which does not tell
    // the session - never outlives the next session call
    procedure CommitExecuted;
    procedure RetireEnded(ABeforeEpoch: Integer);
    // The transaction the flushes wrote in was rolled back: the rows are
    // what they were before it, and so are the operations - last
    // statement first, so an entry several statements ran for ends in
    // the registration it had before the first. An insert or update is
    // the pending operation it was (measured against the values it had),
    // unless a Delete was registered after its statement: that one
    // stands, a rolled-back insert leaves it nothing to delete. An
    // executed delete is queued again, in the order its statement ran
    // among the rolled-back ones (the cascade's children before their
    // owner - the stale shape the list held when they ran does not
    // order the re-run), unless the entity was registered
    // again meanwhile - that later registration stands. The records of
    // AFromEpoch on come back; the rest goes with them - a transaction
    // that ended before is not restorable
    procedure RollbackExecuted(AFromEpoch: Integer = 0);
    // True while an executor of a Flush runs: the write events may
    // refuse what would pull the ground from under the statement
    property Executing: Boolean read GetExecuting;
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
    // the body of the scope that runs right now (RunScopeBody), and
    // whether its transaction was still open when the body failed
    FScopeProc: TdTransactionProc;
    FScopeTransactionOpen: Boolean;
    function IndexOfOpf(AClass: TClass): Integer;
    function GetConnection: TConnection;
    // FPC converts object->interface in an assignment only, not in a
    // property read specifier, so the queue leaves through this getter
    function GetWorkQueue: IdOpfWorkQueue;
    function GetDeferred: Boolean;
    procedure SetDeferred(AValue: Boolean);
    function GetPendingCount: Integer;
    // The write executor lookup at registration time: the cached session
    // OPF of AClass as IdOpfWorkTarget, or an EdOpf error naming the
    // class. Queried only while a registration runs - no exception is
    // in flight here, so the interface result is safe; the queue stores
    // the executor itself as a plain method pointer (TdWorkEntry.Exec)
    // and keeps the target alongside for the failure reports
    function FindWorkTarget(AClass: TClass;
      out AOpf: TComponent): IdOpfWorkTarget;
    // Removes the cache entry of Index and frees its OPF; the entry goes
    // out before the object dies, so the opRemove notification the dying
    // OPF sends finds an empty slot instead of a live entry to free again
    procedure DropOpf(AIndex: Integer);
    // A transaction may end without the session (a commit through the
    // connection directly): what the journals still hold of it is not
    // restorable anymore. Every journal record carries the transaction
    // it was made in (the connection's count of the transactions that
    // ended), so this drops the records of the transactions that are
    // over - after letting the connection take note of the transaction
    // state, so an end nobody asked about yet counts here
    procedure RetireEndedTransaction;
    // Puts back what the journals hold from AFromEpoch on - the records
    // of the transaction a rollback just ended, their rows are back,
    // their lookup entries and their queued operations with them - and
    // drops every record before it: those transactions are over
    procedure RestoreJournals(AFromEpoch: Integer);
    // Runs the body of the scope that runs right now (FScopeProc) and
    // records, when it fails, whether its transaction was still open
    // then: from outside, the session cannot tell the scope's rollback
    // - it ended the transaction that was open - from a transaction the
    // body ended itself, by committing through the connection
    // directly. The open one is what the connection's scope rolls back
    // next, and the only one a failing scope puts back
    procedure RunScopeBody;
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
    // The connection's scope (join an explicit transaction, otherwise
    // run - or adopt the implicit one a read left open - and commit one
    // of its own; a failure rolls back) with both journals following the
    // outcome: rows deleted inside a scope that rolled back are tracked
    // again, and the statements its flushes ran are pending again (the
    // whole ambient transaction when the scope joined) - those of the
    // transaction the rollback ends alone: what a transaction committed
    // before it left behind, or the body committed itself, stays gone.
    // Refused with EdOpf from inside a write event of a flush, and with
    // EdConnection without a body
    procedure RunInTransaction(AProc: TdTransactionProc);
    // The deferred writes: an entity registered here is written at Flush,
    // not at call time. Track turns the dirty check on for it (a snapshot
    // of its published values is taken NOW - register first, then edit);
    // Insert/Update/Delete queue the one-shot operations (a deferred
    // session OPF does the same on its Add/Modify/Remove calls). The
    // entity's class must have a session OPF by registration time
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
  FEvicted := TEvictedList.Create(True);
end;

destructor TdIdentityMap.Destroy;
var
  I: Integer;
begin
  // the entries own their key lists but have no destructor of their own
  // (fields only), so the lists go here; the entries themselves, the
  // evicted-entry records and the tracked instances are freed by the
  // three owning lists
  for I := 0 to FEntries.Count - 1 do
    FEntries[I].Keys.Free;
  FEntries.Free;
  FStorage.Free;
  FEvicted.Free;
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
  // an eviction keeps its instance in the storage (references handed out
  // stay valid), so the storage may hold it already - the ownership is
  // per instance, the re-tracking of an evicted row must not add it twice
  if FStorage.IndexOf(AInstance) < 0 then
    FStorage.Add(AInstance);
end;

procedure TdIdentityMap.TrackUnidentified(AInstance: TObject);
begin
  if AInstance = nil then
    raise EdOpf.Create('Identity map must not track nil.');
  FStorage.Add(AInstance);
end;

procedure TdIdentityMap.EvictInstance(AClass: TClass; const AKey: string;
  AEpoch: Integer);
var
  Entry: TClassEntry;
  Idx: Integer;
  E: TEvicted;
begin
  Entry := EntryOf(AClass, False);
  if (Entry <> nil) and Entry.Keys.Find(AKey, Idx) then
  begin
    // journaled: a rollback of the transaction the delete ran in
    // brings the row back, and its lookup entry must come back with it
    // (a load after the rollback would otherwise create a second
    // instance for the restored row)
    E := TEvicted.Create;
    E.EntityClass := AClass;
    E.Key := AKey;
    E.Instance := Entry.Keys.Objects[Idx];
    E.Epoch := AEpoch;
    FEvicted.Add(E);
    // only the lookup entry goes: the instance stays in the storage
    // until the session dies, references handed out keep pointing at it
    Entry.Keys.Delete(Idx);
  end;
end;

procedure TdIdentityMap.CommitEvictions;
begin
  // the deletes are permanent now: their evictions are final
  FEvicted.Clear;
end;

procedure TdIdentityMap.RollbackEvictions(AFromEpoch: Integer);
var
  I, J, At: Integer;
  Evicted: TEvicted;
  Entry: TClassEntry;
  FirstOfKey: Boolean;
begin
  if AFromEpoch < 0 then
    AFromEpoch := 0;
  for I := 0 to Pred(FEvicted.Count) do
  begin
    Evicted := FEvicted[I];
    // only what the transaction being rolled back evicted comes back:
    // a record of a transaction that ended before it is the history
    // of a delete that is final, or that a rollback without the
    // session already undid
    if Evicted.Epoch < AFromEpoch then
      Continue;
    // the first eviction of a key is the one that holds the instance the
    // transaction started with (the row may have been deleted,
    // re-inserted and deleted again since): the later ones restore
    // nothing
    FirstOfKey := True;
    for J := 0 to I - 1 do
      if (FEvicted[J].Epoch >= AFromEpoch) and
        (FEvicted[J].EntityClass = Evicted.EntityClass) and
        (FEvicted[J].Key = Evicted.Key) then
        FirstOfKey := False;
    if not FirstOfKey then
      Continue;
    // whatever the key maps to now was tracked after that eviction,
    // inside the transaction being rolled back - the stub of an insert
    // of another row under the same key, or a load of that row - and
    // that row is undone with the transaction. Only its lookup entry
    // goes: the instance stays in the storage until the session dies,
    // like every instance handed out
    Entry := EntryOf(Evicted.EntityClass, False);
    if Entry <> nil then
    begin
      At := Entry.Keys.IndexOf(Evicted.Key);
      if (At >= 0) and (Entry.Keys.Objects[At] <> Evicted.Instance) then
        Entry.Keys.Delete(At);
    end;
    if FindInstance(Evicted.EntityClass, Evicted.Key) = nil then
      TrackInstance(Evicted.EntityClass, Evicted.Key, Evicted.Instance);
  end;
  // the journal empties: what it held of earlier transactions is not
  // restorable, and is retired here rather than left behind
  FEvicted.Clear;
end;

procedure TdIdentityMap.RetireEndedEvictions(ABeforeEpoch: Integer);
var
  I: Integer;
begin
  for I := FEvicted.Count - 1 downto 0 do
    if FEvicted[I].Epoch < ABeforeEpoch then
      FEvicted.Delete(I);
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
  FOps := specialize TFPGObjectList<TdWorkOp>.Create(True);
end;

destructor TdUnitOfWork.Destroy;
begin
  // the entries' destructors purge their dependencies from the others:
  // off while the lists go down - every entry is going anyway
  FPurging := True;
  FEntries.Free; // owns the entries; the entities stay with the map
  FOps.Free;     // owns the records, and the entries they parked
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
  // the creation order: a flush takes the entries up to the counter it
  // saw at its start, however the indexes move below
  Inc(FSeq);
  Result.Seq := FSeq;
  // the destructor purges the entry out of the others' dependencies:
  // the entries know their queue for that
  Result.Queue := Self;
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

function TdWorkEntry.TakeFailure(out AClass: TClass; out AMsg: string;
  out AApplied: Boolean): Boolean;
begin
  AClass := nil;
  AMsg := '';
  AApplied := False;
  if Target <> nil then
    AClass := Target.TakeFailure(AMsg, AApplied);
  Result := AClass <> nil;
end;

function TdWorkEntry.WrittenSnapshot: string;
begin
  Result := '';
  if Target <> nil then
    Result := Target.WrittenSnapshot;
end;

function TdWorkEntry.StatementEpoch: Integer;
begin
  Result := 0;
  if Target <> nil then
    Result := Target.StatementEpoch;
end;

function TdWorkEntry.Registration: TdWorkState;
begin
  Result.Kind := Kind;
  Result.Exec := Exec;
  Result.Owner := Owner;
  Result.Target := Target;
  Result.IgnorePK := IgnorePK;
  Result.IgnoreProps := IgnoreProps;
  Result.ForceWrite := ForceWrite;
  Result.Snapshot := Snapshot;
end;

procedure TdWorkEntry.Restore(const ARegistration: TdWorkState);
begin
  Kind := ARegistration.Kind;
  Exec := ARegistration.Exec;
  Owner := ARegistration.Owner;
  Target := ARegistration.Target;
  IgnorePK := ARegistration.IgnorePK;
  IgnoreProps := ARegistration.IgnoreProps;
  ForceWrite := ARegistration.ForceWrite;
  Snapshot := ARegistration.Snapshot;
end;

procedure TdWorkEntry.AddDependency(AEntry: TdWorkEntry);
begin
  if AEntry = nil then
    Exit;
  if WaitsFor = nil then
    WaitsFor := TdWorkEntryList.Create;
  if WaitsFor.IndexOf(AEntry) < 0 then
    WaitsFor.Add(AEntry);
end;

function TdWorkEntry.RestoreStatementState(AContext: TObject;
  AWaitsFor: TdWorkEntryList): Boolean;
var
  I: Integer;
begin
  // the statement that consumed them is undone: the keys the entry's
  // writes must hand over (and the order its pairs need) are pending
  // again. The context merges, not replaces: a statement may have been
  // re-registered between (its fresh hand-offs would be lost to the
  // older record's list)
  if AContext <> nil then
  begin
    if WriteContext = nil then
    begin
      // the record's ownership moves with it
      WriteContext := AContext;
      Result := True;
    end
    else
    begin
      TdWorkContext(WriteContext).AppendFrom(TdWorkContext(AContext));
      Result := False;
    end;
  end
  else
    Result := False;
  if AWaitsFor <> nil then
    for I := 0 to Pred(AWaitsFor.Count) do
      AddDependency(AWaitsFor[I]);
end;

destructor TdWorkEntry.Destroy;
begin
  // the entries the others wait for leave those lists behind: a stale
  // reference would order a later Flush by a dead entry. The live
  // entries and the ones the journal's records hold are both tidied
  // (a parked delete's membership-time dependencies go the same way)
  if (Queue <> nil) and not Queue.FPurging then
    Queue.PurgeDependencies(Self);
  WaitsFor.Free;
  // the context dies with the entry: a consumed one is already gone
  // (the journal owns it), a pending one belongs to nobody else
  WriteContext.Free;
  inherited Destroy;
end;

{ TdWorkOp }

constructor TdWorkOp.Create(AEntry: TdWorkEntry; AKind: TdWorkKind;
  const APrev: TdWorkState);
begin
  inherited Create;
  Entry := AEntry;
  Kind := AKind;
  Prev := APrev;
end;

destructor TdWorkOp.Destroy;
begin
  // an entry the record took out of the queue has no other owner
  if Parked then
    Entry.Free;
  // the statement's consumed state dies with the record: a committed
  // transaction's keys are handed over for good, a restored one moved
  // back to the entry (the list holds references only) - a context the
  // restore adopted belongs to the entry from then on
  if not Restored then
    Context.Free;
  WaitsFor.Free;
  inherited Destroy;
end;

procedure TdUnitOfWork.FillTarget(AEntry: TdWorkEntry; AOwner: TObject);
begin
  AEntry.Target := nil;
  if AOwner <> nil then
    Supports(AOwner, IdOpfWorkTarget, AEntry.Target);
end;

function TdUnitOfWork.Baseline(AEntry: TdWorkEntry): string;
begin
  // without a reporting target the entity's values stand in for the
  // written ones
  if AEntry.Target = nil then
    Result := dSnapshotValues(AEntry.Entity)
  else
    Result := AEntry.WrittenSnapshot;
end;

procedure TdUnitOfWork.Park(AEntry: TdWorkEntry);
var
  I, At: Integer;
begin
  // the newest record of the entry is the one of the statement that
  // just ran for it
  for I := FOps.Count - 1 downto 0 do
    if (FOps[I].Entry = AEntry) and not FOps[I].Parked then
    begin
      FOps[I].Parked := True;
      // out of the queue without dying: the list frees what it removes
      // while it owns its items, so it does not for this one removal -
      // the record owns the entry now
      At := FEntries.IndexOf(AEntry);
      if At >= 0 then
      begin
        FEntries.FreeObjects := False;
        FEntries.Delete(At);
        FEntries.FreeObjects := True;
      end;
      Exit;
    end;
end;

procedure TdUnitOfWork.CloseExecuted(AOp: TdWorkOp;
  const ADeferRemoval: Boolean);
var
  AEntry: TdWorkEntry;
  AKind: TdWorkKind;
begin
  AEntry := AOp.Entry;
  AKind := AOp.Kind;
  // a write event may have replaced the operation meanwhile (a delete
  // queued from OnUpdated): what it queued stays for a later phase or
  // the next Flush - only the operation that ran is closed. Its record
  // is in the journal all the same: a rollback puts back the
  // registration the statement started from
  if AEntry.Kind <> AKind then
    Exit;
  if AKind = wkDelete then
  begin
    // the instance stays with the identity map until the session dies.
    // The entry leaves the queue into its record: right away, or after
    // the walk (the removal pass takes the ones marked Done)
    if ADeferRemoval then
      AEntry.Done := True
    else
      Park(AEntry);
  end
  else
  begin
    // a membership from here on: clean against what the statement wrote
    // (not against what an OnUpdated handler changed afterwards), and
    // its dirty updates write the non-key columns only, like Modify.
    // The forced flag dies with the operation: what the next Flush
    // writes is the ordinary dirty check's business
    AEntry.Kind := wkTrack;
    AEntry.IgnorePK := True;
    AEntry.ForceWrite := False;
    AEntry.Snapshot := Baseline(AEntry);
    // ...through the UPDATE executor: an insert's entry carried the
    // INSERT one until now, and the membership writes its later changes
    // as updates (a dirty inserted entity must never insert again)
    if AEntry.Target <> nil then
      AEntry.Exec := AEntry.Target.UpdateExecutor;
  end;
end;

function TdUnitOfWork.CaptureFailure(AEntry: TdWorkEntry;
  out AApplied: Boolean): Boolean;
var
  Cls: TClass;
  Msg: string;
begin
  AApplied := False;
  Result := AEntry.TakeFailure(Cls, Msg, AApplied);
  if not Result then
    Exit;
  FFailureClass := Cls;
  FFailureMsg := Msg;
end;

procedure TdUnitOfWork.RunStatement(AEntry: TdWorkEntry; AKind: TdWorkKind;
  AFlag: Boolean; const ADeferRemoval: Boolean);
var
  // the registration the statement starts from, taken before the
  // executor runs: a write event may replace the operation meanwhile,
  // and this is what a rollback of the transaction puts back
  Prev: TdWorkState;
  Applied: Boolean;
  Failed: Boolean;
  Op: TdWorkOp;
  Ctx: IdOpfStatementContext;
begin
  Prev := AEntry.Registration;
  // the executor records a failure instead of raising it (an FPC 3.2.2
  // win64 bug breaks the unwinding of exceptions that cross its frames
  // upward) and it is read back below. FExecuting publishes the entry
  // to the registrations the write events may run
  FExecuting := AEntry;
  // the entry's write context goes to the executor's owner before the
  // statement: the related-write targets read their key hand-offs off
  // it. Every run hands the CURRENT context over, nil included - a
  // target whose earlier statement consumed the pairs must not re-run
  // them at a later statement of the same entry
  if (AEntry.Target <> nil) and
    Supports(AEntry.Target, IdOpfStatementContext, Ctx) then
    Ctx.SetStatementContext(AEntry.WriteContext);
  AEntry.Exec(AEntry.Entity, AFlag);
  FExecuting := nil;
  Failed := CaptureFailure(AEntry, Applied);
  // the statement did not run (the database refused it, OnUpdating
  // raised): nothing was written, nothing is left to put back
  if Failed and not Applied then
    Exit;
  // the row is written: from here on only a rollback of the transaction
  // undoes it, and the journal is what carries that undo into the queue
  Op := TdWorkOp.Create(AEntry, AKind, Prev);
  // the transaction the statement ran in, as the executor reported it
  Op.Epoch := AEntry.StatementEpoch;
  // the statement consumed the entry's write context and its
  // dependency list: the record keeps both for the rollback of the
  // transaction it ran in, and the entry carries neither into a later
  // statement (a re-save queues fresh ones)
  Op.Context := AEntry.WriteContext;
  AEntry.WriteContext := nil;
  Op.WaitsFor := AEntry.WaitsFor;
  AEntry.WaitsFor := nil;
  FOps.Add(Op);
  if Failed then
    // a failure after the statement ran (the OnUpdated event, the key
    // read-back, the identity maintenance): the row is written, so the
    // operation is done - keeping it queued would run the statement
    // again on the next Flush (a second row for an insert). The walk
    // aborts right after: an executed delete goes at once
    CloseExecuted(Op, False)
  else
    // ran clean: the operation is done
    CloseExecuted(Op, ADeferRemoval);
end;

procedure TdUnitOfWork.RunPhase(ASeq: Integer; APhase: TdFlushPhase);
var
  I: Integer;
  E: TdWorkEntry;
begin
  // inserts first: the later phases see their rows, and each inserted
  // entity joins the dirty-check set. The dirty-check phase writes a
  // tracked membership or an explicit update only when the values
  // differ from the registration snapshot - an unchanged entity
  // produces no UPDATE, a refill from an identical row never looks like
  // a change. Deletes last: an insert deleted by its own event is one
  I := 0;
  while I < FEntries.Count do
  begin
    E := FEntries[I];
    // the entries created after this Flush started go to the next one.
    // Skipped, not stopped: the moves of the write events can put an
    // older entry behind a newer one (a delete an event requests
    // carries its entry to the end of the queue), and stopping at the
    // newer one would silently drop the older statement from this very
    // Flush - Apply would commit without it
    if E.Seq > ASeq then
    begin
      Inc(I);
      Continue;
    end;
    case APhase of
      fpInsert:
        if E.Kind = wkInsert then
          RunStatement(E, wkInsert, E.IgnorePK, False);
      fpDirty:
        if E.Kind in [wkTrack, wkUpdate] then
        begin
          // a forced update (the related-write entries) runs whatever
          // the values say: its executor carries the foreign-key
          // propagation - side effects the snapshot cannot measure, and
          // the only writer of an unchanged child's owner key
          if E.ForceWrite and (E.Kind = wkUpdate) then
            RunStatement(E, E.Kind, E.IgnorePK, False)
          else if dSnapshotValues(E.Entity) <> E.Snapshot then
            RunStatement(E, E.Kind, E.IgnorePK, False)
          else if E.Kind = wkUpdate then
          begin
            // a one-shot update with nothing to write becomes the
            // persistent membership, which keeps watching
            E.Kind := wkTrack;
            E.IgnorePK := True;
            E.ForceWrite := False;
          end;
        end;
      fpDelete:
        if E.Kind = wkDelete then
          RunStatement(E, wkDelete, E.IgnoreProps, True);
    end;
    // a recorded failure stops the whole flush: Flush checks
    // FFailureClass when the phase returns
    if FFailureClass <> nil then
      Exit;
    // advance: a write event may have removed entries - when the slot
    // no longer holds E, the rest shifted down (or E itself is gone),
    // and the entry in the slot has not run yet: the walk stays here
    if (I < FEntries.Count) and (FEntries[I] = E) then
      Inc(I);
  end;
end;

procedure TdUnitOfWork.EnqueueTrack(AEntity: TObject; AClass: TClass;
  AUpdateExec: TdWorkExec; AOwner: TObject);
var
  E: TdWorkEntry;
begin
  if AEntity = nil then
    raise EdOpf.Create('Track: the entity is not assigned.');
  // tracking only fills a gap: an entry with a pending operation keeps
  // it - and keeps its executor, owner and failure target too (the
  // flush must run the requested statement through its own OPF, not
  // the tracker's UPDATE, and that OPF's destructor must still find
  // and drop the entry); only a fresh membership takes the update
  // executor (the dirty check runs the UPDATE through it)
  E := EntryOf(AEntity, AClass, True);
  if E.Kind = wkTrack then
  begin
    E.Exec := AUpdateExec;
    E.Owner := AOwner;
    FillTarget(E, AOwner);
    // the dirty update writes CHANGES only, never the identity: the same
    // default as Modify, so the key columns stay out of the SET clause
    // (generated or immutable key columns would refuse the ordinary
    // dirty update on strict databases)
    E.IgnorePK := True;
  end;
  // a new membership snapshots the values NOW: what changes after this
  // call is the dirt the flush writes (register first, then edit). An
  // insert entry re-snapshots at its execution, an explicit update keeps
  // its own baseline, a delete carries none, so only a fresh membership
  // takes one here
  if (E.Kind = wkTrack) and (E.Snapshot = '') then
    E.Snapshot := dSnapshotValues(AEntity);
end;

procedure TdUnitOfWork.EnqueueInsert(AEntity: TObject; AClass: TClass;
  AIgnorePK: Boolean; AExec: TdWorkExec; AOwner: TObject);
var
  E: TdWorkEntry;
begin
  if AEntity = nil then
    raise EdOpf.Create('Insert: the entity is not assigned.');
  E := EntryOf(AEntity, AClass, True);
  E.Kind := wkInsert;
  E.Exec := AExec;
  E.Owner := AOwner;
  FillTarget(E, AOwner);
  E.IgnorePK := AIgnorePK;
  E.IgnoreProps := False;
  // no snapshot at enqueue time: the flush re-snapshots after the row
  // is in (the generated primary key included)
end;

procedure TdUnitOfWork.EnqueueUpdate(AEntity: TObject; AClass: TClass;
  AIgnorePK: Boolean; AExec: TdWorkExec; AOwner: TObject;
  AForceWrite: Boolean);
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
  E.Exec := AExec;
  E.Owner := AOwner;
  FillTarget(E, AOwner);
  E.IgnorePK := AIgnorePK;
  E.IgnoreProps := False;
  // once forced, forced until written: a later plain registration of
  // the same pending write must not un-mark it (the forced run carries
  // the executor's side effects, not only the values)
  if AForceWrite then
    E.ForceWrite := True;
  // a fresh registration snapshots the values now (register first, then
  // edit); an existing membership keeps its baseline snapshot, so the
  // dirt measured at the flush is the dirt since it was first registered
  if E.Snapshot = '' then
    E.Snapshot := dSnapshotValues(AEntity);
end;

procedure TdUnitOfWork.EnqueueDelete(AEntity: TObject; AClass: TClass;
  AIgnoreProps: Boolean; AExec: TdWorkExec; AOwner: TObject);
var
  E: TdWorkEntry;
  At: Integer;
begin
  if AEntity = nil then
    raise EdOpf.Create('Delete: the entity is not assigned.');
  // deleting a loaded row is the normal flow: the entry is created when
  // the entity has none yet
  E := EntryOf(AEntity, AClass, True);
  if E.Kind = wkDelete then
    // already a pending delete (or one that ran in this flush and waits
    // for the removal pass): a repeated request adds nothing and must
    // not un-mark the executed one for a second run
    Exit;
  if (E.Kind = wkInsert) and (E <> FExecuting) then
  begin
    // insert-then-delete of the same new entity: the row never reached
    // the database, the whole entry goes
    FEntries.Delete(FEntries.IndexOf(E));
    Exit;
  end;
  // an insert whose executor runs right now (the delete comes from its
  // own OnUpdating/OnUpdated event) is not dropped: the flush walk sits
  // on its index, and the statement writes or wrote the row. The delete
  // replaces the operation instead and the delete phase of the same
  // flush removes the row
  E.Kind := wkDelete;
  E.Exec := AExec;
  E.Owner := AOwner;
  FillTarget(E, AOwner);
  E.IgnoreProps := AIgnoreProps;
  E.Done := False; // the flush marks it after the statement runs
  // a delete carries no values baseline, and neither the save state it
  // may carry from an earlier registration: the write context dies here
  // (a delete propagates no keys, and the owners its pairs name may not
  // live to see this flush), and the save pairs leave with it - the
  // delete order is the order the deletes were requested in, and the
  // stale "child after owner" edge of an earlier save would order a
  // later cascade's deletes owner-first, breaking the foreign keys
  E.WriteContext.Free;
  E.WriteContext := nil;
  E.WaitsFor.Free;
  E.WaitsFor := nil;
  E.Snapshot := '';
  // the delete order is the order the deletes were requested in, not
  // the order the entities were first registered: an owner tracked or
  // inserted long before its cascade queued the children would
  // otherwise sit ahead of them and delete first, breaking the foreign
  // keys (and the link clears would land after the owner they clear the
  // way for). The entry goes behind every entry the queue already
  // holds; its Seq stays, so the Flush that is running keeps it inside
  // its bound, and the walk's own slot recovery absorbs the shift when
  // this runs from a write event mid-flush. The entry of the statement
  // running right now stays where it is: the walk sits on its index
  if E <> FExecuting then
  begin
    At := FEntries.IndexOf(E);
    if At >= 0 then
    begin
      FEntries.FreeObjects := False;
      FEntries.Delete(At);
      FEntries.FreeObjects := True;
      FEntries.Add(E);
    end;
  end;
end;

procedure TdUnitOfWork.OrderBefore(AFirst, AThen: TObject);
var
  E, T: TdWorkEntry;
begin
  if (AFirst = nil) or (AThen = nil) then
    Exit;
  E := EntryOf(AFirst, AFirst.ClassType, False);
  T := EntryOf(AThen, AThen.ClassType, False);
  // an entry that is not queued (yet) registers nothing: the save that
  // creates the missing entry enqueues it behind the entries this call
  // made, which is the order the pair needs (the owner write still
  // ahead of the SaveChild call is that shape). The same entry on both
  // sides needs no order. The entry of the statement running right now
  // takes the registration all the same - the sort runs at the next
  // Flush, when nothing is executing
  if (E = nil) or (T = nil) or (E = T) then
    Exit;
  // a save pair with a pending delete on either side orders nothing
  // useful: the delete order is the order the deletes were requested in
  // (see EnqueueDelete), and an edge taken from the save would reorder
  // the deletes - the "target before owner" of a BelongsTo save turns
  // into the referenced row's delete running ahead of the row that
  // still references it
  if (E.Kind = wkDelete) or (T.Kind = wkDelete) then
    Exit;
  T.AddDependency(E);
end;

function TdUnitOfWork.WriteContextOf(AEntity: TObject): TObject;
var
  E: TdWorkEntry;
begin
  Result := nil;
  if AEntity = nil then
    raise EdOpf.Create('WriteContextOf: the entity is not assigned.');
  E := EntryOf(AEntity, AEntity.ClassType, False);
  if E <> nil then
    Result := E.WriteContext;
end;

procedure TdUnitOfWork.SetWriteContext(AEntity: TObject; AContext: TObject);
var
  E: TdWorkEntry;
begin
  if (AEntity = nil) or (AContext = nil) then
    raise EdOpf.Create(
      'SetWriteContext: the entity and the context must be assigned.');
  E := EntryOf(AEntity, AEntity.ClassType, False);
  // both refusals are caller bugs, not states a flush produces: the
  // enqueue comes first (an entry exists), and the callers consult
  // WriteContextOf before they attach (the one the entry already
  // carries serves every call that queued it)
  if (E = nil) or (E.WriteContext <> nil) then
    raise EdOpf.Create(
      'SetWriteContext: the entry must be queued and carry no context yet.');
  E.WriteContext := AContext;
end;

procedure TdUnitOfWork.SortByDependencies;
var
  Rest: array of TdWorkEntry;
  Ordered: array of TdWorkEntry;
  I, J, K, Taken, Met, Count: Integer;
  AnyDependency, Blocked: Boolean;
  E, W: TdWorkEntry;
begin
  // the flush order over the list order: every queued dependency (the
  // related-write pairs, see IdOpfWorkQueue.OrderBefore) is honored,
  // everything else keeps its place. Stable - the smallest list
  // position wins the ties - so the enqueue order and the delete order
  // the EnqueueDelete moves encode stand wherever no dependency says
  // otherwise
  Count := FEntries.Count;
  if Count < 2 then
    Exit;
  AnyDependency := False;
  for I := 0 to Pred(Count) do
    if (FEntries[I].WaitsFor <> nil) and (FEntries[I].WaitsFor.Count > 0) then
      AnyDependency := True;
  if not AnyDependency then
    Exit;
  SetLength(Rest, Count);
  SetLength(Ordered, Count);
  for I := 0 to Pred(Count) do
    Rest[I] := FEntries[I];
  K := 0;
  while K < Count do
  begin
    // the first remaining entry whose dependencies are met: already
    // ordered, or no longer queued (dead, or parked out of the list -
    // an executed delete held by its journal record; the constraint it
    // carried is satisfied or moot)
    Taken := -1;
    for I := 0 to Pred(Count) do
    begin
      E := Rest[I];
      if E = nil then
        Continue;
      Blocked := False;
      if E.WaitsFor <> nil then
        for J := 0 to Pred(E.WaitsFor.Count) do
        begin
          W := E.WaitsFor[J];
          // a partner the queue no longer holds (dead, or parked out of
          // the list - an executed delete held by its journal record)
          // does not block: its constraint is satisfied or moot
          if FEntries.IndexOf(W) < 0 then
            Continue;
          // a partner ordered already has its statement behind it: met.
          // One still waiting blocks this entry
          Met := 0;
          while (Met < K) and (Ordered[Met] <> W) do
            Inc(Met);
          if Met = K then
          begin
            Blocked := True;
            Break;
          end;
        end;
      if not Blocked then
      begin
        Taken := I;
        Break;
      end;
    end;
    if Taken < 0 then
      // nothing ready: a cycle of dependencies - the statements the
      // pair's keys need cannot both precede each other. The list order
      // breaks it: the first remaining entry goes next, whatever it
      // still waits for, and the database has the last word on the keys
      for I := 0 to Pred(Count) do
        if Rest[I] <> nil then
        begin
          Taken := I;
          Break;
        end;
    Ordered[K] := Rest[Taken];
    Rest[Taken] := nil;
    Inc(K);
  end;
  // the sorted order becomes the list's: the entries keep their
  // objects, the list keeps the ownership (the same dance the moves of
  // EnqueueDelete and Park do)
  FEntries.FreeObjects := False;
  FEntries.Clear;
  FEntries.FreeObjects := True;
  for K := 0 to Pred(Count) do
    FEntries.Add(Ordered[K]);
end;

procedure TdUnitOfWork.PurgeDependencies(AEntry: TdWorkEntry);
var
  I: Integer;
  E: TdWorkEntry;
begin
  // AEntry died: every list that waits for it forgets it. The live
  // entries first, then the ones the journal's records hold - a parked
  // entry may still wait for the dead one (the membership of a
  // later-restored delete carried the edges of its save). The journal
  // walk is off while the journal itself frees its records: the purges
  // its dying parked entries run would read records the very clear has
  // freed already
  for I := 0 to Pred(FEntries.Count) do
  begin
    E := FEntries[I];
    if (E <> AEntry) and (E.WaitsFor <> nil) then
      E.WaitsFor.Remove(AEntry);
  end;
  if FPurgingJournal then
    Exit;
  for I := 0 to Pred(FOps.Count) do
  begin
    E := FOps[I].Entry;
    if (E <> nil) and (E <> AEntry) and (E.WaitsFor <> nil) then
      E.WaitsFor.Remove(AEntry);
    // the records carry the dependency lists of the statements that ran
    // - a rollback puts them back, and a dead partner must not order
    // the restored entry
    if FOps[I].WaitsFor <> nil then
      FOps[I].WaitsFor.Remove(AEntry);
  end;
end;

procedure TdUnitOfWork.DropEntriesOf(AOwner: TObject);
var
  I: Integer;
begin
  // the entries call AOwner's methods: an OPF freed before Flush takes
  // its queued work with it (the session frees its OPFs before the work
  // queue, so this stays safe from the OPF destructor too). The journal
  // goes first, while its entries are all alive: a record of a dropped
  // entry must not put it back at a rollback, and a parked entry calls
  // AOwner's methods just the same (it goes with its record). The owner
  // is read off the record's own copy of the registration, never off
  // the entry: deleting a parked record frees its entry, and an older
  // record of the same entry still follows in this loop
  for I := FOps.Count - 1 downto 0 do
    if FOps[I].Prev.Owner = AOwner then
      FOps.Delete(I);
  for I := FEntries.Count - 1 downto 0 do
    if FEntries[I].Owner = AOwner then
      FEntries.Delete(I);
end;

procedure TdUnitOfWork.RetireEntriesOf(AOwner: TObject);
var
  I: Integer;
  E: TdWorkEntry;
  Survivor: TObject;
  T: IdOpfWorkTarget;
begin
  // a dying write target (its OPF freed before Flush) takes its key
  // hand-offs out of the queue first: every pending entry's context and
  // every journal record of the open transaction - a rollback restores
  // those into their entries, and the pairs of a dead target must not
  // come back with them. Its own records go with it, like DropEntriesOf
  // drops them: a record whose registration carries the dead target's
  // executor must not put its statement back at a rollback - unless the
  // record's context still carries a pair of a surviving target: the
  // statement that ran (the shared child's insert, say) is the one the
  // surviving OPF's pairs fed from, and dropping the record would lose
  // the insert for good - the rollback could not replay it, and the
  // surviving owner's write would carry the rolled-back key (see the
  // record hand-over below)
  for I := FOps.Count - 1 downto 0 do
  begin
    if FOps[I].Context <> nil then
      Survivor := TdWorkContext(FOps[I].Context).RetireOwnerPairs(AOwner)
    else
      Survivor := nil;
    if FOps[I].Prev.Owner <> AOwner then
      Continue;
    // the record hands itself over when a surviving pair names a live
    // target: its registration is re-armed to that target's executor
    // (insert, or update for a membership), so RollbackExecuted puts
    // the statement back through the target that remains
    if (Survivor <> nil) and Supports(Survivor, IdOpfWorkTarget, T) and
      (FOps[I].Prev.Kind in [wkInsert, wkUpdate, wkTrack]) then
    begin
      if FOps[I].Prev.Kind = wkInsert then
        FOps[I].Prev.Exec := T.InsertExecutor
      else
        FOps[I].Prev.Exec := T.UpdateExecutor;
      FOps[I].Prev.Owner := Survivor;
      FOps[I].Prev.Target := T;
      // the entry the statement closed into is queued still (an insert
      // or an update never parks): its membership executor and owner
      // point at the dead target until the rollback replaces them from
      // the record - re-arm them now, or a dirty flush before the
      // rollback would call the dead one. An entry a later registration
      // turned back into a pending insert or update carries its own
      // fresh executor; the pending hand-over below re-arms it
      E := FOps[I].Entry;
      if (E <> nil) and (E.Kind = wkTrack) then
      begin
        E.Exec := T.UpdateExecutor;
        E.Owner := Survivor;
        FillTarget(E, Survivor);
      end;
    end
    else
      FOps.Delete(I);
  end;
  for I := FEntries.Count - 1 downto 0 do
  begin
    E := FEntries[I];
    // the purge is not bound to the ownership: an entry two OPFs share
    // carries pairs of both, and the dying target's pairs leave it even
    // though another target owns the entry
    if E.WriteContext <> nil then
      Survivor := TdWorkContext(E.WriteContext).RetireOwnerPairs(AOwner)
    else
      Survivor := nil;
    if E.Owner <> AOwner then
      Continue;
    // the entry drops with its owner unless a surviving pair names the
    // target to hand the pending statement over to. The hand-over keeps
    // the kind and takes the survivor's executor for it - insert, or
    // update for the explicit and the demoted membership - so the
    // statement runs the same way it would have through the dead one,
    // with the context the entry carries driving the propagation
    if (Survivor <> nil) and Supports(Survivor, IdOpfWorkTarget, T) and
      (E.Kind in [wkInsert, wkUpdate, wkTrack]) then
    begin
      if E.Kind = wkInsert then
        E.Exec := T.InsertExecutor
      else
        E.Exec := T.UpdateExecutor;
      E.Owner := Survivor;
      FillTarget(E, Survivor);
    end
    else
      FEntries.Delete(I);
  end;
end;

procedure TdUnitOfWork.Clear;
begin
  // a rollback from inside a write event of the flush (a handler calling
  // the session's Rollback) would free the entry whose executor is
  // still running: refused before anything is freed, the error surfaces
  // like any other failure of the statement's event
  if FExecuting <> nil then
    raise EdOpf.Create(
      'The work queue cannot be cleared from inside a write event of ' +
      'its own flush.');
  // the entries are owned; the entity instances they reference stay
  // with the identity map. The journal's records go the same way - with
  // the executed deletes they hold. Everything goes at once, like the
  // destructor: the purges the dying entries run have nobody left to
  // tidy
  FPurging := True;
  try
    FEntries.Clear;
    FOps.Clear;
  finally
    FPurging := False;
  end;
end;

procedure TdUnitOfWork.CommitExecuted;
begin
  // the statements are permanent: their records are not restorable
  // anymore. The executed deletes they hold are done for good. The
  // journal purge is off while the records go down (see
  // PurgeDependencies)
  FPurgingJournal := True;
  try
    FOps.Clear;
  finally
    FPurgingJournal := False;
  end;
end;

procedure TdUnitOfWork.RetireEnded(ABeforeEpoch: Integer);
var
  I: Integer;
begin
  // downwards, so the removals cannot shift the indexes still to
  // visit; each removal frees the record and the entry it parked. The
  // journal purge is off while the records go down (see
  // PurgeDependencies)
  FPurgingJournal := True;
  try
    for I := FOps.Count - 1 downto 0 do
      if FOps[I].Epoch < ABeforeEpoch then
        FOps.Delete(I);
  finally
    FPurgingJournal := False;
  end;
end;

procedure TdUnitOfWork.RollbackExecuted(AFromEpoch: Integer);
var
  I: Integer;
  Op: TdWorkOp;
  E: TdWorkEntry;
begin
  if AFromEpoch < 0 then
    AFromEpoch := 0;
  // last statement first: an entry several statements ran for (an
  // insert, then its dirty update) passes back through the
  // registrations it had and ends in the one before the first
  for I := FOps.Count - 1 downto 0 do
  begin
    Op := FOps[I];
    // only what the transaction being rolled back ran comes back: a
    // record of a transaction that ended before it belongs to
    // statements that are permanent, or that a rollback without the
    // session already undid
    if Op.Epoch < AFromEpoch then
      Continue;
    // the keys the statement's propagation wrote into owners' unset
    // reference properties leave them: the rows they name are undone,
    // and a retried owner write must not carry a rolled-back row's key
    // (with the foreign keys enforced the retry fails loudly, without
    // them it writes a dangling reference). Every record of the
    // rollback takes its undo, restored or not: a delete queued after
    // the statement stands, but the reference the statement filled
    // still names a row that is gone now
    if Op.Context <> nil then
      TdWorkContext(Op.Context).UndoPropagatedReferences;
    E := Op.Entry;
    // an insert or an update: the statement turned the operation into a
    // membership, the registration it started from is pending again. A
    // delete registered after that statement stands - a rolled-back
    // insert left it nothing to delete, and writing the entity again
    // would undo what the caller asked for. The executed deletes come
    // back below, in their statement order
    if (Op.Kind <> wkDelete) and (E.Kind <> wkDelete) then
    begin
      E.Restore(Op.Prev);
      // the statement's consumed state comes back with the
      // registration: the keys it must propagate and the order its
      // pairs need are pending again (the re-run writes the rows the
      // rollback took back, the keys have to land with them). A context
      // the entry adopts is the entry's from then on - the record dies
      // at the clear below without freeing it
      Op.Restored := E.RestoreStatementState(Op.Context, Op.WaitsFor);
    end;
  end;
  // the executed deletes are queued again, in the order their
  // statements ran among the rolled-back ones: a cascade deleted the
  // children before the owner, and the moves had left the list in
  // whatever shape the queue held when they ran - restoring them by
  // that stale shape (or by their creation sequence) used to put the
  // owner ahead of its children again, and the re-run broke on the
  // foreign keys. The order that ran is the order that reruns. An
  // entry the entity has by now is a registration made after that
  // statement - it stands, and the record frees the one it held on the
  // way out
  for I := 0 to Pred(FOps.Count) do
  begin
    Op := FOps[I];
    if (Op.Epoch < AFromEpoch) or (Op.Kind <> wkDelete) then
      Continue;
    E := Op.Entry;
    if EntryOf(E.Entity, E.EntityClass, False) = nil then
    begin
      Op.Parked := False;
      E.Done := False;
      FEntries.Add(E);
    end;
  end;
  // the records go, each taking the entry it still holds - the skipped
  // ones included: their transaction is over. The journal purge is off
  // while the records go down (see PurgeDependencies); the entries the
  // rollback restored are not parked anymore, and the skipped records'
  // entries die with them - the restored ones carry no reference to
  // them (their deletes dropped their dependencies)
  FPurgingJournal := True;
  try
    FOps.Clear;
  finally
    FPurgingJournal := False;
  end;
end;

function TdUnitOfWork.GetExecuting: Boolean;
begin
  Result := FExecuting <> nil;
end;

procedure TdUnitOfWork.Flush;
var
  I, Seq: Integer;
begin
  // a flush from inside a write event of the flush (a handler calling
  // Flush or Apply) would run the queue under the running statement -
  // and the entry of that statement still reads as a pending operation,
  // so its statement would run twice. Refused before anything is
  // touched, like Clear; the error surfaces like any other handler error
  if FExecuting <> nil then
    raise EdOpf.Create(
      'The work queue cannot be flushed from inside a write event of ' +
      'its own flush.');
  FFailureClass := nil;
  FFailureMsg := '';
  // the entries created up to here belong to this flush; ones the write
  // events create carry a higher sequence number and go to the next one
  Seq := FSeq;
  // the dependencies the related-write saves registered reshape the
  // list order where they must (a BelongsTo target before its owner,
  // a to-many child after it); everything else keeps its place
  SortByDependencies;
  // inserts first: the later phases see their rows, and each inserted
  // entity joins the dirty-check set with the values the statement
  // wrote (the generated primary key included)
  RunPhase(Seq, fpInsert);
  if FFailureClass <> nil then
    Exit;
  RunPhase(Seq, fpDirty);
  if FFailureClass <> nil then
    Exit;
  RunPhase(Seq, fpDelete);
  if FFailureClass <> nil then
    Exit;
  // the executed deletes leave the queue into their journal records
  // (the instances stay with the identity map until the session dies);
  // the removal walks downwards, so the removals cannot reshuffle the
  // indexes still to visit
  for I := FEntries.Count - 1 downto 0 do
    if FEntries[I].Done then
      Park(FEntries[I]);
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
  // the deletes the transaction carried are permanent now: their
  // evictions are not restorable anymore
  FIdentityMap.CommitEvictions;
  // and so are the statements its flushes ran
  FWork.CommitExecuted;
end;

procedure TdGSession.Rollback;
begin
  RequireConnection;
  // what the journals hold of transactions that are over is not
  // restorable (see RetireEndedTransaction). It goes before the
  // rollback, while the records of the transaction being rolled back
  // still count as the current ones
  RetireEndedTransaction;
  // the queued work must not replay after the database rolled back:
  // the queue clears even when the rollback itself fails below
  FWork.Clear;
  FConnection.Rollback;
  // the rolled-back deletes bring their rows back: the evicted lookup
  // entries come back with them, so a later load still resolves to one
  // instance per row (only on a successful rollback - a failed one
  // leaves the transaction open and the journal restorable). What the
  // journal holds now was journaled in the transaction just ended
  FIdentityMap.RollbackEvictions;
end;

procedure TdGSession.RetireEndedTransaction;
var
  Epoch: Integer;
begin
  // the connection takes note first: a transaction that ended since
  // its last look - committed or rolled back without the session -
  // counts as ended, and the records made in it fall behind the count
  FConnection.NoteTransactionState;
  Epoch := FConnection.TransactionsEnded;
  // the records of transactions that are over are not restorable: their
  // statements are permanent (a commit through the connection directly
  // does not tell the session), or a rollback without the session
  // already undid them. The records of the transaction running now
  // carry the count itself and stay
  FIdentityMap.RetireEndedEvictions(Epoch);
  FWork.RetireEnded(Epoch);
end;

procedure TdGSession.RestoreJournals(AFromEpoch: Integer);
begin
  FIdentityMap.RollbackEvictions(AFromEpoch);
  FWork.RollbackExecuted(AFromEpoch);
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

function TdGSession.FindWorkTarget(AClass: TClass;
  out AOpf: TComponent): IdOpfWorkTarget;
begin
  RequireConnection;
  AOpf := FindOpf(AClass);
  // a class without a cached session OPF has no executor: the
  // registration refuses before anything is queued
  if (AOpf = nil) or not Supports(AOpf, IdOpfWorkTarget, Result) then
    raise EdOpf.CreateFmt(
      'The session has no OPF for class "%s" - create the class''s ' +
      'session OPF before registering its entities.', [AClass.ClassName]);
end;

procedure TdGSession.Flush;
begin
  RequireConnection;
  // what the journals hold of transactions that are over is not
  // restorable anymore (see RetireEndedTransaction)
  RetireEndedTransaction;
  FWork.Flush;
  // the statement failure of the flush surfaces from this frame, not
  // from inside the queue: same class, same message as the failed
  // statement raised
  if FWork.FailureClass <> nil then
    raise ExceptClass(FWork.FailureClass).Create(FWork.FailureMsg);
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
var
  Target: IdOpfWorkTarget;
  Opf: TComponent;
begin
  RequireConnection;
  // the entity is validated before its class is read: a nil entity is
  // an EdOpf, not an access violation (the queue would check too, but
  // the class resolution above runs first)
  if AEntity = nil then
    raise EdOpf.Create('Track: the entity is not assigned.');
  // resolve first, enqueue second: FPC evaluates the arguments of the
  // enqueue call right to left, so an inline FindWorkTarget would leave
  // Opf uninitialized when the owner argument is read
  Target := FindWorkTarget(AEntity.ClassType, Opf);
  FWork.EnqueueTrack(AEntity, AEntity.ClassType,
    Target.UpdateExecutor, Opf);
end;

procedure TdGSession.Insert(AEntity: TObject);
var
  Target: IdOpfWorkTarget;
  Opf: TComponent;
begin
  RequireConnection;
  // validate before the class is read: see Track
  if AEntity = nil then
    raise EdOpf.Create('Insert: the entity is not assigned.');
  // resolve first, enqueue second: see Track
  Target := FindWorkTarget(AEntity.ClassType, Opf);
  FWork.EnqueueInsert(AEntity, AEntity.ClassType, True,
    Target.InsertExecutor, Opf);
end;

procedure TdGSession.Update(AEntity: TObject);
var
  Target: IdOpfWorkTarget;
  Opf: TComponent;
begin
  RequireConnection;
  // validate before the class is read: see Track
  if AEntity = nil then
    raise EdOpf.Create('Update: the entity is not assigned.');
  // resolve first, enqueue second: see Track
  Target := FindWorkTarget(AEntity.ClassType, Opf);
  FWork.EnqueueUpdate(AEntity, AEntity.ClassType, True,
    Target.UpdateExecutor, Opf, False);
end;

procedure TdGSession.Delete(AEntity: TObject);
var
  Target: IdOpfWorkTarget;
  Opf: TComponent;
begin
  RequireConnection;
  // validate before the class is read: see Track
  if AEntity = nil then
    raise EdOpf.Create('Delete: the entity is not assigned.');
  // resolve first, enqueue second: see Track
  Target := FindWorkTarget(AEntity.ClassType, Opf);
  FWork.EnqueueDelete(AEntity, AEntity.ClassType, True,
    Target.DeleteExecutor, Opf);
end;

function TdGSession.InTransaction: Boolean;
begin
  RequireConnection;
  Result := FConnection.InTransaction;
end;

procedure TdGSession.RunScopeBody;
begin
  try
    FScopeProc();
  except
    // the body failed while its transaction was still open: the
    // connection's scope rolls that one back next, and what the
    // journals hold of it has to come back. A transaction the body
    // ended itself - committed through the connection directly - is
    // over for good, whatever it held
    FScopeTransactionOpen := FConnection.InTransaction;
    raise;
  end;
end;

procedure TdGSession.RunInTransaction(AProc: TdTransactionProc);
var
  Joined: Boolean;
begin
  RequireConnection;
  // a scope started from a write event of a flush joins the transaction
  // the running flush writes into (its statements already ran), and a
  // failing one rolls it back under the flush: the rows written so far
  // are gone while their entries close as executed. Refused before
  // anything starts, like Rollback and a second Flush from there
  if FWork.Executing then
    raise EdOpf.Create(
      'The session cannot run a transaction scope from inside a write ' +
      'event of its own flush.');
  // the connection's scope would miss the absent body: it gets the
  // session's wrapper, which is always there. Refused here, with the
  // error the connection raises
  if AProc = nil then
    raise EdConnection.Create(
      'RunInTransaction: the procedure is not assigned.');
  // what the journals hold of transactions that are over is not this
  // scope's to put back should it fail (see RetireEndedTransaction)
  RetireEndedTransaction;
  // the scope either joins an explicit transaction (its owner commits or
  // rolls it back later - through this session, which reconciles the
  // journals itself) or ends one itself: the one it started, or the
  // implicit one it adopted - a read leaves one open that is nobody's to
  // commit. Success commits it, a failure rolls it back. Both journals
  // follow that outcome
  Joined := FConnection.InTransaction and FConnection.ExplicitTransaction;
  FScopeProc := AProc;
  FScopeTransactionOpen := False; // until the body fails inside one
  try
    FConnection.RunInTransaction(@RunScopeBody);
  except
    on E: Exception do
    begin
      // the scope rolled back the transaction that was open when its
      // body failed: the deleted rows come back, their lookup entries
      // with them, and the statements the flushes ran are pending
      // again. The transaction just ended is the newest one the
      // connection saw end, so its count is the stamp of its records.
      // Older records stay gone: what a transaction committed before
      // left behind - through the connection directly, from a write
      // event, by the body itself. A transaction still active means the
      // rollback itself failed: the journals stay for the retry. None
      // was open when the body failed: the body ended its transaction
      // itself, nothing of it comes back
      if FScopeTransactionOpen and not FConnection.InTransaction then
        RestoreJournals(FConnection.TransactionsEnded - 1);
      raise;
    end;
  end;
  // the scope's own transaction committed: its evictions and its
  // statements are final. A joined scope committed nothing - the
  // owner's Commit decides
  if not Joined then
  begin
    FIdentityMap.CommitEvictions;
    FWork.CommitExecuted;
  end;
end;

end.
