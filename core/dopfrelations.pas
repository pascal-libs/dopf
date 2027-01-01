(*
  Copyright (C) 2025 Renat Suleymanov

  See the file LICENSE.txt, included in this distribution,
  for details about the copyright.

  This library is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
*)

unit dOpfRelations;

{$i dopf.inc}
{$interfaces corba}

interface

uses
  // DB is public since the identity-map helpers take TFields parameters;
  // dSqlBuilder for the CREATE TABLE defs the DDL resolvers answer
  dClasses, dOpf, dSqlBuilder, Classes, SysUtils, DB, Contnrs, FGL, dUtils
  ;

const
  // Maximum number of key values in one IN (...) list of LoadRelationForList:
  // larger key sets are split into several queries of this size, keeping the
  // statements within the practical limits of the target database.
  dMaxRelationInParams = 500;

type
  TdRelationType = (rtOneToOne, rtOneToMany, rtManyToOne, rtManyToMany);

  TdLoadStrategy = (lsLazy, lsEager);

  { TdRelationInfo }
  TdRelationInfo = class(TdObject)
  private
    FRelationType: TdRelationType;
    FPropertyName: string;
    FTargetClass: TClass;
    FForeignKey: string;
    FMappingTable: string; // For Many-to-Many
    FLocalKey: string;
    FLoadStrategy: TdLoadStrategy;
    FTargetTableName: string;
    FLocalColumn: string; // For Many-to-Many: the mapping table's local column
  public
    // ALocalColumn (Many-to-Many) names the mapping table's column that
    // carries the owner key - the last parameter, after the link table
    // itself. A declaration is vetted here, every type over what its own
    // loads interpolate unquoted: AForeignKey and ALocalKey on all of
    // them (a HasMany load reads WHERE <AForeignKey> = <LocalKey value>),
    // the whole link-table set - AMappingTable, AForeignKey, ALocalColumn,
    // ALocalKey and ATargetTableName - on a many-to-many; the link table
    // carries the owner key and the target key as two distinct columns,
    // so ALocalColumn and AForeignKey must differ too. The names must be
    // plain identifiers, refused with EdOpf and the offending name; a
    // many-to-many's target table must be named, other types may leave it
    // to the table registry (an empty name resolves as it always has)
    constructor Create(const APropertyName: string; ATargetClass: TClass; const ATargetTableName: string;
      ARelationType: TdRelationType; const AForeignKey: string; const ALocalKey: string = 'id';
      const AMappingTable: string = ''; const ALocalColumn: string = '');
    // True when AOther declares the same relation: equal type, target
    // class, table, keys, mapping table and local column. The load
    // strategy is a setting, not part of the declaration.
    function IsSameDeclaration(AOther: TdRelationInfo): Boolean;
    // The table this declaration's writes and loads address: the
    // declared target table name, resolved through the class-to-table
    // registry when it is empty (the same resolution every relation
    // load uses). The write targets keep their declaration's table, and
    // a deferred save refuses a second relation whose table differs
    // while the entity is queued for one (see
    // TdGRelationalOpf.CheckPendingWriteTables)
    function TargetTable: string;
    property RelationType: TdRelationType read FRelationType;
    property PropertyName: string read FPropertyName;
    property TargetClass: TClass read FTargetClass;
    property TargetTableName: string read FTargetTableName;
    property ForeignKey: string read FForeignKey;
    property LocalKey: string read FLocalKey;
    property MappingTable: string read FMappingTable;
    property LocalColumn: string read FLocalColumn;
    property LoadStrategy: TdLoadStrategy read FLoadStrategy write FLoadStrategy;
  end;

  { TdRelationList }
  TdRelationList = class(specialize TFPGObjectList<TdRelationInfo>)
  public
    function FindByProperty(const APropertyName: string): TdRelationInfo;
  end;

  { IdRelationalEntity - interface for entities with relations }
  IdRelationalEntity = interface
    ['{A1234567-B123-C123-D123-E12345678901}']
    procedure ConfigureRelations(ARelations: TdRelationList);
    function GetRelations: TdRelationList;
    procedure SetRelationValue(const APropertyName: string; AValue: TObject);
    function GetRelationValue(const APropertyName: string): TObject;
    // Per-instance loading state of a relation: the relation map itself is
    // shared class metadata, so "loaded" cannot live on it
    function IsRelationLoaded(const APropertyName: string): Boolean;
    procedure MarkRelationLoaded(const APropertyName: string);
  end;

  { TdRelationalEntity - base class for entities with relations. The
    relation map (ConfigureRelations) is class metadata: it is built once
    per class by TdMetadataRegistry and shared by all instances; every
    instance keeps only its relation values and its loaded flags. }
  TdRelationalEntity = class(TdObject, IdRelationalEntity)
  private
    FRelationValues: TStringList; // Stores pointers to objects
    FLoadedRelations: TStringList; // Names of the relations loaded for THIS instance
    // Adds AInfo to the class' relation map under its name
    procedure RegisterRelation(AInfo: TdRelationInfo);
  public
    constructor Create; virtual;
    destructor Destroy; override;

    // IdRelationalEntity interface methods
    procedure ConfigureRelations(ARelations: TdRelationList); virtual; abstract;
    // The shared relation map of this entity's class (built once per
    // class, see TdMetadataRegistry); treat it as read-only configuration
    function GetRelations: TdRelationList;
    procedure SetRelationValue(const APropertyName: string; AValue: TObject);
    function GetRelationValue(const APropertyName: string): TObject;
    function IsRelationLoaded(const APropertyName: string): Boolean;
    procedure MarkRelationLoaded(const APropertyName: string);
    // Forgets a loaded relation: clears the loaded flag and frees the
    // cached value (references to it obtained earlier become invalid),
    // so the next LoadRelation / GetRelatedObject loads it again
    procedure UnloadRelation(const APropertyName: string);

    // Convenience methods for configuring relations: they declare a
    // relation in the class' shared relation map and belong in
    // ConfigureRelations. A relation name is unique per class: the
    // latest declaration of a name wins. Once the class metadata is
    // built its map is final - loaders read it without a lock - so a
    // declaration made afterwards only goes through as a no-op when it
    // repeats the published one (an entity may declare its relations in
    // its constructor); a new name, or a different relation under an
    // existing one, raises EdOpf.
    //
    // HasOne/HasMany: AForeignKey names the column of the TARGET table
    // that holds the owner key (orders.person_id), ALocalKey names the key
    // property of THIS entity (id) matched against it. The load reads
    //   SELECT * FROM <target> WHERE <ForeignKey> = <LocalKey value>
    procedure HasOne(const APropertyName: string; ATargetClass: TClass; const ATargetTableName: string;
      const AForeignKey: string; const ALocalKey: string = 'id');
    procedure HasMany(const APropertyName: string; ATargetClass: TClass; const ATargetTableName: string;
      const AForeignKey: string; const ALocalKey: string = 'id');
    // NOTE - for the reverse direction the parameter sides are swapped
    // relative to HasMany: AForeignKey names the key column OF THE TARGET
    // that the query matches (usually the target's primary key, person.id),
    // ALocalKey names the property of THIS entity holding the reference
    // value (orders.person_id). The load reads the same
    //   SELECT * FROM <target> WHERE <ForeignKey> = <LocalKey value>
    // but both identifiers point to the opposite sides.
    procedure BelongsTo(const APropertyName: string; ATargetClass: TClass; const ATargetTableName: string;
      const AForeignKey: string; const ALocalKey: string = 'id');
    // The mapping table joins target rows (m.<AForeignKey> = target.id) to
    // this entity. ALocalColumn names the mapping table's column that
    // carries the owner key, ALocalKey the key property of THIS entity
    // whose value binds to it - every identifier of the declaration is
    // explicit, none is derived. All of them travel the relation SQL
    // unquoted and must be plain identifiers, ALocalColumn and AForeignKey
    // must be distinct (two columns of the link table) - anything else
    // raises EdOpf with the offending name (see TdRelationInfo.Create).
    // The load reads
    //   SELECT t.* FROM <target> t JOIN <mapping> m
    //     ON t.id = m.<AForeignKey> WHERE m.<ALocalColumn> = <LocalKey value>
    procedure BelongsToMany(const APropertyName: string; ATargetClass: TClass; const ATargetTableName: string;
      const AMappingTable, AForeignKey, ALocalColumn, ALocalKey: string);
  end;

  { TdRelationalEntityClass - class reference used by the lazy metadata
    build to run the ConfigureRelations recipe of a concrete entity class }
  TdRelationalEntityClass = class of TdRelationalEntity;

  { TdClassMetadata - persistence metadata of one entity class: the table
    name, the primary key property names and the relation map. One instance
    exists per class, built lazily on first access and shared by every
    instance of the class. The relation map is filled once by running the
    class' ConfigureRelations (the HasMany & co. calls inside it land in
    this list); it is owned here and is configuration, not per-row state. }
  TdClassMetadata = class(TdObject)
  private
    FEntityClass: TClass;
    FTableName: string;
    FPrimaryKeys: TStrings;
    FRelations: TdRelationList;
  public
    constructor Create(AEntityClass: TClass);
    destructor Destroy; override;
    property EntityClass: TClass read FEntityClass;
    // The TdTableRegistry name at the moment the metadata was built
    property TableName: string read FTableName;
    // Entity key properties; holds dDefaultPrimaryKeyName until changed
    property PrimaryKeys: TStrings read FPrimaryKeys;
    property Relations: TdRelationList read FRelations;
  end;

  { TdClassMetadataList - the registered per-class metadata objects }
  TdClassMetadataList = class(specialize TFPGObjectList<TdClassMetadata>)
  public
    function FindByClass(AClass: TClass): TdClassMetadata;
  end;

  { TdMetadataRegistry - the register of per-class persistence metadata
    (table + relations + primary keys), the companion of the class-to-table
    TdTableRegistry. Metadata is built lazily on the first access to a
    class: one temporary entity instance runs ConfigureRelations, the
    resulting relation map becomes the class' shared metadata, and later
    instances reuse it instead of rebuilding it in their constructors.
    Entries are keyed by the class itself (two classes may share a short
    class name), and builds are serialised, so ConfigureRelations runs
    exactly once per class even when threads hit an unregistered class at
    the same time. A recipe may resolve the metadata of other classes
    (nested builds); a class whose recipe resolves its own metadata, be it
    directly or through other recipes, is reported as a circular
    dependency instead of recursing. A recipe must not wait on another
    thread that touches metadata: a build holds the registry lock until
    it finishes. }
  TdMetadataRegistry = class(TdObject)
  private
    FMetadata: TdClassMetadataList; // owns the TdClassMetadata objects
    constructor Create;
    destructor Destroy; override;
    class var FInstance: TdMetadataRegistry;
    // Nestable on the calling thread: a build may resolve other classes'
    // metadata (a nested MetadataFor) while holding the lock
    class procedure Lock;
    class procedure Unlock;
    // The metadata of AClass currently being built on the calling thread
    // (at any nesting depth), or nil
    class function FindInProgress(AClass: TClass): TdClassMetadata;
  public
    class function Instance: TdMetadataRegistry;
    // Lazily built (once per class) metadata of AClass; AClass must
    // inherit TdRelationalEntity. Raises EdOpf when the metadata of
    // AClass is needed while AClass is still being built on the calling
    // thread: the ConfigureRelations recipes form a cycle
    class function MetadataFor(AClass: TClass): TdClassMetadata;
    // Shared relation map of AClass, a shortcut for MetadataFor(...).Relations
    class function RelationsOf(AClass: TClass): TdRelationList;
    // The foreign keys of AClass' own table, from its BelongsTo
    // (rtManyToOne) declarations in declaration order: one
    //   FOREIGN KEY (<local key property>) REFERENCES <target table>(<foreign key>)
    // per declaration, no action clauses (NO ACTION is the SQL default: a
    // parent with children fails loudly instead of cascading or nulling
    // silently). HasMany/HasOne put their foreign key into the TARGET
    // table only through that target's own BelongsTo - the set is the
    // class' own map, deterministically; a class without BelongsTo
    // relations answers an empty array. The target table falls back to
    // the class-to-table registry, like the loaders do
    class function EntityForeignKeys(AClass: TClass): TdForeignKeyDefs;
    // The CREATE TABLE def of the mapping table behind the BelongsToMany
    // relation ARelationProperty of AOwnerClass: the two key columns NOT
    // NULL (their types from the key properties of each side - the
    // owner's ALocalKey property and the target's id - so a TEXT key
    // carries, an unmapped one is refused by name), PRIMARY KEY (a, b)
    // over both, and two foreign keys with ON DELETE CASCADE - a link
    // row has no life of its own; the local column references the owner
    // table's ALocalKey column, the target column the target's id, the
    // column the loader joins on. The owner table's name: the caller's
    // explicit AOwnerTableName - the name the entity's own CREATE TABLE
    // carries - wins, an empty one resolves through the class-to-table
    // registry exactly like every relation load does (RegisterEntityTable
    // for a custom name, the class-name fallback otherwise; a def the
    // registry does not know about must pass its name here, or the
    // foreign key points at the fallback name and the enforced key fails
    // on the first row). Refuses with EdOpf when the relation is not a
    // BelongsToMany one
    class function LinkTableDef(AOwnerClass: TClass;
      const ARelationProperty: string;
      const AOwnerTableName: string = ''): TdTableDef;
    // The relation list currently being configured for AClass on the
    // calling thread, or nil outside a metadata build: HasMany & co.
    // called inside ConfigureRelations resolve to this list, so the
    // recipe lands in the list under construction instead of recursing
    // into the registry
    class function BuildingListFor(AClass: TClass): TdRelationList;
    // Drops every registered class: each class is rebuilt on its next
    // access. For tests and reconfiguration only: relation lists and
    // TdRelationInfo references obtained before the clear become invalid,
    // so call it while no entity is being loaded or saved.
    class procedure ClearRegistry;
  end;

  { TdKeyPropagation - one owner the written child hands its key to (or
    takes the owner's key from): the relation declaration served and the
    owner entity of the SaveChild call that queued it. A child several
    calls share (two orders over one BelongsTo target) carries one pair
    per call, and every pair gets its key }
  TdKeyPropagation = class(TdObject)
  public
    Relation: TdRelationInfo; // the declaration served, not owned
    Owner: TObject;           // the owner entity of the call, not owned
    // the write target that registered the pair: its OPF's destructor
    // retires it, and the pairs it registered leave the queue with it -
    // the owners they name may die with that OPF (see
    // IdOpfWorkQueue.RetireEntriesOf). Not owned
    AddedBy: TObject;
  end;

  // named, not inline: FPC 3.2.2 refuses one inline specialization used
  // both as a field type and in an expression (Duplicate identifier)
  TdKeyPropagationList = specialize TFPGObjectList<TdKeyPropagation>;

  { TdFilledReference - one key the statements' propagation wrote into
    an owner's unset reference property (see
    TdRelatedWriteTarget.PropagateOwnerReferences). The rollback of the
    transaction the write ran in clears it again: the row it names is
    undone, and a retried owner write must not carry the rolled-back
    row's key (with the foreign keys enforced the retry fails loudly,
    without them it writes a dangling reference). AddedBy is the write
    target that wrote the key: it leaves with the target when the
    target's OPF dies (see TdWorkContext.RetireOwnerPairs) - the
    entities it names may die with that OPF, and the undo must not
    touch them }
  TdFilledReference = class(TObject)
    Owner: TObject;       // the entity whose property took the key, not owned
    PropertyName: string; // the reference property the key landed in
    AddedBy: TObject;     // the write target that wrote it, not owned
  end;

  { TdKeyPropagationContext - the write context one pending work entry
    carries (see IdOpfWorkQueue.WriteContextOf): every SaveChild call
    that queued the entry adds its pair - the relation declaration
    served, the owner entity of the call - whatever OPF made the call.
    Every pair remembers the write target that added it: a retired
    target's pairs leave the queue with it, the owners they name may
    die with its OPF (IdOpfWorkQueue.RetireEntriesOf).
    The queue holds one entry per entity, and the one executor of the
    flush reads every pair off the context when the statement runs
    (through IdOpfStatementContext). The context lives on the work
    entry, not on a write target: the statement consumes it (the
    journal of the open transaction keeps it for a rollback), so no
    pair outlives the write it fed - a target holding the pairs kept
    every owner entity of every past save reachable forever, and a
    later statement of the same child read a freed one }
  TdKeyPropagationContext = class(TdWorkContext)
  private
    FPairs: TdKeyPropagationList;
    FFilledRefs: TObjectList; // of TdFilledReference, owns them
  public
    constructor Create;
    destructor Destroy; override;
    // Registers one more owner the written child hands its key to (or
    // takes the owner's key from); AAddedBy is the write target of the
    // call - the pair leaves the queue when its target is retired
    procedure Add(ARelation: TdRelationInfo; AOwner: TObject;
      AAddedBy: TObject);
    // Notes one key the statement's propagation wrote into an owner's
    // unset reference property: AAddedBy (the write target) owns the
    // fill the way it owns its pair, and the rollback's undo clears
    // what its statements wrote
    procedure MarkReferenceFilled(AOwner: TObject;
      const APropertyName: string; AAddedBy: TObject);
    // The RTTI halves of the reference writes, shared by the write
    // target's propagation and this context's undo. Methods, not
    // unit-level routines: the write target is a generic, and FPC
    // refuses a generic template that references the unit's own
    // routines. WriteReference takes integer and string properties
    // (the key decisions only fill those), the rest stays untouched;
    // ClearReference puts the unset value back - the propagation
    // writes into unset properties only (the '' or '0' rule), so ''
    // and 0 are what stood there
    procedure WriteReference(AEntity: TObject; const APropName,
      AValue: string);
    procedure ClearReference(AEntity: TObject; const APropName: string);
    // The pairs in registration order; the statement reads them all
    property Pairs: TdKeyPropagationList read FPairs;
    // TdWorkContext: the rollback's restore appends every pair of
    // ASource (a context of the same entry, of a statement that ran
    // earlier) this context does not carry yet - the same relation
    // declaration and owner. The pairs are copied: the record keeps
    // its own until it dies. The FILLED references are not copied:
    // they belong to the statement that made them, and its undo (which
    // runs before the restore merges) cleared them already
    procedure AppendFrom(AContext: TdWorkContext); override;
    // TdWorkContext: the pairs AOwner registered leave the context and
    // the first remaining pair's target comes back - the one an entry
    // of AOwner hands its statement over to (see
    // IdOpfWorkQueue.RetireEntriesOf); nil when nothing remains
    function RetireOwnerPairs(AOwner: TObject): TObject; override;
    // TdWorkContext: the keys the statements' propagation wrote into
    // owners' unset reference properties leave them again (see
    // TdFilledReference)
    procedure UndoPropagatedReferences; override;
  end;

  { TdRelatedWriteTarget - the write executor of the related-entity saves
    of TdGRelationalOpf.SaveWithRelations. The OPF cannot specialize a
    typed OPF for a relation's target class at run time (FPC generics are
    a compile-time shape), so the child rows are written over class-driven
    statements: TdRelationWriteBuilder builds the INSERT/UPDATE/DELETE
    from the target class' published properties, the table is the one the
    relation declaration names (an empty name resolves through the
    class-to-table registry, like every relation load does), and
    dSetParams fills the parameters from the child's published values.
    One instance serves one relation declaration of the SaveWithRelations
    calls: the first call over the declaration creates it, every later
    call over the same declaration reuses it - the key hand-offs live on
    the work entry's write context, so one target per declaration serves
    every child of the relation. The child instance is not a reuse key:
    it dies with its flush, a new object can take its address, and a
    target found by the old pointer would write the new save into the
    old declaration's table. The
    foreign-key propagation lives on the work entry's write context
    (TdKeyPropagationContext), not here: one entry per entity serves
    every SaveChild call that queued it, whatever OPF made the call,
    and the statement reads its pairs off the context the queue hands
    over (IdOpfStatementContext) - so the pairs die with the statement
    that consumed them and no owner entity of a past save stays
    reachable. The declaration the target was created for names the
    target table the statements write. A to-one pair hands the child's
    key to the owner's reference property, a to-many pair takes the
    owner's key into the child's own foreign-key property - both only
    into a still-unset ('' or '0') property, so a reference the caller
    assigned deliberately is never overwritten. In the deferred mode
    the propagation runs at Flush,
    when the keys it reads have really been written.
    The class implements IdOpfWorkTarget, so a deferred session can queue
    the child writes through it: the queue stores its executor method
    pointers, DropEntriesOf drops the entries it queued when it dies, and
    the whole failure protocol is its own - a failure is recorded, never
    raised out of an executor (the FPC 3.2.2 win64 unwinding cannot carry
    an exception across these frames upward), and read back through
    TakeFailure after the call. The immediate path runs the same bodies
    through WriteNow and lets their exceptions fly, like Add/Modify do.
    The inserted child is tracked in the identity map when one is set (a
    stub twin under its new key, the first load refills it) and the
    deleted child's lookup entry is evicted - the maintenance the typed
    write path does, at the class-driven level. The write events
    (OnUpdating/OnUpdated) fire for the main entity only. }
  generic TdRelatedWriteTarget<T1, T2> = class(TdObject, IdOpfWorkTarget,
    IdOpfStatementContext)
  private
    // the relation declaration the target was created for: its target
    // table is the one the statements write
    FRelation: TdRelationInfo;
    // the statement context the queue handed over before the executor
    // ran (SetStatementContext): the key hand-offs of the SaveChild
    // calls that queued the entry. Borrowed for the one statement - the
    // entry (or the journal record of the transaction being rolled
    // back) owns it
    FContext: TObject;
    FConnection: T1;
    FUseUtf8: Boolean;
    // the OPF's FieldQuote, handed to the class-driven statement builder:
    // the columns it names are quoted exactly like the typed writes quote
    // theirs (a reserved-word column must not break one path and not the
    // other)
    FFieldQuote: string;
    FIdentityMap: IdOpfIdentityMap;
    // the failure the last executor call recorded instead of raising it,
    // read back through TakeFailure by the work queue (see TdGOpf)
    FFailureClass: TClass;
    FFailureMsg: string;
    FWriteApplied: Boolean;
    FWritten: string;
    FStatementEpoch: Integer;
    // The target table: the first pair's declaration's own name, the
    // class-to-table registry otherwise - the same resolution the
    // relation loads use
    function TargetTable: string;
    // The class metadata of AEntity's class; a plain class is refused -
    // a related entity is written over its metadata keys
    function MetadataOf(AEntity: TObject): TdClassMetadata;
    // The framed identity key of AEntity by its metadata primary keys,
    // '' when a key property is missing on the class or carries no value
    function IdentityKeyOf(AEntity: TObject): string;
    // Writes AValue into the published property APropName of AEntity,
    // like the propagation hands a key over: integer properties take
    // StrToInt64Def, string ones the text as it is
    procedure SetReference(AEntity: TObject; const APropName: string;
      const AValue: string);
    // IdOpfStatementContext: the queue hands the entry's current write
    // context over before every statement, nil included - a target
    // whose earlier statement consumed the pairs must not re-run them
    // at a later statement of the same entry. Borrowed, not owned
    procedure SetStatementContext(AContext: TObject);
    // The foreign-key propagations of one written child, one per queued
    // call: a to-many pair takes the OWNER's key into the child's
    // foreign-key property - before the statement builds its parameters,
    // the values it writes are the ones the propagation set; a to-one
    // pair hands the child's (generated) key to the owner's reference
    // property after the statement. Both only into a still-unset ('' or
    // '0') property, so a reference the caller assigned deliberately is
    // never overwritten. The value crosses as text and lands typed:
    // integer key properties take StrToInt64Def, string ones the text
    // as it is
    procedure PropagateChildForeignKeys(AEntity: TObject);
    procedure PropagateOwnerReferences(AEntity: TObject);
    // The identity-map maintenance of one written child: an inserted row
    // is tracked as a stub twin under its new key (the first load refills
    // it, the map owns the twin), a deleted row's lookup entry is evicted
    // - the instance itself stays in the map's storage
    procedure TrackWrittenChild(AEntity: TObject);
    procedure EvictRemovedChild(AEntity: TObject);
    // The write bodies behind both paths: the executors wrap them into
    // the failure protocol, WriteNow calls them directly
    procedure DoInsert(AEntity: TObject; const AIgnorePK: Boolean);
    procedure DoUpdate(AEntity: TObject; const AIgnorePK: Boolean);
    procedure DoDelete(AEntity: TObject; const AIgnoreProps: Boolean);
    // The IdOpfWorkTarget executor bodies of the queued entries: failures
    // recorded, never raised (see the class comment)
    procedure ExecInsert(AEntity: TObject; AFlag: Boolean);
    procedure ExecUpdate(AEntity: TObject; AFlag: Boolean);
    procedure ExecDelete(AEntity: TObject; AFlag: Boolean);
    function InsertExecutor: TdWorkExec;
    function UpdateExecutor: TdWorkExec;
    function DeleteExecutor: TdWorkExec;
    function TakeFailure(out AMsg: string; out AApplied: Boolean): TClass;
    function WrittenSnapshot: string;
    function StatementEpoch: Integer;
    // IInterface of the COM IdOpfWorkTarget, implemented by hand: the
    // unit compiles under {$interfaces corba}, so the compiler brings no
    // automatic stubs, and the base TdObject carries none. No reference
    // counting - the OPF owns the target and frees it; QueryInterface
    // resolves through the class' interface table, so the work queue's
    // FillTarget (a Supports call) finds it
    // the convention of IInterface's methods: stdcall on Windows, cdecl
    // everywhere else - the signatures must match the interface exactly
    {$IFDEF WINDOWS}
    function QueryInterface(constref IID: TGuid; out Obj): LongInt; stdcall;
    function _AddRef: LongInt; stdcall;
    function _Release: LongInt; stdcall;
    {$ELSE}
    function QueryInterface(constref IID: TGuid; out Obj): LongInt; cdecl;
    function _AddRef: LongInt; cdecl;
    function _Release: LongInt; cdecl;
    {$ENDIF}
  public
    // AConnection is the OPF's connection, AUseUtf8 its query's codec
    // setting, AIdentityMap the OPF's identity map (nil outside a
    // session), ARelation the declaration the target serves (its target
    // table is the one the statements write), AFieldQuote the OPF's
    // FieldQuote for the statements - the relation outlives the target
    // and is not owned by it
    constructor Create(AConnection: T1; const AUseUtf8: Boolean;
      AIdentityMap: IdOpfIdentityMap; ARelation: TdRelationInfo;
      const AFieldQuote: string);
    destructor Destroy; override;
    // The immediate write: runs the body directly, the exceptions fly
    // like they do out of Add/Modify; AInsert carries the key decision,
    // AContext is the hand-offs the write propagates (borrowed)
    procedure WriteNow(AEntity: TObject; const AInsert: Boolean;
      AContext: TObject);
    // The immediate delete: runs the body directly, the exceptions fly
    // (the cascade's immediate path)
    procedure DeleteNow(AEntity: TObject);
  end;

  { TdLinkSyncTarget - the deferred executor of the BelongsToMany link
    sync behind TdGRelationalOpf.SaveWithRelations, the Django .set()
    semantics: the link table ends up holding exactly the pairs of the
    relation's current value for this owner - missing pairs are added,
    surplus pairs are removed per pair, existing ones are never touched.
    The sync of one relation of one SaveWithRelations call is one queued
    operation, and it rides the work queue as a DELETE-kind entry: the
    delete phase runs last of a Flush, after the inserts and the dirty
    updates, so the child rows the same call queued carry their generated
    keys when the diff runs. The diff itself is recomputed at execution
    time from the database (one SELECT of the link table's current pairs
    for the owner), not captured at call time, and the sync writes only
    the difference - so the same call re-runs cleanly after a partial
    write or a rollback, it stays idempotent, and a pair the database
    already holds costs no INSERT.
    A relation whose value is not set (nil - never loaded, never
    assigned) syncs nothing: an unloaded relation carries no intent. An
    empty loaded list is an explicit "no links": every pair of the owner
    is removed. The class implements IdOpfWorkTarget like
    TdRelatedWriteTarget: the queue reads its failure protocol, the
    executor records failures instead of raising them, and the immediate
    path (RunSyncNow) lets the exceptions fly. }
  generic TdLinkSyncTarget<T1, T2> = class(TdObject, IdOpfWorkTarget)
  private
    FEntity: TObject;        // the owner entity of the call, not owned
    FRelationName: string;   // the relation of the call
    FConnection: T1;
    FUseUtf8: Boolean;
    FFailureClass: TClass;
    FFailureMsg: string;
    FWriteApplied: Boolean;
    FWritten: string;
    FStatementEpoch: Integer;
    // True when the job clears every pair of the owner instead of diffing
    // (the cascade's shape): the DeleteWithCascade walk runs it for every
    // BelongsToMany relation of every row it deletes - a deleted row's
    // links go with it, the target rows live on
    FClearOnly: Boolean;
    // The declaration of FRelationName on the entity's class metadata;
    // refused by name when the relation is gone (the metadata is final
    // once built, so this refuses only a job that outlived its recipe)
    function Relation: TdRelationInfo;
    // The framed key of AEntity by its metadata primary keys, '' when a
    // key property is missing or carries no value
    function IdentityKeyOf(AEntity: TObject): string;
    // The clear of the cascade shape: one DELETE of every pair of the
    // owner, no diff, no refusal on a missing target - the owner key is
    // all the statement needs
    procedure RunClear;
    // The diff itself: the current pairs of the owner are read fresh from
    // the link table, the surplus ones are deleted per pair, the missing
    // ones inserted per pair - statements over the declaration's own
    // names, all of them vetted plain identifiers at the declaration
    procedure RunDiff;
    // One pair statement over the reused query: an INSERT of the pair or
    // a DELETE of it, the parameters bound by their two d_ names (the
    // declaration vetted the columns distinct)
    procedure RunPair(AQ: T2; ARel: TdRelationInfo; const AInsert: Boolean;
      const AOwnerKey, ATargetKey: string);
    // The IdOpfWorkTarget executor bodies of the queued entry: failures
    // recorded, never raised (see the class comment). The entry's entity
    // is this target itself, the flag is unused
    procedure ExecSync(AEntity: TObject; AFlag: Boolean);
    function InsertExecutor: TdWorkExec;
    function UpdateExecutor: TdWorkExec;
    function DeleteExecutor: TdWorkExec;
    function TakeFailure(out AMsg: string; out AApplied: Boolean): TClass;
    function WrittenSnapshot: string;
    function StatementEpoch: Integer;
    // The cascade's shape: when True the queued entry clears every pair
    // of the owner instead of diffing (see FClearOnly)
    property ClearOnly: Boolean read FClearOnly write FClearOnly;
    // IInterface of the COM IdOpfWorkTarget, by hand like
    // TdRelatedWriteTarget's: no reference counting, QueryInterface
    // through the class' interface table
    // the convention of IInterface's methods: stdcall on Windows, cdecl
    // everywhere else - the signatures must match the interface exactly
    {$IFDEF WINDOWS}
    function QueryInterface(constref IID: TGuid; out Obj): LongInt; stdcall;
    function _AddRef: LongInt; stdcall;
    function _Release: LongInt; stdcall;
    {$ELSE}
    function QueryInterface(constref IID: TGuid; out Obj): LongInt; cdecl;
    function _AddRef: LongInt; cdecl;
    function _Release: LongInt; cdecl;
    {$ENDIF}
  public
    // AConnection is the OPF's connection, AUseUtf8 its query's codec
    // setting, AEntity the owner entity of the call (not owned),
    // ARelationName the relation of the call
    constructor Create(AConnection: T1; const AUseUtf8: Boolean;
      AEntity: TObject; const ARelationName: string);
    // The immediate sync: runs the diff directly, the exceptions fly
    procedure RunSyncNow;
    // The immediate clear: runs the cascade's one DELETE directly, the
    // exceptions fly
    procedure RunClearNow;
  end;

  { TdGRelationalOpf - extended OPF with relation support }
  generic TdGRelationalOpf<T1, T2; T3: TObject> = class(specialize TdGOpf<T1, T2, T3>)
  private type
    // Named aliases of the relation write executors: inline specializations
    // cannot be referenced twice in one scope (the same construct as the
    // TEngine alias of the entity OPF below)
    TRelatedTarget = specialize TdRelatedWriteTarget<T1, T2>;
    TLinkSyncTarget = specialize TdLinkSyncTarget<T1, T2>;
  private
    // The write targets of the SaveWithRelations calls in the deferred
    // mode: owned here, and their queued entries are dropped in the
    // destructor before the targets die (the entries store the targets'
    // method pointers)
    FRelatedTargets: TObjectList;
    function IsRelationalEntity(AEntity: T3): Boolean;
    function GetRelationalEntity(AEntity: T3): IdRelationalEntity;
    // Creates an instance of ATargetClass with its virtual constructor
    // dispatched: TdRelationalEntity.Create must run (it owns the
    // relation storage), and a plain TClass.Create static-binds
    // TObject.Create in FPC, leaving a relational entity without it
    function CreateTarget(ATargetClass: TClass): TObject;
    // The framed identity key of the current row for ATargetClass by the
    // class metadata's primary keys, '' when no identity map is set or a
    // key column is missing from AFields or NULL (the row has no
    // identity)
    function RelatedRowKey(ATargetClass: TClass; AFields: TFields): string;
    // Resolves the current row to the tracked instance of ATargetClass
    // (refilled from the row - row wins state) or creates one and tracks
    // it. With AKeyFramed the caller already resolved the row's identity
    // from the columns that are the row's OWN (LoadWith: the child's,
    // aliased in the joined result) and AKey is it, '' meaning the row
    // has none. Without it the key is resolved from AFields here (the
    // lazy and the batch loaders hand a field set of the child alone).
    // The instance is owned by the identity map when one is set,
    // otherwise the caller keeps ownership
    function RelatedRowInstance(ATargetClass: TClass; AFields: TFields;
      AResolved: TdFieldProps; const AKey: string;
      const AKeyFramed: Boolean = False): TObject;
    // Takes ownership of a write target of the deferred mode (the targets
    // of an immediate call are local to it)
    procedure OwnRelatedTarget(ATarget: TObject);
    // The deferred write target a previous SaveChild call queued for
    // ARelation, or nil: one target per relation declaration (the reuse
    // keeps the entry's executor and failure protocol stable; the key
    // hand-offs live on the entry's write context, so no pair is lost
    // to an executor replacement). The child instance is not a key: it
    // dies with its flush, a new object can take its address, and a
    // target found by the old pointer would write the new save into
    // the old declaration's table
    function RelatedTargetOf(ARelation: TdRelationInfo): TRelatedTarget;
    // The pending-table rule of the whole graph a deferred save is about
    // to queue, checked BEFORE anything of the call is registered: every
    // child the call would save must carry one table - the one its
    // already-pending write serves (an earlier call queued the child),
    // and the one the earlier relations of this very call queue it for.
    // Raising mid-walk instead used to leave the already-registered
    // relations of the same save in the queue: the next Flush wrote half
    // the graph of a call that failed. An immediate session skips the
    // check - nothing queues
    procedure CheckPendingWriteTables(ARelEntity: IdRelationalEntity);
    // The rule for one child of the walk above: the tables of the pairs
    // already pending for it (WriteContextOf) and the table ARelation
    // saves it into must agree, and so must the tables of the relations
    // of this one call that save it. AMap carries the children the call
    // has decided to queue so far - the child as the object, its table
    // as the string
    procedure CheckPendingChildTable(ARelation: TdRelationInfo;
      AChild: TObject; AMap: TStringList);
    // The key-propagation contract of the whole graph a save is about to
    // write, checked BEFORE anything of the call is declared, queued or
    // run: every relation the call actually saves (its value is set - a
    // nil value carries no intent and is never refused) must carry a
    // key-capable property on BOTH ends of its propagation. A
    // HasMany/HasOne declaration's foreign key names the target's
    // property the key is written into and its local key the owner's
    // property the key is read from, a BelongsTo declaration the other
    // way round; a property missing at either end used to be skipped by
    // the propagation (a missing write property by its silent exit, a
    // missing read one by the empty key the read returns), and the row
    // went out without the key - with enforced foreign keys the INSERT
    // failed, without them an orphan row. The check runs on the ACTUAL
    // classes (each list element, the HasOne value, the BelongsTo
    // target), not the declaration's: a subclass child carrying the
    // property the declared class lacks must save, a foreign element
    // lacking it must refuse. The key vocabulary is the one both ends
    // speak - the integer and AnsiString keys, and the nullable wrappers
    // over them; a property of any other kind refuses (the write would
    // leave the row without its key), and a nullable write property
    // whose instance holds no wrapper object refuses with it (the
    // entity owns its wrappers, the lazy getter creates). Both ends must
    // also be reachable: EVERY key property must be readable - the
    // propagation reads a write property before it writes it, to find
    // whether it is unset (PropagateChildForeignKeys and its BelongsTo
    // twin), so a property with no getter and no field fails on that
    // read mid-save whatever it publishes; a plain write property with
    // no setter refuses unless it already holds a key (the propagation
    // fills unset properties only - SetOrdProp/SetStrProp raise
    // EPropertyError on a read-only one, mid-save), a nullable write
    // property needs no setter of its own (the key travels through the
    // wrapper's Value). BelongsToMany
    // joins are not checked: their link sync writes link rows, no
    // property carries a key. AOwner is the entity the call saves - the
    // owner whose reference property the BelongsTo propagation writes
    // into
    procedure CheckPropagationProperties(ARelEntity: IdRelationalEntity;
      AOwner: TObject);
    // Saves one related entity of ARelation: the insert-or-update decision
    // by the child's first metadata key ('' or '0' is a new row, the rule
    // of Save), immediate through a fresh target, deferred through an
    // owned one whose executors the queue entries store. The owner entity
    // travels along: the target's foreign-key propagation needs it
    procedure SaveChild(ARelation: TdRelationInfo; AChild: TObject;
      AOwner: T3);
    // Queues the link sync of a BelongsToMany relation as one delete-kind
    // entry - the delete phase runs after the inserts and the dirty
    // updates of the same Flush, so the diff sees the keys the child
    // writes of the same call have just read back
    procedure QueueLinkSync(ARelation: TdRelationInfo; AOwner: T3);
    // Deletes one related entity of the cascade walk: immediate through a
    // fresh target, deferred through an owned one whose delete executor
    // the queue entry stores (a delete needs no propagation)
    procedure DeleteChild(ARelation: TdRelationInfo; AChild: TObject;
      AOwner: TObject);
    // Clears every link row of AOwner for ARelation (the cascade's
    // BelongsToMany branch): deferred as one ClearOnly delete-kind entry,
    // immediate as one statement
    procedure ClearBelongsToMany(ARelation: TdRelationInfo; AOwner: TObject);
    // The walk of the cascade: for every HasMany/HasOne relation of the
    // entity's class metadata whose target is relational, the rows the
    // database actually holds behind the foreign key are loaded (the
    // loaded relation values are not consulted - the database is the
    // truth a cascade deletes by), recursed into depth-first and deleted
    // post-order, so the deepest rows go first; every BelongsToMany
    // relation clears its link rows (the target rows live on) and every
    // BelongsTo target is left alone. A plain-target relation is left to
    // the database's own ON DELETE rules. AVisited guards the rows
    // already met (className + framed key), so two paths to one row
    // delete it once and a cycle of relations ends
    procedure CascadeInto(AEntity: TObject; AVisited: TStringList);
    // The visited-set entry of AEntity: its class name plus the framed
    // metadata key, '' when the class is not relational or a key property
    // is missing or unset (an unidentified row is left unguarded - it has
    // no key to recurse by, so its own walk is empty and bounded)
    function VisitedKeyOf(AEntity: TObject): string;
  public
    destructor Destroy; override;
    // Loading related data
    procedure LoadRelation(AEntity: T3; const ARelationName: string);
    procedure LoadAllRelations(AEntity: T3);

    // Batch loading of a relation for a whole list of entities: the local
    // keys are gathered first, then loaded with one SELECT ... WHERE
    // <fk> IN (...) per chunk of at most AMaxInParams keys, and the rows are
    // distributed to their owners in memory. Kills the N+1 pattern of a
    // LoadRelation loop over a list.
    //
    // AKeyCaseInsensitive declares the database's key collation semantics:
    // by default keys compare exactly (SQLite TEXT, PostgreSQL, ...); set
    // it for case-insensitive collations (MySQL *_ci, SQLite COLLATE
    // NOCASE) so collation-equivalent keys - including two owners whose
    // keys differ only by case - share the fetched rows like separate
    // LoadRelation calls would.
    procedure LoadRelationForList(AEntities: TEntities; const ARelationName: string;
      const AMaxInParams: Integer = dMaxRelationInParams;
      const AKeyCaseInsensitive: Boolean = False);

    // Eager loading: the parents of AEntities and their HasMany/HasOne/
    // BelongsTo relations arrive in ONE query - every requested relation
    // adds a LEFT JOIN leg to the parent select and its columns come back
    // aliased under the relation name (d_Orders_id, ...), never longer
    // than a server keeps it (dEagerAliasMaxLength in dSqlBuilder).
    // Parents are created here (deduplicated by the primary key, ordered
    // by it) and appended to AEntities like List does; children are split
    // off the wide result and attached to the parent of their row, so no
    // key matching is needed.
    // A HasMany parent keeps an empty list when no child rows exist; a
    // HasOne or BelongsTo without a matching row keeps its value unset,
    // and duplicated target rows load the first one only. Returns True
    // when parents were found, like List. ACondition filters the parent
    // rows (qualify parent columns with the table name when a joined
    // child table carries a same-named column), AParams supplies its
    // parameter values.
    //
    // Only HasMany (rtOneToMany), HasOne (rtOneToOne) and BelongsTo
    // (rtManyToOne) relations are supported: all three join one target
    // table by one key pair (a BelongsTo leg joins ON the target's key
    // column = the owner's reference column, the declaration's own
    // sides). BelongsToMany has no single-join shape - load it with
    // LoadRelationForList. A BelongsTo child loads like a HasOne one:
    // entity-owned, not identity-map tracked, the first matching row
    // wins. The entity class and every requested relation's target must
    // inherit TdRelationalEntity: the relations come from the class
    // metadata, the targets are built through the typed class reference
    // and identified by their configured key columns (plain targets load
    // with LoadRelation/LoadRelationForList). Children load shallow
    // (their own relations stay unloaded); the parents' requested
    // relations are marked loaded, so a later LoadRelation does not
    // re-query. Child order within a relation is unspecified - one ORDER
    // BY cannot sort every relation at once.
    function LoadWith(AEntities: TEntities; const ARelationNames: array of string;
      AParams: TObject = nil; const ACondition: string = ''): Boolean;

    // Getting related data (returns TObject, needs type casting)
    function GetRelatedObject(AEntity: T3; const ARelationName: string): TObject;
    function GetRelatedObjectList(AEntity: T3; const ARelationName: string): TObjectList;

    // Saving with relations: one call writes the entity graph the loaded
    // relation values describe.
    //
    // The write order makes the keys meet. The BelongsTo targets save
    // FIRST - a new one is inserted with its generated key read back, an
    // existing one updated - and the owner's reference property takes the
    // target's key (only when that property is still unset, so a
    // reference the caller assigned deliberately is never overwritten).
    // Then the main entity: an insert for an unset key, an update for any
    // other value, the rule of Save. Then the HasOne targets and the
    // to-many children, whose foreign-key properties take the OWNER's key
    // (again only into an unset one), each saved by its own key decision.
    // Children absent from a loaded list are never deleted - the call
    // saves, it does not reconcile.
    //
    // A BelongsToMany relation saves its target rows the same way and then
    // syncs the link table to exactly the loaded list - the semantics of
    // Django's .set(): the current pairs of the owner are read fresh from
    // the link table, missing pairs are added, surplus pairs are removed
    // per pair, existing ones are never touched. A relation whose value is
    // not set (nil - never loaded, never assigned) syncs nothing: an
    // unloaded relation carries no intent; an empty loaded list is an
    // explicit "no links" and removes every pair of the owner. A target
    // whose key stays unknown after its write (the broker could not report
    // the generated one) refuses the save with EdOpf - a link row must not
    // reference nothing.
    //
    // Related entities are written over class-driven statements (see
    // TdRelatedWriteTarget): the target classes must inherit
    // TdRelationalEntity (the metadata carries their keys), their table is
    // the one the relation declaration names. No session OPF is needed for
    // a target class - the writes need no typed OPF at all.
    //
    // Under a deferred session everything queues: the children through
    // TdRelatedWriteTarget's executors, the link sync as one entry of the
    // delete phase (the diff runs last of a Flush and recomputes itself
    // from the database, so it sees the keys the same Flush's inserts have
    // just read back and re-runs cleanly after a rollback). The queue
    // keeps the entries in the order the keys need - a BelongsTo target's
    // statement runs before its owner's, the children's after it,
    // whatever was queued first - and a child whose values did not change
    // since its registration is written all the same: its executor
    // carries the foreign-key propagation, which the flush cannot see in
    // the values. The write
    // events fire for the main entity only, the children carry the
    // identity-map maintenance with their writes.
    procedure SaveWithRelations(AEntity: T3);

    // Cascade deletion: deletes the entity's row and, over the class'
    // declared relations, everything that hangs off it in the database.
    // The owner must carry a key - the relations are resolved by it, and
    // an unset one refuses with EdOpf naming the entity.
    //
    // The walk reads the database, not the loaded relation values: for
    // every HasMany/HasOne relation of the class metadata, the rows behind
    // the foreign key are loaded (the lazy loader's own SELECT), recursed
    // into depth-first and deleted post-order - the deepest rows go
    // first, the owner's row goes last, through Remove (its deferred
    // behavior and identity-map eviction included). Every BelongsToMany
    // relation of every deleted row clears its link rows (one DELETE of
    // the owner's pairs; the target rows live on, like Django's m2m) and
    // every BelongsTo target is left alone. Rows met over two paths die
    // once; a cycle of relations ends at the visited set. The relations'
    // targets must inherit TdRelationalEntity (the metadata carries their
    // keys); a child whose key components are not all published stops its
    // own walk (nothing to recurse by) but is still deleted. Under a
    // deferred session the loads run at once and the deletes queue -
    // grandchildren, children and owner land in the delete phase in that
    // order, the link clears among them; the write events fire for the
    // deleted rows through their write targets' protocol, no exceptions
    // cross the executor frames.
    procedure DeleteWithCascade(AEntity: T3);
  end;

  { TdGRelationalEntityOpf - simplified version for working with a single entity }
  generic TdGRelationalEntityOpf<T1, T2; T3: TObject> = class(specialize TdGEntityOpf<T1, T2, T3>)
  private type
    // Named alias of the relation engine specialization: inline
    // specializations cannot be referenced twice in one scope
    TEngine = specialize TdGRelationalOpf<T1, T2, T3>;
  private
    // The shared relation engine behind the forwarding methods: created on
    // first use and reused for every call instead of a fresh OPF per call
    FRelEngine: TEngine;
    function RelEngine: TEngine;
    function IsRelationalEntity: Boolean;
    function GetRelationalEntity: IdRelationalEntity;
  public
    destructor Destroy; override;
    procedure LoadRelation(const ARelationName: string);
    procedure LoadRelationForEntity(AEntity: T3; const ARelationName: string);
    procedure LoadAllRelations;
    procedure LoadAllRelationsForEntity(AEntity: T3);
    // Batch loading of a relation for a list of owner entities, see
    // TdGRelationalOpf.LoadRelationForList
    procedure LoadRelationForList(AEntities: TEntities;
      const ARelationName: string);
    // Eager load of a list of entities with their HasMany/HasOne relations
    // in one query, see TdGRelationalOpf.LoadWith
    function LoadWith(AEntities: TEntities; const ARelationNames: array of string;
      AParams: TObject = nil; const ACondition: string = ''): Boolean;
    function GetRelatedObject(const ARelationName: string): TObject;
    function GetRelatedObject(aEntity: T3; const ARelationName: string): TObject;
    function GetRelatedObjectForEntity(AEntity: T3; const ARelationName: string): TObject;
    function GetRelatedObjectList(const ARelationName: string): TObjectList;
    function GetRelatedObjectList(aEntity: T3; const ARelationName: string): TObjectList;
    function GetRelatedObjectListForEntity(AEntity: T3; const ARelationName: string): TObjectList;
    procedure SaveWithRelations;
    // Cascade deletion over the entity, see TdGRelationalOpf.DeleteWithCascade
    procedure DeleteWithCascade;
  end;

  { Typed helper classes for safe type casting }
  { TdGRelatedObjectHelper }
  generic TdGRelatedObjectHelper<T: class> = class(TdObject)
  public type
    // Named alias of the typed list specialization: inline specializations
    // cannot be referenced twice in one scope
    TTypedList = specialize TFPGObjectList<T>;
  public
    class function SafeCast(AObject: TObject): T;
    // Typed view of a relation list: returns a non-owning TTypedList
    // holding the entries that actually are T (others are skipped), an
    // empty list for nil. The result list is the caller's to free; the
    // items remain owned by their entity cache.
    class function SafeCastList(AList: TObjectList): TTypedList;
  end;

implementation

uses
  TypInfo, Variants, dOpfTableRegistry
  ;

var
  // Serialises metadata lookups and builds; the registry instance is
  // created under it as well.
  MetadataLock: TRTLCriticalSection;

threadvar
  // Stack of the metadata builds in progress on the calling thread, the
  // innermost on top: HasMany & co. called from ConfigureRelations
  // resolve to the list being filled, and a class found on the stack is
  // never built again (see TdMetadataRegistry.MetadataFor). Thread-local,
  // so a build never shows up in another thread's GetRelations (which
  // finds the finished metadata under the lock). It holds class
  // references only and grows with the chain of nested builds - a recipe
  // may resolve the metadata of other classes, whose recipes may resolve
  // more - so its depth is bounded by the number of distinct entity
  // classes only: a class on the stack is never built again. The list is
  // an object created by the outermost build of the thread and freed when
  // that build ends, not a managed threadvar such as a dynamic array:
  // FPC does not finalize managed threadvars when a thread ends, so every
  // thread would leak its stack.
  GBuildStack: TList;
  // Nesting depth of MetadataLock on the calling thread: > 0 while held
  GLockDepth: Integer;

type
  { TdRetainedValue - one entry of the relation-value registry: the
    retained object and the number of relation-value slots holding it.
    The reference is weak: the slots hold the object too. Elements is
    the takeover of a to-many list that owned its children (see
    dRetainRelationValue): the element entries the registry retained
    then, in list order - references only, the elements' own entries
    keep them alive }
  TdRetainedValue = class(TObject)
    Value: TObject;
    Count: Integer;
    Elements: TList; // of TdRetainedValue, references only
  end;

  { TdRetainedTable - the registry itself: an open-addressing hash of
    the entries over the retained pointer, linear probing, power-of-two
    bucket count, backward-shift deletions (no tombstones, every probe
    still terminates at a nil bucket). The linear scan the first draft
    ran over a TObjectList made every retain and release O(registry):
    every relation value of every entity passes through the registry,
    so a session loading thousands of related entities paid a quadratic
    walk on the load and again on the free - all under one global lock.
    Find and release are O(1) here, a grow is O(entries) and amortizes
    over the inserts that asked for it. The table owns its entries; the
    values themselves die in the release path, never here }
  TdRetainedTable = class(TObject)
  private
    FBuckets: array of TdRetainedValue; // nil = empty, length = 2^FBucketBits
    FBucketBits: Integer;
    FCount: Integer;
    // The bucket an object's probe starts at
    function StartBucket(AValue: TObject): Integer;
    // The slot of AValue's entry, -1 without one
    function FindSlot(AValue: TObject): Integer;
    // Whether X lies cyclically in (A, B] over the bucket count - the
    // backward shift's test for an entry that stays findable behind the
    // gap a removal opened
    function InProbeRun(X, A, B: Integer): Boolean;
    procedure Grow;
  public
    constructor Create;
    destructor Destroy; override; // the leftover entries, not the values
    function Find(AValue: TObject): TdRetainedValue;
    procedure Add(AEntry: TdRetainedValue);
    // Takes the entry out of the buckets; the caller frees it
    procedure Remove(AEntry: TdRetainedValue);
  end;

var
  // Serialises the registry. A TRTLCriticalSection is re-entrant on its
  // owning thread on both platforms the library builds for - a
  // CRITICAL_SECTION on Windows, a PTHREAD_MUTEX_RECURSIVE mutex in
  // InitCriticalSection on the unixes - and the release IS nested: the
  // last slot's free runs a relational entity's destructor, which
  // releases its own values on the way down. The explicit depth counter
  // the first draft guarded the entry with sat in a plain var where the
  // metadata build stack's twin sits in a threadvar: a second thread
  // reading depth > 0 skipped the EnterCriticalSection and worked the
  // registry concurrently with the holder - a corrupted table, a
  // desynced count, an unbalanced leave
  RetainedValuesLock: TRTLCriticalSection;
  // The registry itself, created on the first retain under the lock
  GRetainedValues: TdRetainedTable;

procedure LockRetainedValues;
begin
  EnterCriticalSection(RetainedValuesLock);
end;

procedure UnlockRetainedValues;
begin
  LeaveCriticalSection(RetainedValuesLock);
end;

// Retains AValue as a relation value; the lock is held by the caller,
// so the element takeover below needs no second entry. Returns the
// entry the object lives behind: it dies exactly once, at the last
// release, instead of at the first entity to die (which used to leave
// the other holders - and a deferred flush still to write it - on
// freed memory). One object may sit in many slots - two entities
// sharing one BelongsTo target, one entity carrying it under two names
function RetainValueUnlocked(AValue: TObject): TdRetainedValue;
var
  I: Integer;
begin
  if GRetainedValues = nil then
    GRetainedValues := TdRetainedTable.Create;
  Result := GRetainedValues.Find(AValue);
  if Result <> nil then
  begin
    Inc(Result.Count);
    Exit;
  end;
  Result := TdRetainedValue.Create;
  Result.Value := AValue;
  Result.Count := 1;
  GRetainedValues.Add(Result);
  // A to-many list that owns its children hands the ownership over: the
  // registry retains every element and remembers the entries on the
  // list's own entry, so the elements die at THEIR last holder too -
  // one instance in two holders' lists (two persons whose Tags hold one
  // Tag) used to die at each list, once per holder. A session's list
  // keeps its OwnsObjects=False (the identity map owns the children)
  // and is left alone. The takeover happens once, at the entry's
  // creation: a repeated retain of the same list only counts its slot
  // up, or the elements' counts would grow with no releases to answer
  // them. From then on the list owns nothing: an object added to it
  // later is the adder's to free, an object removed from it stays alive
  // until this entry dies - the snapshot below releases what the list
  // held at the takeover, removed or not
  if (AValue is TObjectList) and TObjectList(AValue).OwnsObjects then
  begin
    TObjectList(AValue).OwnsObjects := False;
    Result.Elements := TList.Create;
    for I := 0 to Pred(TObjectList(AValue).Count) do
      if TObjectList(AValue)[I] <> nil then
        Result.Elements.Add(RetainValueUnlocked(TObjectList(AValue)[I]));
  end;
end;

procedure dRetainRelationValue(AValue: TObject);
begin
  if AValue = nil then
    Exit;
  LockRetainedValues;
  try
    RetainValueUnlocked(AValue);
  finally
    UnlockRetainedValues;
  end;
end;

// Releases one relation-value slot of AValue; the lock is held by the
// caller. The object is freed when the last slot holding it releases,
// and stays alive (with its registry entry) for every holder that
// remains
procedure ReleaseValueUnlocked(AValue: TObject);
var
  Retained: TdRetainedValue;
  I: Integer;
  Value: TObject;
begin
  if GRetainedValues = nil then
    Exit;
  Retained := GRetainedValues.Find(AValue);
  if Retained = nil then
    Exit;
  Dec(Retained.Count);
  if Retained.Count > 0 then
    Exit;
  Value := Retained.Value;
  // the takeover's elements release first: each dies at its own last
  // holder (the entry may live on for another list), and the list frees
  // without them - the takeover cleared its OwnsObjects. The snapshot
  // releases what the list held at the takeover, so an element removed
  // from the list after it stays alive until here, not forever
  if Retained.Elements <> nil then
  begin
    for I := 0 to Pred(Retained.Elements.Count) do
      ReleaseValueUnlocked(TdRetainedValue(Retained.Elements[I]).Value);
    FreeAndNil(Retained.Elements);
  end;
  // the entry leaves the table before the value dies: its destructor
  // may release further values, and the entry it just closed must not
  // be found again
  GRetainedValues.Remove(Retained);
  Retained.Free;
  // re-entrant: a freed relational entity releases its own values on
  // the way down
  Value.Free;
end;

procedure dReleaseRelationValue(AValue: TObject);
begin
  if AValue = nil then
    Exit;
  LockRetainedValues;
  try
    ReleaseValueUnlocked(AValue);
  finally
    UnlockRetainedValues;
  end;
end;

{ TdRetainedTable }

constructor TdRetainedTable.Create;
begin
  inherited Create;
  // 64 buckets to start: a registry a handful of entities fits, and the
  // grows double it - the shr below must stay inside the word, so the
  // count never starts at zero
  FBucketBits := 6;
  SetLength(FBuckets, 1 shl FBucketBits);
end;

destructor TdRetainedTable.Destroy;
var
  I: Integer;
begin
  // the values are somebody else's: only the entries die here
  for I := 0 to Pred(Length(FBuckets)) do
    if FBuckets[I] <> nil then
      FBuckets[I].Free;
  inherited Destroy;
end;

function TdRetainedTable.StartBucket(AValue: TObject): Integer;
var
  H: PtrUInt;
begin
  // the multiplicative hash of the pointer: the allocator's alignment
  // zeroes the low bits, the golden-ratio multiply spreads the rest,
  // the top bits pick the bucket
  H := (PtrUInt(AValue) shr 3) * PtrUInt(2654435761);
  Result := Integer(H shr (SizeOf(PtrUInt) * 8 - FBucketBits));
end;

function TdRetainedTable.InProbeRun(X, A, B: Integer): Boolean;
var
  N, DX, DB: Integer;
begin
  N := Length(FBuckets);
  DX := (X - A + N) mod N;
  DB := (B - A + N) mod N;
  Result := (DX > 0) and (DX <= DB);
end;

function TdRetainedTable.FindSlot(AValue: TObject): Integer;
var
  I: Integer;
begin
  Result := -1;
  if FCount = 0 then
    Exit;
  I := StartBucket(AValue);
  // the probe ends at the first nil bucket: the load factor keeps one
  // behind every run (Add grows at three quarters)
  while FBuckets[I] <> nil do
  begin
    if FBuckets[I].Value = AValue then
      Exit(I);
    I := (I + 1) and (Length(FBuckets) - 1);
  end;
end;

procedure TdRetainedTable.Grow;
var
  NewBuckets: array of TdRetainedValue;
  I, Slot: Integer;
begin
  Inc(FBucketBits);
  // the fresh layout fills first, from the old field, and swaps in
  // last: a dynamic array is not copy-on-write, so an Old-local kept
  // across a SetLength of the field would see the same buffer - the
  // rehash would read its own half-migrated state and insert entries
  // twice, filling the table behind FCount's back until a probe never
  // finds a nil bucket
  SetLength(NewBuckets, 1 shl FBucketBits);
  for I := 0 to Pred(Length(FBuckets)) do
    if FBuckets[I] <> nil then
    begin
      Slot := StartBucket(FBuckets[I].Value);
      while NewBuckets[Slot] <> nil do
        Slot := (Slot + 1) and (Length(NewBuckets) - 1);
      NewBuckets[Slot] := FBuckets[I];
    end;
  FBuckets := NewBuckets; // the old buffer goes with the assignment
end;

function TdRetainedTable.Find(AValue: TObject): TdRetainedValue;
var
  Slot: Integer;
begin
  Result := nil;
  Slot := FindSlot(AValue);
  if Slot >= 0 then
    Result := FBuckets[Slot];
end;

procedure TdRetainedTable.Add(AEntry: TdRetainedValue);
var
  Slot: Integer;
begin
  if (FCount + 1) * 4 > Length(FBuckets) * 3 then
    Grow;
  Slot := StartBucket(AEntry.Value);
  while FBuckets[Slot] <> nil do
    Slot := (Slot + 1) and (Length(FBuckets) - 1);
  FBuckets[Slot] := AEntry;
  Inc(FCount);
end;

procedure TdRetainedTable.Remove(AEntry: TdRetainedValue);
var
  I, J: Integer;
begin
  I := FindSlot(AEntry.Value);
  if I < 0 then
    Exit;
  Dec(FCount);
  // the backward shift: every entry the removed one's slot shields -
  // its probe would stop at the new nil bucket and lose its entry -
  // slides into the gap; an entry whose home lies in (I, J] probes past
  // the gap behind I and stays where it is
  J := I;
  while True do
  begin
    J := (J + 1) and (Length(FBuckets) - 1);
    if FBuckets[J] = nil then
      Break;
    if not InProbeRun(StartBucket(FBuckets[J].Value), I, J) then
    begin
      FBuckets[I] := FBuckets[J];
      I := J;
    end;
  end;
  FBuckets[I] := nil;
end;

{ TdRelationInfo }

// The rule of the relation identifiers: the one plain-identifier rule
// of the library (dIsPlainIdentifier) - a letter or an underscore first,
// then letters, digits and underscores. The names reach the relation SQL
// unquoted, so anything else - an empty name included - would end the
// name and start something else; this layer raises its EdOpf over the
// shared rule
procedure CheckLinkIdentifier(const AName, AWhat: string);
begin
  if Trim(AName) = '' then
    raise EdOpf.Create(AWhat + ' must not be empty.');
  if not dUtils.dIsPlainIdentifier(AName) then
    raise EdOpf.CreateFmt('%s "%s" is not a plain identifier: letters, ' +
      'digits and underscores only, no digit first.', [AWhat, AName]);
end;

constructor TdRelationInfo.Create(const APropertyName: string; ATargetClass: TClass; const ATargetTableName: string;
  ARelationType: TdRelationType; const AForeignKey: string; const ALocalKey: string; const AMappingTable: string;
  const ALocalColumn: string);
begin
  // the declaration is vetted before anything is stored: the relation
  // SQL is built from these names on every load, and a bad name must be
  // refused where the relation is declared, not at the first load.
  // Every relation type vets what its own loads interpolate unquoted:
  // the foreign key and the local key on all of them, the whole
  // link-table set on a many-to-many; a declared target table name
  // travels the FROM the same way (an empty one resolves through the
  // table registry, as it always has)
  if ARelationType = rtManyToMany then
  begin
    CheckLinkIdentifier(AMappingTable, 'Mapping table');
    CheckLinkIdentifier(AForeignKey, 'Foreign key');
    CheckLinkIdentifier(ALocalColumn, 'Local column');
    CheckLinkIdentifier(ATargetTableName, 'Target table name');
    CheckLinkIdentifier(ALocalKey, 'Local key');
    // the link table carries the owner key and the target key as its
    // two columns and its primary key pair: the same name twice would
    // render one column twice, PRIMARY KEY (x, x) - the declaration is
    // a bug, refused here
    if SameText(ALocalColumn, AForeignKey) then
      raise EdOpf.CreateFmt(
        'Local column "%s" and foreign key "%s" must differ: the link ' +
        'table carries the owner key and the target key as two distinct ' +
        'columns.', [ALocalColumn, AForeignKey]);
  end
  else
  begin
    CheckLinkIdentifier(AForeignKey, 'Foreign key');
    CheckLinkIdentifier(ALocalKey, 'Local key');
    if Trim(ATargetTableName) <> '' then
      CheckLinkIdentifier(ATargetTableName, 'Target table name');
  end;
  inherited Create;
  FPropertyName := APropertyName;
  FTargetClass := ATargetClass;
  FTargetTableName := ATargetTableName;
  FRelationType := ARelationType;
  FForeignKey := AForeignKey;
  FLocalKey := ALocalKey;
  FMappingTable := AMappingTable;
  FLocalColumn := ALocalColumn;
  FLoadStrategy := lsLazy; // Lazy loading by default
end;

function TdRelationInfo.IsSameDeclaration(AOther: TdRelationInfo): Boolean;
begin
  Result := (AOther <> nil) and (FRelationType = AOther.FRelationType) and
    (FTargetClass = AOther.FTargetClass) and SameText(FTargetTableName, AOther.FTargetTableName) and
    SameText(FForeignKey, AOther.FForeignKey) and SameText(FLocalKey, AOther.FLocalKey) and
    SameText(FMappingTable, AOther.FMappingTable) and SameText(FLocalColumn, AOther.FLocalColumn);
end;

function TdRelationInfo.TargetTable: string;
begin
  Result := FTargetTableName;
  if Result.IsEmpty then
    Result := GetTableNameForClass(FTargetClass);
end;

{ TdRelationList }

function TdRelationList.FindByProperty(const APropertyName: string): TdRelationInfo;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Count - 1 do
    if SameText(Items[I].PropertyName, APropertyName) then
    begin
      Result := Items[I];
      Exit;
    end;
end;

{ TdRelationalEntity }

constructor TdRelationalEntity.Create;
begin
  inherited Create;
  FRelationValues := TStringList.Create;
  // The list does NOT own its objects: every stored value is retained
  // in the shared registry (dRetainRelationValue below), and releasing
  // it there frees it at the LAST holder - an object several slots
  // share (two entities over one BelongsTo target, one entity carrying
  // it under two names) used to die at the first entity to destroy,
  // leaving the other holders - and a deferred flush still to write it
  // - on freed memory
  FRelationValues.OwnsObjects := False;
  // Loaded flags are per-instance state (case-insensitive: relation names
  // match SameText, like TdRelationList.FindByProperty); the relation map
  // itself is NOT built here - it is shared per class in TdMetadataRegistry
  // and built once by TdMetadataRegistry.MetadataFor, lazily on the first
  // GetRelations call.
  FLoadedRelations := TStringList.Create;
  FLoadedRelations.CaseSensitive := False;
  FLoadedRelations.Sorted := True;
  FLoadedRelations.Duplicates := dupIgnore;
end;

destructor TdRelationalEntity.Destroy;
var
  I: Integer;
begin
  FLoadedRelations.Free;
  // releasing, not freeing: an object several relation-value slots hold
  // dies at its last holder, not at the first entity to destroy
  if FRelationValues <> nil then
    for I := 0 to Pred(FRelationValues.Count) do
    begin
      dReleaseRelationValue(FRelationValues.Objects[I]);
      FRelationValues.Objects[I] := nil;
    end;
  FRelationValues.Free;
  inherited Destroy;
end;

function TdRelationalEntity.GetRelations: TdRelationList;
var
  Building: TdRelationList;
begin
  // Inside a metadata build for this class the registry hands out the
  // relation list being filled, so HasMany & co. called from
  // ConfigureRelations land in it instead of recursing into the registry.
  Building := TdMetadataRegistry.BuildingListFor(ClassType);
  if Building <> nil then
    Result := Building
  else
    Result := TdMetadataRegistry.MetadataFor(ClassType).Relations;
end;

function TdRelationalEntity.IsRelationLoaded(const APropertyName: string): Boolean;
begin
  Result := FLoadedRelations.IndexOf(APropertyName) >= 0;
end;

procedure TdRelationalEntity.MarkRelationLoaded(const APropertyName: string);
begin
  // Sorted + dupIgnore make the add itself idempotent
  FLoadedRelations.Add(APropertyName);
end;

procedure TdRelationalEntity.UnloadRelation(const APropertyName: string);
var
  Index: Integer;
  Value: TObject;
begin
  Index := FLoadedRelations.IndexOf(APropertyName);
  if Index >= 0 then
    FLoadedRelations.Delete(Index);
  // the registry releases the cached value (a related entity or the
  // to-many list): it dies here unless another slot still holds it
  Index := FRelationValues.IndexOf(APropertyName);
  if Index >= 0 then
  begin
    Value := FRelationValues.Objects[Index];
    FRelationValues.Objects[Index] := nil;
    FRelationValues.Delete(Index);
    dReleaseRelationValue(Value);
  end;
end;

procedure TdRelationalEntity.RegisterRelation(AInfo: TdRelationInfo);
var
  Relations: TdRelationList;
  Existing: TdRelationInfo;
  Same: Boolean;
  Name: string;
begin
  Relations := GetRelations;
  // Inside the build the list is still private to the recipe: a new name
  // is declared, and the latest declaration of a name replaces the
  // earlier one
  if TdMetadataRegistry.BuildingListFor(ClassType) <> nil then
  begin
    Existing := Relations.FindByProperty(AInfo.PropertyName);
    if Existing = nil then
      Relations.Add(AInfo)
    else
      Relations[Relations.IndexOf(Existing)] := AInfo; // frees the replaced one
    Exit;
  end;

  // The published map is read without a lock by loaders - enumerating it,
  // or keeping the TdRelationInfo they found - so it is never changed
  // after the build. A declaration repeated afterwards (an entity
  // declaring its relations in its constructor does so on every instance)
  // is a no-op when it matches the published one; anything else is
  // refused, be it a new name or a different relation under a known one
  Existing := Relations.FindByProperty(AInfo.PropertyName);
  Same := (Existing <> nil) and Existing.IsSameDeclaration(AInfo);
  Name := AInfo.PropertyName;
  AInfo.Free;
  if Existing = nil then
    raise EdOpf.CreateFmt(
      'Relation "%s" is not declared by ConfigureRelations of class "%s": relations are class metadata and cannot be added afterwards.',
      [Name, ClassType.ClassName]);
  if not Same then
    raise EdOpf.CreateFmt(
      'Relation "%s" of class "%s" is already declared: relation metadata is built once per class, a different relation cannot be registered afterwards.',
      [Name, ClassType.ClassName]);
end;

procedure TdRelationalEntity.SetRelationValue(const APropertyName: string; AValue: TObject);
var
  Index: Integer;
begin
  Index := FRelationValues.IndexOf(APropertyName);
  if Index >= 0 then
  begin
    // retained before the old slot releases: re-setting the very same
    // object must not free it between the two calls
    dRetainRelationValue(AValue);
    dReleaseRelationValue(FRelationValues.Objects[Index]);
    FRelationValues.Objects[Index] := AValue
  end
  else
  begin
    dRetainRelationValue(AValue);
    FRelationValues.AddObject(APropertyName, AValue);
  end;
end;

function TdRelationalEntity.GetRelationValue(const APropertyName: string): TObject;
var
  Index: Integer;
begin
  Index := FRelationValues.IndexOf(APropertyName);
  if Index >= 0 then
    Result := FRelationValues.Objects[Index]
  else
    Result := nil;
end;

procedure TdRelationalEntity.HasOne(const APropertyName: string; ATargetClass: TClass; const ATargetTableName: string;
  const AForeignKey: string; const ALocalKey: string);
begin
  RegisterRelation(TdRelationInfo.Create(APropertyName, ATargetClass, ATargetTableName, rtOneToOne, AForeignKey,
    ALocalKey));
end;

procedure TdRelationalEntity.HasMany(const APropertyName: string; ATargetClass: TClass; const ATargetTableName: string;
  const AForeignKey: string; const ALocalKey: string);
begin
  RegisterRelation(TdRelationInfo.Create(APropertyName, ATargetClass, ATargetTableName, rtOneToMany, AForeignKey,
    ALocalKey));
end;

procedure TdRelationalEntity.BelongsTo(const APropertyName: string; ATargetClass: TClass;
  const ATargetTableName: string; const AForeignKey: string; const ALocalKey: string);
begin
  RegisterRelation(TdRelationInfo.Create(APropertyName, ATargetClass, ATargetTableName, rtManyToOne, AForeignKey,
    ALocalKey));
end;

procedure TdRelationalEntity.BelongsToMany(const APropertyName: string; ATargetClass: TClass;
  const ATargetTableName: string; const AMappingTable, AForeignKey, ALocalColumn, ALocalKey: string);
begin
  RegisterRelation(TdRelationInfo.Create(APropertyName, ATargetClass, ATargetTableName, rtManyToMany,
    AForeignKey, ALocalKey, AMappingTable, ALocalColumn));
end;

{ TdClassMetadata }

constructor TdClassMetadata.Create(AEntityClass: TClass);
begin
  inherited Create;
  FEntityClass := AEntityClass;
  FTableName := GetTableNameForClass(AEntityClass);
  FPrimaryKeys := TStringList.Create;
  FPrimaryKeys.Add(dDefaultPrimaryKeyName);
  FRelations := TdRelationList.Create;
end;

destructor TdClassMetadata.Destroy;
begin
  FRelations.Free;
  FPrimaryKeys.Free;
  inherited Destroy;
end;

{ TdClassMetadataList }

function TdClassMetadataList.FindByClass(AClass: TClass): TdClassMetadata;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Count - 1 do
    if Items[I].EntityClass = AClass then
      Exit(Items[I]);
end;

{ TdMetadataRegistry }

constructor TdMetadataRegistry.Create;
begin
  inherited Create;
  // Owns the metadata objects: the list frees its items
  FMetadata := TdClassMetadataList.Create;
end;

class procedure TdMetadataRegistry.Lock;
begin
  if GLockDepth = 0 then
    EnterCriticalSection(MetadataLock);
  Inc(GLockDepth);
end;

class procedure TdMetadataRegistry.Unlock;
begin
  Dec(GLockDepth);
  if GLockDepth = 0 then
    LeaveCriticalSection(MetadataLock);
end;

destructor TdMetadataRegistry.Destroy;
begin
  FMetadata.Free;
  inherited Destroy;
end;

class function TdMetadataRegistry.Instance: TdMetadataRegistry;
begin
  Lock;
  try
    if not Assigned(FInstance) then
      FInstance := TdMetadataRegistry.Create;
    Result := FInstance;
  finally
    Unlock;
  end;
end;

class function TdMetadataRegistry.MetadataFor(AClass: TClass): TdClassMetadata;
var
  Meta: TdClassMetadata;
  Entity: TdRelationalEntity;
begin
  if AClass = nil then
    raise EdOpf.Create('Metadata entity class must not be nil.');
  if not AClass.InheritsFrom(TdRelationalEntity) then
    raise EdOpf.CreateFmt(
      'Class "%s" does not support relations: relational entities must inherit TdRelationalEntity.',
      [AClass.ClassName]);

  // A class on this thread's build stack is never built again: its recipe
  // resolved the metadata of a class whose recipe resolved its own (or
  // its own directly). Building it again would recurse that way until the
  // stack overflows, so the cycle is reported instead.
  if FindInProgress(AClass) <> nil then
    raise EdOpf.CreateFmt(
      'Circular relation metadata: the metadata of class "%s" is resolved while it is still being built (ConfigureRelations recipes must not depend on each other in a cycle).',
      [AClass.ClassName]);

  // The lock covers the lookup and the whole build, so two threads hitting
  // an unregistered class at once get one build and the same metadata
  Lock;
  try
    Result := Instance.FMetadata.FindByClass(AClass);
    if Result <> nil then
      Exit;

    Meta := TdClassMetadata.Create(AClass);
    // One temporary instance carries the ConfigureRelations recipe of the
    // class: it runs exactly once per class, its HasMany & co. calls resolve
    // to the list under construction (see BuildingListFor), and the result
    // becomes the shared metadata of every instance of the class.
    if GBuildStack = nil then
      GBuildStack := TList.Create;
    GBuildStack.Add(Pointer(Meta));
    try
      try
        Entity := TdRelationalEntityClass(AClass).Create;
        try
          Entity.ConfigureRelations(Meta.Relations);
        finally
          Entity.Free;
        end;
        Instance.FMetadata.Add(Meta); // the list owns it from here on
      except
        // a failed recipe leaves no half-built metadata behind
        Meta.Free;
        raise;
      end;
    finally
      GBuildStack.Delete(GBuildStack.Count - 1);
      if GBuildStack.Count = 0 then
        FreeAndNil(GBuildStack); // nothing outlives the outermost build
    end;
    Result := Meta;
  finally
    Unlock;
  end;
end;

class function TdMetadataRegistry.FindInProgress(AClass: TClass): TdClassMetadata;
var
  I: Integer;
begin
  Result := nil;
  if GBuildStack = nil then
    Exit; // no build in progress on the calling thread
  for I := 0 to GBuildStack.Count - 1 do
    if TdClassMetadata(GBuildStack[I]).EntityClass = AClass then
      Exit(TdClassMetadata(GBuildStack[I]));
end;

class function TdMetadataRegistry.RelationsOf(AClass: TClass): TdRelationList;
begin
  Result := MetadataFor(AClass).Relations;
end;

class function TdMetadataRegistry.BuildingListFor(AClass: TClass): TdRelationList;
var
  InProgress: TdClassMetadata;
begin
  InProgress := FindInProgress(AClass);
  if InProgress <> nil then
    Result := InProgress.Relations
  else
    Result := nil;
end;

class procedure TdMetadataRegistry.ClearRegistry;
begin
  Lock;
  try
    Instance.FMetadata.Clear; // frees the metadata objects
  finally
    Unlock;
  end;
end;

{ TdMetadataRegistry - the DDL resolvers }

class function TdMetadataRegistry.EntityForeignKeys(
  AClass: TClass): TdForeignKeyDefs;
var
  Relations: TdRelationList;
  RelInfo: TdRelationInfo;
  Target: string;
  I, N: Integer;
begin
  Result := nil;
  Relations := RelationsOf(AClass);
  N := 0;
  for I := 0 to Pred(Relations.Count) do
  begin
    RelInfo := Relations[I];
    // only the BelongsTo declarations put a foreign key into THIS
    // class' table: HasMany/HasOne address the target table through the
    // target's own BelongsTo
    if RelInfo.RelationType <> rtManyToOne then
      Continue;
    Target := RelInfo.TargetTableName;
    if Target = '' then
      Target := GetTableNameForClass(RelInfo.TargetClass);
    if Target = '' then
      raise EdOpf.CreateFmt(
        'Foreign key of relation "%s" of class "%s" has no target table: ' +
        'the target carries no declared table name and nothing is ' +
        'registered for its class.',
        [RelInfo.PropertyName, AClass.ClassName]);
    SetLength(Result, N + 1);
    // the reference property of THIS entity is the column, the foreign
    // key names the target column the load matches - the names render
    // lower case, like the columns of the CREATE TABLE do
    Result[N].Columns := LowerCase(RelInfo.LocalKey);
    Result[N].RefTable := Target;
    Result[N].RefColumns := LowerCase(RelInfo.ForeignKey);
    // no action clauses: NO ACTION is the SQL default, a parent with
    // children fails loudly instead of cascading or nulling silently
    Result[N].OnDelete := fkNoAction;
    Result[N].OnUpdate := fkNoAction;
    Inc(N);
  end;
end;

class function TdMetadataRegistry.LinkTableDef(AOwnerClass: TClass;
  const ARelationProperty: string;
  const AOwnerTableName: string): TdTableDef;
var
  RelInfo: TdRelationInfo;
  LocalProp, TargetProp: PPropInfo;
  Kind: TdColumnKind;
  OwnerTable: string;
begin
  RelInfo := RelationsOf(AOwnerClass).FindByProperty(ARelationProperty);
  if (RelInfo = nil) or (RelInfo.RelationType <> rtManyToMany) then
    raise EdOpf.CreateFmt(
      'Relation "%s" of class "%s" is not a BelongsToMany relation: ' +
      'no mapping table to define.',
      [ARelationProperty, AOwnerClass.ClassName]);

  // the column types come from the key properties of each side (the
  // nullable wrappers resolve through their declared Value type): a
  // non-integer key carries as what it is (TEXT), an unmapped one is
  // refused by name - the mapping cannot carry it into a column
  LocalProp := GetPropInfo(AOwnerClass, RelInfo.LocalKey);
  if LocalProp = nil then
    raise EdOpf.CreateFmt(
      'Local key property "%s" of class "%s" has no published property.',
      [RelInfo.LocalKey, AOwnerClass.ClassName]);
  Kind := dColumnKindOf(LocalProp);
  if Kind = ckNone then
    raise EdOpf.CreateFmt(
      'Property "%s" has no column type mapping.', [RelInfo.LocalKey]);

  // the target side joins on its id, the loader's rule - the property
  // must exist to type the column from
  TargetProp := GetPropInfo(RelInfo.TargetClass, dDefaultPrimaryKeyName);
  if TargetProp = nil then
    raise EdOpf.CreateFmt(
      'Target class "%s" of relation "%s" publishes no "%s" property.',
      [RelInfo.TargetClass.ClassName, RelInfo.PropertyName,
       dDefaultPrimaryKeyName]);
  Kind := dColumnKindOf(TargetProp);
  if Kind = ckNone then
    raise EdOpf.CreateFmt(
      'Property "%s" of class "%s" has no column type mapping.',
      [dDefaultPrimaryKeyName, RelInfo.TargetClass.ClassName]);

  // the mapping table name is a plain identifier already - the
  // declaration vetting refused anything else
  Result.Name := RelInfo.MappingTable;
  SetLength(Result.Columns, 2);
  // the local column carries the owner key
  Result.Columns[0].Name := LowerCase(RelInfo.LocalColumn);
  Result.Columns[0].Kind := dColumnKindOf(LocalProp);
  Result.Columns[0].NotNull := True;
  Result.Columns[0].PkInline := False;
  // the target column is the one the loader joins on (t.id)
  Result.Columns[1].Name := LowerCase(RelInfo.ForeignKey);
  Result.Columns[1].Kind := dColumnKindOf(TargetProp);
  Result.Columns[1].NotNull := True;
  Result.Columns[1].PkInline := False;
  // the link row is identified by the pair, not by its own key
  Result.PrimaryKeys := LowerCase(RelInfo.LocalColumn) + ',' +
    LowerCase(RelInfo.ForeignKey);
  // both foreign keys ON DELETE CASCADE: a link row has no life of its
  // own - it dies with either side; ON UPDATE carries no clause
  SetLength(Result.ForeignKeys, 2);
  Result.ForeignKeys[0].Columns := LowerCase(RelInfo.LocalColumn);
  // the owner table's name: the caller's explicit word - the name the
  // entity's own CREATE TABLE carries - wins, the registry resolves an
  // empty one like every relation load does
  if Trim(AOwnerTableName) <> '' then
    OwnerTable := AOwnerTableName
  else
    OwnerTable := GetTableNameForClass(AOwnerClass);
  Result.ForeignKeys[0].RefTable := OwnerTable;
  Result.ForeignKeys[0].RefColumns := LowerCase(RelInfo.LocalKey);
  Result.ForeignKeys[0].OnDelete := fkCascade;
  Result.ForeignKeys[0].OnUpdate := fkNoAction;
  Result.ForeignKeys[1].Columns := LowerCase(RelInfo.ForeignKey);
  Result.ForeignKeys[1].RefTable := RelInfo.TargetTableName;
  Result.ForeignKeys[1].RefColumns := dDefaultPrimaryKeyName;
  Result.ForeignKeys[1].OnDelete := fkCascade;
  Result.ForeignKeys[1].OnUpdate := fkNoAction;
end;

{ TdGRelationalOpf }

{ TdRelatedWriteTarget }

constructor TdKeyPropagationContext.Create;
begin
  inherited Create;
  FPairs := TdKeyPropagationList.Create(True);
  FFilledRefs := TObjectList.Create(True);
end;

destructor TdKeyPropagationContext.Destroy;
begin
  FFilledRefs.Free;
  FPairs.Free;
  inherited Destroy;
end;

procedure TdKeyPropagationContext.MarkReferenceFilled(AOwner: TObject;
  const APropertyName: string; AAddedBy: TObject);
var
  Filled: TdFilledReference;
begin
  Filled := TdFilledReference.Create;
  Filled.Owner := AOwner;
  Filled.PropertyName := APropertyName;
  Filled.AddedBy := AAddedBy;
  FFilledRefs.Add(Filled);
end;

procedure TdKeyPropagationContext.WriteReference(AEntity: TObject;
  const APropName, AValue: string);
var
  PI: PPropInfo;
  W: TObject;
  VI: PPropInfo;
begin
  PI := GetPropInfo(PTypeInfo(AEntity.ClassInfo), APropName);
  // the silent exit stays a guard: the pre-graph walk refuses a missing
  // key property before anything of the call runs, so no write reaches
  // this line without it
  if PI = nil then
    Exit;
  if IsNullableProp(PI) then
  begin
    // a nullable foreign key receives the key through the wrapper's
    // published Value property, whose setter marks HasValue - the same
    // write-through SetKeyPropValue does for the generated keys. The
    // entity owns its wrappers: an instance the getter never provides
    // cannot carry the key, and the write refuses instead of leaving
    // the row without it
    W := GetNullableWrapper(AEntity, PI);
    if W = nil then
      raise EdOpf.CreateFmt(
        'Key propagation: the "%s" property of "%s" is a nullable ' +
        'wrapper, but the instance holds no wrapper object to write ' +
        'through - the entity owns its wrappers, the lazy getter ' +
        'creates; the row would go out without its key.',
        [APropName, AEntity.ClassName]);
    VI := GetPropInfo(W, 'Value');
    if VI = nil then
      raise EdOpf.CreateFmt(
        'Key propagation: the "%s" property of "%s" wraps a class ' +
        'that publishes no Value property - no key to write through.',
        [APropName, AEntity.ClassName]);
    case VI^.PropType^.Kind of
      tkInteger, tkInt64, tkQWord:
        SetOrdProp(W, VI, StrToInt64Def(AValue, 0));
      tkAString:
        SetStrProp(W, VI, AValue);
    else
      raise EdOpf.CreateFmt(
        'Key propagation: the "%s" property of "%s" wraps %s, a kind ' +
        'no key reads or writes - the propagation serves the integer ' +
        'and AnsiString keys, and the nullable wrappers over them.',
        [APropName, AEntity.ClassName, VI^.PropType^.Name]);
    end;
    Exit;
  end;
  case PI^.PropType^.Kind of
    tkInteger, tkInt64, tkQWord:
      SetOrdProp(AEntity, PI, StrToInt64Def(AValue, 0));
    tkAString:
      SetStrProp(AEntity, PI, AValue);
  else
    raise EdOpf.CreateFmt(
      'Key propagation: the "%s" property of "%s" has type %s, which ' +
      'the propagation cannot write - it serves the integer and ' +
      'AnsiString keys, and the nullable wrappers over them.',
      [APropName, AEntity.ClassName, PI^.PropType^.Name]);
  end;
end;

procedure TdKeyPropagationContext.ClearReference(AEntity: TObject;
  const APropName: string);
var
  PI: PPropInfo;
  W: TObject;
begin
  PI := GetPropInfo(PTypeInfo(AEntity.ClassInfo), APropName);
  // the same guard as the write's: the undo only clears what a fill
  // wrote, and a fill never ran without the property
  if PI = nil then
    Exit;
  if IsNullableProp(PI) then
  begin
    // the undo of a fill drops the wrapper's value the same way the
    // mapping clears a NULL column: value zeroed, HasValue False. A nil
    // wrapper has nothing to clear - a fill never happened on one, the
    // write refuses a wrapper the instance does not provide
    W := GetNullableWrapper(AEntity, PI);
    if W = nil then
      Exit;
    NullableClearWrapper(W);
    Exit;
  end;
  case PI^.PropType^.Kind of
    tkInteger, tkInt64, tkQWord:
      SetOrdProp(AEntity, PI, 0);
    tkAString:
      SetStrProp(AEntity, PI, '');
  else
    raise EdOpf.CreateFmt(
      'Key propagation: the "%s" property of "%s" has type %s, which ' +
      'the propagation cannot clear - it serves the integer and ' +
      'AnsiString keys, and the nullable wrappers over them.',
      [APropName, AEntity.ClassName, PI^.PropType^.Name]);
  end;
end;

procedure TdKeyPropagationContext.UndoPropagatedReferences;
var
  I: Integer;
begin
  // the rollback's undo: the keys the statements' propagation wrote
  // into owners' unset reference properties leave them again, and the
  // fills die here - the statement that made them is undone, a re-run
  // records its own. The target's own fills left at the retire (the
  // entities they name may have died with its OPF)
  for I := 0 to Pred(FFilledRefs.Count) do
    ClearReference(TdFilledReference(FFilledRefs[I]).Owner,
      TdFilledReference(FFilledRefs[I]).PropertyName);
  FFilledRefs.Clear;
end;

procedure TdKeyPropagationContext.Add(ARelation: TdRelationInfo;
  AOwner: TObject; AAddedBy: TObject);
var
  Pair: TdKeyPropagation;
begin
  Pair := TdKeyPropagation.Create;
  Pair.Relation := ARelation;
  Pair.Owner := AOwner;
  Pair.AddedBy := AAddedBy;
  FPairs.Add(Pair);
end;

function TdKeyPropagationContext.RetireOwnerPairs(
  AOwner: TObject): TObject;
var
  I: Integer;
begin
  // the pairs of a retired write target leave the context - the owners
  // they name may die with the target's OPF - and the fills the target
  // wrote leave with them: the undo must not touch an owner that died
  // with its OPF. The first remaining pair's target is the one an entry
  // of AOwner hands its statement over to
  for I := FPairs.Count - 1 downto 0 do
    if FPairs[I].AddedBy = AOwner then
      FPairs.Delete(I);
  for I := FFilledRefs.Count - 1 downto 0 do
    if TdFilledReference(FFilledRefs[I]).AddedBy = AOwner then
      FFilledRefs.Delete(I);
  if FPairs.Count > 0 then
    Result := FPairs[0].AddedBy
  else
    Result := nil;
end;

procedure TdKeyPropagationContext.AppendFrom(AContext: TdWorkContext);
var
  I, J: Integer;
  Other: TdKeyPropagationContext;
  Pair: TdKeyPropagation;
  Found: Boolean;
begin
  // the same entry's earlier statement carried these pairs: they join
  // this context unless the very same relation and owner is here
  // already (the rollback restores the records last statement first,
  // and one SaveChild call's pair may sit in two of them)
  if not (AContext is TdKeyPropagationContext) then
    Exit;
  Other := TdKeyPropagationContext(AContext);
  for I := 0 to Pred(Other.Pairs.Count) do
  begin
    Found := False;
    for J := 0 to Pred(FPairs.Count) do
      if (FPairs[J].Relation = Other.Pairs[I].Relation) and
        (FPairs[J].Owner = Other.Pairs[I].Owner) then
      begin
        Found := True;
        Break;
      end;
    if not Found then
    begin
      Pair := TdKeyPropagation.Create;
      Pair.Relation := Other.Pairs[I].Relation;
      Pair.Owner := Other.Pairs[I].Owner;
      Pair.AddedBy := Other.Pairs[I].AddedBy;
      FPairs.Add(Pair);
    end;
  end;
end;

constructor TdRelatedWriteTarget.Create(AConnection: T1;
  const AUseUtf8: Boolean; AIdentityMap: IdOpfIdentityMap;
  ARelation: TdRelationInfo; const AFieldQuote: string);
begin
  inherited Create;
  FConnection := AConnection;
  FUseUtf8 := AUseUtf8;
  FFieldQuote := AFieldQuote;
  FIdentityMap := AIdentityMap;
  FRelation := ARelation;
end;

destructor TdRelatedWriteTarget.Destroy;
begin
  // the context is borrowed - the entry (or the journal record) owns it
  inherited Destroy;
end;

procedure TdRelatedWriteTarget.SetStatementContext(AContext: TObject);
begin
  // the queue hands the entry's current context over before every
  // statement, nil included: only the pairs of the statement that runs
  // now are served
  FContext := AContext;
end;

function TdRelatedWriteTarget.TargetTable: string;
begin
  // the declaration the target was created for names the table: one
  // target per relation declaration, so one table per target
  Result := FRelation.TargetTable;
end;

function TdRelatedWriteTarget.MetadataOf(AEntity: TObject): TdClassMetadata;
begin
  if not AEntity.ClassType.InheritsFrom(TdRelationalEntity) then
    raise EdOpf.CreateFmt('Related entity "%s" is not a relational entity: saving with relations needs TdRelationalEntity targets.',
      [AEntity.ClassName]);
  Result := TdMetadataRegistry.MetadataFor(AEntity.ClassType);
end;

function TdRelatedWriteTarget.IdentityKeyOf(AEntity: TObject): string;
var
  Pks: TStrings;
  I: Integer;
  Value: string;
begin
  Result := '';
  Pks := MetadataOf(AEntity).PrimaryKeys;
  for I := 0 to Pred(Pks.Count) do
  begin
    Value := GetKeyPropValue(AEntity, Pks[I]);
    if (Value = '') or (Value = '0') then
      Exit('');
    Result := Result + dFrameKeyComponent(Value);
  end;
end;

procedure TdRelatedWriteTarget.SetReference(AEntity: TObject;
  const APropName: string; const AValue: string);
begin
  // through the context: a generic template cannot call the unit's
  // own routines, and this method only runs for a statement whose
  // context is set (the propagation checks it first)
  TdKeyPropagationContext(FContext).WriteReference(AEntity, APropName,
    AValue);
end;

procedure TdRelatedWriteTarget.PropagateChildForeignKeys(AEntity: TObject);
var
  I: Integer;
  Pair: TdKeyPropagation;
  Pairs: TdKeyPropagationList;
  OwnerValue: string;

  // '' and '0' both mean "no value yet", the rule of the key decisions
  function Unset(const AValue: string): Boolean;
  begin
    Result := (AValue = '') or (AValue = '0');
  end;

begin
  if FContext = nil then
    Exit;
  Pairs := TdKeyPropagationContext(FContext).Pairs;
  // the owner's key travels into the child's foreign-key property
  // (HasMany/HasOne pairs: the relation's ForeignKey names the child's
  // column holding the owner key, LocalKey the owner's key property)
  for I := 0 to Pred(Pairs.Count) do
  begin
    Pair := Pairs[I];
    if not (Pair.Relation.RelationType in [rtOneToMany, rtOneToOne]) then
      Continue;
    OwnerValue := GetKeyPropValue(Pair.Owner, Pair.Relation.LocalKey);
    if Unset(OwnerValue) then
      Continue;
    if Unset(GetKeyPropValue(AEntity, Pair.Relation.ForeignKey)) then
      SetReference(AEntity, Pair.Relation.ForeignKey, OwnerValue);
  end;
end;

procedure TdRelatedWriteTarget.PropagateOwnerReferences(AEntity: TObject);
var
  I: Integer;
  Pair: TdKeyPropagation;
  Pairs: TdKeyPropagationList;
  ChildValue: string;

  // '' and '0' both mean "no value yet", the rule of the key decisions
  function Unset(const AValue: string): Boolean;
  begin
    Result := (AValue = '') or (AValue = '0');
  end;

begin
  if FContext = nil then
    Exit;
  Pairs := TdKeyPropagationContext(FContext).Pairs;
  // the saved target hands its key to every owner's reference property
  // (BelongsTo pairs: the relation's ForeignKey names the target's key
  // column, LocalKey the owner's reference property)
  for I := 0 to Pred(Pairs.Count) do
  begin
    Pair := Pairs[I];
    if Pair.Relation.RelationType <> rtManyToOne then
      Continue;
    ChildValue := GetKeyPropValue(AEntity, Pair.Relation.ForeignKey);
    if Unset(ChildValue) then
      Continue;
    if Unset(GetKeyPropValue(Pair.Owner, Pair.Relation.LocalKey)) then
    begin
      SetReference(Pair.Owner, Pair.Relation.LocalKey, ChildValue);
      // the undo of a rollback must find it: the key names a row the
      // transaction may still take back
      TdKeyPropagationContext(FContext).MarkReferenceFilled(Pair.Owner,
        Pair.Relation.LocalKey, Self);
    end;
  end;
end;

procedure TdRelatedWriteTarget.TrackWrittenChild(AEntity: TObject);
var
  Key: string;
  Twin: TObject;
begin
  if FIdentityMap = nil then
    Exit;
  Key := IdentityKeyOf(AEntity);
  if Key = '' then
    Exit;
  if FIdentityMap.FindInstance(AEntity.ClassType, Key) <> nil then
    Exit; // the row is already tracked (a save can re-run over a tracked child)
  // a stub is enough: the session owns it and the first load refills it
  // from its row (row wins state), like IdentityTrackAdded tracks the
  // main entity
  Twin := TdRelationalEntityClass(AEntity.ClassType).Create;
  try
    FIdentityMap.TrackInstance(AEntity.ClassType, Key, Twin);
  except
    Twin.Free;
    raise;
  end;
end;

procedure TdRelatedWriteTarget.EvictRemovedChild(AEntity: TObject);
var
  Key: string;
begin
  if FIdentityMap = nil then
    Exit;
  Key := IdentityKeyOf(AEntity);
  if Key <> '' then
    // only the lookup entry goes; the instance itself stays in the map's
    // storage until the session dies, like every eviction
    FIdentityMap.EvictInstance(AEntity.ClassType, Key, FStatementEpoch);
end;

procedure TdRelatedWriteTarget.DoInsert(AEntity: TObject;
  const AIgnorePK: Boolean);
var
  Meta: TdClassMetadata;
  Q: T2;
  NewId: Int64;
begin
  Meta := MetadataOf(AEntity);
  // the owner's key lands in the child's unset foreign-key property
  // BEFORE the statement is built - the parameters read the values as
  // they are
  PropagateChildForeignKeys(AEntity);
  Q := T2.Create(FConnection);
  try
    Q.SQL.Text := TdRelationWriteBuilder.InsertSql(AEntity.ClassType,
      TargetTable, Meta.PrimaryKeys, AIgnorePK, FFieldQuote);
    dSetParams(AEntity, Q.Params, FUseUtf8);
    Q.Execute;
    FStatementEpoch := FConnection.TransactionsEnded;
    FWriteApplied := True;
    // the generated key of the FIRST key column comes back, like the
    // typed Add path reads it; 0 means the broker cannot report it and
    // the entity keeps its value
    if AIgnorePK and (Meta.PrimaryKeys.Count > 0) then
    begin
      NewId := Q.GetLastInsertId;
      if NewId <> 0 then
        SetKeyPropValue(AEntity, Meta.PrimaryKeys[0], NewId);
    end;
    FWritten := dSnapshotValues(AEntity);
  finally
    Q.Free;
  end;
  // the saved target's key lands in every owner's unset reference
  // property AFTER the statement - the generated key is in by now (and
  // before the owner write in both modes: immediate, the call order;
  // deferred, the enqueue order of the insert phase)
  PropagateOwnerReferences(AEntity);
  TrackWrittenChild(AEntity);
end;

procedure TdRelatedWriteTarget.DoUpdate(AEntity: TObject;
  const AIgnorePK: Boolean);
var
  Meta: TdClassMetadata;
  Q: T2;
begin
  Meta := MetadataOf(AEntity);
  // the unset foreign keys fill the same way an insert fills them: the
  // values the statement writes are the ones the propagation set, and a
  // reference the caller assigned deliberately is never overwritten
  PropagateChildForeignKeys(AEntity);
  Q := T2.Create(FConnection);
  try
    Q.SQL.Text := TdRelationWriteBuilder.UpdateSql(AEntity.ClassType,
      TargetTable, Meta.PrimaryKeys, AIgnorePK, FFieldQuote);
    dSetParams(AEntity, Q.Params, FUseUtf8);
    Q.Execute;
    FStatementEpoch := FConnection.TransactionsEnded;
    FWriteApplied := True;
    FWritten := dSnapshotValues(AEntity);
  finally
    Q.Free;
  end;
  PropagateOwnerReferences(AEntity);
end;

procedure TdRelatedWriteTarget.DoDelete(AEntity: TObject;
  const AIgnoreProps: Boolean);
var
  Meta: TdClassMetadata;
  Q: T2;
begin
  Meta := MetadataOf(AEntity);
  Q := T2.Create(FConnection);
  try
    // the WHERE is the metadata's primary keys (every one of them must be
    // published, the builder refuses otherwise) - AIgnoreProps is the
    // queue entry's payload and stays unused: a delete deletes by key
    Q.SQL.Text := TdRelationWriteBuilder.DeleteSql(AEntity.ClassType,
      TargetTable, Meta.PrimaryKeys, FFieldQuote);
    dSetParams(AEntity, Q.Params, FUseUtf8);
    Q.Execute;
    FStatementEpoch := FConnection.TransactionsEnded;
    FWriteApplied := True;
    FWritten := '';
  finally
    Q.Free;
  end;
  EvictRemovedChild(AEntity);
end;

procedure TdRelatedWriteTarget.ExecInsert(AEntity: TObject; AFlag: Boolean);
begin
  FFailureClass := nil;
  FFailureMsg := '';
  FWriteApplied := False;
  FWritten := '';
  if AEntity = nil then
  begin
    FFailureClass := EdOpf;
    FFailureMsg := 'Related insert: entity must not be nil.';
    Exit;
  end;
  try
    DoInsert(AEntity, AFlag);
  except
    on E: Exception do
    begin
      FFailureClass := E.ClassType;
      FFailureMsg := E.Message;
    end;
  end;
end;

procedure TdRelatedWriteTarget.ExecUpdate(AEntity: TObject; AFlag: Boolean);
begin
  FFailureClass := nil;
  FFailureMsg := '';
  FWriteApplied := False;
  FWritten := '';
  if AEntity = nil then
  begin
    FFailureClass := EdOpf;
    FFailureMsg := 'Related update: entity must not be nil.';
    Exit;
  end;
  try
    DoUpdate(AEntity, AFlag);
  except
    on E: Exception do
    begin
      FFailureClass := E.ClassType;
      FFailureMsg := E.Message;
    end;
  end;
end;

procedure TdRelatedWriteTarget.ExecDelete(AEntity: TObject; AFlag: Boolean);
begin
  FFailureClass := nil;
  FFailureMsg := '';
  FWriteApplied := False;
  FWritten := '';
  if AEntity = nil then
  begin
    FFailureClass := EdOpf;
    FFailureMsg := 'Related delete: entity must not be nil.';
    Exit;
  end;
  try
    DoDelete(AEntity, AFlag);
  except
    on E: Exception do
    begin
      FFailureClass := E.ClassType;
      FFailureMsg := E.Message;
    end;
  end;
end;

function TdRelatedWriteTarget.InsertExecutor: TdWorkExec;
begin
  Result := @ExecInsert;
end;

function TdRelatedWriteTarget.UpdateExecutor: TdWorkExec;
begin
  Result := @ExecUpdate;
end;

function TdRelatedWriteTarget.DeleteExecutor: TdWorkExec;
begin
  Result := @ExecDelete;
end;

function TdRelatedWriteTarget.TakeFailure(out AMsg: string;
  out AApplied: Boolean): TClass;
begin
  Result := FFailureClass;
  AMsg := FFailureMsg;
  AApplied := FWriteApplied;
  FFailureClass := nil;
  FFailureMsg := '';
end;

function TdRelatedWriteTarget.WrittenSnapshot: string;
begin
  Result := FWritten;
end;

function TdRelatedWriteTarget.StatementEpoch: Integer;
begin
  Result := FStatementEpoch;
end;

procedure TdRelatedWriteTarget.WriteNow(AEntity: TObject;
  const AInsert: Boolean; AContext: TObject);
begin
  // the hand-offs travel with the call: the body reads the context it
  // is given, and nothing of a previous one survives the target
  FContext := AContext;
  if AInsert then
    DoInsert(AEntity, True)
  else
    DoUpdate(AEntity, True);
end;

procedure TdRelatedWriteTarget.DeleteNow(AEntity: TObject);
begin
  DoDelete(AEntity, True);
end;

{$IFDEF WINDOWS}
function TdRelatedWriteTarget.QueryInterface(constref IID: TGuid;
  out Obj): LongInt; stdcall;
{$ELSE}
function TdRelatedWriteTarget.QueryInterface(constref IID: TGuid;
  out Obj): LongInt; cdecl;
{$ENDIF}
begin
  if GetInterface(IID, Obj) then
    Result := 0
  else
    Result := -2147467262; // E_NOINTERFACE
end;

{$IFDEF WINDOWS}
function TdRelatedWriteTarget._AddRef: LongInt; stdcall;
{$ELSE}
function TdRelatedWriteTarget._AddRef: LongInt; cdecl;
{$ENDIF}
begin
  // the OPF owns the target: no reference counting, like a TComponent's
  Result := -1;
end;

{$IFDEF WINDOWS}
function TdRelatedWriteTarget._Release: LongInt; stdcall;
{$ELSE}
function TdRelatedWriteTarget._Release: LongInt; cdecl;
{$ENDIF}
begin
  Result := -1;
end;

{ TdLinkSyncTarget }

constructor TdLinkSyncTarget.Create(AConnection: T1;
  const AUseUtf8: Boolean; AEntity: TObject; const ARelationName: string);
begin
  inherited Create;
  FConnection := AConnection;
  FUseUtf8 := AUseUtf8;
  FEntity := AEntity;
  FRelationName := ARelationName;
end;

function TdLinkSyncTarget.Relation: TdRelationInfo;
begin
  Result := TdMetadataRegistry.RelationsOf(FEntity.ClassType).FindByProperty(FRelationName);
  if Result = nil then
    raise EdOpf.CreateFmt('Relation "%s" not found in entity "%s"',
      [FRelationName, FEntity.ClassName]);
end;

function TdLinkSyncTarget.IdentityKeyOf(AEntity: TObject): string;
var
  Pks: TStrings;
  I: Integer;
  Value: string;
begin
  Result := '';
  Pks := TdMetadataRegistry.MetadataFor(AEntity.ClassType).PrimaryKeys;
  for I := 0 to Pred(Pks.Count) do
  begin
    Value := GetKeyPropValue(AEntity, Pks[I]);
    if (Value = '') or (Value = '0') then
      Exit('');
    Result := Result + dFrameKeyComponent(Value);
  end;
end;

procedure TdLinkSyncTarget.RunPair(AQ: T2; ARel: TdRelationInfo;
  const AInsert: Boolean; const AOwnerKey, ATargetKey: string);
begin
  AQ.Close;
  AQ.Params.Clear;
  if AInsert then
    AQ.SQL.Text := 'insert into ' + ARel.MappingTable + ' (' +
      ARel.LocalColumn + ', ' + ARel.ForeignKey + ')' +
      ' values (:d_link_owner, :d_link_target)'
  else
    AQ.SQL.Text := 'delete from ' + ARel.MappingTable + ' where ' +
      ARel.LocalColumn + ' = :d_link_owner and ' + ARel.ForeignKey +
      ' = :d_link_target';
  AQ.Params.CreateParam(ftUnknown, 'd_link_owner', ptInput).AsString := AOwnerKey;
  AQ.Params.CreateParam(ftUnknown, 'd_link_target', ptInput).AsString := ATargetKey;
  AQ.Execute;
  // the transaction the statement ran in, noted right after it - the
  // journal records it, so a rollback puts the entry back for a re-run
  FStatementEpoch := FConnection.TransactionsEnded;
end;

procedure TdLinkSyncTarget.RunClear;
var
  Rel: TdRelationInfo;
  OwnerKey: string;
  Q: T2;
begin
  Rel := Relation;
  OwnerKey := GetKeyPropValue(FEntity, Rel.LocalKey);
  if (OwnerKey = '') or (OwnerKey = '0') then
    Exit; // nothing to clear for an owner without a key
  Q := T2.Create(FConnection);
  try
    Q.SQL.Text := 'delete from ' + Rel.MappingTable + ' where ' +
      Rel.LocalColumn + ' = :d_link_owner';
    Q.Params.CreateParam(ftUnknown, 'd_link_owner', ptInput).AsString := OwnerKey;
    Q.Execute;
    // the transaction the statement ran in, noted right after it - the
    // journal records it, so a rollback puts the entry back for a re-run
    FStatementEpoch := FConnection.TransactionsEnded;
  finally
    Q.Free;
  end;
end;

procedure TdLinkSyncTarget.RunDiff;
var
  Rel: TdRelationInfo;
  RelEntity: IdRelationalEntity;
  RelObj: TObject;
  Children: TObjectList;
  TargetPks: TStrings;
  OwnerKey, Key: string;
  Desired, Current: TStringList;
  Q: T2;
  I, Idx: Integer;
begin
  Rel := Relation;
  if not Supports(FEntity, IdRelationalEntity, RelEntity) then
    raise EdOpf.CreateFmt('Entity "%s" does not support relations',
      [FEntity.ClassName]);
  RelObj := RelEntity.GetRelationValue(Rel.PropertyName);
  if RelObj = nil then
    Exit; // never loaded, never assigned: no intent, no statements
  if not (RelObj is TObjectList) then
    raise EdOpf.CreateFmt('Relation "%s" of "%s" holds no object list: the link sync syncs a BelongsToMany list.',
      [Rel.PropertyName, FEntity.ClassName]);
  OwnerKey := GetKeyPropValue(FEntity, Rel.LocalKey);
  if (OwnerKey = '') or (OwnerKey = '0') then
    raise EdOpf.CreateFmt('Relation "%s": the owner carries no key, its link rows cannot be resolved.',
      [Rel.PropertyName]);
  if not Rel.TargetClass.InheritsFrom(TdRelationalEntity) then
    raise EdOpf.CreateFmt('Target "%s" of relation "%s" is not a relational entity: the link sync needs TdRelationalEntity targets.',
      [Rel.TargetClass.ClassName, Rel.PropertyName]);
  TargetPks := TdMetadataRegistry.MetadataFor(Rel.TargetClass).PrimaryKeys;
  if TargetPks.Count < 1 then
    raise EdOpf.CreateFmt('Target "%s" of relation "%s" declares no primary keys: its link rows cannot be built.',
      [Rel.TargetClass.ClassName, Rel.PropertyName]);
  Desired := TStringList.Create;
  Current := TStringList.Create;
  try
    // keys compare exactly, like the identity map keys and the eager
    // split's attached-child bookkeeping
    Desired.CaseSensitive := True;
    Desired.Sorted := True;
    Desired.Duplicates := dupIgnore;
    Current.CaseSensitive := True;
    Current.Sorted := True;
    Current.Duplicates := dupIgnore;
    // the desired pairs: one target key per child of the loaded list
    // (duplicate children collapse, a link table holds the pair once)
    Children := TObjectList(RelObj);
    for I := 0 to Children.Count - 1 do
    begin
      if Children[I] = nil then
        Continue;
      Key := GetKeyPropValue(Children[I], TargetPks[0]);
      if (Key = '') or (Key = '0') then
        raise EdOpf.CreateFmt('Relation "%s": a target of "%s" carries no key, a link row would reference nothing.',
          [Rel.PropertyName, Rel.TargetClass.ClassName]);
      Desired.Add(Key);
    end;
    Q := T2.Create(FConnection);
    try
      // the current pairs, read fresh from the database: the diff follows
      // what is really there, so a re-run after a partial write or a
      // rollback rebuilds its statements from the state as it is
      Q.SQL.Text := 'select ' + Rel.ForeignKey + ' from ' + Rel.MappingTable +
        ' where ' + Rel.LocalColumn + ' = :' + Rel.LocalColumn;
      Q.Params.CreateParam(ftUnknown, Rel.LocalColumn, ptInput).AsString := OwnerKey;
      Q.Open;
      while not Q.EOF do
      begin
        Current.Add(Q.Fields[0].AsString);
        Q.Next;
      end;
      // surplus pairs: removed per pair, an existing pair is never touched
      for I := 0 to Pred(Current.Count) do
        if not Desired.Find(Current[I], Idx) then
          RunPair(Q, Rel, False, OwnerKey, Current[I]);
      // missing pairs: added per pair
      for I := 0 to Pred(Desired.Count) do
        if not Current.Find(Desired[I], Idx) then
          RunPair(Q, Rel, True, OwnerKey, Desired[I]);
    finally
      Q.Free;
    end;
  finally
    Current.Free;
    Desired.Free;
  end;
end;

procedure TdLinkSyncTarget.ExecSync(AEntity: TObject; AFlag: Boolean);
begin
  FFailureClass := nil;
  FFailureMsg := '';
  FWriteApplied := False;
  FWritten := '';
  // the entry's entity is this target itself; the flag is unused
  if FEntity = nil then
  begin
    FFailureClass := EdOpf;
    FFailureMsg := 'Link sync: the owner entity must not be nil.';
    Exit;
  end;
  try
    if FClearOnly then
      RunClear
    else
      RunDiff;
    // ran clean: the sync is done, whether it wrote statements or not.
    // A failure leaves the flag False - the entry stays queued for the
    // retry, and the retry's diff recomputes itself, so the pairs an
    // earlier attempt managed to write cost nothing the second time
    FWriteApplied := True;
  except
    on E: Exception do
    begin
      FFailureClass := E.ClassType;
      FFailureMsg := E.Message;
    end;
  end;
end;

function TdLinkSyncTarget.InsertExecutor: TdWorkExec;
begin
  // the sync never rides an insert-kind entry; the interface wants all
  // three, and a nil pointer would be worse than a wrong one
  Result := @ExecSync;
end;

function TdLinkSyncTarget.UpdateExecutor: TdWorkExec;
begin
  Result := @ExecSync;
end;

function TdLinkSyncTarget.DeleteExecutor: TdWorkExec;
begin
  // the sync's own shape: a delete-kind entry runs in the delete phase,
  // after the inserts and the dirty updates of the same Flush
  Result := @ExecSync;
end;

function TdLinkSyncTarget.TakeFailure(out AMsg: string;
  out AApplied: Boolean): TClass;
begin
  Result := FFailureClass;
  AMsg := FFailureMsg;
  AApplied := FWriteApplied;
  FFailureClass := nil;
  FFailureMsg := '';
end;

function TdLinkSyncTarget.WrittenSnapshot: string;
begin
  // a link sync writes no entity values
  Result := FWritten;
end;

function TdLinkSyncTarget.StatementEpoch: Integer;
begin
  Result := FStatementEpoch;
end;

procedure TdLinkSyncTarget.RunSyncNow;
begin
  RunDiff;
end;

procedure TdLinkSyncTarget.RunClearNow;
begin
  RunClear;
end;

{$IFDEF WINDOWS}
function TdLinkSyncTarget.QueryInterface(constref IID: TGuid;
  out Obj): LongInt; stdcall;
{$ELSE}
function TdLinkSyncTarget.QueryInterface(constref IID: TGuid;
  out Obj): LongInt; cdecl;
{$ENDIF}
begin
  if GetInterface(IID, Obj) then
    Result := 0
  else
    Result := -2147467262; // E_NOINTERFACE
end;

{$IFDEF WINDOWS}
function TdLinkSyncTarget._AddRef: LongInt; stdcall;
{$ELSE}
function TdLinkSyncTarget._AddRef: LongInt; cdecl;
{$ENDIF}
begin
  Result := -1;
end;

{$IFDEF WINDOWS}
function TdLinkSyncTarget._Release: LongInt; stdcall;
{$ELSE}
function TdLinkSyncTarget._Release: LongInt; cdecl;
{$ENDIF}
begin
  Result := -1;
end;

function TdGRelationalOpf.IsRelationalEntity(AEntity: T3): Boolean;
begin
  Result := Supports(AEntity, IdRelationalEntity);
end;

function TdGRelationalOpf.GetRelationalEntity(AEntity: T3): IdRelationalEntity;
begin
  if not Supports(AEntity, IdRelationalEntity, Result) then
    raise EdOpf.CreateFmt('Entity "%s" does not support relations', [AEntity.ClassName]);
end;

function TdGRelationalOpf.CreateTarget(ATargetClass: TClass): TObject;
begin
  if ATargetClass.InheritsFrom(TdRelationalEntity) then
    Result := TdRelationalEntityClass(ATargetClass).Create
  else
    Result := ATargetClass.Create;
end;

function TdGRelationalOpf.RelatedRowKey(ATargetClass: TClass;
  AFields: TFields): string;
var
  I: Integer;
  Field: TField;
  Pks: TStrings;
begin
  Result := '';
  if IdentityMap = nil then
    Exit;
  // a plain (non-relational) target carries no class metadata: it stays
  // unidentified (the lazy path supports plain targets - CreateTarget
  // creates them too - and MetadataFor would refuse the class)
  if not ATargetClass.InheritsFrom(TdRelationalEntity) then
    Exit;
  // the class metadata carries the primary keys of the target class
  // (the 'id' default, like TdGTable)
  Pks := TdMetadataRegistry.MetadataFor(ATargetClass).PrimaryKeys;
  for I := 0 to Pks.Count - 1 do
  begin
    Field := AFields.FindField(Pks[I]);
    // a missing or NULL key column means the row has no identity
    if (Field = nil) or Field.IsNull then
      Exit('');
    Result := Result + dFrameKeyComponent(Field.AsString);
  end;
end;

function TdGRelationalOpf.RelatedRowInstance(ATargetClass: TClass;
  AFields: TFields; AResolved: TdFieldProps; const AKey: string;
  const AKeyFramed: Boolean): TObject;
var
  Key: string;
  Tracked: TObject;
begin
  // a framed key is the row's identity as the caller read it from the
  // columns that are the row's own - '' is "no identity" then, and
  // nothing may be derived from AFields in its place: in LoadWith those
  // are the whole joined result, where a key column looked up by name
  // answers with the parent's (the child's come back aliased) - every
  // child of a parent would resolve to one tracked instance
  if AKeyFramed then
    Key := AKey
  else
    Key := RelatedRowKey(ATargetClass, AFields);
  Tracked := nil;
  if Key <> '' then
    Tracked := IdentityMap.FindInstance(ATargetClass, Key);
  if Tracked <> nil then
  begin
    // row wins state: the tracked instance comes back and is refilled
    // from the row, one instance per row per session
    Result := Tracked;
  end
  else
  begin
    Result := CreateTarget(ATargetClass);
  end;
  try
    if AResolved <> nil then
      dUtils.dGetFields(Result, AFields, AResolved, FQuery.UseUtf8)
    else
      dUtils.dGetFields(Result, AFields, FQuery.UseUtf8);
  except
    if Tracked = nil then
      Result.Free; // a hit belongs to the map, only a fresh one dies here
    raise;
  end;
  if (IdentityMap <> nil) and (Tracked = nil) then
  begin
    if Key <> '' then
      IdentityMap.TrackInstance(ATargetClass, Key, Result)
    else
      // a row without identity still needs an owner: tracked without a
      // lookup entry, it lives in the map's storage
      IdentityMap.TrackUnidentified(Result);
  end;
end;

procedure TdGRelationalOpf.LoadRelation(AEntity: T3; const ARelationName: string);
var
  RelEntity: IdRelationalEntity;
  RelInfo: TdRelationInfo;
  LocalKeyValue: String;
  TargetTableName: string;

  TempQuery: T2;
  TempEntity: TObject;
  RelatedList: TObjectList;
  ConditionSQL: string;
  ParamName: string;

begin
  if not IsRelationalEntity(AEntity) then
    raise EdOpf.CreateFmt('Entity "%s" does not support relations', [AEntity.ClassName]);

  RelEntity := GetRelationalEntity(AEntity);
  RelInfo := RelEntity.GetRelations.FindByProperty(ARelationName);

  if RelInfo = nil then
    raise EdOpf.CreateFmt('Relation "%s" not found in entity "%s"',
      [ARelationName, AEntity.ClassName]);

  if RelEntity.IsRelationLoaded(ARelationName) then
    Exit; // Already loaded

  // Getting the name of the target table
  TargetTableName := RelInfo.TargetTableName;
  if TargetTableName.IsEmpty then
    TargetTableName := GetTableNameForClass(RelInfo.TargetClass);

  // Getting the local key value using RTTI
  LocalKeyValue := GetKeyPropValue(AEntity, RelInfo.LocalKey);

  if LocalKeyValue.IsEmpty then
    Exit;

  // Creating a request to get related data
  TempQuery := T2.Create(FConnection);
  try
    case RelInfo.RelationType of
      rtOneToOne, rtManyToOne:
        begin
          // Creating SQL to search for a related record
          ConditionSQL := TdRelationSelectBuilder.BuildSelect(TargetTableName, RelInfo.ForeignKey);
          ParamName := TdRelationSelectBuilder.SelectParamName(RelInfo.ForeignKey);

          TempQuery.SQL.Text := ConditionSQL;
          TempQuery.Params.CreateParam(ftUnknown, ParamName, ptInput).AsString := LocalKeyValue;
          TempQuery.Open;

          if not TempQuery.IsEmpty then
          begin
            // a to-one target stays owned by the entity (SetRelationValue
            // frees it), so it is not tracked - but its virtual constructor
            // must run, see CreateTarget
            TempEntity := CreateTarget(RelInfo.TargetClass);
            dUtils.dGetFields(TempEntity, TempQuery.Fields, FQuery.UseUtf8);

            RelEntity.SetRelationValue(ARelationName, TempEntity);
          end;
        end;

      rtOneToMany:
        begin
          ConditionSQL := TdRelationSelectBuilder.BuildSelect(TargetTableName, RelInfo.ForeignKey, True);
          ParamName := TdRelationSelectBuilder.SelectParamName(RelInfo.ForeignKey);

          TempQuery.SQL.Text := ConditionSQL;
          TempQuery.Params.CreateParam(ftUnknown, ParamName, ptInput);
          TempQuery.Params.ParamByName(ParamName).Value := LocalKeyValue;

          TempQuery.Open;

          // the children are the identity map's instances when a session
          // set the map: the list must not own them (the entity owns only
          // the list, the map owns the instances until the session dies)
          RelatedList := TObjectList.Create(IdentityMap = nil);

          TempQuery.First;
          while not TempQuery.EOF do
          begin
            TempEntity := RelatedRowInstance(RelInfo.TargetClass,
              TempQuery.Fields, nil, '');

            RelatedList.Add(TempEntity);
            TempQuery.Next;
          end;

          RelEntity.SetRelationValue(ARelationName, RelatedList);
        end;

      rtManyToMany:
        begin
          // Для Many-to-Many: the declaration names the mapping table's
          // local column, and the bound parameter carries its name
          ConditionSQL := TdRelationSelectBuilder.BuildJoinSelect(TargetTableName, RelInfo.MappingTable,
            RelInfo.ForeignKey, RelInfo.LocalColumn);
          ParamName := RelInfo.LocalColumn;

          TempQuery.SQL.Text := ConditionSQL;
          TempQuery.Params.CreateParam(ftUnknown, ParamName, ptInput);
          TempQuery.Params.ParamByName(ParamName).Value := LocalKeyValue;

          TempQuery.Open;

          RelatedList := TObjectList.Create(IdentityMap = nil);

          TempQuery.First;
          while not TempQuery.EOF do
          begin
            TempEntity := RelatedRowInstance(RelInfo.TargetClass,
              TempQuery.Fields, nil, '');
            RelatedList.Add(TempEntity);
            TempQuery.Next;
          end;

          RelEntity.SetRelationValue(ARelationName, RelatedList);
        end;
    end;

    RelEntity.MarkRelationLoaded(ARelationName);

  finally
    TempQuery.Free;
  end;
end;

procedure TdGRelationalOpf.LoadAllRelations(AEntity: T3);
var
  RelEntity: IdRelationalEntity;
  I: Integer;
begin
  if not IsRelationalEntity(AEntity) then
    Exit;

  RelEntity := GetRelationalEntity(AEntity);
  for I := 0 to RelEntity.GetRelations.Count - 1 do
    LoadRelation(AEntity, RelEntity.GetRelations[I].PropertyName);
end;

procedure TdGRelationalOpf.LoadRelationForList(AEntities: TEntities; const ARelationName: string;
  const AMaxInParams: Integer; const AKeyCaseInsensitive: Boolean);
var
  RelEntity: IdRelationalEntity;
  RelInfo: TdRelationInfo;
  TargetTableName: string;
  KeyMap: TStringList;
  KeyMapCI: TStringList;
  UniqueKeys: TStringList;
  TempQuery: T2;
  Resolved: TdFieldProps;
  OwnerEntity: T3;
  FkField: TField;
  KeyField: TField;
  KeyCaseInsensitive: Boolean;
  HelperIdx: Integer;
  KeyProp: PPropInfo;
  RowFound: Boolean;
  DistrColumn: string;
  LocalColumn: string;
  RowOwnerKey: string;
  ChunkStart, ChunkSize: Integer;
  I: Integer;
  OwnerPos: Integer;

  // Appends the current result row to the list of the owner at APos of
  // AOwners; used by the to-many distribution loops (exact and fallback).
  // Under a session's identity map the row resolves to the tracked
  // instance (refilled from the row), which the map owns
  procedure AddOwnerRow(AOwners: TStringList; APos: Integer);
  var
    NewEntity: TObject;
    List: TObjectList;
  begin
    NewEntity := RelatedRowInstance(RelInfo.TargetClass,
      TempQuery.Fields, Resolved, '');
    List := TObjectList(GetRelationalEntity(T3(AOwners.Objects[APos])).GetRelationValue(ARelationName));
    List.Add(NewEntity);
  end;

  // Fills the relation reference of the owner at APos of AOwners with a
  // fresh instance of the current result row; used by the to-one branch.
  // The target stays owned by the entity (SetRelationValue), so it is
  // not tracked - but its virtual constructor must run, see CreateTarget
  procedure SetOwnerRef(AOwners: TStringList; APos: Integer);
  var
    NewEntity: TObject;
  begin
    NewEntity := CreateTarget(RelInfo.TargetClass);
    try
      dGetFields(NewEntity, TempQuery.Fields, Resolved, FQuery.UseUtf8);
    except
      NewEntity.Free;
      raise;
    end;
    GetRelationalEntity(T3(AOwners.Objects[APos])).SetRelationValue(ARelationName, NewEntity);
  end;

  // ACaseInsensitive pairs collation-equivalent spellings (the fallback
  // walk and the AKeyCaseInsensitive opt-in); false compares keys exactly.
  function MatchEntry(const AEntry: string; ACaseInsensitive: Boolean): Boolean;
  begin
    if ACaseInsensitive then
      Result := SameText(AEntry, RowOwnerKey)
    else
      Result := AEntry = RowOwnerKey;
  end;

  // Walks the equal-key block of AOwners the found position landed in and
  // gives every owner in it its share of the current result row.
  procedure DistributeBlock(AOwners: TStringList; APos: Integer; ACaseInsensitive: Boolean);
  begin
    while (APos > 0) and MatchEntry(AOwners[APos - 1], ACaseInsensitive) do
      Dec(APos);
    while (APos < AOwners.Count) and MatchEntry(AOwners[APos], ACaseInsensitive) do
    begin
      AddOwnerRow(AOwners, APos);
      Inc(APos);
    end;
  end;

  procedure DistributeRefBlock(AOwners: TStringList; APos: Integer; ACaseInsensitive: Boolean);
  begin
    while (APos > 0) and MatchEntry(AOwners[APos - 1], ACaseInsensitive) do
      Dec(APos);
    while (APos < AOwners.Count) and MatchEntry(AOwners[APos], ACaseInsensitive) do
    begin
      SetOwnerRef(AOwners, APos);
      Inc(APos);
    end;
  end;

  // Scans the fetched buffer for a row whose key column matches
  // RowOwnerKey under the requested comparison.
  function ScanRowKey(ACaseInsensitive: Boolean): Boolean;
  begin
    Result := False;
    TempQuery.First;
    while (not TempQuery.EOF) and (not Result) do
      if KeyField.IsNull then
        TempQuery.Next
      else if ACaseInsensitive then
      begin
        if SameText(KeyField.AsString, RowOwnerKey) then
          Result := True
        else
          TempQuery.Next;
      end
      else
      begin
        if KeyField.AsString = RowOwnerKey then
          Result := True
        else
          TempQuery.Next;
      end;
  end;

  // True for the driver-generated duplicate names of the helper column
  // (d_owner_key_1, d_owner_key_2, ...): SQLdb keeps the first occurrence
  // under the plain name and appends an underscore with a number to the
  // later ones. Prefix matches without a numeric suffix (d_owner_key_extra)
  // are unrelated target columns and must not be remapped.
  function IsRenamedHelperField(const AFieldName: string): Boolean;
  var
    S: string;
    K: Integer;
  begin
    Result := False;
    if Length(AFieldName) <= Length(dBatchOwnerKeyField) then
      Exit;
    if not SameText(Copy(AFieldName, 1, Length(dBatchOwnerKeyField)), dBatchOwnerKeyField) then
      Exit;
    S := Copy(AFieldName, Length(dBatchOwnerKeyField) + 1, MaxInt);
    if (Length(S) < 2) or (S[1] <> '_') then
      Exit;
    Delete(S, 1, 1);
    for K := 1 to Length(S) do
      if not (S[K] in ['0'..'9']) then
        Exit;
    Result := True;
  end;

begin
  KeyCaseInsensitive := AKeyCaseInsensitive;
  if AEntities = nil then
    raise EdOpf.Create('Entity list must not be nil.');
  if AMaxInParams < 1 then
    raise EdOpf.CreateFmt('Maximum IN list size must be positive, got %d.', [AMaxInParams]);

  KeyMap := TStringList.Create;
  KeyMapCI := TStringList.Create;
  UniqueKeys := TStringList.Create;
  try
    // Database keys are case-sensitive in most engines (SQLite BINARY,
    // PostgreSQL, ...): compare the same way, so case-distinct string keys
    // stay distinct through dedup and distribution, and the exact-equality
    // block walks below see the same grouping as the sort does.
    KeyMap.CaseSensitive := True;
    KeyMap.Sorted := True;
    // BelongsTo-style keys legitimately repeat: several owners referencing
    // one target row is the normal case, and every key occurrence is filled
    // (with its own instance, for its own owner) in the to-one branch below.
    KeyMap.Duplicates := dupAccept;
    // The chunked queries take the deduplicated keys: a key that straddles
    // an IN chunk boundary would otherwise be fetched (and re-appended to
    // its owners) once per chunk it appears in.
    UniqueKeys.CaseSensitive := True;
    UniqueKeys.Sorted := True;
    UniqueKeys.Duplicates := dupIgnore;
    // Case-insensitive mirror of KeyMap for the distribution fallback: on
    // databases with a case-insensitive key collation the server returns
    // rows stored under a different spelling than the requested key, and
    // those must reach their owner just like the single-entity
    // LoadRelation's server-side comparison would pair them.
    KeyMapCI.Sorted := True;
    KeyMapCI.Duplicates := dupAccept;

    // Collect the participants: relational entities of the list that have
    // the requested relation, a local key value, and are not loaded yet.
    for I := 0 to AEntities.Count - 1 do
    begin
      OwnerEntity := AEntities[I];
      if not IsRelationalEntity(OwnerEntity) then
        raise EdOpf.CreateFmt('Entity "%s" does not support relations', [OwnerEntity.ClassName]);

      RelEntity := GetRelationalEntity(OwnerEntity);
      RelInfo := RelEntity.GetRelations.FindByProperty(ARelationName);
      if RelInfo = nil then
        raise EdOpf.CreateFmt('Relation "%s" not found in entity "%s"',
          [ARelationName, OwnerEntity.ClassName]);

      if RelEntity.IsRelationLoaded(ARelationName) then
        Continue; // already loaded, never overwrite

      RowOwnerKey := GetKeyPropValue(OwnerEntity, RelInfo.LocalKey);
      if RowOwnerKey = '' then
        Continue; // no key -> nothing to load, same as LoadRelation

      KeyMap.AddObject(RowOwnerKey, OwnerEntity);
      KeyMapCI.AddObject(RowOwnerKey, OwnerEntity);
      UniqueKeys.Add(RowOwnerKey);

      // To-many owners get their list right away, so result rows can be
      // appended while streaming; owners without rows keep an empty list
      // instead of nil, like LoadRelation does. The list is non-owning
      // under a session's identity map: the map owns the instances that
      // stream into it
      case RelInfo.RelationType of
        rtOneToMany, rtManyToMany:
          RelEntity.SetRelationValue(ARelationName, TObjectList.Create(IdentityMap = nil));
      end;
    end;

    if KeyMap.Count > 0 then
    begin
      // All entities share the class configuration, so the relation
      // metadata of the first participant describes the whole batch.
      RelInfo := GetRelationalEntity(T3(KeyMap.Objects[0])).GetRelations.FindByProperty(ARelationName);
      TargetTableName := RelInfo.TargetTableName;
      if TargetTableName.IsEmpty then
        TargetTableName := GetTableNameForClass(RelInfo.TargetClass);

      TempQuery := T2.Create(FConnection);
      try
        ChunkStart := 0;
        while ChunkStart < UniqueKeys.Count do
        begin
          ChunkSize := AMaxInParams;
          if ChunkSize > UniqueKeys.Count - ChunkStart then
            ChunkSize := UniqueKeys.Count - ChunkStart;

          TempQuery.Close;
          TempQuery.Params.Clear;

          case RelInfo.RelationType of
            rtOneToOne, rtManyToOne:
              // BelongsTo/HasOne: the foreign key names the target's key
              // column, the local key property holds the reference value.
              begin
                TempQuery.SQL.Text := TdRelationSelectBuilder.BuildSelectIn(TargetTableName,
                  RelInfo.ForeignKey, ChunkSize);
                for I := ChunkStart to ChunkStart + ChunkSize - 1 do
                  TempQuery.Params.CreateParam(ftUnknown,
                    TdRelationSelectBuilder.SelectInParamName(RelInfo.ForeignKey, I - ChunkStart),
                    ptInput).AsString := UniqueKeys[I];
              end;

            rtOneToMany:
              begin
                TempQuery.SQL.Text := TdRelationSelectBuilder.BuildSelectIn(TargetTableName,
                  RelInfo.ForeignKey, ChunkSize, True);
                for I := ChunkStart to ChunkStart + ChunkSize - 1 do
                  TempQuery.Params.CreateParam(ftUnknown,
                    TdRelationSelectBuilder.SelectInParamName(RelInfo.ForeignKey, I - ChunkStart),
                    ptInput).AsString := UniqueKeys[I];
              end;

            rtManyToMany:
              begin
                TempQuery.SQL.Text := TdRelationSelectBuilder.BuildJoinSelectIn(TargetTableName,
                  RelInfo.MappingTable, RelInfo.ForeignKey, RelInfo.LocalColumn, ChunkSize);
                LocalColumn := RelInfo.LocalColumn;
                for I := ChunkStart to ChunkStart + ChunkSize - 1 do
                  TempQuery.Params.CreateParam(ftUnknown,
                    TdRelationSelectBuilder.SelectInParamName(LocalColumn, I - ChunkStart),
                    ptInput).AsString := UniqueKeys[I];
              end;
          end;

          TempQuery.Open;
          // one RTTI mapping per result set, rows fill through it
          Resolved := dResolveFields(RelInfo.TargetClass, TempQuery.Fields);

          case RelInfo.RelationType of
            rtOneToOne, rtManyToOne:
              begin
                // Match owners against the fetched buffer directly: the
                // in-memory scan keeps the batch to exactly one query and
                // avoids TSQLQuery.Locate, which re-queries the server.
                // Fill per owner, not per result row: relation values are
                // owned by their entity, so owners sharing one target row
                // must each get their own instance.
                KeyField := TempQuery.Fields.FindField(RelInfo.ForeignKey);
                if KeyField = nil then
                  raise EdOpf.CreateFmt('Column "%s" not found in the result set of relation "%s".',
                    [RelInfo.ForeignKey, ARelationName]);
                for I := ChunkStart to ChunkStart + ChunkSize - 1 do
                begin
                  RowOwnerKey := UniqueKeys[I];
                  // Exact match first; the case-insensitive second pass
                  // covers databases whose key collation matched a
                  // differently spelled stored key to this one, keeping
                  // the batch aligned with the single-entity LoadRelation's
                  // server-side comparison. With the caller opting into
                  // case-insensitive keys the single pass already pairs
                  // collation-equivalent spellings.
                  RowFound := ScanRowKey(False);
                  if (not RowFound) and (not KeyCaseInsensitive) then
                    RowFound := ScanRowKey(True);
                  if RowFound then
                  begin
                    // every owner carrying this key gets its own instance:
                    // relation values are owned by their entity, sharing
                    // one would double-free
                    if KeyCaseInsensitive then
                    begin
                      if KeyMapCI.Find(RowOwnerKey, OwnerPos) then
                        DistributeRefBlock(KeyMapCI, OwnerPos, True);
                    end
                    else
                    begin
                      if KeyMap.Find(RowOwnerKey, OwnerPos) then
                        DistributeRefBlock(KeyMap, OwnerPos, False)
                      else if KeyMapCI.Find(RowOwnerKey, OwnerPos) then
                        DistributeRefBlock(KeyMapCI, OwnerPos, True);
                    end;
                  end;
                end;
              end;

            rtOneToMany, rtManyToMany:
              begin
                // One-to-many groups by the target's foreign key column;
                // many-to-many by the mapping key, which BuildJoinSelectIn
                // selects as the FIRST result column under the
                // dBatchOwnerKeyField name, so FindField resolves to it
                // even when the target table carries a column of the same
                // name (the driver renames the later duplicate, not ours).
                if RelInfo.RelationType = rtOneToMany then
                  DistrColumn := RelInfo.ForeignKey
                else
                  DistrColumn := dBatchOwnerKeyField;
                FkField := TempQuery.Fields.FindField(DistrColumn);
                if FkField = nil then
                  raise EdOpf.CreateFmt('Column "%s" not found in the result set of relation "%s".',
                    [DistrColumn, ARelationName]);
                if RelInfo.RelationType = rtManyToMany then
                begin
                  // The mapping-key helper column must not feed the entity
                  // fill (the owner key is not the row's data), but a
                  // same-named published property of the target must still
                  // receive its own row value: the driver renames the
                  // target's duplicate column (d_owner_key_1, ...) while
                  // ours keeps the plain name, so remap only those renamed
                  // duplicates to the property.
                  HelperIdx := TempQuery.Fields.IndexOf(FkField);
                  Resolved[HelperIdx] := nil;
                  KeyProp := GetPropInfo(RelInfo.TargetClass, dBatchOwnerKeyField);
                  if KeyProp <> nil then
                    for I := 0 to TempQuery.Fields.Count - 1 do
                      if (I <> HelperIdx) and
                        IsRenamedHelperField(TempQuery.Fields[I].FieldName) then
                        Resolved[I] := KeyProp;
                end;

                TempQuery.First;
                while not TempQuery.EOF do
                begin
                  if not FkField.IsNull then
                  begin
                    RowOwnerKey := FkField.AsString;
                    // Exact owners first; the case-insensitive fallback
                    // covers databases whose key collation matched a
                    // differently spelled stored key to a requested one,
                    // keeping the batch aligned with the single-entity
                    // LoadRelation's server-side comparison. With the
                    // caller opting into case-insensitive keys the single
                    // pass already pairs collation-equivalent spellings,
                    // so every equivalent owner shares the fetched rows.
                    if KeyCaseInsensitive then
                    begin
                      if KeyMapCI.Find(RowOwnerKey, OwnerPos) then
                        DistributeBlock(KeyMapCI, OwnerPos, True);
                    end
                    else
                    begin
                      if KeyMap.Find(RowOwnerKey, OwnerPos) then
                        DistributeBlock(KeyMap, OwnerPos, False)
                      else if KeyMapCI.Find(RowOwnerKey, OwnerPos) then
                        DistributeBlock(KeyMapCI, OwnerPos, True);
                    end;
                  end;
                  TempQuery.Next;
                end;
              end;
          end;

          TempQuery.Close;
          Inc(ChunkStart, ChunkSize);
        end;
      finally
        TempQuery.Free;
      end;

      // The batch replaces the per-entity lazy load: later LoadRelation
      // calls must not re-query for these entities.
      for I := 0 to KeyMap.Count - 1 do
        GetRelationalEntity(T3(KeyMap.Objects[I])).MarkRelationLoaded(ARelationName);
    end;
  finally
    KeyMap.Free;
    KeyMapCI.Free;
    UniqueKeys.Free;
  end;
end;

function TdGRelationalOpf.LoadWith(AEntities: TEntities;
  const ARelationNames: array of string; AParams: TObject;
  const ACondition: string): Boolean;
var
  Relations: TdRelationList;
  Rels: array of TdRelationInfo;
  Legs: array of TdEagerJoinLeg;
  TargetTableName: string;
  TargetKeys: TStrings;
  ChildResolved: array of TdFieldProps;
  ChildFieldIdx: array of array of Integer;
  ChildKeyFields: array of TField;
  PkFields: array of TField;
  ParentResolved: TdFieldProps;
  SavedResolved: TdFieldProps;
  ParentColumns: string;
  OrderColumns: string;
  Seen: TStringList;
  AttachedKeys: TStringList;
  ExpectedAliases: array of string;
  ExpectedColumns: array of string;
  Parent: T3;
  Rel: TdRelationalEntity;
  Child: TObject;
  RowKey: string;
  AttachKey: string;
  Tuple: string;
  Column: string;
  Rest: string;
  Idx: Integer;
  KeyIdx: Integer;
  I, J, K, R: Integer;
  RowHasNull: Boolean;
  Tracked: TObject;
  ChildKey: string;
  KeyProp: PPropInfo;
  KeyField: TField;

  // Comma-separated list of AClass' published property names (the columns
  // the join leg selects and dGetFields fills), lowercased like
  // TdGSelectBuilder.MakeFields lowercases the parent columns. A procedure
  // instead of a function: FPC rejects a second function result inside a
  // generic method (Duplicate identifier $result)
  procedure PublishedColumns(AClass: TClass; out AColumns: string);
  var
    Props: PPropList;
    Count, K: Integer;
  begin
    AColumns := '';
    Count := GetPropList(PTypeInfo(AClass.ClassInfo), Props);
    try
      for K := 0 to Pred(Count) do
      begin
        if AColumns <> '' then
          AColumns := AColumns + ',';
        AColumns := AColumns + LowerCase(Props^[K]^.Name);
      end;
    finally
      if Assigned(Props) then
        FreeMem(Props);
    end;
  end;

begin
  if AEntities = nil then
    raise EdOpf.Create('Entity list must not be nil.');
  if Length(ARelationNames) < 1 then
    raise EdOpf.Create('At least one relation name is required.');
  // A repeated name would join the same table twice under one alias
  for I := 1 to High(ARelationNames) do
    for J := 0 to Pred(I) do
      if ARelationNames[I] = ARelationNames[J] then
        raise EdOpf.CreateFmt('Relation "%s" is listed twice in the eager load.',
          [ARelationNames[I]]);

  CheckTableName;
  if FTable.PrimaryKeys.Count < 1 then
    raise EdOpf.CreateFmt('Table "%s" declares no primary keys: the eager load deduplicates parent rows by them.',
      [FTable.Name]);

  // LoadWith has no entity instances to ask for the relation map: it comes
  // from the class metadata (built once per class by TdMetadataRegistry),
  // which requires the entity class to inherit TdRelationalEntity - the
  // per-instance Supports() of the other loaders cannot run without an
  // instance
  if not T3.InheritsFrom(TdRelationalEntity) then
    raise EdOpf.CreateFmt('Entity "%s" does not support relations', [T3.ClassName]);
  Relations := TdMetadataRegistry.RelationsOf(T3);

  SetLength(Rels, Length(ARelationNames));
  SetLength(Legs, Length(ARelationNames));
  for I := 0 to High(ARelationNames) do
  begin
    Rels[I] := Relations.FindByProperty(ARelationNames[I]);
    if Rels[I] = nil then
      raise EdOpf.CreateFmt('Relation "%s" not found in entity "%s"',
        [ARelationNames[I], T3.ClassName]);
    // A single LEFT JOIN leg pairs the parent with the joined rows of one
    // table; all of HasMany, HasOne and BelongsTo have exactly that shape
    // (a BelongsTo leg joins ON the target's key column = the owner's
    // reference column, the declaration's own sides) - only BelongsToMany
    // has none, the batch loader is its one-query path
    if not (Rels[I].RelationType in [rtOneToMany, rtOneToOne, rtManyToOne]) then
      raise EdOpf.CreateFmt('Relation "%s" cannot be eager-joined: load it with LoadRelationForList.',
        [ARelationNames[I]]);
    // The eager path is metadata-driven end to end: the children are
    // built through the typed class reference (TClass.Create would
    // static-bind TObject.Create in FPC and skip a virtual constructor's
    // initialization) and identified by their configured key columns,
    // which only the class metadata knows
    if not Rels[I].TargetClass.InheritsFrom(TdRelationalEntity) then
      raise EdOpf.CreateFmt('Target "%s" of relation "%s" is not a relational entity: eager loading needs TdRelationalEntity targets.',
        [Rels[I].TargetClass.ClassName, ARelationNames[I]]);

    TargetTableName := Rels[I].TargetTableName;
    if TargetTableName.IsEmpty then
      TargetTableName := GetTableNameForClass(Rels[I].TargetClass);
    Legs[I].PropertyName := Rels[I].PropertyName;
    Legs[I].TableName := TargetTableName;
    Legs[I].KeyColumn := Rels[I].ForeignKey;
    Legs[I].ParentKeyColumn := Rels[I].LocalKey;
    // The child columns the leg selects: the target's published properties,
    // exactly what dGetFields fills. A target without published properties
    // has nothing to select and nothing to fill
    PublishedColumns(Rels[I].TargetClass, Legs[I].Columns);
    if Legs[I].Columns = '' then
      raise EdOpf.CreateFmt('Target entity "%s" of relation "%s" publishes no fields to select.',
        [Rels[I].TargetClass.ClassName, ARelationNames[I]]);
    // The join key is a table column, not necessarily a published property
    // of the target (the lazy path reads it from SELECT *): project it
    // even when no property will receive it - the loader needs the aliased
    // field to tell a child row from an empty join miss
    if Pos(',' + LowerCase(Rels[I].ForeignKey) + ',', ',' + Legs[I].Columns + ',') = 0 then
      Legs[I].Columns := Legs[I].Columns + ',' + LowerCase(Rels[I].ForeignKey);
    // The child identity of the split needs the target's database key
    // columns: two target rows that agree on every published value (the
    // target does not even publish its key) must not collapse into one
    // attached child. The key columns come from the target's class
    // metadata (the target is relational, checked above)
    TargetKeys := TdMetadataRegistry.MetadataFor(Rels[I].TargetClass).PrimaryKeys;
    for J := 0 to Pred(TargetKeys.Count) do
      if Pos(',' + LowerCase(TargetKeys[J]) + ',', ',' + Legs[I].Columns + ',') = 0 then
        Legs[I].Columns := Legs[I].Columns + ',' + LowerCase(TargetKeys[J]);
  end;

  // Parent columns follow the List convention (the published properties of
  // T3); the builder emits them table-qualified, because the JOIN legs
  // bring tables that may carry same-named columns. The relation SQL path
  // works without quoting, see TdRelationSelectBuilder
  TSelectBuilder.MakeFields(FTable, ParentColumns, True, '');
  // The split reads every primary key column even when the table
  // configuration filters it out of the projection (WatchedFields/
  // IgnoredFields): the row identity outweighs what the fill hydrates,
  // so the missing keys are added to the select list
  for I := 0 to Pred(FTable.PrimaryKeys.Count) do
    if Pos(',' + LowerCase(FTable.PrimaryKeys[I]) + ',', ',' + ParentColumns + ',') = 0 then
      ParentColumns := ParentColumns + ',' + LowerCase(FTable.PrimaryKeys[I]);
  // Parents stream back in primary key order; every key column is
  // qualified with the table name because the child tables carry
  // same-named columns
  OrderColumns := '';
  for I := 0 to Pred(FTable.PrimaryKeys.Count) do
  begin
    if OrderColumns <> '' then
      OrderColumns := OrderColumns + ',';
    OrderColumns := OrderColumns + FTable.Name + '.' + FTable.PrimaryKeys[I];
  end;

  SetSql(TdRelationSelectBuilder.BuildEagerSelect(FTable.Name, ParentColumns, Legs));
  // the caller's condition sits before the sort, and the parents stream
  // back in primary key order - the statement tail is the loader's (the
  // builder stops after the JOINs), every key column is qualified with the
  // table name because the child tables carry same-named columns
  if ACondition <> '' then
    FQuery.SQL.Add('where ' + ACondition);
  FQuery.SQL.Add('order by ' + OrderColumns);
  if Assigned(AParams) then
    dSetParams(AParams, FQuery.Params, FQuery.UseUtf8);
  FQuery.Open;
  Result := FQuery.Count > 0;
  if not Result then
    Exit;
  // a session's parents are the map's instances: the caller's list must
  // not free them with itself, like the List path (PopulateEntities)
  if IdentityMap <> nil then
    AEntities.FreeObjects := False;

  // One RTTI mapping per result set for the parents (aliased child columns
  // resolve to nil - no parent property carries the d_<relation> prefix,
  // that is the alias convention) and one per relation for the children
  // (prefix stripped, matched like dResolveFields matches)
  ParentResolved := dResolveFields(T3, FQuery.Fields);

  SetLength(PkFields, FTable.PrimaryKeys.Count);
  for I := 0 to High(PkFields) do
  begin
    PkFields[I] := FQuery.Fields.FindField(FTable.PrimaryKeys[I]);
    if PkFields[I] = nil then
      raise EdOpf.CreateFmt('Column "%s" not found in the result set of the eager load.',
        [FTable.PrimaryKeys[I]]);
  end;

  SetLength(ChildResolved, Length(Rels));
  SetLength(ChildFieldIdx, Length(Rels));
  SetLength(ChildKeyFields, Length(Rels));
  for R := 0 to High(Rels) do
  begin
    SetLength(ChildResolved[R], FQuery.Fields.Count);
    SetLength(ChildFieldIdx[R], FQuery.Fields.Count);
    // The select list is built from the legs, so the field names a
    // relation emits are known exactly: match by the full alias. A
    // prefix check would misfile a sibling relation whose name shares
    // the prefix (d_Orders vs d_Orders_Archive), its values would bleed
    // into this relation's child identity
    SetLength(ExpectedAliases, 0);
    SetLength(ExpectedColumns, 0);
    KeyIdx := -1;
    Rest := Legs[R].Columns;
    while Rest <> '' do
    begin
      J := Pos(',', Rest);
      if J = 0 then
      begin
        Column := Rest;
        Rest := '';
      end
      else
      begin
        Column := Copy(Rest, 1, Pred(J));
        Delete(Rest, 1, J);
      end;
      Column := Trim(Column);
      SetLength(ExpectedAliases, Length(ExpectedAliases) + 1);
      SetLength(ExpectedColumns, Length(ExpectedColumns) + 1);
      // the names the builder emitted: past the alias length limit a
      // column's alias carries its position in the leg's list
      ExpectedAliases[High(ExpectedAliases)] :=
        TdRelationSelectBuilder.EagerColumnAlias(Rels[R].PropertyName, Column,
          R, High(ExpectedAliases));
      ExpectedColumns[High(ExpectedColumns)] := Column;
      if SameText(Column, Rels[R].ForeignKey) then
        KeyIdx := High(ExpectedAliases);
    end;
    J := 0;
    for I := 0 to Pred(FQuery.Fields.Count) do
      for K := 0 to High(ExpectedAliases) do
        if SameText(FQuery.Fields[I].FieldName, ExpectedAliases[K]) then
        begin
          Column := ExpectedColumns[K];
          ChildResolved[R][I] := GetPropInfo(PTypeInfo(Rels[R].TargetClass.ClassInfo), Column);
          // the child's projected columns are its identity for the split
          // (see the attach loop below)
          ChildFieldIdx[R][J] := I;
          Inc(J);
        end;
    SetLength(ChildFieldIdx[R], J);
    // The join key was projected into the leg's column list (see the
    // legs above): the field that tells a child row from an empty join
    // miss is one of the expected ones
    if KeyIdx < 0 then
      raise EdOpf.CreateFmt('Column "%s" not found in the result set of relation "%s".',
        [Rels[R].ForeignKey, ARelationNames[R]]);
    ChildKeyFields[R] := FQuery.Fields.FindField(ExpectedAliases[KeyIdx]);
    if ChildKeyFields[R] = nil then
      raise EdOpf.CreateFmt('Column "%s" not found in the result set of relation "%s".',
        [ExpectedAliases[KeyIdx], ARelationNames[R]]);
  end;

  Seen := TStringList.Create;
  AttachedKeys := TStringList.Create;
  try
    // Parent keys compare exactly (SQLite TEXT, PostgreSQL, ...), like the
    // List identity they replace; the same settings for the attached-child
    // bookkeeping below
    Seen.CaseSensitive := True;
    Seen.Sorted := True;
    Seen.Duplicates := dupIgnore;
    AttachedKeys.CaseSensitive := True;
    AttachedKeys.Sorted := True;
    AttachedKeys.Duplicates := dupIgnore;
    FQuery.First;
    while not FQuery.EOF do
    begin
      // The parent of the row, deduplicated by its primary key: the LEFT
      // JOIN repeats the parent columns once per child row. Rows with a
      // NULL key have no identity and are skipped (nothing to attach a
      // child to, and they would duplicate on every child row). Key
      // components are length-prefixed, so the framing cannot be faked by
      // a component holding the delimiter: the composite key ('a', 'b')
      // and the single key 'a<delimiter>b' stay distinct
      RowKey := '';
      RowHasNull := False;
      for I := 0 to High(PkFields) do
        if PkFields[I].IsNull then
        begin
          RowHasNull := True;
          Break;
        end
        else
        begin
          Column := PkFields[I].AsString;
          RowKey := RowKey + IntToStr(Length(Column)) + ':' + Column;
        end;
      if not RowHasNull then
      begin
        if Seen.Find(RowKey, Idx) then
          Parent := T3(Seen.Objects[Idx])
        else
        begin
          // cross-load identity: a parent the session already tracks comes
          // back (refilled from this row below), a fresh one is created
          // and tracked - the map owns it, AEntities does not (the list
          // was turned non-owning for the session)
          Parent := nil;
          Tracked := nil;
          if IdentityMap <> nil then
          begin
            Tracked := IdentityMap.FindInstance(T3, RowKey);
            if Tracked <> nil then
              Parent := T3(Tracked);
          end;
          if Parent = nil then
            Parent := T3.Create;
          try
            // Hydrate through the virtual GetFields like List does, so an
            // OPF subclass override keeps working on eager parents; the
            // resolved mapping is published to the hook the same way
            // PopulateEntities publishes one. On a map hit this refills
            // the tracked instance - row wins state
            SavedResolved := FResolvedFields;
            FResolvedFields := ParentResolved;
            try
              GetFields(Parent);
            finally
              FResolvedFields := SavedResolved;
            end;
          except
            if Tracked = nil then
              Parent.Free; // a hit belongs to the map, a fresh one dies here
            raise;
          end;
          if (IdentityMap <> nil) and (Tracked = nil) then
            IdentityMap.TrackInstance(T3, RowKey, Parent);
          AEntities.Add(Parent);
          Seen.AddObject(RowKey, Parent);
          // HasMany parents get their list right away, so child rows can
          // append while streaming and parents without rows keep an empty
          // list instead of nil, like LoadRelation. Non-owning under a
          // session's identity map (the map owns the children); on a
          // reloaded parent SetRelationValue replaces the previous load's
          // list - the instances themselves stay with the map. A HasOne
          // or BelongsTo value is dropped as well: the rows of this load
          // refill it the way they fill a fresh parent, so a reloaded
          // parent does not keep the previous load's child. The child is
          // entity-owned, so it dies here; the parent is marked loaded
          // below either way, and no lazy load would repair a stale value
          // - a target that is gone leaves the relation empty
          Rel := TdRelationalEntity(Parent);
          for R := 0 to High(Rels) do
            if Rels[R].RelationType = rtOneToMany then
              Rel.SetRelationValue(Rels[R].PropertyName, TObjectList.Create(IdentityMap = nil))
            else
              Rel.SetRelationValue(Rels[R].PropertyName, nil);
        end;

        // The children of the row: the JOIN already paired them with this
        // parent, no key matching is needed. With more than one relation
        // the LEFT JOIN legs multiply the parent's rows - every
        // combination of one child per relation arrives as its own result
        // row - so a (relation, child values) pair already attached to
        // this parent is a Cartesian repeat, not another child: skip it.
        // The set is keyed by the parent's framed key: the sorted Seen
        // list shifts indexes when a later parent sorts before an earlier
        // one (a string key 'abc' precedes 'b' in SQL but not in the
        // length-prefixed encoding), so indexes are no identity. The
        // child tuple includes the target's key columns (projected from
        // the class metadata), so distinct target rows are told apart
        // even when their published values coincide
        Rel := TdRelationalEntity(Parent);
        for R := 0 to High(Rels) do
          if not ChildKeyFields[R].IsNull then
          begin
            Tuple := '';
            for I := 0 to High(ChildFieldIdx[R]) do
              if FQuery.Fields[ChildFieldIdx[R][I]].IsNull then
                Tuple := Tuple + 'N:'
              else
              begin
                Column := FQuery.Fields[ChildFieldIdx[R][I]].AsString;
                Tuple := Tuple + IntToStr(Length(Column)) + ':' + Column;
              end;
            AttachKey := RowKey + '|' + IntToStr(R) + '|' + Tuple;
            if Rels[R].RelationType = rtOneToMany then
            begin
              if AttachedKeys.Find(AttachKey, J) then
                Continue; // Cartesian repeat of an already attached child
              AttachedKeys.Add(AttachKey);
            end;
            if Rels[R].RelationType = rtOneToMany then
            begin
              // The identity key frames only the target's key columns:
              // the attach tuple holds every projected column and would
              // miss a row whose non-key value changed between two loads.
              // A key column is told by its resolved property (per
              // relation, see ChildResolved); a target that does not
              // publish its key stays unidentified - the map then only
              // owns the instance, without a lookup entry
              ChildKey := '';
              if IdentityMap <> nil then
              begin
                TargetKeys := TdMetadataRegistry.MetadataFor(
                  Rels[R].TargetClass).PrimaryKeys;
                for J := 0 to Pred(TargetKeys.Count) do
                begin
                  KeyProp := GetPropInfo(PTypeInfo(Rels[R].TargetClass.ClassInfo),
                    TargetKeys[J]);
                  if KeyProp = nil then
                  begin
                    // a composite key whose class does not publish every
                    // component cannot identify the row: a key built from
                    // the rest would merge distinct rows into one tracked
                    // instance (the later row overwriting the earlier's
                    // values) - treat the row as unidentified, like a row
                    // whose key column is missing or NULL
                    ChildKey := '';
                    Break;
                  end;
                  KeyField := nil;
                  for I := 0 to Pred(FQuery.Fields.Count) do
                    if ChildResolved[R][I] = KeyProp then
                    begin
                      KeyField := FQuery.Fields[I];
                      Break;
                    end;
                  if (KeyField = nil) or KeyField.IsNull then
                  begin
                    ChildKey := ''; // the row has no identity
                    Break;
                  end;
                  ChildKey := ChildKey + dFrameKeyComponent(KeyField.AsString);
                end;
              end;
              // RelatedRowInstance dispatches the virtual constructor, see
              // CreateTarget - a plain TClass.Create would skip it. The
              // key above is the child's identity as framed here, an
              // empty one included: the helper must not derive one from
              // the joined field set, where the parent's key column
              // would answer for the child's
              Child := RelatedRowInstance(Rels[R].TargetClass,
                FQuery.Fields, ChildResolved[R], ChildKey, True);
              TObjectList(Rel.GetRelationValue(Rels[R].PropertyName)).Add(Child);
            end
            else
            begin
              // a HasOne or BelongsTo target stays owned by the entity
              // (SetRelationValue frees it), so it is not tracked; the
              // first matching row wins, like the single-entity LoadRelation
              // reading one record. The relation was emptied when the
              // parent was first met, so on a reloaded parent this is the
              // child replacing the previous load's one; SetRelationValue
              // frees the stored value, so the surplus duplicates (the
              // Cartesian repeats) are dropped here instead
              Child := TdRelationalEntityClass(Rels[R].TargetClass).Create;
              try
                dGetFields(Child, FQuery.Fields, ChildResolved[R], FQuery.UseUtf8);
              except
                Child.Free;
                raise;
              end;
              if Rel.GetRelationValue(Rels[R].PropertyName) = nil then
                Rel.SetRelationValue(Rels[R].PropertyName, Child)
              else
                Child.Free;
            end;
          end;
      end;
      FQuery.Next;
    end;

    // The eager load replaces the per-entity lazy load for the parents it
    // created: later LoadRelation calls must not re-query
    for I := 0 to Pred(Seen.Count) do
      for R := 0 to High(Rels) do
        TdRelationalEntity(Seen.Objects[I]).MarkRelationLoaded(Rels[R].PropertyName);
  finally
    AttachedKeys.Free;
    Seen.Free;
  end;
end;

function TdGRelationalOpf.GetRelatedObject(AEntity: T3; const ARelationName: string): TObject;
var
  RelEntity: IdRelationalEntity;
begin
  Result := nil;
  if not IsRelationalEntity(AEntity) then
    Exit;

  RelEntity := GetRelationalEntity(AEntity);

  // Try to load if not loaded yet
  LoadRelation(AEntity, ARelationName);

  Result := RelEntity.GetRelationValue(ARelationName);
end;

function TdGRelationalOpf.GetRelatedObjectList(AEntity: T3; const ARelationName: string): TObjectList;
var
  RelEntity: IdRelationalEntity;
  RelObj: TObject;
begin
  Result := TObjectList.Create(False); // Doesn't own objects

  if not IsRelationalEntity(AEntity) then
    Exit;

  RelEntity := GetRelationalEntity(AEntity);

  // Try to load if not loaded yet
  LoadRelation(AEntity, ARelationName);

  RelObj := RelEntity.GetRelationValue(ARelationName);
  if (RelObj <> nil) and (RelObj is TObjectList) then
  begin
    Result.Free;
    Result:=TObjectList.Create(False);
    Result.Assign(TObjectList(RelObj));
  end;
end;

procedure TdGRelationalOpf.SaveWithRelations(AEntity: T3);
var
  RelEntity: IdRelationalEntity;
  RelInfo: TdRelationInfo;
  RelObj: TObject;
  RelList: TObjectList;
  SyncTarget: TLinkSyncTarget;
  I, J: Integer;
  K: string;
begin
  if not IsRelationalEntity(AEntity) then
  begin
    // a plain entity has no relations to walk: it saves like Save does
    if FTable.PrimaryKeys.Count > 0 then
    begin
      K := GetKeyPropValue(AEntity, FTable.PrimaryKeys[0]);
      if (K = '') or (K = '0') then
        Add(AEntity)
      else
        Modify(AEntity);
    end
    else
      Add(AEntity);
    Exit;
  end;

  RelEntity := GetRelationalEntity(AEntity);

  // The key-propagation contract of the whole graph holds before
  // everything else of this call, the first SQL included: the BelongsTo
  // targets of the walk below save before the owner, and a refusal
  // arriving after their inserts would leave rows behind
  CheckPropagationProperties(RelEntity, AEntity);

  // The pending-table rule of the whole graph holds BEFORE anything of
  // this call is queued: the refusal a child's second relation would
  // raise used to fire mid-walk, with the earlier relations of the very
  // same call (the BelongsTo targets, the owner itself) already in the
  // queue - the next Flush wrote half the graph of a failed save
  CheckPendingWriteTables(RelEntity);

  // The BelongsTo targets save first: a new one is inserted with its
  // generated key read back (at Flush in the deferred mode), so the
  // owner's reference property can take it into the owner write that
  // follows. The propagation into the still-unset reference property is
  // the write target's job (TdRelatedWriteTarget.PropagateOwnerReferences).
  // HasOne
  // targets hold the OWNER's key in their own foreign-key property, so
  // they wait for the owner write below - they save with the to-many
  // children, whose shape they share
  for I := 0 to RelEntity.GetRelations.Count - 1 do
  begin
    RelInfo := RelEntity.GetRelations[I];
    if RelInfo.RelationType <> rtManyToOne then
      Continue;
    RelObj := RelEntity.GetRelationValue(RelInfo.PropertyName);
    if RelObj = nil then
      Continue;
    SaveChild(RelInfo, RelObj, AEntity);
  end;

  // First save the main entity. TdGTable always populates PrimaryKeys with
  // the default key, so decide by the entity's key value instead: an unset
  // key (empty or 0) is a new row to insert, any other value is an update.
  if FTable.PrimaryKeys.Count > 0 then
  begin
    K := GetKeyPropValue(AEntity, FTable.PrimaryKeys[0]);
    if (K = '') or (K = '0') then
      Add(AEntity)
    else
      Modify(AEntity);
  end
  else
    Add(AEntity);

  // The HasOne targets and the to-many children save after the owner: its
  // key (read back when the owner row was new) travels into their unset
  // foreign-key properties. Children absent from a loaded list are never
  // deleted - the call saves, it does not reconcile. A BelongsToMany
  // relation syncs its link table after its targets saved: missing pairs
  // are added, surplus pairs are removed per pair, existing ones are
  // never touched (the semantics of Django's .set()); a relation whose
  // value is nil syncs nothing
  for I := 0 to RelEntity.GetRelations.Count - 1 do
  begin
    RelInfo := RelEntity.GetRelations[I];
    // the BelongsTo relations were saved above, their single values are
    // not this loop's business; HasOne belongs HERE - its children carry
    // the owner's key, which only exists after the owner write
    if not (RelInfo.RelationType in [rtOneToMany, rtManyToMany, rtOneToOne]) then
      Continue;
    RelObj := RelEntity.GetRelationValue(RelInfo.PropertyName);
    if RelObj = nil then
      Continue;
    case RelInfo.RelationType of
      rtOneToOne:
        SaveChild(RelInfo, RelObj, AEntity);
      rtOneToMany, rtManyToMany:
        begin
          if not (RelObj is TObjectList) then
            raise EdOpf.CreateFmt('Relation "%s" of "%s" holds no object list: a to-many relation saves a list.',
              [RelInfo.PropertyName, AEntity.ClassName]);
          RelList := TObjectList(RelObj);
          for J := 0 to RelList.Count - 1 do
            if RelList[J] <> nil then
              SaveChild(RelInfo, RelList[J], AEntity);
          if RelInfo.RelationType = rtManyToMany then
          begin
            if (WorkQueue <> nil) and WorkQueue.GetDeferred then
              QueueLinkSync(RelInfo, AEntity)
            else
            begin
              SyncTarget := TLinkSyncTarget.Create(Connection, Query.UseUtf8,
                AEntity, RelInfo.PropertyName);
              try
                SyncTarget.RunSyncNow;
              finally
                SyncTarget.Free;
              end;
            end;
          end;
        end;
    end;
  end;
end;

destructor TdGRelationalOpf.Destroy;
var
  I: Integer;
begin
  // the deferred targets die before their entries do: the queued entries
  // call the targets' methods, so every target retires first - the key
  // pairs it registered leave the pending entries and the journal (the
  // owners they name may die with this OPF), and its own entries either
  // drop with it or hand their statement over to the target a surviving
  // pair names - an entry two OPFs share outlives the OPF that queued
  // it when the other OPF's pairs are still on it. The OPF's own
  // entries are dropped by the inherited destructor
  if (FRelatedTargets <> nil) and (WorkQueue <> nil) then
    for I := 0 to Pred(FRelatedTargets.Count) do
      WorkQueue.RetireEntriesOf(FRelatedTargets[I]);
  FreeAndNil(FRelatedTargets);
  inherited Destroy;
end;

procedure TdGRelationalOpf.OwnRelatedTarget(ATarget: TObject);
begin
  if FRelatedTargets = nil then
    FRelatedTargets := TObjectList.Create(True);
  FRelatedTargets.Add(ATarget);
end;

function TdGRelationalOpf.RelatedTargetOf(
  ARelation: TdRelationInfo): TRelatedTarget;
var
  I: Integer;
begin
  Result := nil;
  if FRelatedTargets = nil then
    Exit;
  for I := 0 to Pred(FRelatedTargets.Count) do
    if (FRelatedTargets[I] is TRelatedTarget) and
      TRelatedTarget(FRelatedTargets[I]).FRelation.IsSameDeclaration(
        ARelation) then
      Exit(TRelatedTarget(FRelatedTargets[I]));
end;

procedure TdGRelationalOpf.CheckPendingWriteTables(
  ARelEntity: IdRelationalEntity);
var
  Deferred: Boolean;
  RelInfo: TdRelationInfo;
  RelObj: TObject;
  RelList: TObjectList;
  Map: TStringList;
  I, J: Integer;
begin
  Deferred := (WorkQueue <> nil) and WorkQueue.GetDeferred;
  if not Deferred then
    Exit; // the immediate save writes at once, nothing queues
  // the walk mirrors the save walk's children - the BelongsTo targets
  // first, then the HasOne/HasMany/BelongsToMany values - and decides
  // the table of every child it would queue, without queueing anything
  Map := TStringList.Create;
  try
    for I := 0 to ARelEntity.GetRelations.Count - 1 do
    begin
      RelInfo := ARelEntity.GetRelations[I];
      RelObj := ARelEntity.GetRelationValue(RelInfo.PropertyName);
      if RelObj = nil then
        Continue;
      if RelInfo.RelationType in [rtManyToOne, rtOneToOne] then
        CheckPendingChildTable(RelInfo, RelObj, Map)
      else
      begin
        // a relation whose value is no object list is refused by the
        // save walk itself (with the owner already queued - the shape
        // this walk does not change); the table rule applies to lists
        if not (RelObj is TObjectList) then
          Continue;
        RelList := TObjectList(RelObj);
        for J := 0 to RelList.Count - 1 do
          if RelList[J] <> nil then
            CheckPendingChildTable(RelInfo, RelList[J], Map);
      end;
    end;
  finally
    Map.Free;
  end;
end;

procedure TdGRelationalOpf.CheckPendingChildTable(ARelation: TdRelationInfo;
  AChild: TObject; AMap: TStringList);
var
  CtxObj: TObject;
  PendingTable, ChildTable: string;
  I: Integer;
begin
  ChildTable := ARelation.TargetTable;
  // the entry an earlier call queued for the child carries the pairs of
  // the relations it was queued for: one pending write per entity
  // instance, and a second relation whose declaration resolves to a
  // DIFFERENT table cannot share the entry - its statement would write
  // the pending table or die on a column it does not have
  CtxObj := WorkQueue.WriteContextOf(AChild);
  if CtxObj <> nil then
    for I := 0 to Pred(TdKeyPropagationContext(CtxObj).Pairs.Count) do
    begin
      PendingTable :=
        TdKeyPropagationContext(CtxObj).Pairs[I].Relation.TargetTable;
      if not SameText(PendingTable, ChildTable) then
        raise EdOpf.CreateFmt(
          'SaveWithRelations: relation "%s" saves "%s" into table "%s", ' +
          'but the entity is already queued for a write into "%s" - one ' +
          'pending write serves one table; save the two relations in ' +
          'separate flushes.',
          [ARelation.PropertyName, AChild.ClassName,
           ChildTable, PendingTable]);
    end;
  // the relations of this very call that save the same child must
  // resolve to one table as well: the call raises here, before its
  // first relation registered anything
  for I := 0 to Pred(AMap.Count) do
    if AMap.Objects[I] = AChild then
    begin
      if not SameText(AMap.Strings[I], ChildTable) then
        raise EdOpf.CreateFmt(
          'SaveWithRelations: relation "%s" saves "%s" into table "%s", ' +
          'but the same save already queues the entity for a write into ' +
          '"%s" - one pending write serves one table; save the two ' +
          'relations in separate flushes.',
          [ARelation.PropertyName, AChild.ClassName,
           ChildTable, AMap.Strings[I]]);
      Exit;
    end;
  AMap.AddObject(ChildTable, AChild);
end;

procedure TdGRelationalOpf.CheckPropagationProperties(
  ARelEntity: IdRelationalEntity; AOwner: TObject);
var
  RelInfo: TdRelationInfo;
  RelObj: TObject;
  I, J: Integer;

  // The key the propagation READS: the holder class must publish a
  // property of the declaration's name, of a kind dKeyPropValue reads -
  // the key vocabulary - and one it can READ (a property without a
  // getter or a field makes GetOrdProp/GetStrProp raise EPropertyError
  // in the middle of the save). An unset value is no refusal here: ''
  // and '0' and a nil wrapper are the legitimate no-key states, the
  // read decides at the statement
  procedure RequireReadableKey(AHolderClass: TClass;
    const APropName, AConsequence: string);
  var
    PI: PPropInfo;
  begin
    PI := GetPropInfo(PTypeInfo(AHolderClass.ClassInfo), APropName);
    if PI = nil then
      raise EdOpf.CreateFmt(
        'SaveWithRelations: relation "%s" reads a key by the "%s" ' +
        'property, but "%s" publishes no property of that name - %s; ' +
        'publish the property the declaration names (the name match ' +
        'ignores case).',
        [RelInfo.PropertyName, APropName, AHolderClass.ClassName,
         AConsequence]);
    if not KeyPropSupports(PI) then
      raise EdOpf.CreateFmt(
        'SaveWithRelations: relation "%s" reads a key by the "%s" ' +
        'property of "%s", but the property''s type (%s) carries no ' +
        'key - the propagation serves the integer and AnsiString ' +
        'keys, and the nullable wrappers over them; %s.',
        [RelInfo.PropertyName, APropName, AHolderClass.ClassName,
         PI^.PropType^.Name, AConsequence]);
    // the read goes through the property's getter or field whatever the
    // kind - a nullable wrapper is fetched by GetObjectProp (which
    // raises on a property with no getter no less than GetOrdProp does),
    // a plain key by GetOrdProp/GetStrProp
    if not IsReadableProp(PI) then
      raise EdOpf.CreateFmt(
        'SaveWithRelations: relation "%s" reads a key by the "%s" ' +
        'property of "%s", but the property cannot be read (it ' +
        'publishes neither a getter nor a field) - the read would fail ' +
        'mid-save; %s.',
        [RelInfo.PropertyName, APropName, AHolderClass.ClassName,
         AConsequence]);
  end;

  // The property the propagation WRITES the key into: the actual class
  // of the object receiving the key must publish it (the declaration's
  // class would refuse a subclass child that carries the property and
  // pass a foreign list element that does not), of a kind WriteReference
  // delivers, and for a nullable wrapper the instance must provide the
  // wrapper object to write through. A plain property must be WRITABLE
  // when the propagation would actually write it: SetOrdProp/SetStrProp
  // raise EPropertyError on a property without a setter, and that raise
  // used to land mid-save - the owner row of a HasMany/HasOne already
  // out in the immediate mode, the half-written graph this walk exists
  // to prevent. A read-only property already holding a key never takes
  // a write (the propagation fills unset properties only) and saves on;
  // a nullable wrapper needs no setter of its own - the key travels
  // through the wrapper's Value
  procedure RequireWritableKey(AInstance: TObject;
    const APropName, AConsequence: string);
  var
    PI: PPropInfo;
    W: TObject;
  begin
    PI := GetPropInfo(PTypeInfo(AInstance.ClassInfo), APropName);
    if PI = nil then
      raise EdOpf.CreateFmt(
        'SaveWithRelations: relation "%s" writes a key into the "%s" ' +
        'property, but "%s" publishes no property of that name - %s; ' +
        'publish the property the declaration names (the name match ' +
        'ignores case).',
        [RelInfo.PropertyName, APropName, AInstance.ClassName,
         AConsequence]);
    if not KeyPropSupports(PI) then
      raise EdOpf.CreateFmt(
        'SaveWithRelations: relation "%s" writes a key into the "%s" ' +
        'property of "%s", but the property''s type (%s) carries no ' +
        'key the propagation writes - it serves the integer and ' +
        'AnsiString keys, and the nullable wrappers over them; %s.',
        [RelInfo.PropertyName, APropName, AInstance.ClassName,
         PI^.PropType^.Name, AConsequence]);
    // the propagation READS the property before it writes it - the
    // unset check of PropagateChildForeignKeys/PropagateOwnerReferences
    // decides whether a write goes to it at all - so a property with no
    // getter and no field fails on that read, whatever else it
    // publishes: the wrapper instance of a nullable is fetched through
    // the same getter (GetObjectProp raises no less than GetOrdProp)
    if not IsReadableProp(PI) then
      raise EdOpf.CreateFmt(
        'SaveWithRelations: relation "%s" writes a key into the "%s" ' +
        'property of "%s", but the property cannot be read (it ' +
        'publishes neither a getter nor a field) - the propagation reads ' +
        'a property before it writes it, to find whether it is unset; ' +
        'the read would fail mid-save; %s.',
        [RelInfo.PropertyName, APropName, AInstance.ClassName,
         AConsequence]);
    if IsNullableProp(PI) then
    begin
      // the wrapper instance is fetched through the getter checked
      // above, and the key travels on through the wrapper's own Value -
      // the property needs no setter of its own
      W := GetNullableWrapper(AInstance, PI);
      if W = nil then
        raise EdOpf.CreateFmt(
          'SaveWithRelations: relation "%s" writes a key into the ' +
          '"%s" nullable property of "%s", but the instance holds no ' +
          'wrapper object to write through - the entity owns its ' +
          'wrappers, the lazy getter creates; %s.',
          [RelInfo.PropertyName, APropName, AInstance.ClassName,
           AConsequence]);
    end
    else if not IsWriteableProp(PI) then
    begin
      // the propagation writes an unset property only: one that already
      // holds a key takes no write, read-only or not. The is-set read
      // is safe here - the property is readable, checked above
      if dKeyPropIsSet(AInstance, PI) then
        Exit;
      raise EdOpf.CreateFmt(
        'SaveWithRelations: relation "%s" writes a key into the "%s" ' +
        'property of "%s", but the property is read-only (it publishes ' +
        'no setter) and holds no key yet - the write would fail ' +
        'mid-save, with the owner row already out in the immediate ' +
        'mode; give the property a setter, or publish the key through a ' +
        'nullable wrapper; %s.',
        [RelInfo.PropertyName, APropName, AInstance.ClassName,
         AConsequence]);
    end;
  end;

begin
  // the walk mirrors the save walk's children - the BelongsTo targets
  // first, then the HasOne/HasMany values - and refuses on both ends of
  // the propagation before the first SQL: the property the key is READ
  // by (a typo'd local or foreign key would return no key, the
  // propagation would skip and the row go out without it, the same
  // defect a missing write property is) and the property the key is
  // WRITTEN into. GetPropInfo matches the name ignoring case, so only
  // a property missing altogether refuses: a deliberately assigned key
  // never saves a declaration whose property is absent
  for I := 0 to Pred(ARelEntity.GetRelations.Count) do
  begin
    RelInfo := ARelEntity.GetRelations[I];
    // one fetch for every relation type: a nil relation value carries
    // no intent - nothing saves and nothing propagates, the rule the
    // walk keeps
    RelObj := ARelEntity.GetRelationValue(RelInfo.PropertyName);
    if RelObj = nil then
      Continue;
    case RelInfo.RelationType of
      rtManyToOne:
        begin
          // the saved target's key is read by its own foreign-key
          // property (PropagateOwnerReferences), then lands in the
          // owner's reference property the declaration's local key
          // names - AOwner is that owner itself
          RequireReadableKey(RelObj.ClassType, RelInfo.ForeignKey,
            'the owner would keep no reference to the saved target');
          RequireWritableKey(AOwner, RelInfo.LocalKey,
            'the owner row would keep no reference');
        end;
      rtOneToOne:
        begin
          // the owner's key is read by the local key, then lands in
          // the HasOne value's foreign-key property
          RequireReadableKey(AOwner.ClassType, RelInfo.LocalKey,
            'the row would be written without its owner key');
          RequireWritableKey(RelObj, RelInfo.ForeignKey,
            'the row would be written without its owner key');
        end;
      rtOneToMany:
        begin
          // a to-many value that is no object list is the save walk's
          // own refusal (with the owner already written) - not this
          // one's; an empty list saves no child, nothing to check
          if not (RelObj is TObjectList) then
            Continue;
          if TObjectList(RelObj).Count = 0 then
            Continue;
          RequireReadableKey(AOwner.ClassType, RelInfo.LocalKey,
            'the children would be written without their owner key');
          // each child by its own class: the elements of one list may
          // carry subclasses the declaration's class knows nothing of
          for J := 0 to Pred(TObjectList(RelObj).Count) do
            if TObjectList(RelObj)[J] <> nil then
              RequireWritableKey(TObjectList(RelObj)[J],
                RelInfo.ForeignKey,
                'the row would be written without its owner key');
        end;
    end;
  end;
end;

procedure TdGRelationalOpf.SaveChild(ARelation: TdRelationInfo;
  AChild: TObject; AOwner: T3);
var
  Deferred: Boolean;
  Key: string;
  Pks: TStrings;
  Target: TRelatedTarget;
  Ctx: TdKeyPropagationContext;
  CtxObj: TObject;
begin
  Deferred := (WorkQueue <> nil) and WorkQueue.GetDeferred;
  // the insert-or-update decision by the child's first metadata key - the
  // same '' or '0' rule the main entity's Save makes. The metadata lookup
  // refuses a plain target class by name: a related entity is written
  // over its metadata keys
  Pks := TdMetadataRegistry.MetadataFor(AChild.ClassType).PrimaryKeys;
  if Pks.Count > 0 then
    Key := GetKeyPropValue(AChild, Pks[0])
  else
    Key := '';
  if Deferred then
  begin
    // The pending-table rule held before anything of the call queued
    // (CheckPendingWriteTables, called by SaveWithRelations): the child
    // reaching this point carries one table - its pending write's, this
    // call's earlier relations'. The check itself lives on the save
    // walk, so a refusal can no longer leave the earlier relations of
    // the same save in the queue. One target per relation declaration:
    // a relation whose child was queued before is served by the target
    // the first call created, and the statements it builds write that
    // declaration's own table. The child instance is not a reuse key -
    // it dies with its flush, a new object can take its address, and a
    // target found by the old pointer would write the new save into the
    // old declaration's table
    Target := RelatedTargetOf(ARelation);
    if Target = nil then
    begin
      Target := TRelatedTarget.Create(Connection, Query.UseUtf8,
        IdentityMap, ARelation, FieldQuote);
      OwnRelatedTarget(Target);
    end;
    if (Key = '') or (Key = '0') then
      WorkQueue.EnqueueInsert(AChild, AChild.ClassType, True,
        Target.InsertExecutor, Target)
    else
      // forced: the executor carries the foreign-key propagation, and
      // an unchanged existing child (its values match the snapshot the
      // queue took) would skip its statement and lose the key - the
      // owner's reference or the child's foreign key never lands
      WorkQueue.EnqueueUpdate(AChild, AChild.ClassType, True,
        Target.UpdateExecutor, Target, True);
    // the hand-offs go to the context the entry already carries, and
    // only a fresh one is attached: the pairs of an earlier call (this
    // OPF's or another one's) are already on it, and the one executor
    // of the flush serves them all. Each pair remembers the target that
    // added it: the pairs leave with that target when its OPF is freed
    // before the Flush (IdOpfWorkQueue.RetireEntriesOf). The context
    // dies with the statement that consumed it, so no pair outlives
    // the write it fed
    CtxObj := WorkQueue.WriteContextOf(AChild);
    if CtxObj = nil then
    begin
      Ctx := TdKeyPropagationContext.Create;
      Ctx.Add(ARelation, AOwner, Target);
      WorkQueue.SetWriteContext(AChild, Ctx);
    end
    else
      TdKeyPropagationContext(CtxObj).Add(ARelation, AOwner, Target);
    // the keys need a specific order, and the pair becomes a dependency
    // the Flush honors before it runs: a BelongsTo target's statement
    // must run before its owner's (the owner's statement writes the
    // reference it propagates), a to-many child's after the owner's (it
    // propagates the owner's key). An edge, not a move: ordering one
    // pair cannot break the order an earlier pair established. An entry
    // that is not queued at all (the owner write still ahead of this
    // call, say) registers nothing - the entry the call creates later
    // lands behind the entry this call created, which is the order the
    // pair needs
    if ARelation.RelationType = rtManyToOne then
      WorkQueue.OrderBefore(AChild, AOwner)
    else
      WorkQueue.OrderBefore(AOwner, AChild);
  end
  else
  begin
    // the immediate call owns its context for the duration of the write
    Ctx := TdKeyPropagationContext.Create;
    try
      Target := TRelatedTarget.Create(Connection, Query.UseUtf8,
        IdentityMap, ARelation, FieldQuote);
      try
        Ctx.Add(ARelation, AOwner, Target);
        Target.WriteNow(AChild, (Key = '') or (Key = '0'), Ctx);
      finally
        Target.Free;
      end;
    finally
      Ctx.Free;
    end;
  end;
end;

procedure TdGRelationalOpf.QueueLinkSync(ARelation: TdRelationInfo;
  AOwner: T3);
var
  Target: TLinkSyncTarget;
begin
  Target := TLinkSyncTarget.Create(Connection, Query.UseUtf8, AOwner,
    ARelation.PropertyName);
  OwnRelatedTarget(Target);
  // one delete-kind entry: never dirty-checked, and the delete phase
  // runs after the inserts and the dirty updates of the same Flush - the
  // diff sees the keys the child writes of this call have read back
  WorkQueue.EnqueueDelete(Target, TLinkSyncTarget, False,
    Target.DeleteExecutor, Target);
end;

function TdGRelationalOpf.VisitedKeyOf(AEntity: TObject): string;
var
  Meta: TdClassMetadata;
  I: Integer;
  V: string;
begin
  Result := '';
  if not AEntity.ClassType.InheritsFrom(TdRelationalEntity) then
    Exit;
  Meta := TdMetadataRegistry.MetadataFor(AEntity.ClassType);
  for I := 0 to Pred(Meta.PrimaryKeys.Count) do
  begin
    V := GetKeyPropValue(AEntity, Meta.PrimaryKeys[I]);
    if (V = '') or (V = '0') then
      Exit('');
    Result := Result + dFrameKeyComponent(V);
  end;
  // the class name keeps two classes' identical keys apart
  Result := AEntity.ClassName + '|' + Result;
end;

procedure TdGRelationalOpf.DeleteChild(ARelation: TdRelationInfo;
  AChild: TObject; AOwner: TObject);
var
  Target: TRelatedTarget;
begin
  Target := TRelatedTarget.Create(Connection, Query.UseUtf8, IdentityMap,
    ARelation, FieldQuote);
  if (WorkQueue <> nil) and WorkQueue.GetDeferred then
  begin
    // the target must outlive the call - its executor runs at Flush, in
    // the delete phase, after the entries the deeper rows queued
    OwnRelatedTarget(Target);
    WorkQueue.EnqueueDelete(AChild, AChild.ClassType, True,
      Target.DeleteExecutor, Target);
  end
  else
  begin
    try
      Target.DeleteNow(AChild);
    finally
      Target.Free;
    end;
  end;
end;

procedure TdGRelationalOpf.ClearBelongsToMany(ARelation: TdRelationInfo;
  AOwner: TObject);
var
  Target: TLinkSyncTarget;
begin
  Target := TLinkSyncTarget.Create(Connection, Query.UseUtf8, AOwner,
    ARelation.PropertyName);
  Target.ClearOnly := True;
  if (WorkQueue <> nil) and WorkQueue.GetDeferred then
  begin
    OwnRelatedTarget(Target);
    // one delete-kind entry: the pairs of the owner go at Flush, with the
    // deletes of the rows the walk queued
    WorkQueue.EnqueueDelete(Target, TLinkSyncTarget, False,
      Target.DeleteExecutor, Target);
  end
  else
  begin
    try
      Target.RunClearNow;
    finally
      Target.Free;
    end;
  end;
end;

procedure TdGRelationalOpf.CascadeInto(AEntity: TObject;
  AVisited: TStringList);
var
  Meta: TdClassMetadata;
  RelInfo: TdRelationInfo;
  RelEntity: IdRelationalEntity;
  Key, TargetTableName, ParamName, ChildKey: string;
  Q: T2;
  Child: TObject;
  OwnRows: Boolean;
  I, Idx: Integer;
begin
  if not Supports(AEntity, IdRelationalEntity, RelEntity) then
    Exit; // a plain entity carries no relation map: nothing to walk
  // without an identity map every row instance the walk resolves is a
  // fresh one nobody owns: it dies here, once its delete has run (or
  // queued). With a map the instance belongs to the map - tracked or
  // resolved - and the map frees it
  OwnRows := IdentityMap = nil;
  Meta := TdMetadataRegistry.MetadataFor(AEntity.ClassType);
  for I := 0 to Meta.Relations.Count - 1 do
  begin
    RelInfo := Meta.Relations[I];
    case RelInfo.RelationType of
      rtOneToMany, rtOneToOne:
        begin
          // a plain target carries no metadata: its children cannot be
          // identified or deleted by the library - the relation is left
          // to the database's own ON DELETE rules (or the user)
          if not RelInfo.TargetClass.InheritsFrom(TdRelationalEntity) then
            Continue;
          // the rows the database holds behind the foreign key - the
          // lazy loader's own SELECT, not the relation's loaded value
          Key := GetKeyPropValue(AEntity, RelInfo.LocalKey);
          if (Key = '') or (Key = '0') then
            Continue;
          TargetTableName := RelInfo.TargetTableName;
          if TargetTableName.IsEmpty then
            TargetTableName := GetTableNameForClass(RelInfo.TargetClass);
          Q := T2.Create(FConnection);
          try
            Q.SQL.Text := TdRelationSelectBuilder.BuildSelect(TargetTableName,
              RelInfo.ForeignKey, True);
            ParamName := TdRelationSelectBuilder.SelectParamName(RelInfo.ForeignKey);
            Q.Params.CreateParam(ftUnknown, ParamName, ptInput).AsString := Key;
            Q.Open;
            while not Q.EOF do
            begin
              // RelatedRowInstance resolves the row to the identity map's
              // instance when a session tracks it, like every load
              Child := RelatedRowInstance(RelInfo.TargetClass, Q.Fields, nil, '');
              try
                ChildKey := VisitedKeyOf(Child);
                if (ChildKey = '') or (not AVisited.Find(ChildKey, Idx)) then
                begin
                  if ChildKey <> '' then
                    AVisited.Add(ChildKey);
                  // depth first: the rows this child holds go before it
                  CascadeInto(Child, AVisited);
                  DeleteChild(RelInfo, Child, AEntity);
                end;
              finally
                // the walk's own instance dies with its delete stated (or
                // queued - a deferred walk always runs under a session,
                // whose map owns the instances); a row met over two paths
                // was skipped above and dies just the same. The finally
                // keeps that true when the walk or the delete raises - a
                // failed row used to leak its instance out of the walk
                if OwnRows then
                  Child.Free;
              end;
              Q.Next;
            end;
          finally
            Q.Free;
          end;
        end;
      rtManyToMany:
        // a deleted row's links go with it, the target rows live on
        ClearBelongsToMany(RelInfo, AEntity);
      rtManyToOne:
        ; // the referenced rows live on
    end;
  end;
end;

procedure TdGRelationalOpf.DeleteWithCascade(AEntity: T3);
var
  Visited: TStringList;
  K: string;
begin
  // the relations are resolved by the owner's key: an unset one would
  // walk nothing and delete by nothing
  if FTable.PrimaryKeys.Count < 1 then
    raise EdOpf.CreateFmt('Table "%s" declares no primary keys: the cascade resolves its relations by them.',
      [FTable.Name]);
  K := GetKeyPropValue(AEntity, FTable.PrimaryKeys[0]);
  if (K = '') or (K = '0') then
    raise EdOpf.CreateFmt('Entity "%s" carries no key: the cascade resolves its relations by it.',
      [AEntity.ClassName]);

  Visited := TStringList.Create;
  try
    Visited.CaseSensitive := True;
    Visited.Sorted := True;
    Visited.Duplicates := dupIgnore;
    // the owner itself starts guarded, so a relation cycle cannot walk
    // back into it
    K := VisitedKeyOf(AEntity);
    if K <> '' then
      Visited.Add(K);
    CascadeInto(AEntity, Visited);
  finally
    Visited.Free;
  end;
  // the owner's row goes last, through the ordinary Remove: its deferred
  // behavior and identity-map eviction included
  Remove(AEntity);
end;

{ TdGRelationalEntityOpf }

destructor TdGRelationalEntityOpf.Destroy;
begin
  FRelEngine.Free;
  inherited Destroy;
end;

function TdGRelationalEntityOpf.RelEngine: TEngine;
begin
  // One engine per facade instead of a fresh OPF per call; rebuilt only
  // when the table is replaced (SetTable), because the per-call engines
  // it replaces always picked up the current table name. The rest of the
  // facade's table configuration is copied over on every call: the
  // callers configure the facade's table (primary keys, ignored and
  // watched fields), and the loaders read them from the engine's own
  // table object - LoadWith, for one, deduplicates the parent rows by
  // the configured primary keys.
  if FRelEngine = nil then
    // the engine is owned by this facade (Self as the component owner):
    // it dies with the facade even when the facade itself was created
    // with the connection as its owner and the connection dies first
    FRelEngine := TEngine.Create(Self, Connection, Table.Name)
  else if FRelEngine.Table.Name <> Table.Name then
  begin
    FRelEngine.Free;
    FRelEngine := TEngine.Create(Self, Connection, Table.Name);
  end;
  FRelEngine.Table.PrimaryKeys.Assign(Table.PrimaryKeys);
  FRelEngine.Table.IgnoredFields.Assign(Table.IgnoredFields);
  FRelEngine.Table.WatchedFields.Assign(Table.WatchedFields);
  // The identity map rides along like the table configuration: the
  // session entity OPF received it in its constructor, and every loader
  // call goes through this engine - without the hand-down the session's
  // one-instance-per-row promise would stop at the facade
  FRelEngine.IdentityMap := IdentityMap;
  // The work queue rides along for the engine's writes: SaveWithRelations
  // is an Add/Modify on the engine, and under a deferred session it has to
  // queue there like the facade's own writes. The entries name the engine
  // as their owner, and the engine dies with the facade
  FRelEngine.WorkQueue := WorkQueue;
  // The codec rides along too: every loader fill reads FQuery.UseUtf8 of
  // the OPF the call lands on (dGetFields converts the field strings with
  // it), and the engine's own query defaults to False. Without the
  // hand-down a session facade with UseUtf8 loads relation strings
  // through the raw field values - non-ASCII text arrives as the
  // database driver returned it, not as the facade's codec has it
  FRelEngine.UseUtf8 := UseUtf8;
  Result := FRelEngine;
end;

function TdGRelationalEntityOpf.IsRelationalEntity: Boolean;
begin
  Result := Supports(FEntity, IdRelationalEntity);
end;

function TdGRelationalEntityOpf.GetRelationalEntity: IdRelationalEntity;
begin
  if not Supports(FEntity, IdRelationalEntity, Result) then
    raise EdOpf.CreateFmt('Entity "%s" does not support relations', [FEntity.ClassName]);
end;

procedure TdGRelationalEntityOpf.LoadRelation(const ARelationName: string);
begin
  RelEngine.LoadRelation(FEntity, ARelationName);
end;

procedure TdGRelationalEntityOpf.LoadRelationForEntity(AEntity: T3; const ARelationName: string);
begin
  RelEngine.LoadRelation(AEntity, ARelationName);
end;

procedure TdGRelationalEntityOpf.LoadAllRelations;
begin
  RelEngine.LoadAllRelations(FEntity);
end;

procedure TdGRelationalEntityOpf.LoadAllRelationsForEntity(AEntity: T3);
begin
  RelEngine.LoadAllRelations(AEntity);
end;

procedure TdGRelationalEntityOpf.LoadRelationForList(AEntities: TEntities;
  const ARelationName: string);
begin
  RelEngine.LoadRelationForList(AEntities, ARelationName);
end;

function TdGRelationalEntityOpf.LoadWith(AEntities: TEntities;
  const ARelationNames: array of string; AParams: TObject;
  const ACondition: string): Boolean;
begin
  Result := RelEngine.LoadWith(AEntities, ARelationNames, AParams, ACondition);
end;

function TdGRelationalEntityOpf.GetRelatedObject(const ARelationName: string): TObject;
begin
  Result := GetRelatedObject(FEntity, ARelationName);
end;

function TdGRelationalEntityOpf.GetRelatedObjectForEntity(AEntity: T3; const ARelationName: string): TObject;
begin
  Result := RelEngine.GetRelatedObject(AEntity, ARelationName);
end;

function TdGRelationalEntityOpf.GetRelatedObject(aEntity: T3; const ARelationName: string): TObject;
begin
  Result := RelEngine.GetRelatedObject(aEntity, ARelationName);
end;

function TdGRelationalEntityOpf.GetRelatedObjectList(const ARelationName: string): TObjectList;
begin
  Result := GetRelatedObjectList(FEntity, ARelationName);
end;

function TdGRelationalEntityOpf.GetRelatedObjectList(aEntity: T3; const ARelationName: string): TObjectList;
begin
  Result := RelEngine.GetRelatedObjectList(aEntity, ARelationName);
end;

function TdGRelationalEntityOpf.GetRelatedObjectListForEntity(AEntity: T3; const ARelationName: string): TObjectList;
begin
  Result := RelEngine.GetRelatedObjectList(AEntity, ARelationName);
end;

procedure TdGRelationalEntityOpf.SaveWithRelations;
begin
  RelEngine.SaveWithRelations(FEntity);
end;

procedure TdGRelationalEntityOpf.DeleteWithCascade;
begin
  RelEngine.DeleteWithCascade(FEntity);
end;

{ TdGRelatedObjectHelper }

class function TdGRelatedObjectHelper.SafeCast(AObject: TObject): T;
begin
  if (AObject <> nil) and (AObject is T) then
    Result := T(AObject)
  else
    Result := nil;
end;

class function TdGRelatedObjectHelper.SafeCastList(AList: TObjectList): TdGRelatedObjectHelper.TTypedList;
var
  I: Integer;
  CastedItem: T;
begin
  // Non-owning typed view: the items stay owned by their entity cache
  Result := TTypedList.Create(False);
  if AList = nil then
    Exit;

  for I := 0 to AList.Count - 1 do
  begin
    CastedItem := SafeCast(AList[I]);
    if CastedItem <> nil then
      Result.Add(CastedItem);
  end;
end;

initialization
  InitCriticalSection(MetadataLock);
  InitCriticalSection(RetainedValuesLock);

finalization
  FreeAndNil(TdMetadataRegistry.FInstance);
  FreeAndNil(GRetainedValues);
  DoneCriticalSection(MetadataLock);
  DoneCriticalSection(RetainedValuesLock);

end.
