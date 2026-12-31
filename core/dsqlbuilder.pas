(*
  Duall Sistemas, SQL Builder Classes

  Copyright (C) 2014 Silvio Clecio

  See the file LICENSE.txt, included in this distribution,
  for details about the copyright.

  This library is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
*)

unit dSqlBuilder;

{$i dopf.inc}

interface

uses
  dClasses, dUtils, DB, Variants, FGL, Classes, SysUtils, TypInfo;

type
  EdTable = class(EdException);

  EdSqlBuilder = class(EdException);

  { TdVersionStrings }

  { String list that keeps a version counter in sync with its content:
    TdGTable stamps table configuration changes for the SQL caches. }
  TdVersionStrings = class(TStringList)
  private
    FVersion: PInteger;
  public
    constructor Create(AVersion: PInteger); reintroduce;
  protected
    procedure Changed; override;
  end;

  { TdGTable }

  generic TdGTable<T> = class(TdObject)
  private
    FPrimaryKeys: TStrings;
    FPropCount: Integer;
    FPropList: PPropList;
    FName: string;
    FIgnoredFields: TStrings;
    FWatchedFields: Tstrings;
    FVersion: Integer;
    procedure SetName(const AValue: string);
  public
    constructor Create; virtual;
    destructor Destroy; override;
    property PropCount: Integer read FPropCount;
    property PropList: PPropList read FPropList;
    // Bumped on every change that affects the generated SQL: the table name
    // and the content of the three lists. SQL caches compare it to drop
    // stale statements.
    property Version: Integer read FVersion;
  published
    property Name: string read FName write SetName;
    property PrimaryKeys: TStrings read FPrimaryKeys;
    property IgnoredFields: TStrings read FIgnoredFields;
    property WatchedFields: TStrings read FWatchedFields;
  end;

  { TdSqlBuilder - the abstract root of the statement builders. The
    Boolean of Build has no meaning of its own: every builder names it
    and decides (AIgnoreWildcard, AIgnorePrimaryKeys, AIgnoreProperties,
    AIfNotExists of the CREATE TABLE builder), and a call through this
    base type takes the base default, True. The builders are used
    through their own types, where each flag is what its builder says }
  TdSqlBuilder = class(TdComponent)
  public
    procedure Build(out ASql: string;
      const ACondition: Boolean = True; AFieldQuote: String = ''); virtual; abstract;
  end;

  { TdGSqlBuilder }

  generic TdGSqlBuilder<T> = class(TdSqlBuilder)
  private
    FTable: T;
  protected
    procedure CheckTableName; virtual;
  public
    procedure SetTable(ATable: T);
  end;

  { TdGSelectBuilder }

  generic TdGSelectBuilder<T> = class(specialize TdGSqlBuilder<T>)
  public
    class function MakeFields(ATable: T; out AFields: string;
      const AIgnoreWildcard: Boolean; AFieldQuote: String = ''): Boolean; virtual;
    procedure Build(out ASql: string;
      const AIgnoreWildcard: Boolean = True; AFieldQuote: String = ''); override;
  end;

  { TdGInsertBuilder }

  generic TdGInsertBuilder<T> = class(specialize TdGSqlBuilder<T>)
  public
    class function MakeFields(ATable: T; out AFields, AParams: string;
      const AIgnorePrimaryKeys: Boolean; AFieldQuote: String = ''): Boolean; virtual;
    procedure Build(out ASql: string;
      const AIgnorePrimaryKeys: Boolean = True; AFieldQuote: String = ''); override;
  end;

  { TdGUpdateBuilder }

  generic TdGUpdateBuilder<T> = class(specialize TdGSqlBuilder<T>)
  public
    class function MakeFields(ATable: T; out AFields, AParams: string;
      const AIgnorePrimaryKeys: Boolean; AFieldQuote: String = ''): Boolean; virtual;
    procedure Build(out ASql: string;
      const AIgnorePrimaryKeys: Boolean = True; AFieldQuote: String = ''); override;
  end;

  { TdGDeleteBuilder }

  generic TdGDeleteBuilder<T> = class(specialize TdGSqlBuilder<T>)
  public
    class function MakeParams(ATable: T; out AParams: string;
      const AIgnoreProperties: Boolean; AFieldQuote: String = ''): Boolean; virtual;
    procedure Build(out ASql: string;
      const AIgnoreProperties: Boolean = True; AFieldQuote: String = ''); override;
  end;

  { The structural parts of a CREATE TABLE. TdCreateTableSql renders the
    statement from them - the one rendering point of the family; the defs
    are built from the entity metadata (TdGCreateTableBuilder.MakeTableDef)
    and from the relation metadata (TdMetadataRegistry of dOpfRelations:
    the foreign keys of the BelongsTo declarations, the mapping tables of
    the BelongsToMany ones). A def is plain data: its table names are
    never quoted and must be plain identifiers (the rule of the criteria
    field names - the render refuses anything else), its column names are
    rendered lower case and quoted by AFieldQuote }

  { One column: its name (the property name, rendered lower case), its
    structural kind (TdColumnKind - the SQL type word is the rendering's
    business), NOT NULL when the mapping cannot carry NULL into it, and
    PkInline: the single integer key, the column shape the generated-key
    read-back of Add works over (SQLite assigns it as the rowid alias) -
    never NOT NULL, a NULL insert is how SQLite hands the key out }
  TdColumnDef = record
    Name: string;
    Kind: TdColumnKind;
    NotNull: Boolean;
    PkInline: Boolean;
  end;

  TdColumnDefs = array of TdColumnDef;

  { The referential action of one foreign key; fkNoAction renders no
    clause at all - NO ACTION is the SQL default, a parent with children
    fails loudly instead of cascading or nulling silently }
  TdForeignKeyAction = (fkNoAction, fkRestrict, fkCascade, fkSetNull, fkSetDefault);

  { One foreign key of the table: comma-separated column lists without
    spaces (quoted by AFieldQuote at the render), the referenced table
    (plain identifier, never quoted) and its columns }
  TdForeignKeyDef = record
    Columns: string;
    RefTable: string;
    RefColumns: string;
    OnDelete: TdForeignKeyAction;
    OnUpdate: TdForeignKeyAction;
  end;

  TdForeignKeyDefs = array of TdForeignKeyDef;

  TdTableDef = record
    Name: string;
    Columns: TdColumnDefs;
    // The members of the PRIMARY KEY (a, b) table constraint,
    // comma-separated, in the constraint's own order; empty when the
    // table has no key or the single key is inlined (PkInline)
    PrimaryKeys: string;
    ForeignKeys: TdForeignKeyDefs;
  end;

  { TdCreateTableSql - the one rendering point of CREATE TABLE }

  TdCreateTableSql = class(TdObject)
  public
    // The SQL type words of the structural kinds in the SQLite dialect -
    // the dColumnTypeSql family's map; ckNone answers '' - the builders
    // refuse it by name first. Public since the schema diff renders the
    // bare ADD COLUMN words of its ALTER TABLE from it: the column a
    // diff adds must carry the type words the CREATE of the same def
    // would have (the diff is SQLite only)
    class function ColumnTypeSql(AKind: TdColumnKind): string;
    // The column list with the PRIMARY KEY table constraint - the text
    // TdGCreateTableBuilder.MakeColumns has always answered: lower case
    // quoted names, the inlined key as the dialect's generated key
    // without NOT NULL, the members of the constraint NOT NULL whatever
    // their kind
    class function RenderColumns(const ADef: TdTableDef;
      const ADialect: TdSqlDialect; const AFieldQuote: String): string;
    // CREATE TABLE [IF NOT EXISTS] <name> (<columns>, <PRIMARY KEY>,
    // <FOREIGN KEY ...>); the foreign keys render after the columns, each
    // fkNoAction carrying no action clause. The table name and the
    // reference tables reach the statement unquoted: they must be plain
    // identifiers, and an empty column list is refused
    class function Render(const ADef: TdTableDef; const ADialect: TdSqlDialect;
      const AIfNotExists: Boolean; const AFieldQuote: String): string;
  end;

  { TdGCreateTableBuilder }

  { CREATE TABLE from the table metadata. The columns are the published
    properties the mapping writes and reads - the IgnoredFields/
    WatchedFields filter of the INSERT builder, but the primary keys stay
    in: a DDL without them is meaningless (a constraint or rowid alias
    would name a missing column), and a key naming no published property
    is rejected by name before the columns are rendered. A key the
    filter excludes is admitted only as the rowid alias (SQLite assigns
    that one, the INSERT path leaves it out on purpose): a composite or
    non-integer key the INSERT path would leave without a value is
    rejected by name as well. The column types are the ones
    dUtils maps the values through (dColumnTypeSql); ordinary properties
    are NOT NULL - in 4.0 only the nullable wrappers carry NULL -, the
    wrappers are nullable. A single integer primary key becomes the
    rowid alias (<column> INTEGER PRIMARY KEY), the only column shape
    the generated-key read-back of Add works over (and the only one
    without NOT NULL: a NULL insert lets SQLite assign the rowid); a
    composite or non-integer key gets a PRIMARY KEY (a, b) table
    constraint and no generated key - composite keys are assigned by
    hand - and its columns are NOT NULL whatever their kind, a nullable
    wrapper of a key included. The table name is never quoted, like in
    every statement of the library (see the FAQ), so a table the builder
    creates is a table the statements address - and the name must be a
    plain identifier (the rule of the criteria field names: a letter or
    an underscore first, then letters, digits and underscores): a space,
    a quote or a semicolon would end the name and start something else,
    and is refused by name on both paths, Sql and Build, through the
    render's one check. AFieldQuote quotes the column names as with the
    other builders }

  generic TdGCreateTableBuilder<T> = class(specialize TdGSqlBuilder<T>)
  public
    class function MakeColumns(ATable: T; out AColumns: string;
      const AFieldQuote: String = ''): Boolean; virtual;
    // The structural def of the CREATE TABLE: the same checks MakeColumns
    // has always made (the key rules over the INSERT filter, the unmapped
    // refusal by name, the rowid alias for the single integer key), the
    // rendering left to TdCreateTableSql. False when there is nothing to
    // build (ATable nil, or without a property list) - Sql and Build
    // answer an empty string for it
    class function MakeTableDef(ATable: T; out ADef: TdTableDef): Boolean; virtual;
    // '' when ATable is nil or carries no property list - and Build
    // answers the same: there is nothing to build (ExecuteDdl refuses
    // the blank statement)
    class function Sql(ATable: T;
      const AFieldQuote: String = ''): string;
    // AIfNotExists renders CREATE TABLE IF NOT EXISTS: the flag of the
    // family's virtual Build carries a meaning here too, and False is
    // its default on this type (the base default, True, is what a call
    // through TdSqlBuilder passes)
    procedure Build(out ASql: string; const AIfNotExists: Boolean = False;
      AFieldQuote: String = ''); override;
  end;

  { Typed criteria }

  { One node of the criteria tree: a comparison leaf (ckEq..ckIsNotNull,
    carries Field and Value) or a boolean group (ckAnd/ckOr, carries the
    child nodes). Built by TdCriteria, rendered by TdCriteriaBuilder. }
  TdCriterionKind = (
    ckAnd, ckOr,
    ckEq, ckNe, ckGt, ckGte, ckLt, ckLte,
    ckLike, ckIn, ckIsNull, ckIsNotNull
  );

  TdCriterion = class;

  TdCriterionList = specialize TFPGObjectList<TdCriterion>;

  TdCriterionValues = array of Variant;

  TdOrdering = record
    Field: string;
    Ascending: Boolean;
  end;

  TdOrderings = array of TdOrdering;

  TdCriterion = class(TdObject)
  private
    FKind: TdCriterionKind;
    FField: string;
    FValue: Variant;
    FValues: TdCriterionValues; // ckIn leaves hold the IN list here
    FChildren: TdCriterionList;
  public
    constructor Create(AKind: TdCriterionKind);
    destructor Destroy; override;
    property Kind: TdCriterionKind read FKind;
    property Field: string read FField write FField;
    property Value: Variant read FValue write FValue;
    property Values: TdCriterionValues read FValues write FValues;
    property Children: TdCriterionList read FChildren;
  end;

  { One bound value produced by TdCriteriaBuilder.BuildWhere: applied to
    the query parameters after the whole statement text is assembled (the
    SQLdb engine parses the named placeholders out of the SQL text). }
  TdParamBinding = record
    Name: string;
    DataType: TFieldType;
    Value: Variant;
  end;

  TdParamBindings = array of TdParamBinding;

  { Typed criteria for the OPF Find/List overloads: a tree of comparison
    terms (Eq/Ne/Gt/Gte/Lt/Lte/Like/In/IsNull/IsNotNull) connected by AND
    and OR, an ORDER BY list and a LIMIT/OFFSET clause. Values travel as
    bound parameters only - nothing is interpolated into the SQL text.

    Fluent usage: every method returns the receiver, so the calls chain.
    A term joins the previous ones with AND unless a preceding And_/Or_
    call set another connector for it (the connector is consumed once;
    AND is the default). AND binds tighter than OR, so
      Eq('a', 1).Or_.Eq('b', 2).And_.Eq('c', 3)
    renders "a = 1 OR b = 2 AND c = 3" - SQL precedence, no parens needed.
    Group adopts the tree of another TdCriteria as a parenthesized term.

    The caller owns the object - the OPF never frees a passed criteria. }
  TdCriteria = class(TdObject)
  private
    // The tree is kept in DNF-lite shape: an OR group whose children are
    // AND runs. Every term joins the current AND run; an Or_ connector
    // starts a new run. Only list Add operations build it - a slot
    // replacement would free the replaced node (TFPGObjectList frees a
    // replaced slot item), and Group embeds the adopted sub-criteria root
    // as a plain term of the current run
    FRoot: TdCriterion;                 // the OR group; nil until the first term
    FCurrentRun: TdCriterion;           // the AND run new terms join
    FOrderings: TdOrderings;
    FHasLimit: Boolean;
    FLimitCount: Integer;
    FLimitOffset: Integer;
    FPendingConnector: TdCriterionKind; // consumed by the next added term
    function Comparison(AKind: TdCriterionKind; const AField: string;
      const AValue: Variant): TdCriterion;
    function FieldOnlyCriterion(AKind: TdCriterionKind;
      const AField: string): TdCriterion;
    procedure AddTerm(ATerm: TdCriterion);
    class procedure ValidateField(const AField: string);
    class procedure ValidateValue(const AValue: Variant);
    function GetOrderCount: Integer;
    function GetOrdering(AIndex: Integer): TdOrdering;
  public
    destructor Destroy; override;
    function Eq(const AField: string; const AValue: Variant): TdCriteria;
    function Ne(const AField: string; const AValue: Variant): TdCriteria;
    function Gt(const AField: string; const AValue: Variant): TdCriteria;
    function Gte(const AField: string; const AValue: Variant): TdCriteria;
    function Lt(const AField: string; const AValue: Variant): TdCriteria;
    function Lte(const AField: string; const AValue: Variant): TdCriteria;
    function Like(const AField: string; const APattern: Variant): TdCriteria;
    function In_(const AField: string;
      const AValues: array of const): TdCriteria;
    function IsNull(const AField: string): TdCriteria;
    function IsNotNull(const AField: string): TdCriteria;
    function And_: TdCriteria;
    function Or_: TdCriteria;
    function Group(AGroupCriteria: TdCriteria): TdCriteria;
    function OrderBy(const AField: string;
      const AAscending: Boolean = True): TdCriteria;
    function Limit(const ACount: Integer;
      const AOffset: Integer = 0): TdCriteria;
    property Root: TdCriterion read FRoot;
    property HasLimit: Boolean read FHasLimit;
    property LimitCount: Integer read FLimitCount;
    property LimitOffset: Integer read FLimitOffset;
    property OrderCount: Integer read GetOrderCount;
    property Orderings[AIndex: Integer]: TdOrdering read GetOrdering;
  end;

  { Renders a TdCriteria tree into the WHERE/ORDER BY parts of a select. }
  TdCriteriaBuilder = class(TdObject)
  public
    // TFieldType the value binds to; raises EdSqlBuilder for a type the
    // parameter layer cannot carry (also used by TdCriteria validation)
    class function FieldTypeOf(const AValue: Variant): TFieldType;
    // Renders the criteria tree as a WHERE fragment (without the 'where'
    // keyword; '' for an empty criteria) and collects the value bindings
    class function BuildWhere(ACriteria: TdCriteria; const AFieldQuote: String;
      out ABindings: TdParamBindings): string;
    // Applies the BuildWhere bindings to AParams: placeholders the broker
    // parsed out of the statement text are filled, the missing ones are
    // created. AUseUtf8 carries the query's codec (dSetParams applies the
    // same conversion for the entity property parameters): string values
    // travel as UTF-8 bytes in memory, so the raw AsString assignment
    // would have the driver re-encode the bytes through the system code
    // page and the criterion stops matching the stored text - with the
    // flag the value is decoded first. Call after the whole SQL text is
    // in place, before Open
    class procedure ApplyBindings(const ABindings: TdParamBindings;
      AParams: TParams; const AUseUtf8: Boolean = False);
    // Renders the ORDER BY list (without the 'order by' keyword; '' for none)
    class function BuildOrderBy(ACriteria: TdCriteria;
      const AFieldQuote: String): string;
  end;

const
  // Name prefix of the bound parameters the criteria renderer emits
  // (d_c0, d_c0_1, ...): the d_ family keeps them apart from the entity
  // property parameters, like dBatchOwnerKeyField and dEagerAliasPrefix do
  dCriteriaParamPrefix = 'd_c';

  // Field name under which the batch join select (BuildJoinSelectIn)
  // exposes the mapping table's local key: it tells which owner entity each
  // result row belongs to. The column is selected FIRST, before t.*, so a
  // FindField by this name resolves to the mapping key even when the target
  // table pulls in a column of the same name (the driver then renames the
  // target's copy, never ours).
  dBatchOwnerKeyField = 'd_owner_key';

  // Prefix of the joined-table aliases and the aliased result columns of
  // the eager select (BuildEagerSelect): a HasMany('Orders', ...) leg is
  // joined as "LEFT JOIN orders d_Orders" and its columns arrive as
  // d_Orders_id, d_Orders_personid, ... Same d_-family as
  // dBatchOwnerKeyField: a parent property named like a column alias would
  // receive the child value (a documented limitation of the eager path).
  // Past dEagerAliasMaxLength an alias takes its index form: the leg's
  // table becomes d_<leg index>, a column alias that is still too long
  // d_<leg index>_<column index>. An index form never meets a natural
  // alias - a relation name is an identifier and does not start with a
  // digit
  dEagerAliasPrefix = 'd_';

type
  { TdEagerJoinLeg - one LEFT JOIN leg of the eager select
    (TdRelationSelectBuilder.BuildEagerSelect): a relation of the FROM
    table joined by its own key columns, its columns aliased under the
    relation name. }
  TdEagerJoinLeg = record
    // The relation's property name: the joined-table alias and the aliased
    // result columns are derived from it (d_Orders, d_Orders_id, ...) as
    // long as they fit dEagerAliasMaxLength
    PropertyName: string;
    // The joined (target) table
    TableName: string;
    // Column of the joined table the leg matches on (HasMany: the target
    // column holding the owner key, orders.personid)
    KeyColumn: string;
    // Column of the FROM table KeyColumn references (the relation's local
    // key property, persons.id)
    ParentKeyColumn: string;
    // Plain comma-separated list of the joined table's columns (the target
    // entity's published properties, no spaces); each is selected as
    // <alias>.<column> AS <alias>_<column>. The order is part of the
    // contract: an alias past dEagerAliasMaxLength carries the column's
    // index in this list
    Columns: string;
  end;

  { TdRelationSelectBuilder - SELECT builder for relation queries }

  TdRelationSelectBuilder = class(TdObject)
  private
    // The local column of the mapping table reaches the join SQL
    // unquoted, and the bound parameter carries its name: a plain
    // identifier only, the rule of the criteria field names - a space,
    // a quote or a semicolon would end the name and start something else
    class procedure CheckPlainIdentifier(const AName, AWhat: string);
  public
    class function BuildSelect(const ATargetTable, AKeyColumn: string;
      const AOrderById: Boolean = False): string;
    class function BuildJoinSelect(const ATargetTable, AMappingTable, AForeignKey, ALocalColumn: string): string;
    class function SelectParamName(const AKeyColumn: string): string;
    // Batch variants: an IN (...) list with <AParamCount> individually named
    // placeholders (see SelectInParamName) instead of a single parameter.
    class function SelectInParamName(const AKeyColumn: string; const AIndex: Integer): string;
    class function BuildSelectIn(const ATargetTable, AKeyColumn: string;
      const AParamCount: Integer; const AOrderById: Boolean = False): string;
    class function BuildJoinSelectIn(const ATargetTable, AMappingTable, AForeignKey,
      ALocalColumn: string; const AParamCount: Integer): string;
    // Eager variants: the parents and their children of one query, the
    // child columns aliased per relation (see TdEagerJoinLeg). The parent
    // columns are emitted table-qualified (a joined child table may carry
    // same-named columns); the statement ends after the JOINs - a caller
    // condition and the ordering sit between it and the tail.
    //
    // EagerAlias is the joined-table alias of leg ALegIndex (d_Orders),
    // EagerColumnAlias the alias of its column AColumnIndex (d_Orders_id):
    // the names BuildEagerSelect emits and the eager loader looks its
    // child fields up by. Past dEagerAliasMaxLength they take their index
    // form (see dEagerAliasPrefix) - ALegIndex is the leg's position in
    // the join list, AColumnIndex the column's in the leg's column list
    class function EagerAlias(const APropertyName: string;
      const ALegIndex: Integer): string;
    class function EagerColumnAlias(const APropertyName, AColumn: string;
      const ALegIndex, AColumnIndex: Integer): string;
    class function BuildEagerSelect(const ATable, AParentColumns: string;
      const AJoins: array of TdEagerJoinLeg): string;
  end;

  { TdRelationWriteBuilder - INSERT/UPDATE/DELETE statements for a related
    entity of an arbitrary class. The typed builders work over a
    TdGTable<T> of a statically known entity type; the relation writers
    (TdGRelationalOpf.SaveWithRelations, DeleteWithCascade) meet their
    targets as plain TClass references at run time, where no generic can
    be specialized any more. This builder drives the same conventions off
    the class' published properties instead: the properties that carry a
    column value (the scalar kinds and a nullable wrapper - an object
    property, a relation value or a plain object field, has no column of
    its own, the same kinds the snapshot and dSetParams skip), lowercase
    column names,
    one :named parameter per column, primary keys left out of the INSERT
    (and of the UPDATE's SET) while AIgnorePrimaryKeys holds - the
    database-generated key comes back through the query's GetLastInsertId
    exactly like the typed Add path reads it. The statement reaches the
    database through dSetParams(AObject, Params), which fills every
    parameter from the published property of the same name. The WHERE of
    the UPDATE and the DELETE is built from APrimaryKeys (the class
    metadata's primary keys): a key component the class does not publish
    cannot carry its value and is refused with EdSqlBuilder, like the
    eager loader refuses a partially published composite key. AFieldQuote
    quotes every column name with the OPF's own FieldQuote, exactly like
    the typed builders quote theirs; '' (the default) leaves the names
    bare. }
  TdRelationWriteBuilder = class(TdObject)
  public
    class function InsertSql(AClass: TClass; const ATable: string;
      const APrimaryKeys: TStrings;
      const AIgnorePrimaryKeys: Boolean;
      const AFieldQuote: String = ''): string;
    class function UpdateSql(AClass: TClass; const ATable: string;
      const APrimaryKeys: TStrings;
      const AIgnorePrimaryKeys: Boolean;
      const AFieldQuote: String = ''): string;
    class function DeleteSql(AClass: TClass; const ATable: string;
      const APrimaryKeys: TStrings;
      const AFieldQuote: String = ''): string;
  end;

var
  dDefaultPrimaryKeyName: ShortString = 'id';
  // Longest eager alias, in bytes, a server keeps as it was written. The
  // default is PostgreSQL's identifier limit: the server truncates a
  // longer alias silently, and the eager loader would look the child
  // columns up by names that never come back. Lower it for a server with
  // a shorter limit (Firebird 3: 31)
  dEagerAliasMaxLength: Integer = 63;

implementation

{ TdVersionStrings }

constructor TdVersionStrings.Create(AVersion: PInteger);
begin
  inherited Create;
  FVersion := AVersion;
end;

procedure TdVersionStrings.Changed;
begin
  inherited Changed;
  // any content change can alter the generated SQL
  if Assigned(FVersion) then
    Inc(FVersion^);
end;

{ TdGTable }

constructor TdGTable.Create;
begin
  inherited Create;
  FPropCount := GetPropList(PTypeInfo(T.ClassInfo), FPropList);
  FPrimaryKeys := TdVersionStrings.Create(@FVersion);
  FPrimaryKeys.Add(dDefaultPrimaryKeyName);
  FIgnoredFields := TdVersionStrings.Create(@FVersion);
  FWatchedFields := TdVersionStrings.Create(@FVersion);
end;

destructor TdGTable.Destroy;
begin
  if Assigned(FPropList) then
    FreeMem(FPropList);
  FPrimaryKeys.Free;
  FIgnoredFields.Free;
  FWatchedFields.Free;
  inherited Destroy;
end;

procedure TdGTable.SetName(const AValue: string);
begin
  if Trim(AValue) = '' then
    Exit;
  if AValue <> FName then
  begin
    FName := LowerCase(AValue);
    Inc(FVersion);
  end;
end;

{ TdGSqlBuilder }

procedure TdGSqlBuilder.CheckTableName;
begin
  if Trim(FTable.Name) = '' then
    raise EdSqlBuilder.Create('Table name must not be empty.');
end;

procedure TdGSqlBuilder.SetTable(ATable: T);
begin
  FTable := ATable;
end;

{ TdGSelectBuilder }

class function TdGSelectBuilder.MakeFields(ATable: T; out AFields: string;
  const AIgnoreWildcard: Boolean; AFieldQuote: String): Boolean;
var
  N: string;
  I: Integer;
begin
  Result := (ATable <> nil) and Assigned(ATable.PropList);
  if not Result then
    Exit;
  if not AIgnoreWildcard then
  begin
    AFields := '*';
    Exit;
  end;
  AFields:=EmptyStr;
  for I := 0 to Pred(ATable.PropCount) do
  begin
    N := ATable.PropList^[I]^.Name;
    if (ATable.WatchedFields.Count<>0) and (ATable.WatchedFields.IndexOf(N) = -1) then
      Continue;
    if ATable.IgnoredFields.IndexOf(N) > -1 then
      Continue;
    AFields += AFieldQuote + N + AFieldQuote + ', ';
  end;
  if AFields <> '' then
    SetLength(AFields, Length(AFields) - 2);
  AFields := LowerCase(AFields);
  if AFields = '' then
    raise EdSqlBuilder.Create('Field list must not be empty.');
end;

procedure TdGSelectBuilder.Build(out ASql: string; const AIgnoreWildcard: Boolean;
  AFieldQuote: String);
var
  FS: string;
begin
  if MakeFields(FTable, FS, AIgnoreWildcard, aFieldQuote) then
  begin
    CheckTableName;
    ASql := 'SELECT ' + FS + ' FROM ' + FTable.Name;
  end;
end;

{ TdGInsertBuilder }

class function TdGInsertBuilder.MakeFields(ATable: T; out AFields, AParams: string;
  const AIgnorePrimaryKeys: Boolean; AFieldQuote: String): Boolean;
var
  N: string;
  I: Integer;
begin
  AFields := '';
  AParams := '';
  Result := (ATable <> nil) and Assigned(ATable.PropList);
  if not Result then
    Exit;
  for I := 0 to Pred(ATable.PropCount) do
  begin
    N := ATable.PropList^[I]^.Name;
    if (ATable.IgnoredFields.IndexOf(N) > -1) or
      (AIgnorePrimaryKeys and (ATable.PrimaryKeys.IndexOf(N) > -1)) or
      ((ATable.WatchedFields.Count <> 0) and (ATable.WatchedFields.IndexOf(N) = -1))  then
      Continue;
    AFields += AFieldQuote + N + AFieldQuote + ', ';
    AParams += ':' + N + ', ';
  end;
  if AFields <> '' then
    SetLength(AFields, Length(AFields) - 2);
  if AParams <> '' then
    SetLength(AParams, Length(AParams) - 2);
  AFields := LowerCase(AFields);
  AParams := LowerCase(AParams);
  // AParams is built in lockstep with AFields: one check covers both.
  if AFields = '' then
    raise EdSqlBuilder.Create('Field list must not be empty.');
end;

procedure TdGInsertBuilder.Build(out ASql: string; const AIgnorePrimaryKeys: Boolean;
  AFieldQuote: String);
var
  FS, PS: string;
begin
  if MakeFields(FTable, FS, PS, AIgnorePrimaryKeys, AFieldQuote) then
  begin
    CheckTableName;
    ASql := 'INSERT INTO ' + FTable.Name + ' (' + FS + ') ' +
      'VALUES (' + PS + ')';
  end;
end;

{ TdGUpdateBuilder }

class function TdGUpdateBuilder.MakeFields(ATable: T; out AFields, AParams: string;
  const AIgnorePrimaryKeys: Boolean; AFieldQuote: String): Boolean;
var
  N, P: string;
  I, X: Integer;
begin
  AFields := '';
  AParams := '';
  Result := (ATable <> nil) and Assigned(ATable.PropList);
  if not Result then
    Exit;
  for I := 0 to Pred(ATable.PropCount) do
  begin
    N := ATable.PropList^[I]^.Name;
    X := ATable.PrimaryKeys.IndexOf(N);
    if X > -1 then
    begin
      P := ATable.PrimaryKeys[X];
      AParams += AFieldQuote + P + AFieldQuote + ' = :' + P + ' AND ';
      if AIgnorePrimaryKeys then
        Continue;
    end;
    if (ATable.WatchedFields.Count <> 0) and (ATable.WatchedFields.IndexOf(N) = -1) then
      Continue;
    if ATable.IgnoredFields.IndexOf(N) > -1 then
      Continue;
    AFields += AFieldQuote + N + AFieldQuote + ' = :' + N + ', '
  end;
  if AFields <> '' then
    SetLength(AFields, Length(AFields) - 2);
  AFields := LowerCase(AFields);
  if AParams <> '' then
    SetLength(AParams, Length(AParams) - 5);
  AParams := LowerCase(AParams);
  if AFields = '' then
    raise EdSqlBuilder.Create('Field list must not be empty.');
  if AParams = '' then
    raise EdSqlBuilder.Create('Condition list must not be empty.');
end;

procedure TdGUpdateBuilder.Build(out ASql: string; const AIgnorePrimaryKeys: Boolean;
  AFieldQuote: String);
var
  FS, PS: string;
begin
  if MakeFields(FTable, FS, PS, AIgnorePrimaryKeys, AFieldQuote) then
  begin
    CheckTableName;
    ASQL := 'UPDATE ' + FTable.Name + ' SET ' + FS + ' WHERE ' + PS;
  end;
end;

{ TdGDeleteBuilder }

class function TdGDeleteBuilder.MakeParams(ATable: T; out AParams: string;
  const AIgnoreProperties: Boolean; AFieldQuote: String): Boolean;
var
  N, P: string;
  I, X: Integer;
begin
  AParams := '';
  Result := (ATable <> nil) and Assigned(ATable.PropList);
  if not Result then
    Exit;
  for I := 0 to Pred(ATable.PropCount) do
  begin
    N := ATable.PropList^[I]^.Name;
    X := ATable.PrimaryKeys.IndexOf(N);
    if X > -1 then
    begin
      P := ATable.PrimaryKeys[X];
      AParams += AFieldQuote + P + AFieldQuote + ' = :' + P + ' AND ';
    end
    else
    begin
      if (ATable.WatchedFields.Count <> 0) and (ATable.WatchedFields.IndexOf(N) = -1) then
        Continue;
      if ATable.IgnoredFields.IndexOf(N) > -1 then
        Continue;
      if not AIgnoreProperties then
        AParams += AFieldQuote + N + AFieldQuote + ' = :' + N + ' AND ';
    end;
  end;
  if AParams <> '' then
    SetLength(AParams, Length(AParams) - 5);
  AParams := LowerCase(AParams);
  if AParams = '' then
    raise EdSqlBuilder.Create('Condition list must not be empty.');
end;

procedure TdGDeleteBuilder.Build(out ASql: string; const AIgnoreProperties: Boolean;
  AFieldQuote: String);
var
  PS: string;
begin
  if MakeParams(FTable, PS, AIgnoreProperties, AFieldQuote) then
  begin
    CheckTableName;
    ASQL := 'DELETE FROM ' + FTable.Name + ' WHERE ' + PS;
  end;
end;

{ TdCreateTableSql }

class function TdCreateTableSql.ColumnTypeSql(AKind: TdColumnKind): string;
begin
  // the SQLite map: the declared date/time types decide how the
  // connection reads the fields back, so they stay declared words
  Result := dUtils.dColumnTypeSql(AKind, dialectSQLite);
end;

class function TdCreateTableSql.RenderColumns(const ADef: TdTableDef;
  const ADialect: TdSqlDialect; const AFieldQuote: String): string;
var
  I, P: Integer;
  C: TdColumnDef;
  Rest, Key, Keys, ColType: string;
  PrimaryKeys: TStringList;
begin
  if Length(ADef.Columns) = 0 then
    raise EdSqlBuilder.Create('Column list must not be empty.');
  // the key members are vetted here once: trimmed, lowercased, each
  // named - a 'a,,b' string is a def bug and is refused, and the table
  // constraint quotes this vetted list, not the raw declaration
  PrimaryKeys := TStringList.Create;
  try
    Rest := ADef.PrimaryKeys;
    while Rest <> '' do
    begin
      P := Pos(',', Rest);
      if P = 0 then
        P := Length(Rest) + 1;
      Key := Trim(Copy(Rest, 1, P - 1));
      Delete(Rest, 1, P);
      if Key = '' then
        raise EdSqlBuilder.Create(
          'Primary key column list must not carry an empty name.');
      PrimaryKeys.Add(LowerCase(Key));
    end;
    Result := '';
    for I := 0 to High(ADef.Columns) do
    begin
      C := ADef.Columns[I];
      if Result <> '' then
        Result += ', ';
      ColType := dUtils.dColumnTypeSql(C.Kind, ADialect);
      // an unmapped kind has no word in any dialect: refused by name -
      // the INSERT of this table would fail on the unbound parameter
      if ColType = '' then
        raise EdSqlBuilder.CreateFmt(
          'Column "%s" has no column type mapping.', [C.Name]);
      Result += AFieldQuote + LowerCase(C.Name) + AFieldQuote + ' ' + ColType;
      // only the rowid alias carries the key inline - the only column
      // shape without NOT NULL: a NULL insert is how the server hands
      // the key out. Each dialect spells its generated key its own way:
      // the SQLite rowid alias, the SQL-standard identity of PostgreSQL
      // (BY DEFAULT admits a hand-assigned key, like AIgnorePrimaryKeys,
      // and the broker's lastval() reads the sequence), MySQL's
      // AUTO_INCREMENT (LAST_INSERT_ID() is in the broker already)
      if C.PkInline then
        case ADialect of
          dialectSQLite: Result += ' PRIMARY KEY';
          dialectPostgres: Result += ' GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY';
          dialectMySQL: Result += ' AUTO_INCREMENT PRIMARY KEY';
        end
      // a key member is NOT NULL whatever the def says: SQLite implies
      // nothing on the table constraint (a NULL passes a non-INTEGER
      // PRIMARY KEY column), so a def that forgot it renders the
      // documented shape all the same
      else if C.NotNull or (PrimaryKeys.IndexOf(LowerCase(C.Name)) > -1) then
        Result += ' NOT NULL';
    end;
    if PrimaryKeys.Count > 0 then
    begin
      // the table constraint over the key members, in the order the def
      // carries them; SQLite does not imply NOT NULL on it (the rowid
      // alias does not either) - the NOT NULL of the key columns is
      // forced in the loop above, def's word or not
      Keys := '';
      for I := 0 to Pred(PrimaryKeys.Count) do
      begin
        if Keys <> '' then
          Keys += ', ';
        Keys += AFieldQuote + PrimaryKeys[I] + AFieldQuote;
      end;
      Result += ', PRIMARY KEY (' + Keys + ')';
    end;
  finally
    PrimaryKeys.Free;
  end;
end;

class function TdCreateTableSql.Render(const ADef: TdTableDef;
  const ADialect: TdSqlDialect; const AIfNotExists: Boolean;
  const AFieldQuote: String): string;
var
  I: Integer;
  FK: TdForeignKeyDef;

  // the identifiers reach the statement unquoted: the one
  // plain-identifier rule of the library (dIsPlainIdentifier), the rule
  // the entity path has always applied to the table name - this render
  // raises EdSqlBuilder over it
  procedure CheckPlainName(const AName, AWhat: string);
  begin
    if Trim(AName) = '' then
      raise EdSqlBuilder.Create(AWhat + ' must not be empty.');
    if not dUtils.dIsPlainIdentifier(AName) then
      raise EdSqlBuilder.CreateFmt('%s must be a plain identifier: "%s".',
        [AWhat, AName]);
  end;

  // quotes a comma-separated column list
  function QuotedList(const AColumns: string): string;
  var
    Rest, Col: string;
    P: Integer;
  begin
    Result := '';
    Rest := AColumns;
    while Rest <> '' do
    begin
      P := Pos(',', Rest);
      if P = 0 then
        P := Length(Rest) + 1;
      Col := Trim(Copy(Rest, 1, P - 1));
      Delete(Rest, 1, P);
      if Col = '' then
        raise EdSqlBuilder.Create('Foreign key column list must not be empty.');
      if Result <> '' then
        Result += ', ';
      Result += AFieldQuote + LowerCase(Col) + AFieldQuote;
    end;
    if Result = '' then
      raise EdSqlBuilder.Create('Foreign key column list must not be empty.');
  end;

  // fkNoAction is the SQL default: no clause at all
  function ActionClause(const AKind: string; AAction: TdForeignKeyAction): string;
  begin
    case AAction of
      fkRestrict: Result := ' ' + AKind + ' RESTRICT';
      fkCascade: Result := ' ' + AKind + ' CASCADE';
      fkSetNull: Result := ' ' + AKind + ' SET NULL';
      fkSetDefault: Result := ' ' + AKind + ' SET DEFAULT';
    else
      Result := '';
    end;
  end;

begin
  CheckPlainName(ADef.Name, 'Table name');
  Result := RenderColumns(ADef, ADialect, AFieldQuote);
  for I := 0 to High(ADef.ForeignKeys) do
  begin
    FK := ADef.ForeignKeys[I];
    CheckPlainName(FK.RefTable, 'Foreign key reference table');
    Result += ', FOREIGN KEY (' + QuotedList(FK.Columns) + ') REFERENCES ' +
      FK.RefTable + ' (' + QuotedList(FK.RefColumns) + ')' +
      ActionClause('ON DELETE', FK.OnDelete) + ActionClause('ON UPDATE', FK.OnUpdate);
  end;
  if AIfNotExists then
    Result := 'CREATE TABLE IF NOT EXISTS ' + ADef.Name + ' (' + Result + ')'
  else
    Result := 'CREATE TABLE ' + ADef.Name + ' (' + Result + ')';
end;

{ TdGCreateTableBuilder }

class function TdGCreateTableBuilder.MakeTableDef(ATable: T;
  out ADef: TdTableDef): Boolean;
var
  N, Constraint: string;
  Col: TdColumnDef;
  I, J: Integer;
  IsKey, Found: Boolean;
  // the single primary key was inlined as the rowid alias: a key the
  // builder did not inline needs its table constraint after the columns
  KeyInlined: Boolean;

  // The filter of the INSERT builder: True for a property it leaves out
  // - ignored, or missing from a non-empty allowlist
  function ExcludedByFilter(AIndex: Integer): Boolean;
  var
    PN: string;
  begin
    PN := ATable.PropList^[AIndex]^.Name;
    Result := (ATable.IgnoredFields.IndexOf(PN) > -1) or
      ((ATable.WatchedFields.Count <> 0) and
       (ATable.WatchedFields.IndexOf(PN) = -1));
  end;

  // The one column shape that inlines as the rowid alias: a plain
  // integer single key - the column shape the generated-key read-back
  // of Add reads (a nullable wrapper carries its kind as tkClass and
  // never inlines)
  function InlinesRowidAlias(AIndex: Integer): Boolean;
  begin
    Result := (ATable.PrimaryKeys.Count = 1) and
      (ATable.PrimaryKeys.IndexOf(ATable.PropList^[AIndex]^.Name) = 0) and
      (ATable.PropList^[AIndex]^.PropType^.Kind in
        [tkInteger, tkInt64, tkQWord]);
  end;

begin
  Result := (ATable <> nil) and Assigned(ATable.PropList);
  if not Result then
    Exit;
  KeyInlined := False;
  ADef := Default(TdTableDef);
  ADef.Name := ATable.Name;
  // the keys stay in whatever the filters do (the constraint or the
  // rowid alias would name a missing column otherwise) - that promise
  // rests on every key naming a published property: one naming nothing
  // still reaches the table constraint and is rejected here, by name.
  // And a key the filters exclude is admitted only as the rowid alias:
  // SQLite assigns that one itself and the INSERT path leaves it out on
  // purpose, while a composite or non-integer key column would stay
  // NOT NULL without a value - Add could not insert a single row
  for I := 0 to Pred(ATable.PrimaryKeys.Count) do
  begin
    Found := False;
    for J := 0 to Pred(ATable.PropCount) do
      if SameText(ATable.PropList^[J]^.Name, ATable.PrimaryKeys[I]) then
      begin
        Found := True;
        Break;
      end;
    if not Found then
      raise EdSqlBuilder.CreateFmt(
        'Primary key column "%s" has no matching published property.',
        [ATable.PrimaryKeys[I]]);
    if ExcludedByFilter(J) and not InlinesRowidAlias(J) then
      raise EdSqlBuilder.CreateFmt(
        'Primary key column "%s" is excluded by IgnoredFields/' +
        'WatchedFields: only the rowid alias (a single integer key) may ' +
        'be excluded, the INSERT path leaves every other key column ' +
        'without a value.',
        [ATable.PrimaryKeys[I]]);
  end;
  for I := 0 to Pred(ATable.PropCount) do
  begin
    N := ATable.PropList^[I]^.Name;
    IsKey := ATable.PrimaryKeys.IndexOf(N) > -1;
    // the filter of the INSERT builder; the keys stay in - the
    // constraint or the rowid alias would name a missing column
    if not IsKey and ExcludedByFilter(I) then
      Continue;
    // an unmapped property is a rejection, not a skip: the INSERT of
    // this table lists the column and would fail on the unbound
    // parameter - the DDL says so before the first row is written
    if dUtils.dColumnTypeSql(ATable.PropList^[I]) = '' then
      raise EdSqlBuilder.CreateFmt(
        'Property "%s" has no column type mapping.', [N]);
    SetLength(ADef.Columns, Length(ADef.Columns) + 1);
    Col.Name := N;
    Col.Kind := dColumnKindOf(ATable.PropList^[I]);
    // only a plain integer single key becomes the rowid alias - the
    // column shape the generated-key read-back of Add reads (a
    // nullable wrapper carries its kind as tkClass and never inlines);
    // it carries no NOT NULL: a NULL insert is how SQLite assigns it
    Col.PkInline := InlinesRowidAlias(I);
    if Col.PkInline then
    begin
      KeyInlined := True;
      Col.NotNull := False;
    end
    // a key of the table constraint is NOT NULL whatever its kind: the
    // constraint implies nothing in SQLite (a NULL passes a non-INTEGER
    // PRIMARY KEY column), so a nullable wrapper as a key gets it too
    else if IsKey or not dUtils.IsNullableProp(ATable.PropList^[I]) then
      Col.NotNull := True
    else
      Col.NotNull := False;
    ADef.Columns[High(ADef.Columns)] := Col;
  end;
  // AParams is built in lockstep with AFields in the family: one check
  // covers both. Here the columns are the whole statement body
  if Length(ADef.Columns) = 0 then
    raise EdSqlBuilder.Create('Column list must not be empty.');
  if (ATable.PrimaryKeys.Count > 0) and not KeyInlined then
  begin
    // composite or non-integer key: the table constraint, in the
    // PrimaryKeys' own order
    Constraint := '';
    for I := 0 to Pred(ATable.PrimaryKeys.Count) do
    begin
      if Constraint <> '' then
        Constraint += ',';
      Constraint += LowerCase(ATable.PrimaryKeys[I]);
    end;
    ADef.PrimaryKeys := Constraint;
  end;
  // the entity metadata knows no relations: the foreign keys come from
  // the class' own BelongsTo declarations and the mapping tables from
  // TdMetadataRegistry (dOpfRelations), merged into the def by the caller
end;

class function TdGCreateTableBuilder.MakeColumns(ATable: T;
  out AColumns: string; const AFieldQuote: String): Boolean;
var
  Def: TdTableDef;
begin
  // the entity-path column text is the SQLite dialect's - the shape the
  // value mapping and the generated-key read-back are written against
  Result := MakeTableDef(ATable, Def);
  if not Result then
    Exit;
  AColumns := TdCreateTableSql.RenderColumns(Def, dialectSQLite, AFieldQuote);
end;

class function TdGCreateTableBuilder.Sql(ATable: T;
  const AFieldQuote: String): string;
var
  Def: TdTableDef;
begin
  if MakeTableDef(ATable, Def) then
    Result := TdCreateTableSql.Render(Def, dialectSQLite, False, AFieldQuote)
  else
    Result := '';
end;

procedure TdGCreateTableBuilder.Build(out ASql: string;
  const AIfNotExists: Boolean; AFieldQuote: String);
var
  Def: TdTableDef;
begin
  // with nothing to build ASql stays what an out parameter starts as:
  // empty, the same answer Sql gives for a nil table
  if MakeTableDef(FTable, Def) then
    ASql := TdCreateTableSql.Render(Def, dialectSQLite, AIfNotExists, AFieldQuote);
end;

{ TdRelationSelectBuilder }

class function TdRelationSelectBuilder.SelectParamName(const AKeyColumn: string): string;
begin
  Result := AKeyColumn;
end;

class procedure TdRelationSelectBuilder.CheckPlainIdentifier(const AName, AWhat: string);
begin
  // the one plain-identifier rule of the library (dIsPlainIdentifier);
  // this layer raises EdSqlBuilder over it, the declaration layer its
  // EdOpf - the rule cannot drift apart, the messages stay per layer
  if Trim(AName) = '' then
    raise EdSqlBuilder.Create(AWhat + ' must not be empty.');
  if not dUtils.dIsPlainIdentifier(AName) then
    raise EdSqlBuilder.CreateFmt('%s "%s" must be a plain identifier.', [AWhat, AName]);
end;

class function TdRelationSelectBuilder.BuildSelect(const ATargetTable, AKeyColumn: string;
  const AOrderById: Boolean): string;
begin
  // both reach the SELECT unquoted - the plain-identifier rule for the
  // table and the key column alike, an empty name refusing as before
  CheckPlainIdentifier(ATargetTable, 'Table name');
  CheckPlainIdentifier(AKeyColumn, 'Key column');
  Result := 'SELECT * FROM ' + ATargetTable + ' WHERE ' + AKeyColumn + ' = :' + AKeyColumn;
  if AOrderById then
    Result := Result + ' ORDER BY id';
end;

class function TdRelationSelectBuilder.BuildJoinSelect(const ATargetTable, AMappingTable, AForeignKey,
  ALocalColumn: string): string;
begin
  // every one of the four reaches the SELECT unquoted: all travel the
  // plain-identifier rule (an empty name refuses the same way it always
  // has). The mapping table's local column is named by the relation
  // declaration (TdRelationInfo.LocalColumn) and the bound parameter
  // carries its name, like SelectParamName does
  CheckPlainIdentifier(ATargetTable, 'Table name');
  CheckPlainIdentifier(AMappingTable, 'Mapping table');
  CheckPlainIdentifier(AForeignKey, 'Foreign key');
  CheckPlainIdentifier(ALocalColumn, 'Local column');
  Result := 'SELECT t.* FROM ' + ATargetTable + ' t INNER JOIN ' + AMappingTable + ' m ' +
    'ON t.id = m.' + AForeignKey + ' WHERE m.' + ALocalColumn +
    ' = :' + ALocalColumn + ' ORDER BY t.id';
end;

class function TdRelationSelectBuilder.SelectInParamName(const AKeyColumn: string;
  const AIndex: Integer): string;
begin
  Result := AKeyColumn + '_' + IntToStr(AIndex);
end;

class function TdRelationSelectBuilder.BuildSelectIn(const ATargetTable, AKeyColumn: string;
  const AParamCount: Integer; const AOrderById: Boolean): string;
var
  I: Integer;
begin
  // both reach the SELECT unquoted - the plain-identifier rule for the
  // table and the key column alike, an empty name refusing as before
  CheckPlainIdentifier(ATargetTable, 'Table name');
  CheckPlainIdentifier(AKeyColumn, 'Key column');
  if AParamCount < 1 then
    raise EdSqlBuilder.Create('Param count must be positive.');
  Result := 'SELECT * FROM ' + ATargetTable + ' WHERE ' + AKeyColumn + ' IN (:' +
    SelectInParamName(AKeyColumn, 0);
  for I := 1 to Pred(AParamCount) do
    Result := Result + ',:' + SelectInParamName(AKeyColumn, I);
  Result := Result + ')';
  if AOrderById then
    Result := Result + ' ORDER BY id';
end;

class function TdRelationSelectBuilder.BuildJoinSelectIn(const ATargetTable, AMappingTable,
  AForeignKey, ALocalColumn: string; const AParamCount: Integer): string;
var
  I: Integer;
begin
  if AParamCount < 1 then
    raise EdSqlBuilder.Create('Param count must be positive.');
  // every one of the four reaches the SELECT unquoted: all travel the
  // plain-identifier rule (an empty name refuses the same way it always
  // has). Same mapping-table column as BuildJoinSelect, named by the
  // relation declaration. That column is carried through the result as the
  // FIRST field under the dBatchOwnerKeyField name, so the batch loader can
  // group rows by owner with a plain FindField even when the target table
  // has a column of the same name (t.* cannot shadow an earlier column).
  CheckPlainIdentifier(ATargetTable, 'Table name');
  CheckPlainIdentifier(AMappingTable, 'Mapping table');
  CheckPlainIdentifier(AForeignKey, 'Foreign key');
  CheckPlainIdentifier(ALocalColumn, 'Local column');
  Result := 'SELECT m.' + ALocalColumn + ' AS ' + dBatchOwnerKeyField +
    ', t.* FROM ' + ATargetTable + ' t INNER JOIN ' + AMappingTable + ' m ' +
    'ON t.id = m.' + AForeignKey + ' WHERE m.' + ALocalColumn + ' IN (:' +
    SelectInParamName(ALocalColumn, 0);
  for I := 1 to Pred(AParamCount) do
    Result := Result + ',:' + SelectInParamName(ALocalColumn, I);
  Result := Result + ') ORDER BY t.id';
end;

class function TdRelationSelectBuilder.EagerAlias(const APropertyName: string;
  const ALegIndex: Integer): string;
begin
  if Trim(APropertyName) = '' then
    raise EdSqlBuilder.Create('Relation name must not be empty.');
  Result := dEagerAliasPrefix + APropertyName;
  // longer than the server keeps it: the index form, which the loader
  // derives from the same leg index
  if Length(Result) > dEagerAliasMaxLength then
    Result := dEagerAliasPrefix + IntToStr(ALegIndex);
end;

class function TdRelationSelectBuilder.EagerColumnAlias(const APropertyName,
  AColumn: string; const ALegIndex, AColumnIndex: Integer): string;
begin
  if Trim(AColumn) = '' then
    raise EdSqlBuilder.Create('Column name must not be empty.');
  Result := EagerAlias(APropertyName, ALegIndex) + '_' + AColumn;
  if Length(Result) > dEagerAliasMaxLength then
    Result := dEagerAliasPrefix + IntToStr(ALegIndex) + '_' + IntToStr(AColumnIndex);
end;

class function TdRelationSelectBuilder.BuildEagerSelect(const ATable,
  AParentColumns: string; const AJoins: array of TdEagerJoinLeg): string;
var
  I, J: Integer;
  Qualified: string;
  Emitted: array of string;

  // Appends AColumns (comma-separated, optional spaces) to AList as
  // ATable-qualified columns; raises when a list holds an empty name.
  // The columns are qualified because the JOIN legs bring tables that may
  // carry same-named columns: an unqualified parent column would be
  // ambiguous
  procedure AppendQualifiedColumns(var AList: string; const AColumns: string);
  var
    Rest, Column: string;
    P: Integer;
  begin
    Rest := AColumns;
    while Rest <> '' do
    begin
      P := Pos(',', Rest);
      if P = 0 then
      begin
        Column := Rest;
        Rest := '';
      end
      else
      begin
        Column := Copy(Rest, 1, Pred(P));
        Delete(Rest, 1, P);
      end;
      Column := Trim(Column);
      if Column = '' then
        raise EdSqlBuilder.Create('Parent column list must not hold empty names.');
      if AList <> '' then
        AList := AList + ', ';
      AList := AList + ATable + '.' + Column;
    end;
  end;

  // Appends AColumns (a plain comma-separated list without spaces) to
  // AResult as the select items of leg ALegIndex, the relation
  // APropertyName's table columns under their aliases:
  //   d_Orders.id AS d_Orders_id, d_Orders.personid AS d_Orders_personid
  // Raises when a list holds an empty column name, and when a column would
  // reuse the alias of another one (Emitted keeps the aliases so far)
  procedure AppendAliasedColumns(var AResult: string; const AColumns,
    APropertyName: string; const ALegIndex: Integer);
  var
    Rest, Column, Alias, TableAlias: string;
    P, ColumnIndex, K: Integer;
  begin
    TableAlias := EagerAlias(APropertyName, ALegIndex);
    Rest := AColumns;
    ColumnIndex := 0;
    while Rest <> '' do
    begin
      P := Pos(',', Rest);
      if P = 0 then
      begin
        Column := Rest;
        Rest := '';
      end
      else
      begin
        Column := Copy(Rest, 1, Pred(P));
        Delete(Rest, 1, P);
      end;
      Column := Trim(Column);
      if Column = '' then
        raise EdSqlBuilder.Create('Join column list must not hold empty names.');
      Alias := EagerColumnAlias(APropertyName, Column, ALegIndex, ColumnIndex);
      // The eager loader finds a child field by its alias: under a second
      // column of the same name the driver renames one of them, and the
      // other would answer for both. The names can really meet - relation
      // Orders with a column Archive_total and relation Orders_Archive
      // with a column total both spell d_Orders_Archive_total
      for K := 0 to High(Emitted) do
        if SameText(Emitted[K], Alias) then
          raise EdSqlBuilder.CreateFmt('Duplicate eager column alias "%s".', [Alias]);
      SetLength(Emitted, Length(Emitted) + 1);
      Emitted[High(Emitted)] := Alias;
      Inc(ColumnIndex);
      if AResult <> '' then
        AResult := AResult + ', ';
      AResult := AResult + TableAlias + '.' + Column + ' AS ' + Alias;
    end;
  end;

begin
  if Trim(ATable) = '' then
    raise EdSqlBuilder.Create('Table name must not be empty.');
  if Trim(AParentColumns) = '' then
    raise EdSqlBuilder.Create('Parent column list must not be empty.');
  if Length(AJoins) < 1 then
    raise EdSqlBuilder.Create('Eager join list must not be empty.');
  for I := 0 to High(AJoins) do
  begin
    EagerAlias(AJoins[I].PropertyName, I); // raises on an empty relation name
    if Trim(AJoins[I].TableName) = '' then
      raise EdSqlBuilder.Create('Join table name must not be empty.');
    if Trim(AJoins[I].KeyColumn) = '' then
      raise EdSqlBuilder.Create('Join key column must not be empty.');
    if Trim(AJoins[I].ParentKeyColumn) = '' then
      raise EdSqlBuilder.Create('Join parent key column must not be empty.');
    if Trim(AJoins[I].Columns) = '' then
      raise EdSqlBuilder.Create('Join column list must not be empty.');
    // Duplicate relation names would emit the same alias twice
    for J := 0 to Pred(I) do
      if AJoins[J].PropertyName = AJoins[I].PropertyName then
        raise EdSqlBuilder.CreateFmt('Duplicate eager join relation "%s".',
          [AJoins[I].PropertyName]);
  end;

  Qualified := '';
  AppendQualifiedColumns(Qualified, AParentColumns);
  Result := 'SELECT ' + Qualified;
  for I := 0 to High(AJoins) do
    AppendAliasedColumns(Result, AJoins[I].Columns, AJoins[I].PropertyName, I);
  Result := Result + ' FROM ' + ATable;
  for I := 0 to High(AJoins) do
    Result := Result + ' LEFT JOIN ' + AJoins[I].TableName + ' ' +
      EagerAlias(AJoins[I].PropertyName, I) + ' ON ' + EagerAlias(AJoins[I].PropertyName, I) +
      '.' + AJoins[I].KeyColumn + ' = ' + ATable + '.' + AJoins[I].ParentKeyColumn;
end;

{ TdRelationWriteBuilder }

// A published property joins the column list when its kind carries a
// column value: the scalars dSetParams fills parameters from, and a
// nullable wrapper (its Value goes into the column). Every other kind -
// a relation value, a plain object field, an interface - has no column
// of its own: the snapshot and the parameter fill skip it, so the
// statement does too (a column with no value would hold NULLs or fail
// the statement outright)
function RelationPropIsColumn(APropInfo: PPropInfo): Boolean;
begin
  case APropInfo^.PropType^.Kind of
    tkAString, tkChar, tkInteger, tkInt64, tkQWord, tkBool, tkFloat,
    tkEnumeration, tkSet:
      Result := True;
    tkClass:
      Result := IsNullableProp(APropInfo);
  else
    Result := False;
  end;
end;

class function TdRelationWriteBuilder.InsertSql(AClass: TClass;
  const ATable: string; const APrimaryKeys: TStrings;
  const AIgnorePrimaryKeys: Boolean; const AFieldQuote: String): string;
var
  Props: PPropList;
  Count, I: Integer;
  FS, PS: string;
begin
  Result := '';
  Count := GetPropList(PTypeInfo(AClass.ClassInfo), Props);
  if (Count < 1) or not Assigned(Props) then
    raise EdSqlBuilder.CreateFmt('Class "%s" publishes no fields to write.',
      [AClass.ClassName]);
  try
    FS := '';
    PS := '';
    for I := 0 to Pred(Count) do
    begin
      if AIgnorePrimaryKeys and (APrimaryKeys.IndexOf(Props^[I]^.Name) > -1) then
        Continue;
      // a published property without a column value (an object property -
      // a relation value, a plain object field) takes no column
      if not RelationPropIsColumn(Props^[I]) then
        Continue;
      FS := FS + AFieldQuote + Props^[I]^.Name + AFieldQuote + ', ';
      PS := PS + ':' + Props^[I]^.Name + ', ';
    end;
  finally
    FreeMem(Props);
  end;
  // a class of primary keys only with the keys ignored has no column to
  // insert: the typed builder refuses the same shape
  if FS = '' then
    raise EdSqlBuilder.Create('Field list must not be empty.');
  SetLength(FS, Length(FS) - 2);
  SetLength(PS, Length(PS) - 2);
  Result := 'INSERT INTO ' + ATable + ' (' + LowerCase(FS) + ') ' +
    'VALUES (' + LowerCase(PS) + ')';
end;

class function TdRelationWriteBuilder.UpdateSql(AClass: TClass;
  const ATable: string; const APrimaryKeys: TStrings;
  const AIgnorePrimaryKeys: Boolean; const AFieldQuote: String): string;
var
  Props: PPropList;
  Count, I: Integer;
  N: string;
  FS, PS: string;
begin
  Result := '';
  Count := GetPropList(PTypeInfo(AClass.ClassInfo), Props);
  if (Count < 1) or not Assigned(Props) then
    raise EdSqlBuilder.CreateFmt('Class "%s" publishes no fields to write.',
      [AClass.ClassName]);
  try
    FS := '';
    PS := '';
    for I := 0 to Pred(Count) do
    begin
      N := Props^[I]^.Name;
      if APrimaryKeys.IndexOf(N) > -1 then
      begin
        // the WHERE needs the key's value, and only a published property
        // carries one: a key component the class does not publish would
        // update by the remaining components alone, updating rows it
        // cannot tell apart - refused, like the eager loader refuses a
        // partially published composite key
        PS := PS + AFieldQuote + N + AFieldQuote + ' = :' + N + ' AND ';
        if AIgnorePrimaryKeys then
          Continue;
      end;
      // a published property without a column value (an object property -
      // a relation value, a plain object field) has no SET entry, exactly
      // like it has no INSERT column
      if not RelationPropIsColumn(Props^[I]) then
        Continue;
      FS := FS + AFieldQuote + N + AFieldQuote + ' = :' + N + ', ';
    end;
  finally
    FreeMem(Props);
  end;
  if FS = '' then
    raise EdSqlBuilder.Create('Field list must not be empty.');
  if PS = '' then
    raise EdSqlBuilder.Create('Condition list must not be empty.');
  SetLength(FS, Length(FS) - 2);
  SetLength(PS, Length(PS) - 5);
  Result := 'UPDATE ' + ATable + ' SET ' + LowerCase(FS) + ' WHERE ' +
    LowerCase(PS);
end;

class function TdRelationWriteBuilder.DeleteSql(AClass: TClass;
  const ATable: string; const APrimaryKeys: TStrings;
  const AFieldQuote: String): string;
var
  Props: PPropList;
  Count, I: Integer;
  PS: string;
begin
  Result := '';
  Count := GetPropList(PTypeInfo(AClass.ClassInfo), Props);
  if (Count < 1) or not Assigned(Props) then
    raise EdSqlBuilder.CreateFmt('Class "%s" publishes no fields to write.',
      [AClass.ClassName]);
  try
    PS := '';
    for I := 0 to Pred(Count) do
      if APrimaryKeys.IndexOf(Props^[I]^.Name) > -1 then
        PS := PS + AFieldQuote + Props^[I]^.Name + AFieldQuote + ' = :' +
          Props^[I]^.Name + ' AND ';
  finally
    FreeMem(Props);
  end;
  if PS = '' then
    raise EdSqlBuilder.Create('Condition list must not be empty.');
  SetLength(PS, Length(PS) - 5);
  Result := 'DELETE FROM ' + ATable + ' WHERE ' + LowerCase(PS);
end;

{ Typed criteria }

// TVarRec (an array-of-const element) to Variant: the types the criteria
// IN list carries. Anything else is refused - a criteria value never
// reaches the SQL text unquoted
function VarRecToVariant(const AValue: TVarRec): Variant;
begin
  case AValue.VType of
    vtInteger: Result := AValue.VInteger;
    vtInt64: Result := AValue.VInt64^;
    vtQWord: Result := AValue.VQWord^;
    vtBoolean: Result := AValue.VBoolean;
    vtExtended: Result := AValue.VExtended^;
    vtCurrency: Result := AValue.VCurrency^;
    vtVariant: Result := AValue.VVariant^;
    vtChar: Result := AValue.VChar;
    vtWideChar: Result := AValue.VWideChar;
    vtString: Result := AValue.VString^;
    vtPChar: Result := AValue.VPChar;
    vtAnsiString: Result := AnsiString(AValue.VAnsiString);
    vtWideString: Result := WideString(AValue.VWideString);
    vtUnicodeString: Result := UnicodeString(AValue.VUnicodeString);
  else
    raise EdSqlBuilder.Create('Unsupported criteria IN value type.');
  end;
end;

// The comparison word of a value-taking criterion
function CriteriaOperatorWord(AKind: TdCriterionKind): string;
begin
  case AKind of
    ckEq: Result := '=';
    ckNe: Result := '<>';
    ckGt: Result := '>';
    ckGte: Result := '>=';
    ckLt: Result := '<';
    ckLte: Result := '<=';
    ckLike: Result := 'LIKE';
  else
    raise EdSqlBuilder.Create('Criteria kind does not take a comparison operator.');
  end;
end;

{ TdCriterion }

constructor TdCriterion.Create(AKind: TdCriterionKind);
begin
  inherited Create;
  FKind := AKind;
  FChildren := TdCriterionList.Create;
end;

destructor TdCriterion.Destroy;
begin
  FChildren.Free;
  inherited Destroy;
end;

{ TdCriteria }

destructor TdCriteria.Destroy;
begin
  FRoot.Free;
  inherited Destroy;
end;

class procedure TdCriteria.ValidateField(const AField: string);
begin
  if AField = '' then
    raise EdSqlBuilder.Create('Criteria field name must not be empty.');
  // a plain identifier only: the name reaches the SQL text quoted, so a
  // quote, space or dot would either break the statement or break out of
  // the column context - the one rule of the library
  // (dIsPlainIdentifier), the message stays this layer's
  if not dUtils.dIsPlainIdentifier(AField) then
    raise EdSqlBuilder.CreateFmt(
      'Criteria field name must be a plain identifier: "%s".', [AField]);
end;

class procedure TdCriteria.ValidateValue(const AValue: Variant);
begin
  if VarIsNull(AValue) or VarIsEmpty(AValue) then
    raise EdSqlBuilder.Create(
      'Criteria values must not be null: use IsNull/IsNotNull instead.');
  // raises on a type the parameter layer cannot carry
  TdCriteriaBuilder.FieldTypeOf(AValue);
end;

function TdCriteria.Comparison(AKind: TdCriterionKind; const AField: string;
  const AValue: Variant): TdCriterion;
begin
  Result := TdCriterion.Create(AKind);
  Result.Field := AField;
  Result.Value := AValue;
end;

function TdCriteria.FieldOnlyCriterion(AKind: TdCriterionKind;
  const AField: string): TdCriterion;
begin
  Result := TdCriterion.Create(AKind);
  Result.Field := AField;
end;

procedure TdCriteria.AddTerm(ATerm: TdCriterion);
var
  Connector: TdCriterionKind;
begin
  Connector := FPendingConnector;
  FPendingConnector := ckAnd; // a connector binds exactly the next term
  if FRoot = nil then
  begin
    FCurrentRun := TdCriterion.Create(ckAnd);
    FRoot := TdCriterion.Create(ckOr);
    FRoot.Children.Add(FCurrentRun);
  end
  else if Connector = ckOr then
  begin
    // OR binds looser: the AND run closes and a new one starts
    FCurrentRun := TdCriterion.Create(ckAnd);
    FRoot.Children.Add(FCurrentRun);
  end;
  FCurrentRun.Children.Add(ATerm);
end;

function TdCriteria.Eq(const AField: string; const AValue: Variant): TdCriteria;
begin
  ValidateField(AField);
  ValidateValue(AValue);
  AddTerm(Comparison(ckEq, AField, AValue));
  Result := Self;
end;

function TdCriteria.Ne(const AField: string; const AValue: Variant): TdCriteria;
begin
  ValidateField(AField);
  ValidateValue(AValue);
  AddTerm(Comparison(ckNe, AField, AValue));
  Result := Self;
end;

function TdCriteria.Gt(const AField: string; const AValue: Variant): TdCriteria;
begin
  ValidateField(AField);
  ValidateValue(AValue);
  AddTerm(Comparison(ckGt, AField, AValue));
  Result := Self;
end;

function TdCriteria.Gte(const AField: string; const AValue: Variant): TdCriteria;
begin
  ValidateField(AField);
  ValidateValue(AValue);
  AddTerm(Comparison(ckGte, AField, AValue));
  Result := Self;
end;

function TdCriteria.Lt(const AField: string; const AValue: Variant): TdCriteria;
begin
  ValidateField(AField);
  ValidateValue(AValue);
  AddTerm(Comparison(ckLt, AField, AValue));
  Result := Self;
end;

function TdCriteria.Lte(const AField: string; const AValue: Variant): TdCriteria;
begin
  ValidateField(AField);
  ValidateValue(AValue);
  AddTerm(Comparison(ckLte, AField, AValue));
  Result := Self;
end;

function TdCriteria.Like(const AField: string; const APattern: Variant): TdCriteria;
begin
  ValidateField(AField);
  ValidateValue(APattern);
  AddTerm(Comparison(ckLike, AField, APattern));
  Result := Self;
end;

function TdCriteria.In_(const AField: string;
  const AValues: array of const): TdCriteria;
var
  N: TdCriterion;
  Vs: TdCriterionValues;
  I: Integer;
begin
  ValidateField(AField);
  if Length(AValues) < 1 then
    raise EdSqlBuilder.Create('Criteria IN list must not be empty.');
  N := TdCriterion.Create(ckIn);
  try
    N.Field := AField;
    SetLength(Vs, Length(AValues));
    for I := 0 to High(AValues) do
      Vs[I] := VarRecToVariant(AValues[I]);
    N.Values := Vs;
    AddTerm(N);
  except
    N.Free;
    raise;
  end;
  Result := Self;
end;

function TdCriteria.IsNull(const AField: string): TdCriteria;
begin
  ValidateField(AField);
  AddTerm(FieldOnlyCriterion(ckIsNull, AField));
  Result := Self;
end;

function TdCriteria.IsNotNull(const AField: string): TdCriteria;
begin
  ValidateField(AField);
  AddTerm(FieldOnlyCriterion(ckIsNotNull, AField));
  Result := Self;
end;

function TdCriteria.And_: TdCriteria;
begin
  FPendingConnector := ckAnd;
  Result := Self;
end;

function TdCriteria.Or_: TdCriteria;
begin
  FPendingConnector := ckOr;
  Result := Self;
end;

function TdCriteria.Group(AGroupCriteria: TdCriteria): TdCriteria;
var
  Sub: TdCriterion;
begin
  if AGroupCriteria = nil then
    raise EdSqlBuilder.Create('Group criteria must not be nil.');
  Sub := AGroupCriteria.FRoot;
  if Sub = nil then
    raise EdSqlBuilder.Create('Group criteria must hold at least one term.');
  // the receiver adopts the sub-criteria root (an OR group owning the
  // whole subtree) and frees the argument; the root joins the current run
  // as a plain term - an OR group inside AND context renders parenthesized
  AGroupCriteria.FRoot := nil;
  AGroupCriteria.FCurrentRun := nil;
  try
    AddTerm(Sub);
  except
    Sub.Free;
    raise;
  end;
  AGroupCriteria.Free;
  Result := Self;
end;

function TdCriteria.OrderBy(const AField: string;
  const AAscending: Boolean): TdCriteria;
var
  I: Integer;
begin
  ValidateField(AField);
  SetLength(FOrderings, Length(FOrderings) + 1);
  I := High(FOrderings);
  FOrderings[I].Field := AField;
  FOrderings[I].Ascending := AAscending;
  Result := Self;
end;

function TdCriteria.Limit(const ACount: Integer;
  const AOffset: Integer): TdCriteria;
begin
  if ACount < 0 then
    raise EdSqlBuilder.Create('Criteria limit count must not be negative.');
  if AOffset < 0 then
    raise EdSqlBuilder.Create('Criteria limit offset must not be negative.');
  FHasLimit := True;
  FLimitCount := ACount;
  FLimitOffset := AOffset;
  Result := Self;
end;

function TdCriteria.GetOrderCount: Integer;
begin
  Result := Length(FOrderings);
end;

function TdCriteria.GetOrdering(AIndex: Integer): TdOrdering;
begin
  if (AIndex < 0) or (AIndex > High(FOrderings)) then
    raise EdSqlBuilder.Create('Criteria ordering index out of range.');
  Result := FOrderings[AIndex];
end;

{ TdCriteriaBuilder }

class function TdCriteriaBuilder.FieldTypeOf(const AValue: Variant): TFieldType;
begin
  case VarType(AValue) of
    varShortInt, varSmallInt, varByte, varWord, varInteger:
      Result := ftInteger;
    varLongWord, varInt64, varQWord:
      Result := ftLargeint;
    varSingle, varDouble:
      Result := ftFloat;
    varCurrency:
      Result := ftCurrency;
    varBoolean:
      Result := ftBoolean;
    varDate:
      Result := ftDateTime;
    varString, varOleStr, varUString:
      Result := ftString;
  else
    raise EdSqlBuilder.CreateFmt('Unsupported criteria value type (VarType %d).',
      [VarType(AValue)]);
  end;
end;

class function TdCriteriaBuilder.BuildWhere(ACriteria: TdCriteria;
  const AFieldQuote: String; out ABindings: TdParamBindings): string;
var
  Bindings: TdParamBindings;
  Seq: Integer;

  // The next criteria parameter name: d_c0, d_c1, ... (see
  // dCriteriaParamPrefix); an IN list takes one base name and suffixes
  // the element index (d_c0_0, d_c0_1, ...)
  function NextParam: string;
  begin
    Result := dCriteriaParamPrefix + IntToStr(Seq);
    Inc(Seq);
  end;

  procedure RecordBinding(const AName: string; const AValue: Variant);
  begin
    SetLength(Bindings, Length(Bindings) + 1);
    Bindings[High(Bindings)].Name := AName;
    Bindings[High(Bindings)].DataType := FieldTypeOf(AValue);
    Bindings[High(Bindings)].Value := AValue;
  end;

  // One tree node: a comparison leaf or a (possibly parenthesized) group.
  // An OR group nested in AND context takes parens - AND binds tighter,
  // so an AND group inside OR context and both groups inside their own
  // kind render bare
  function RenderCriterion(ANode: TdCriterion;
    AParentKind: TdCriterionKind): string; forward;

  // The children of a group joined by its connector word
  function RenderGroup(AGroup: TdCriterion): string;
  var
    I: Integer;
  begin
    if AGroup.Children.Count = 0 then
      raise EdSqlBuilder.Create('Criteria group must not be empty.');
    Result := '';
    for I := 0 to AGroup.Children.Count - 1 do
    begin
      if Result <> '' then
        if AGroup.Kind = ckAnd then
          Result := Result + ' AND '
        else
          Result := Result + ' OR ';
      Result := Result + RenderCriterion(AGroup.Children[I], AGroup.Kind);
    end;
  end;

  function RenderCriterion(ANode: TdCriterion;
    AParentKind: TdCriterionKind): string;
  var
    I: Integer;
    P, Name0: string;
  begin
    case ANode.Kind of
      ckAnd, ckOr:
        begin
          Result := RenderGroup(ANode);
          if (ANode.Kind = ckOr) and (AParentKind = ckAnd) and
            (ANode.Children.Count > 1) then
            Result := '(' + Result + ')';
        end;
      ckIsNull:
        Result := AFieldQuote + ANode.Field + AFieldQuote + ' IS NULL';
      ckIsNotNull:
        Result := AFieldQuote + ANode.Field + AFieldQuote + ' IS NOT NULL';
      ckIn:
        begin
          if Length(ANode.Values) = 0 then
            raise EdSqlBuilder.Create('Criteria IN list must not be empty.');
          Name0 := NextParam; // d_c<seq>, suffixed with the element index
          Result := AFieldQuote + ANode.Field + AFieldQuote + ' IN (';
          for I := 0 to High(ANode.Values) do
          begin
            if I > 0 then
              Result := Result + ', ';
            P := Name0 + '_' + IntToStr(I);
            RecordBinding(P, ANode.Values[I]);
            Result := Result + ':' + P;
          end;
          Result := Result + ')';
        end;
    else
      P := NextParam;
      RecordBinding(P, ANode.Value);
      Result := AFieldQuote + ANode.Field + AFieldQuote + ' ' +
        CriteriaOperatorWord(ANode.Kind) + ' :' + P;
    end;
  end;

begin
  ABindings := nil;
  Bindings := nil;
  Seq := 0;
  if (ACriteria = nil) or (ACriteria.Root = nil) then
    Exit('');
  Result := RenderCriterion(ACriteria.Root, ckOr); // the root is never parenthesized
  ABindings := Bindings;
end;

class procedure TdCriteriaBuilder.ApplyBindings(
  const ABindings: TdParamBindings; AParams: TParams;
  const AUseUtf8: Boolean);
var
  I: Integer;
  P: TParam;
  S: string;
begin
  if not Assigned(AParams) then
    raise EdSqlBuilder.Create('AParams must not be nil.');
  for I := 0 to High(ABindings) do
  begin
    P := AParams.FindParam(ABindings[I].Name);
    if P = nil then
      P := AParams.CreateParam(ABindings[I].DataType, ABindings[I].Name, ptInput);
    P.DataType := ABindings[I].DataType;
    case ABindings[I].DataType of
      ftInteger: P.AsInteger := ABindings[I].Value;
      ftLargeint: P.AsLargeInt := ABindings[I].Value;
      ftFloat: P.AsFloat := ABindings[I].Value;
      ftCurrency: P.AsCurrency := ABindings[I].Value;
      ftBoolean: P.AsBoolean := ABindings[I].Value;
      ftDateTime: P.AsDateTime := ABindings[I].Value;
      // dSetParams's codec: the UTF-8 bytes are decoded before the
      // assignment (see the interface comment); the plain variant
      // assignment would re-encode them through the system code page
      ftString:
        begin
          S := ABindings[I].Value;
          if AUseUtf8 then
            P.AsString := UTF8Decode(S)
          else
            P.AsString := S;
        end;
    end;
  end;
end;

class function TdCriteriaBuilder.BuildOrderBy(ACriteria: TdCriteria;
  const AFieldQuote: String): string;
var
  I: Integer;
begin
  Result := '';
  if ACriteria = nil then
    Exit('');
  for I := 0 to ACriteria.OrderCount - 1 do
  begin
    if Result <> '' then
      Result := Result + ', ';
    Result := Result + AFieldQuote + ACriteria.Orderings[I].Field + AFieldQuote;
    if ACriteria.Orderings[I].Ascending then
      Result := Result + ' asc'
    else
      Result := Result + ' desc';
  end;
end;

end.
