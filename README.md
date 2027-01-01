# dOPF

[![Make](https://github.com/pascal-libs/dopf/actions/workflows/make.yml/badge.svg)](https://github.com/pascal-libs/dopf/actions/workflows/make.yml)

English | [Русский](README.ru.md)

## General description
Sleek, intuitive, and fast object persistence (OPF / ORM) for faster and easier database development.
It is designed to simplify working with databases by allowing developers to interact with data at the object level, which makes the code cleaner and more understandable.
A Free Pascal ORM (Lazarus ORM) over SQLite, PostgreSQL and MySQL/MariaDB — and over any other database the `sqldb` FPC package can drive.

## Quick start

Install from the Online Package Manager (Lazarus: *Packages → Online Package Manager*, search `dOPF`, *Install*), or clone the repository and open `packages/dopfrt.lpk`. Then the whole circle — create, insert, read the generated key back:

```pascal
opf.Entity.Name := 'Waldir';
opf.Add; // the database generates the key, the entity receives it
WriteLn('New Id: ', opf.Entity.Id);
```

These lines are taken verbatim from the [Simple example](#simple-example) below — the smallest complete program (connection, entity class, explicit transaction, the full CRUD cycle) — which compiles word for word as `demos/opf/readme/demo1.lpr`. The `demos/` folder runs one topic per project: the plain and entity-level OPF, sessions with deferred writes, relations, typed criteria, the SQL builder, DDL and the schema diff.

## Main characteristics
1. Object-relational mapping: dOPF allows developers to work with objects that are automatically mapped to database tables, simplifying the process of data manipulation.
2. Support for various DBMS: The library supports many database management systems, including MySQL, PostgreSQL, SQLite, (and any others that supports in `sqldb` FPC packages), 
making it a universal tool for application development.
3. Flexibility and extensibility: dOPF provides options for customizing the behavior of the ORM, allowing developers to adapt it to their needs. 
Many classes including various generic classes.
4. It has maximum compatibility with native classes due to the use of TSQLQuery and corresponding database connections.

## IDE
Lazarus IDE / Freepascal. Requires FPC 3.2.2 or newer — the version the suite is developed and tested against; CI builds every demo and runs the FPCUnit test suite on the runners' Ubuntu apt toolchains (ubuntu-latest gates a release, an older LTS image runs as an allowed-to-fail experimental leg).

## Simple example

### `TdGSQLdbEntityOpf`
This is a generic ORM (Object-Relational Mapping) operator that simplifies database operations.
By specializing it with `TPerson`, it manages CRUD operations for the Person table directly, reducing boilerplate SQL code.
The flavor below owns an `Entity` object the calls work on; the lower-level
`TdGSQLdbOpf` passes the entity to every call instead (`Add(APerson)`, `Get(APerson)`,
...). `demos/opf/entity` runs the first, `demos/opf/normal` the second.

### Apply:
Apply flushes the query's cached updates (if any) and commits the active transaction.
The statements themselves run immediately when `Add`, `Modify`, `Remove` or `Execute` is
called — nothing is buffered until `Apply`. Since dOPF 4.0 a write without an
active transaction raises `EdQuery` (StrictTransactions is the default, see
Transactions); in the compatibility mode `Apply` logs a warning and does nothing.

### Add, Modify and Remove:
Add: Adds a new record to the database.
Modify: Updates an existing record based on the entity's ID.
Remove: Deletes a record identified by the entity's ID.

### Save:
Save inserts or updates by the key: an unset key (`''` or `0` on the first
primary key property) is a new row — the insert runs like `Add` and the
generated key lands in the entity — any other value updates the row like
`Modify`. A composite key decides by its first component; a table without
primary keys has nothing to update, so it inserts. Under a deferred
session the decision is made at the call and the insert/update queues as
its own (see *Deferred writes*). `SaveWithRelations` makes the same
decision for its main entity before the relations.

### Generated primary keys
`Add` with the default parameters does not send the entity's key to the
database. After the INSERT, dOPF reads the key the database generated back
into the entity's first primary key property (`Table.PrimaryKeys[0]`, `id`
by default). Previously the key property stayed 0 after `Add`; it is now
filled.

```pascal
opf.Entity.Name := 'Waldir';
opf.Add;
WriteLn('New Id: ', opf.Entity.Id);
```

Call `Add(False)` to insert an explicitly chosen key — dOPF then leaves the
entity's key untouched. Only integer keys (`Integer`/`Int64`) are filled
automatically; string keys (UUIDs and the like) remain the caller's
responsibility. When the broker cannot report a key (an unsupported driver
or a custom broker), nothing is written either — and a session cannot
track the row yet, its key being unknown: the first load creates the
row's instance. The same holds for a composite key: the read-back covers
the first key column only, so a row inserted without its key columns is
not tracked either.

Driver support (SQLdb broker, classified by `ConnectorType`):

| Database | Statement used |
|---|---|
| SQLite | `select last_insert_rowid()` |
| MySQL / MariaDB | `select LAST_INSERT_ID()` |
| PostgreSQL | `select lastval()` — when the INSERT touched no sequence, the key is simply not reported |
| others | not reported, entity key left untouched |

### Entities:
Individual records are represented as instances of `TPerson`.
Multiple records can be stored in a collection (Topf.TEntities), which is iterated using `for..in`.

```pascal
program demo1;

{$mode objfpc}{$H+}

uses
  dOpf, dSQLdbBroker, sqlite3conn, sysutils;

type
  TPerson = class(TObject)
  private
    FId: Int64;
    FName: string;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  Topf = specialize TdGSQLdbEntityOpf<TPerson>;

var
  _con: TdSQLdbConnector = nil;

function con: TdSQLdbConnector;
begin
  if not Assigned(_con) then
  begin
    _con := TdSQLdbConnector.Create(nil);
    _con.Logger.Active := True;
    _con.Logger.FileName := 'OUTPUT.LOG';
    _con.Driver := 'sqlite3';
    _con.Database := '../../data.sqlite3';
  end;
  Result := _con;
end;

var
  i: TPerson;
  pers: Topf.TEntities;
  opf: Topf;
  waldirId, anonId: Int64;
begin
  opf := Topf.Create(con, 'person');
  pers := Topf.TEntities.Create;
  try
    con.StartTransaction;
    try
      WriteLn('Empty table');
      opf.Empty;
      WriteLn('Done.');

      WriteLn('Add Waldir');
      opf.Entity.Name := 'Waldir';
      opf.Add; // the database generates the key, the entity receives it
      waldirId := opf.Entity.Id;
      WriteLn('Done. Id = ', waldirId);

      WriteLn('Add Anonymous');
      opf.Entity.Name := 'Anonymous';
      opf.Add;
      anonId := opf.Entity.Id;
      WriteLn('Done. Id = ', anonId);

      WriteLn('Modify name of Waldir to Waldir Paim');
      opf.Entity.Id := waldirId;
      opf.Entity.Name := 'Waldir Paim';
      opf.Modify;
      WriteLn('Done.');

      WriteLn('Remove Anonymous');
      opf.Entity.Id := anonId;
      opf.Remove;
      WriteLn('Done.');

      opf.Apply; // commits the transaction
    except
      con.Rollback;
      raise;
    end;

    WriteLn('Get Waldir Paim');
    opf.Entity.Id := waldirId;
    if opf.Get then
      WriteLn(opf.Entity.Id, ', ', opf.Entity.Name)
    else
      WriteLn('Not found.');
    WriteLn('Done.');

    WriteLn('Search for names containing "a" (order by id DESC)');
    opf.Entity.Name := '%a%';
    opf.Search(pers, nil,
      'select * from person where name like (:name) order by id desc');
    for i in pers do
      WriteLn(i.Id, ', ', i.Name);
    pers.Clear;
    WriteLn('Done.');
  finally
    pers.Free;
    opf.Free;
  end;

  ReadLn;

  FreeAndNil(_con);

end.
```

The example above is `demos/opf/readme/demo1.lpr`, kept compiling word for word. The
other demos of the repository run the same API against SQLite: `demos/opf/entity` (the
add/modify/remove/get steps of the example over more rows, explicit keys through
`Add(False)` among them, and the criteria API in place of the raw `Search`),
`demos/opf/normal` (the call-parameter flavor), `demos/opf/validate` (a `DoUpdating`
override that validates the entity before the write), `demos/entity` (the query-level
`TdGSQLdbEntityQuery`), `demos/query` (the criteria API with no SQL strings),
`demos/relations` (relations and typed collections, and the cascaded delete wrapped
in `RunInTransaction` — a caller failing right after the walk rolls the whole graph
back, a succeeding one commits it), `demos/session` (a session unit of
work, committed and rolled back) and `demos/sqlbuilder` (the statements the builders
generate).

## Relations

An entity class that inherits `TdRelationalEntity` (unit `dOpfRelations`) declares its
relations once in the overridden `ConfigureRelations`; the declaration becomes the
class' shared metadata on the first access and every instance of the class reuses it.
Four kinds of relation exist, each with its own parameter sides:

```pascal
type
  TPerson = class(TdRelationalEntity)
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  end;

  TOrder = class(TdRelationalEntity)
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  end;

  TProfile = class(TdRelationalEntity)
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  end;

  TTag = class(TdRelationalEntity)
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  end;

procedure TPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  // HasOne/HasMany: the foreign key names the column of the TARGET table
  // that holds the owner key (orders.person_id), the local key names the
  // key property of THIS entity (id)
  HasMany('Orders', TOrder, 'orders', 'person_id', 'id');
  HasOne('Profile', TProfile, 'profiles', 'person_id', 'id');

  // BelongsToMany joins a mapping table; its columns are named by the
  // declaration: AForeignKey is the column the target joins on
  // (person_tags.tag_id), ALocalColumn the one carrying the owner key
  // (person_tags.person_id), ALocalKey the key property of THIS entity
  // whose value binds to ALocalColumn
  BelongsToMany('Tags', TTag, 'tags', 'person_tags', 'tag_id', 'person_id', 'id');
end;

procedure TOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // BelongsTo reverses the sides of HasMany: the foreign key names the
  // TARGET column the query matches (person.id), the local key names THIS
  // entity's reference property (orders.person_id)
  BelongsTo('Person', TPerson, 'person', 'id', 'person_id');
end;

procedure TProfile.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the person names this relation from its side
end;

procedure TTag.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the person names this relation from its side
end;
```

The block is `tests/readme_relations.pas` — its type block the interface, its bodies
the implementation — compiled by the test project; `TTestReadme` checks that it
declares what this section says.

A lazy load of a HasOne, HasMany or BelongsTo relation runs
`SELECT * FROM <target> WHERE <ForeignKey> = :<ForeignKey>` — a HasMany appends
`ORDER BY id` — and binds the value of the entity's local key property. A BelongsToMany
load joins the mapping table; the declaration above reads

```sql
SELECT t.* FROM tags t INNER JOIN person_tags m ON t.id = m.tag_id
WHERE m.person_id = :person_id ORDER BY t.id
```

the target joins on its `id` column, and the value of the entity's local key property
(`id`) is bound to the mapping table's `ALocalColumn`. Every identifier of a
BelongsToMany declaration is explicit — none is derived — and all of it is vetted at
the declaration: `AMappingTable`, `AForeignKey`, `ALocalColumn`, `ALocalKey` and
`ATargetTableName` travel the SQL unquoted and must be plain identifiers (letters,
digits and underscores, no digit first), and `ALocalColumn` must differ from
`AForeignKey` — the link table carries the owner key and the target key as two
distinct columns; anything else raises `EdOpf` with the offending name. The other
relation types vet what their own loads interpolate the same way: `AForeignKey` and
`ALocalKey` must be plain identifiers on `HasOne`/`HasMany`/`BelongsTo` too (an empty
one refuses at the declaration instead of breaking at the first load), a declared
`ATargetTableName` travels the `FROM` unquoted and must be plain as well — an empty
one keeps resolving through the table registry, as it always has. Both statement
shapes are pinned with golden strings by `TTestRelationSelectBuilder`
(`tests/test_dopfrelations.pas`).

Every relation loads on demand only: an entity loads with none of its relations, and
`TdRelationInfo.LoadStrategy` is stored metadata (`lsLazy` by default) that no loader
reads — `lsEager` changes nothing. A relation name is unique per class and the
metadata is final once built: a `ConfigureRelations` recipe may re-declare the same
relation (an entity declaring its relations in its constructor does so on every
instance), but a new name, or a different relation under a known one, raises `EdOpf`.

Loading:

- `LoadRelation('Orders')` loads one relation of one entity — on the entity-level OPF;
  the plain relational OPF takes the entity as its first argument — and `LoadAllRelations`
  loads every declared relation of it. A relation that is already loaded is left
  alone: the call runs no query, so to read the relation from the database once more,
  `UnloadRelation('Orders')` comes first. The loaded value belongs to the entity:
  `UnloadRelation` frees it early (references taken before become invalid), and a value
  a later load stores replaces the one stored before.
- `LoadRelationForList(List, 'Orders')` loads a relation for a whole list with one
  `SELECT ... WHERE <fk> IN (...)` per chunk of at most 500 keys and distributes the
  rows to their owners in memory — the N+1 remedy. The engine-level overload takes
  `AMaxInParams` and `AKeyCaseInsensitive`: declare the latter for the
  case-insensitive collations (MySQL `*_ci`, SQLite `COLLATE NOCASE`), so
  collation-equivalent keys share the fetched rows.
- `GetRelatedObject('Profile')` returns the entity's to-one relation value and
  `GetRelatedObjectList('Orders')` a non-owning copy of its to-many list; both load
  the relation first when it is not loaded yet. Free the returned list object freely,
  never its items — the values stay owned by the entity.
  `specialize TdGRelatedObjectHelper<T>.SafeCast` casts the to-one value to the target
  class (nil for nil and for an object of another class), `SafeCastList` returns a
  typed, non-owning `TFPGObjectList<T>` view of the list — entries of another class
  are skipped — that is the caller's to free.
  `demos/relations` builds typed `TFPGObjectList<T>` accessors on them.
- `SaveWithRelations` writes the whole graph the loaded relation values describe.
  The BelongsTo targets save first (a new one inserts with its generated key read
  back, and the owner's reference property takes that key when it is still unset),
  then the main entity (the insert-or-update rule of `Save`), then the HasOne
  targets and the to-many children with the owner's key carried into their unset
  foreign-key properties, each saved by its own key decision. The propagation only
  fills a still-unset property: a reference (or foreign key) the caller assigned
  deliberately is never overwritten — replacing the BelongsTo target of an owner
  whose reference is already set saves the new target and leaves the owner pointing
  at the old one. The key itself travels through the child's published property
  whose name is the declaration's foreign key — the same string the loads join
  the target's column by — and under the name convention (a column spells its
  property lowercased) the key lands in exactly the column the declaration
  names; the BelongsTo side mirrors it, the target's key landing in the
  owner's property the declaration's local key names. Both ends of the
  propagation are checked before anything is written or queued: the walk that
  precedes every `SaveWithRelations` checks every relation the call actually
  saves — a relation whose value is nil carries no intent and is never
  checked, an empty to-many list saves no child and is not checked, and the
  BelongsToMany joins are never checked (their link sync writes link rows
  rather than keys into properties) — for the property the key is written
  into AND for the property the key is read from (a typo'd local or foreign
  key would return no key, the propagation would skip and the row go out
  without it). Each end is checked by the ACTUAL class of the object holding
  it — every list element, the HasOne value, the BelongsTo target, the owner
  itself — not the declaration's: a subclass child carrying the property the
  declared class lacks saves, a foreign element lacking it refuses. The key
  vocabulary is the one both ends speak: integer and AnsiString keys, and the
  nullable wrappers over them (the key travels through the wrapper's
  published Value, whose setter marks HasValue — the row carries it like a
  plain key would); a property of any other kind refuses the save with
  `EdOpf` before anything is written or queued — the write would leave the
  row without its key — and a nullable write property whose instance holds
  no wrapper object refuses with it: the entity owns its wrappers, the lazy
  getter creates. Both ends must also be reachable: EVERY key property must
  be readable — the propagation reads a property before it writes it, to
  find whether it is unset, so a property without a getter (a write-only
  foreign key or reference) refuses — and a plain write property without
  a setter refuses unless it already holds a key (the propagation fills
  unset properties only, so a read-only property carrying a key saves on
  untouched — `SetOrdProp` would raise `EPropertyError` on a read-only
  one mid-save, after the owner row is out); a nullable property needs no
  setter of its own. Every refusal names the class, the property and the
  relation. The name match ignores case — spell the
  property like the column (the test fixture declares `personid` over the
  property `PersonId`). Children absent from
  a loaded list are never deleted. A BelongsToMany relation syncs its link table to
  exactly the loaded list — the semantics of Django's `.set()`: missing pairs are
  added, surplus pairs are removed per pair, existing ones are never touched; a
  relation whose value is nil syncs nothing (never loaded, never assigned — no
  intent), an empty loaded list is an explicit "no links". A target whose key stays
  unknown after its write refuses with `EdOpf`. The targets are written over
  class-driven statements: they must inherit `TdRelationalEntity`, and no session
  OPF is needed for a target class. Under a deferred session everything queues: the
  children through their write targets, the link sync as one entry of the delete
  phase — the diff recomputes itself at Flush, so it sees the keys the same flush's
  inserts have just read back (see *Deferred writes*). The queue keeps the entries
  in the order the keys need: the save registers its pairs as dependencies the
  Flush honors before it runs (a BelongsTo target's statement before its owner's,
  the children's after it, whatever was queued first — ordering one pair cannot
  break the order an earlier pair established), a child whose values did not
  change since its registration is written all the same (its executor carries the
  foreign-key propagation, which the flush cannot see in the values), and one
  child shared by several owners gets every owner its key — two orders over one
  BelongsTo target are two calls on the same write target, not two executors
  replacing each other. The write target is the relation declaration's, not the
  child instance's: its statements write that declaration's own table, and the
  child instance is not a reuse key (it dies with its flush, a new object can
  take its address). One pending write serves one table: relations whose
  declarations resolve to the same table share the child's single queued entry
  (the one statement serves every pair), and a second relation whose table
  differs refuses with `EdOpf` — and the refusal walks the whole graph BEFORE
  the call queues anything, so a failed save leaves nothing of itself in the
  queue (no half-written graph for the next Flush to commit). Relation values
  RETAIN their objects: an object several entities carry (two orders over one
  BelongsTo target) or one entity carries under several names lives until its
  LAST holder releases it — freeing the first owner does not free it and the
  deferred writes still read it whole; do not `Free` such an object behind the
  holders' backs (destroy the owning entities, or `UnloadRelation` first). A
  to-many list that owns its children hands them to the registry at its first
  retain: every element the list held is retained too, so an instance two
  lists carry (two persons whose Tags hold one Tag) dies at its LAST holder
  as well, and the list frees no children of its own anymore — objects added
  to it afterwards are the adder's to free, and an object removed from it
  stays alive until the holder entities release the list. A session's list
  keeps its `OwnsObjects=False` (the identity map owns the children) and is
  left as it is. The registry is serialised process-wide: entities of
  different threads retain and release their values through one lock.
  Freeing a relational OPF before the Flush takes the key pairs it registered
  out of every entry and journal record they sit on and drops its own queued
  entries with it — unless another OPF's pairs are still on them: a pending
  entry hands its statement over to the target the surviving pair names, and
  an executed statement's journal record hands itself over the same way, so a
  rollback of the open transaction replays the shared child's insert through
  the surviving target instead of losing it. A rollback requeues the executed
  deletes in the order their statements ran, so the cascade's children still
  delete before their owner on the re-run, and takes the keys the flush's
  propagation wrote into owners' unset reference properties back: a retried
  write re-propagates the retried rows' keys instead of carrying a
  rolled-back row's key (otherwise the foreign keys make the retry fail
  loudly, and without them it writes a dangling reference).
- `DeleteWithCascade` deletes the entity's row and, over the declared relations,
  everything that hangs off it in the database. The owner must carry a key (an
  unset one refuses with `EdOpf` — the relations are resolved by it). The walk
  reads the database, not the loaded relation values: every HasMany/HasOne relation
  whose target inherits `TdRelationalEntity` has its rows loaded (the lazy loader's
  own SELECT), recursed into depth-first and deleted post-order — the deepest rows
  go first, the owner's row last, through `Remove`. Every BelongsToMany relation of
  every deleted row clears its link rows (the target rows live on), every BelongsTo
  target is left alone, a plain-target relation is left to the database's own
  `ON DELETE` rules, rows met over two paths die once and a cycle of relations ends
  at the visited set. Under a deferred session the loads run at once and the
  deletes queue — grandchildren, children and owner land in the delete phase in
  that order, and the delete order is the order the deletes were requested in, so
  an owner the session registered long before its cascade still deletes last; a
  rollback requeues them in that same order, and the re-run deletes the children
  before the owner again. Wrap
  the call in a transaction (`RunInTransaction` or the session) when atomicity
  matters: the cascade runs no transaction management of its own (the
  `demos/relations` demo runs the wrapper over enforced foreign keys).

The section below covers `LoadWith`, the one-query eager JOIN of the HasMany/HasOne/
BelongsTo relations; `BelongsToMany` loads through the lazy and the batch loaders only.

## Eager loading (JOIN)

`LoadWith` on the relational OPF loads a list of parents together with their
HasMany and HasOne relations in ONE query: every requested relation adds a
LEFT JOIN leg to the parent select, and its columns come back aliased under
the relation name (`d_Orders_id`, ...). The aliases stay inside the
identifier limit of the server: one longer than `dEagerAliasMaxLength`
(63 bytes by default - PostgreSQL's limit; lower it for a server with a
shorter one, Firebird 3 allows 31) takes an index form instead - the
relation's table becomes `d_0`, a column `d_0_2` for the third column of
the first relation. Parents are created by the call
(deduplicated by the primary key, ordered by it) and appended to the list
like `List` does.

```pascal
persons := TPersonOpf.TEntities.Create;
opf.LoadWith(persons, ['Orders']);
// one query brings the persons and their orders; every person's Orders
// list is filled, an empty list for a person without orders - never nil
```

An optional condition filters the parent rows; its parameter values come
from an object. Qualify parent columns with the table name when a joined
child table carries a same-named column:

```pascal
params.Name := 'Waldir%';
opf.LoadWith(persons, ['Orders'], params, 'person.name like :name');
```

Semantics and limits:

- Only HasMany (one-to-many), HasOne (one-to-one) and BelongsTo (many-to-one)
  relations are eager joined — all three join one target table by one key pair
  (a BelongsTo leg joins `ON` the target's key column = the owner's reference
  column, the declaration's own sides). BelongsToMany has no single-join shape -
  load it with `LoadRelationForList`, the one-query `WHERE ... IN (...)`
  batch loader. A BelongsTo child loads like a HasOne one: entity-owned, not
  identity-map tracked, the first matching row wins.
- `LoadWith` reads the relations from the class' shared metadata, so the
  entity class must inherit `TdRelationalEntity`, and so must the target
  of every requested relation - plain targets load with `LoadRelation`
  and `LoadRelationForList`.
- No two columns of one eager select may spell the same alias: relation
  `Orders` with a column `Archive_total` and relation `Orders_Archive` with
  a column `total` both spell `d_Orders_Archive_total`. The builder refuses
  such a pair with `EdSqlBuilder` rather than let one field answer for both
  relations.
- Children load shallow: their own relations stay unloaded. The order of
  children within a relation is not guaranteed (one ORDER BY cannot sort
  every relation at once); parents stream back in primary key order.
- The requested relations are marked loaded, so later `LoadRelation`
  calls for these parents do not re-query.
- A HasOne with several matching target rows loads the first one only,
  like a per-entity `LoadRelation` does; a HasOne without a matching row
  leaves its value unset.
- Under a session a reloaded parent gets this load's HasOne target in
  place of the previous one: the relation is refilled from scratch, so a
  reference to the earlier target does not survive the reload, and a
  target whose row is gone leaves the relation empty.

## Typed criteria API (filtering, ordering, paging)

Business code does not need SQL strings for its searches: the `Find` and
`List` overloads take a `TdCriteria` object and render it into the
select — the WHERE fragment, the ORDER BY and the LIMIT/OFFSET. The
string-condition `Find` overloads are removed in dOPF 4.0; a search
reads:

```pascal
crit := TdCriteria.Create;
try
  crit.Like('name', '%a%').OrderBy('id', False);
  opf.List(pers, crit);
finally
  crit.Free;
end;
```

The comparison terms: `Eq`, `Ne`, `Gt`, `Gte`, `Lt`, `Lte`, `Like`,
`In_` (a Pascal list of values), `IsNull`, `IsNotNull`. Every term joins
the previous ones with AND; a preceding `Or_`/`And_` call sets the
connector for exactly the next term. AND binds tighter than OR, so

```pascal
crit.Eq('id', 1).Eq('age', 2).Or_.Eq('id', 3).And_.Eq('age', 4);
```

renders `id = 1 AND age = 2 OR id = 3 AND age = 4` — SQL precedence, no
parentheses needed. `Group` embeds another criteria object as a
parenthesized term (it adopts and frees the argument):

```pascal
crit.Eq('id', 1).Group(TdCriteria.Create.Eq('age', 2).Or_.Eq('age', 3));
// id = 1 AND (age = 2 OR age = 3)
```

`OrderBy(field)` appends to the ORDER BY list (`AAscending = False` for
DESC); `Limit(count, offset)` adds the paging clause. The clause is
`LIMIT n OFFSET m`: SQLite, MySQL/MariaDB and PostgreSQL take it as is,
and the SQLdb broker refuses the servers whose pagination syntax differs
(Firebird, MSSQL, Oracle, ...) with an `EdQuery` — their explicit-SQL
`Search` path remains.

The values always travel as bound parameters (`:d_c0`, ...), never
interpolated into the SQL text; a null or unassigned value raises
`EdSqlBuilder` (`IsNull`/`IsNotNull` express that), and field names must
be plain identifiers — they reach the SQL quoted (`FieldQuote`).

Notes:

- The caller owns the criteria object — the OPF never frees a passed
  object, like the params object of `Search`. `Group` is the exception:
  it adopts and frees its argument, so it takes the chained
  `TdCriteria.Create` inline.
- `Find(entity, criteria)` fills the entity, `Find(entity, list,
  criteria)` fills both, `List(list, criteria)` fills the list; the
  entity-level wrappers (the OPF specialized over one entity) take the
  same overloads without the entity argument.
- A nil criteria is the full select: the `Find`/`List` overloads take it
  as "no filter" and read every row — the statement is the one an empty
  `TdCriteria` renders (no WHERE, no ORDER BY, no LIMIT). An empty
  criteria object keeps exactly that meaning, the two forms never
  diverge.
- Raw SQL keeps its explicit `Search`/`List` entry points: a statement
  the criteria API cannot express goes there, not into `Find`.
- The demo in `demos/query` uses the criteria API with no SQL strings.

### Count and Exists

`Count(criteria)` answers the number of rows the criteria selects —
`select count(*) from <table>` over the criteria's WHERE, read as Int64.
`Exists(criteria)` answers whether at least one row matches —
`select 1 from <table>` over the same WHERE, deliberately without a
LIMIT clause, so the statement stays portable over the dialects whose
pagination the broker refuses. The nil rule of Find/List applies to
both: nil (or an empty criteria) is the whole table.

```pascal
crit := TdCriteria.Create;
try
  crit.Like('name', '%a%');
  WriteLn('Matches: ', opf.Count(crit));
  WriteLn('Any match: ', opf.Exists(crit));
finally
  crit.Free;
end;
```

Every OPF flavor carries the two — the plain and relational OPFs, the
entity-level facades and the session OPFs inherit them — and the
criteria bindings travel with the UseUtf8 switch like every criteria
read. Both are reads: no transaction is asked for, and a session's
identity map is untouched by them.

### Paging

`Page(list, criteria, pageIndex, pageSize, total)` is Count and the page
in one call: two statements run — `select count(*)` lands the where's row
count in `total`, then the paged select fills `list` over the same where,
the criteria's order by and the broker's limit clause (`LIMIT pageSize
OFFSET (pageIndex-1)*pageSize`). The result is True when the page carries
rows; a page beyond the last is an empty False with the total still
counted.

```pascal
crit := TdCriteria.Create;
try
  crit.OrderBy('id');
  PageIndex := 1;
  while opf.Page(pers, crit, PageIndex, 50, Total) do
    Inc(PageIndex); // Total comes back with the first call
finally
  crit.Free;
end;
```

`pageIndex` and `pageSize` must be 1 or higher — anything below refuses
with `EdOpf` naming the argument — and a criteria that already carries a
`Limit` refuses too: the page frame is the one limit of the statement,
never a silent override. On the dialects whose pagination the broker
refuses (Firebird, MSSQL, Oracle, ...) the paged statement refuses like a
criteria `Limit` does — the explicit-SQL `Search` path stays. A select
without an order by has no page contract: order the criteria when the
pages must be stable.

## Nullable types

NULL and "empty" are different things: an `Amount` column can hold `NULL`
and it can hold `0`. The sentinel guessing of the removed `Nulls` switch
(a property equal to 0/'' was written as NULL, which made storing a real
0 impossible) is gone; the nullable wrappers make it explicit instead:

```pascal
uses dNullable;

type
  TPerson = class(TObject)
  private
    FId: Int64;
    FName: string;
    FAmount: TdNullableInt; // the entity owns the wrapper
    function GetAmount: TdNullableInt;
    procedure SetAmount(AValue: TdNullableInt);
  public
    destructor Destroy; override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property Amount: TdNullableInt read GetAmount write SetAmount;
  end;

destructor TPerson.Destroy;
begin
  FAmount.Free; // the entity owns its wrapper
  inherited;
end;

function TPerson.GetAmount: TdNullableInt;
begin
  if FAmount = nil then
    FAmount := TdNullableInt.Create; // bare: HasValue = False, i.e. NULL
  Result := FAmount;
end;

procedure TPerson.SetAmount(AValue: TdNullableInt);
begin
  if AValue = FAmount then
    Exit; // assigning the current wrapper back must not free it
  FAmount.Free; // the setter frees the wrapper it replaces
  FAmount := AValue;
end;
```

The wrappers (unit `dNullable`): `TdNullableInt` (Integer),
`TdNullableInt64`, `TdNullableBool`, `TdNullableFloat` (Double),
`TdNullableStr` (string), `TdNullableDate`, `TdNullableTime` and
`TdNullableDateTime` - published specializations of
`generic TdNullable<T>`. Assigning `Value` marks the wrapper
(`HasValue := True`), `Clear` drops it (`HasValue := False`, the stored
value zeroes), `TdNullable.Create(x)` builds a marked one.

Mapping semantics (unit `dUtils`, every read and write path):

- Writing (`Add`, `Modify`, the dataset fills): `HasValue = False` - and a
  nil wrapper whose getter was never called - travels as **NULL**.
  `HasValue = True` travels as the value, and a real **0 stays 0**, an
  empty string stays an empty string: nothing maps sentinels to NULL.
- Reading (`Get`, `Find`, `List`, `LoadWith`, the batch loaders): a NULL
  column yields `HasValue = False` (the stored `Value` zeroes, so the
  wrapper reads back deterministic); a value yields `HasValue = True`
  plus `Value`.

Notes:

- The wrapper property must be **published** to be mapped, like every
  entity property. The wrappers also work standalone as plain nullable
  storage, no OPF needed.
- **The entity owns its wrappers** (see the ownership contract): the lazy
  getter creates, the setter frees the replaced wrapper, the destructor
  frees the current one. The mapping treats a nil wrapper as NULL - it
  never creates, frees or replaces a wrapper.
- The detection is `InheritsFrom(TdNullableValue)`: a custom
  `specialize TdNullable<T>` subclass that re-publishes `Value` maps the
  same way when its `Value` kind is one of the supported ones (Integer,
  Int64, Boolean, Double/string and the date/time family). A wrapper
  with an unmapped inner kind is skipped by the mapping in both
  directions, nil wrapper or not (the declared property type decides
  when the instance does not exist yet): writes send no value for it
  (the column keeps its default, a fresh parameter travels as NULL) and
  reads never touch the wrapper.

## UseUtf8

`UseUtf8` is a switch of the OPF and of the query (`Opf.UseUtf8 := True;` — the query
forwards it to its broker). It decides how string values travel between the entity and
the dataset in every mapping path (`dGetFields`/`dSetFields` and the param twins of
unit `dUtils`):

- The default `False` copies the string as it is, bytes to bytes.
- `True` converts at the boundary, so that the entity's string properties carry
  UTF-8: a read runs the field's (or parameter's) string through `UTF8Encode` into the
  property, a write runs the property through `UTF8Decode` into the field/parameter.
  The dataset side is a plain `string` in the system default code page: the write's
  `UTF8Decode` yields a `UnicodeString`, and its conversion into the `string` the
  field or parameter takes lands in that code page — a character it cannot represent
  (Cyrillic on a Western Windows, say) is substituted there and does not come back on
  the read. With UTF-8 as the system default code page nothing is lost. Nullable
  string wrappers take the same path.

```pascal
opf.UseUtf8 := True; // the entity's string properties carry UTF-8 from here on
```

## Sessions and ownership

A `TdSQLdbSession` is the unit of work: one owner of the OPF instances a
piece of business code needs, plus the transaction scope they run in.

```pascal
type
  // one alias per entity class - the typed entry point of the session
  TPersonOpf = specialize TdGSQLdbSessionOpf<TPerson>;

var
  Sess: TdSQLdbSession;
  Opf: TPersonOpf;
begin
  Sess := TdSQLdbSession.Create(con);
  try
    Opf := TPersonOpf.Create(Sess); // cached by entity class
    Opf.Entity.Name := 'Waldir';
    Opf.Add;
    Sess.Commit; // StartTransaction / Commit / Rollback / RunInTransaction
  finally
    Sess.Free; // frees every OPF it handed out
  end;
end;
```

- `TdSQLdbSession.Create(connection)` — the session is not owned by the
  connection; free it when the unit of work ends. The connection stays
  open for the next one.
- The OPF comes from `TPersonOpf.Create(Sess)` and is created ownerless:
  the session is its only owner. The table name comes from
  `TdTableRegistry` (the class name without the leading letter when the
  class is unregistered).
- **One OPF per entity class per session.** A second `TPersonOpf.Create`
  over the same session raises `EdOpf`; everything routes through the
  cached instance. Two sessions over one connection keep their own
  OPFs.
- The typed entry point is the specialization alias rather than a
  `Sess.Opf<TPerson>` method: FPC 3.2.2 supports no generic methods, and
  a class-constrained generic accessor routine cannot repeat its forward
  declaration in the implementation. The relational flavor
  `TdGSQLdbRelationalSessionOpf<T: TdRelationalEntity>` exists for
  entities with relations.
- The transaction methods (`StartTransaction`, `Commit`, `Rollback`,
  `InTransaction`, `RunInTransaction`) delegate to the connection, so the
  transaction model of the next section applies unchanged.
- A connection destroyed before the session is noticed through a free
  notification: the cached OPFs are dropped and every later session call
  raises `EdOpf` — a dead session answers, it does not touch a dangling
  connection.

### The identity map

A session OPF keeps an identity map (`TdIdentityMap`): one live instance
per database row per session. Whatever loads a row — `List`, `Find`, the
relation loaders, `LoadWith` — hands out the same instance and refreshes
its state from the fresh query result: the row wins the state, the map
wins the identity. The map owns every instance it tracks, until the
session dies:

- the lists a session OPF fills are turned non-owning — freeing them never
  frees the instances, the session does. Never free a session-tracked
  instance yourself, and do not keep references past the session;
- `Add` tracks the inserted row right away (as a stub instance the first
  load refills), so subsequent loads resolve to one instance — unless the
  row's key is unknown (an insert that omitted the primary key, which the
  broker cannot report): nothing is tracked then, and the first load
  creates the row's instance;
- `Remove` evicts the row's lookup entry — a later load creates a fresh
  instance, while the removed one stays alive until the session ends
  (references handed out before remain valid);
- the single-entity `Find`/`Get` fill the passed object as everywhere
  else and keep the tracked instance in sync from the same row — the
  passed object remains yours;
- rows without a key (a NULL key column, raw SQL that does not project
  the primary keys) load as fresh instances each time — an empty string
  is not "without": `''` is a key like any other, tracked by `Add` and
  evicted by `Remove` under the same key a load finds it by;
- to-many children and loaded rows are tracked; HasOne/BelongsTo targets
  are not — the entity owns them, as the contract below says.

Outside a session nothing changes: every OPF over a bare connection keeps
the immediate, owning behavior described below.

### Deferred writes: Flush and Apply

A session can also hold the writes back: set `Deferred := True` and its
OPFs queue `Add`/`Modify`/`Remove` calls instead of running SQL right
away (the default stays immediate — nothing changes until you opt in).
The queue lives on the session next to the identity map, and `Flush`
replays it: the queued inserts, then the dirty-checked entities (only
those whose values differ from the snapshot taken at registration), then
the deletes. Each phase runs in the order Flush sorts the queue into —
the dependencies the related-write saves registered first, the enqueue
order between them — so writes with
foreign-key dependencies between them hold — a parent queued before its
child inserts first, a child queued before its parent deletes first, a
BelongsTo target updates before its owner's statement reads the
reference it propagates. Entries the write events (`OnUpdating`/
`OnUpdated`) create mid-flush go to the next Flush, wherever in the
queue they sit; the identity-map
maintenance fires at Flush, when the write really happens.

```pascal
Sess := TdSQLdbSession.Create(con);
try
  Sess.Deferred := True; // opt-in: from here on Add/Modify/Remove queue
  Opf := TPersonOpf.Create(Sess);

  Opf.Entity.Name := 'Waldir';
  Opf.Add; // queued, no SQL yet

  Pers := TPersonOpf.TEntities.Create;
  try
    Opf.List(Pers);              // loads are not deferred
    Sess.Track(Pers[0]);         // dirty-check membership: snapshot NOW
    Pers[0].Name := 'Changed';   // the flush writes exactly this delta
    Sess.Flush;                  // INSERT + one UPDATE
    Sess.Commit;                 // or Sess.Apply = Flush + Commit
  finally
    Pers.Free; // non-owning, the session keeps the instances
  end;
finally
  Sess.Free; // unflushed work dies with the session
end;
```

The rules, in detail:

- **Register first, then edit.** `Sess.Track(entity)` (and a queued
  `Update`) snapshots the entity's published values at registration;
  what changes after that is the dirt `Flush` writes. An unchanged
  entity produces no UPDATE at all — the dirty check compares values,
  so re-reading an identical row never looks like a change, and NULL
  (the nullable wrappers) is distinct from an empty value. The dirty
  update writes the non-key columns only, like a default `Modify`.
- One entry per entity: a repeated `Track` adds nothing, an explicit
  operation replaces a pending one, `Update` of a row this session has
  not inserted yet stays an insert, `Track` over a pending operation
  keeps that operation (and its executor), and `Delete` of a
  still-unwritten insert drops the entry entirely. A `Delete` of a
  loaded row queues a normal DELETE.
- The entity's class must have a session OPF **by registration time**
  (`Sess.Track/Insert/Update/Delete` refuse otherwise); the deferred
  `Opf.Add` path always has one — its own.
- `Flush` runs no transaction management of its own: the transaction
  model applies unchanged. Under the strict default the flush is refused
  with the usual `EdQuery` until you call `StartTransaction` — the queue
  stays intact for the retry; in the compatibility mode the writes go
  into the implicit transaction.
- A failure aborts the flush, and what did not run yet stays queued.
  What happens to the failing entry depends on whether its statement
  ran: a statement that did not run (the database refused it,
  `OnUpdating` raised) leaves the entry queued — a retry runs it. A
  failure *after* the statement ran (`OnUpdated` raised, the key
  read-back failed) counts the write as done: the error still surfaces
  from `Flush`, the entry closes as executed and the identity map is
  already up to date, and the next `Flush` never repeats that statement.
- The write events (`OnUpdating` before the statement, `OnUpdated`
  after it) may work with the session while the flush runs. Entities
  they newly queue run at the next `Flush`. On the entity being
  written their changes take effect at once: a `Delete` replaces the
  running insert (the delete phase of the same `Flush` removes the
  row), and a property changed by `OnUpdated` is **not** written by
  the statement that fired it — the entity stays measured against the
  values that statement wrote, so the next dirty check writes the
  change (for an insert that is the same `Flush`: its dirty-check
  phase follows the inserts). Rolling the session back, flushing it
  again (`Flush`/`Apply`), or starting a transaction scope
  (`RunInTransaction`), from inside its own flush is refused with
  `EdOpf`.
- `Apply` is `Flush` + `Commit`; flushing nothing with no transaction
  active is an explicit `EdOpf`, not a silent no-op.
- `Rollback` (and the session's death) clears the queue without writing.
  A rollback also brings the deleted rows back, and their identity-map
  entries with them — a later load still resolves to one instance per
  row, to the one tracked before the delete: a row inserted under the
  same key before the rollback had taken the entry, and gives way.
- A scope that rolls back keeps the queue instead. Whatever its body
  flushed — or a `Flush` that failed on a statement — wrote into the
  transaction the rollback undid, so the statements that ran are
  pending again and a retry of the scope replays them: an insert or an
  update is the operation it was (measured against the values it had),
  a delete is queued anew. Work the scope never flushed is untouched.
  Two later registrations stand in the way of that: a `Delete` registered
  after the statement that wrote the entity (a rolled-back insert leaves
  it nothing to delete), and a registration made for an entity whose
  delete the scope ran. A scope that found a transaction open — joined
  or adopted — rolls back the whole of it, so what earlier flushes wrote
  into that transaction comes back to the queue as well.
- The session's `Commit` retires these records together with the
  eviction records (a scope of its own does so at its commit).
- A transaction can end without the session — a commit through the
  connection directly — and what it wrote is final all the same: none
  of it may come back at a later rollback. Every record of both
  journals carries the transaction it was made in. The connection knows
  that transaction by counting the ones it saw end (it takes note
  before and after each statement of its queries and in its own
  transaction calls). The session retires the records of the
  transactions that are over wherever it looks — at `Flush`, `Rollback`
  and the start of a scope — and a rollback restores the records of the
  transaction it ends alone: a row deleted in a committed transaction
  stays evicted, a statement it flushed is never queued again. A
  failing scope restores only what the rollback it performs ended: a
  transaction its body committed itself stays committed, even though
  the scope fails.
  Not seen: a transaction ended and the next one started by statements
  that bypass dOPF's queries in between — the session takes them for
  one. Rolling back through the connection directly is not reconciled
  either — the rows come back, their identity-map entries and queued
  statements do not: use the session's `Rollback` or its scopes.
- Do not free an entity that is still queued: the entries reference the
  instances until `Flush`/`Rollback`/the end of the session.
- Freeing a session OPF early drops its work with it — the queued
  entries and the records of what it flushed into a transaction that is
  still open (a rollback would put those back): the entries call the
  OPF's own write methods and must not outlive it. The entity instances
  themselves stay with the session. Work of other session OPFs survives.
  A relational OPF's key pairs (the hand-offs its relation saves
  registered) die with it the same way: they leave the pending entries
  and the journals, and an entry two OPFs share survives the OPF that
  queued it when the other's pairs are still on it — a pending entry
  hands its statement over to the surviving pair's target, and so does
  the journal record of a statement that already ran into the open
  transaction: a rollback then replays the shared write through the
  surviving target instead of losing it.
- `SaveWithRelations` follows `Deferred` like `Add`/`Modify`: under a
  deferred session it registers the main entity's write — an insert, or
  an update that the dirty check measures like a queued `Update` (so
  register first, then edit) — and `Flush` runs the whole graph: the
  children's writes and the link syncs queue the same way, and the key
  pairs register as dependencies (a BelongsTo target before its owner,
  the children after it, an unchanged child written all the same — its
  executor carries the
  foreign-key propagation). `DeleteWithCascade` queues through the
  relational entity OPFs the same way: the loads run at once, the child
  deletes and link clears queue, the owner's row goes last. The session
  itself has no `SaveWithRelations`/`DeleteWithCascade` methods: call
  them on the relational entity OPF the session handed out.

### The ownership contract

Who frees what, everywhere in dOPF:

- **The session owns the OPFs it handed out.** Freeing the session frees
  them; freeing the connection first is safe (see above); freeing an OPF
  yourself early is allowed — the cache drops it through the same
  notification and never hands out a freed object.
- **An OPF owns its `Entity`** (`TdGEntityOpf.Entity`): freed with the
  OPF, replaced by whoever assigns the property.
- **The connection owns the OPFs created the old way**
  (`TOpf.Create(con, 'person')`): those OPFs are components of the
  connection and die with it — do not free them afterwards. The internal
  query of an OPF is owned by the OPF itself, so a connection destroyed
  before its OPFs can no longer free a query behind their backs (this
  used to be a double free when the destruction order was unlucky).
- **An entity owns its loaded relations** (`TdRelationalEntity`): the
  HasOne target and the HasMany/BelongsToMany lists of one entity are
  freed with the entity, replaced when re-loaded, and freed early by
  `UnloadRelation` — references to the list taken before become invalid,
  the next load queries again. Under a session the lists hold no ownership
  of their items: the identity map owns the children, so unloading frees
  the list while the children stay alive (tracked) in the session.
- **An entity owns its nullable wrappers** (`TdNullable*`): created by
  the entity's lazy getter, freed and replaced by the property setter,
  freed with the entity. The mapping treats a nil wrapper as NULL — it
  never creates, frees or replaces a wrapper.
- **`GetRelatedObjectList` returns a non-owning copy** of the entity's
  list: free the returned list object freely, never its items — they
  stay with the entity.
- **A `TEntities` list owns its entities** outside a session:
  `Find`/`List`/`LoadWith` append freshly created rows and
  `TFPGObjectList` frees them with the list. The lists a session OPF
  fills are the exception — they come back non-owning, the identity map
  owns the instances (see above). `SafeCastList` returns a non-owning
  typed view — free the view, not its items.
- Do not keep references past the death of their owner: after
  `UnloadRelation`, after freeing an entity, after freeing the session's
  OPF. The safe pattern is to re-request (`GetRelatedObject` reloads) or
  to free owners in the reverse order they handed things out.

The demo in `demos/session` runs a scenario through a session, including
a rolled-back unit of work, with no `Opf.Free` anywhere.

## Transactions

All queries of a connector share a single transaction, and with FPC SQLdb it
is started implicitly by the first statement: read a row and the transaction
is already open.

Since dOPF 4.0 the writes require an explicit transaction (see
StrictTransactions below): `Add`, `Modify`, `Remove` and `Query.Execute`
run their SQL inside the transaction you opened, and `Apply` flushes the
query's cached updates (if any) and commits it. The model:

- `StartTransaction` adopts an implicitly started transaction (only a
  transaction you started yourself makes it raise `EdConnection`), so an
  explicit unit of work can begin anywhere in the session.
- The query-side transaction methods (`Apply`, `ApplyRetaining`, `Undo`,
  `UndoRetaining`, `Commit`, `Rollback`) require an active transaction;
  in strict mode a missing one raises `EdQuery`, in compatibility mode
  they are ignored with a logged warning.
- `Connection.CommitIfActive` closes the implicit transaction a read may
  have started; it is a no-op when none is active.
- `Connection.TransactionsEnded` counts the transactions the connection
  saw end: it takes note of the transaction state before and after each
  statement of its queries and in its own transaction calls. A session
  stamps its journal records with that count, so its rollback restores
  the records of the transaction it ends alone (see *Deferred writes*).

An explicit unit of work:

```pascal
con.StartTransaction;
try
  opf.Add;
  opf.Modify;
  opf.Apply; // commits
except
  con.Rollback;
  raise;
end;
```

A scoped helper without the try/except boilerplate:

```pascal
type
  TOrdersForm = class(TForm)
    procedure SaveAll;
  end;

procedure TOrdersForm.SaveAll;
begin
  opf.Add;
  opf.Modify;
end;

con.RunInTransaction(@SaveAll); // atomic: Commit on success, Rollback on error
```

When a transaction is already active, what `RunInTransaction` does with it
depends on who started it:

- An **explicit** transaction — opened with `StartTransaction` or by an outer
  `RunInTransaction` — is joined: the callback runs inside it, an error rolls
  back the whole transaction, and on success it is left open for its owner to
  commit.
- An **implicit** transaction — the one SQLdb starts on the first statement,
  so a read before the scope leaves one open — is adopted: the scope makes it
  its own and commits it on success, an error rolls it back. Nobody else
  would commit it: an implicit transaction has no owner.

Either way the promise holds — Commit on success, Rollback on error: the
transaction the scope started or adopted is committed when the scope
returns, the one it joined by its owner, and no write is left in an open
transaction that nobody would commit. A missing callback raises
`EdConnection`.

### StrictTransactions

Since dOPF 4.0 this is the default: every write requires an explicit
transaction. `Add`, `Modify`, `Remove`, `Query.Execute`, the cached-update
flushes `Query.Apply`, `Query.ApplyRetaining` and `Query.ApplyUpdates`, and
the dataset writes `Query.Post` / `Query.Delete` (they write directly when
SQLdb's `sqoAutoApplyUpdates` is enabled) raise `EdQuery` until you call
`StartTransaction` or `RunInTransaction` (a commit without an active
transaction becomes an `EdQuery` error as well). `Query.Open` and
`Active := True` reject statements whose leading keyword is a write verb
(PostgreSQL `insert ... returning` included); the SQL text is not parsed,
so a CTE-wrapped write is not detected — route such statements through
`Query.Execute`. Reads run without a transaction, as before.

Set

```pascal
con.StrictTransactions := False;
```

to restore the historical behavior: writes run inside the implicit
transaction whether you opened one or not.

## DDL and migrations

The same metadata the statements are built from can build the schema:
`TdGCreateTableBuilder` renders the `CREATE TABLE` of a table, `TdSQLdbMigrator`
runs versioned migrations, single DDL statements and the schema diff over the
connection's usual query path. Three dialects — SQLite, PostgreSQL and MySQL,
classified by substring from the connector type (`dDialectOfConnector`); every
other connector type is refused with a named error. The schema diff reads the
existing schema per dialect too: `PRAGMA table_info` at home, `information_schema`
on the servers bound to the database in force. The dialect behavior is pinned by
golden strings and broker doubles in `tests/test_migrator.pas` and
`tests/test_schema_diff.pas` — no live PostgreSQL/MySQL server is exercised. The
section is exercised by `tests/test_ddl.pas`, `tests/test_migrator.pas`,
`tests/test_schema_diff.pas`, the `demos/ddl` demo and the `demos/ddl_diff`
demo.

### CREATE TABLE from the entity

The builder reads the table object the OPF uses: the columns are the published
properties the INSERT path writes and reads — the same `IgnoredFields` /
`WatchedFields` filter, but the primary keys stay in, a DDL without them is
meaningless. The column types are the ones the value mapping carries
(`dColumnTypeSql`), per dialect:

| Property | SQLite | PostgreSQL | MySQL |
|---|---|---|---|
| `Integer` | `INTEGER` | `INTEGER` | `INT` |
| `Int64`, `QWord` | `INTEGER` | `BIGINT` | `BIGINT` |
| `Boolean` | `INTEGER` | `BOOLEAN` | `BOOLEAN` |
| `Double`, `Single`, `Currency` | `REAL` | `DOUBLE PRECISION` | `DOUBLE` |
| `TDateTime` / `TDate` / `TTime` | `timestamp` / `date` / `time` | the same declared words | `DATETIME` / `DATE` / `TIME` |
| `string`, `Char` | `TEXT` | `TEXT` | `TEXT` |
| enumerations, sets | `TEXT` (identifier lists, as the mapping writes them) | `TEXT` | `TEXT` |
| `TdNullableInt` … `TdNullableTime` | the wrapped value's type, nullable | the same | the same |

The date/time family carries its declared words on SQLite and PostgreSQL — the
declared type decides how the connection reads the fields back (`AsDateTime` on a
`REAL` column is refused). MySQL takes `DATETIME` for the timestamp kind: its
native `TIMESTAMP` carries UTC semantics and a 1970 floor. The driver binds the
family with seconds precision on SQLite, so sub-second parts do not survive the
round trip there (the tests pin that granularity).

Ordinary properties are `NOT NULL` — since 4.0 only the nullable wrappers carry
NULL —, the wrappers are nullable. A single integer primary key becomes the
generated key, the only column shape the key read-back of `Add` works over, and
each dialect spells its own: SQLite the rowid alias (`id INTEGER PRIMARY KEY`),
PostgreSQL the SQL-standard identity (`id INTEGER|BIGINT GENERATED BY DEFAULT AS
IDENTITY PRIMARY KEY` — `BY DEFAULT` admits a hand-assigned key, which
`AIgnorePrimaryKeys` wants, and the broker reads the sequence with `lastval()`),
MySQL `AUTO_INCREMENT` (`LAST_INSERT_ID()` is in the broker already). A composite
or non-integer key falls to a
`PRIMARY KEY (a, b)` table constraint and gets no generated key (composite keys
are assigned by hand), and the columns of that constraint are `NOT NULL` whatever
their kind — a nullable wrapper used as a key included, since SQLite lets a NULL
pass a non-INTEGER `PRIMARY KEY` column. The render keeps that contract on its own:
`RenderColumns` forces the `NOT NULL` of the key members whatever the def says (a
hand-built def that forgot the flag produces the documented shape all the same), and
the members of the constraint are trimmed and must be named — `a,,b` is refused with
`Primary key column list must not carry an empty name.` instead of rendering a
broken constraint. The filters never drop a primary key
column — the constraint or the rowid alias would name a missing column — and a
key naming no published property is rejected with its name before the columns
are rendered.

A key the filters exclude is admitted only as the rowid alias: SQLite assigns
that one itself, and the INSERT path leaves it out on purpose — that is the
generated-key case. A composite or non-integer key that `IgnoredFields` names,
or that a non-empty `WatchedFields` does not, is rejected with its name
(`Primary key column "..." is excluded by IgnoredFields/WatchedFields`): the
INSERT path would leave the column `NOT NULL` without a value, and `Add` could
not insert a row into the table the builder made. A property the mapping does
not carry is rejected with its name instead of failing later on the unbound
parameter.

`AFieldQuote` quotes the column names like in every builder. The table name is
never quoted (see the FAQ), so a table the builder creates is a table the
statements address — and the name must be a plain identifier, the rule of the
criteria field names: a letter or an underscore first, then letters, digits
and underscores. A space, a quote or a semicolon would end the name and start
something else, so any other name is refused by name (`Table name must be a
plain identifier: "..."`), by `Sql` and `Build` through one and the same
check. For a nil table both answer an empty string — there is nothing to
build, and `ExecuteDdl` refuses the blank statement.

Usage, from `demos/ddl` (the demo compiles these lines):

```pascal
type
  TPersonTable = specialize TdGTable<TPerson>;
  TPersonDdl = specialize TdGCreateTableBuilder<TPersonTable>;
  Topf = specialize TdGSQLdbEntityOpf<TPerson>;
...
  tbl := TPersonTable.Create;
  tbl.Name := 'person';
  mig.ExecuteDdl(TPersonDdl.Sql(tbl));
```

`Build`, the instance method of the family, renders the `CREATE TABLE IF NOT
EXISTS` form through its Boolean argument, off by default on this type. The
flag has no meaning of its own in the family — every builder names it — and
the abstract `TdSqlBuilder.Build` defaults it to True: a call through the
base type renders the `IF NOT EXISTS` form, which is why the builders are
used through their own types.

### Foreign keys and mapping tables from the relations

The relation declarations the loaders read build the schema's referential part too.
`TdMetadataRegistry` resolves them into `TdTableDef`/`TdForeignKeyDef` structures
(`core/dsqlbuilder.pas`), and `TdCreateTableSql.Render` — the one rendering point the
`CREATE TABLE` builder uses itself — renders them (`tests/test_ddl.pas` pins the SQL):

- `EntityForeignKeys(EntityClass)` answers one
  `FOREIGN KEY (<local key property>) REFERENCES <target table>(<foreign key>)` per
  `BelongsTo` declaration of the class' own map, in declaration order, without action
  clauses — `NO ACTION` is the SQL default and the intended one: a parent with
  children fails loudly instead of cascading or nulling silently. `HasMany`/`HasOne`
  put their foreign key into the target table only through that target's own
  `BelongsTo` — the set comes from the class' own declarations, deterministically; a
  class without `BelongsTo` relations answers an empty array.
- `LinkTableDef(OwnerClass, 'Tags')` answers the `CREATE TABLE` definition of the
  mapping table behind a `BelongsToMany` relation: the two key columns `NOT NULL`
  (their types from the key properties of each side — the owner's `ALocalKey`
  property and the target's `id`, the column the loader joins on; a TEXT key carries
  as `TEXT`, an unmapped one is refused by name), `PRIMARY KEY (a, b)` over both, and
  two `FOREIGN KEY`s with `ON DELETE CASCADE` — a link row has no life of its own.
  There is no `ON UPDATE` clause and no generated key: the pair is assigned by hand.
  The owner table the first foreign key references: pass the name the entity's own
  `CREATE TABLE` carries as the third argument (`LinkTableDef(OwnerClass, 'Tags',
  'persons')`) — an empty name resolves through the class-to-table registry
  (`RegisterEntityTable`), like every relation load does; a schema built under
  neither the registry's name nor the class-name fallback must pass the name, or the
  foreign key points at the fallback and the enforced key fails on the first row.

The entity def itself carries no foreign keys — the class' own ones merge in by
assignment, and the renders compose. From `tests/test_ddl.pas`:

```pascal
var
  tbl: TFkPersonTable;
  Def: TdTableDef;
begin
  tbl := TFkPersonTable.Create;
  try
    TFkPersonDdl.MakeTableDef(tbl, Def);
    Def.ForeignKeys := TdMetadataRegistry.EntityForeignKeys(TFkPerson);
    // CREATE TABLE fkperson (id INTEGER PRIMARY KEY, name TEXT NOT NULL,
    //   tagid INTEGER NOT NULL, code TEXT NOT NULL,
    //   FOREIGN KEY (tagid) REFERENCES fk_tags (id))
    Sql := TdCreateTableSql.Render(Def, dialectSQLite, False, '');
```

```pascal
  Def := TdMetadataRegistry.LinkTableDef(TFkPerson, 'Tags');
  // CREATE TABLE fkperson_tags (person_id INTEGER NOT NULL,
  //   tag_id INTEGER NOT NULL, PRIMARY KEY (person_id, tag_id),
  //   FOREIGN KEY (person_id) REFERENCES fkperson (id) ON DELETE CASCADE,
  //   FOREIGN KEY (tag_id) REFERENCES fk_tags (id) ON DELETE CASCADE)
  Sql := TdCreateTableSql.Render(Def, dialectSQLite, False, '');
```

The table names and the reference tables reach the statement unquoted — plain
identifiers, refused by name otherwise — and `AFieldQuote` quotes the column names
and lists, like everywhere. SQLite does not enforce foreign keys until the
connection asks for it: `PRAGMA foreign_keys=ON` is the caller's explicit decision,
the library does not silently change the connection state — and within a
transaction the pragma is a no-op, so the SQLite3 connection takes it as a
connect-time param (`foreign_keys=ON`), which `demos/ddl_diff` sets before
`Connect` and then shows both a refused link row and the cascade.

### Schema diff

`EnsureSchema` compares the defs with the existing schema and executes what is
missing — the entry point is the migrator itself, which owns the connection, the
query and the statement discipline. The defs come from the builder and the
resolvers of the section above. From `demos/ddl_diff`:

```pascal
  SetLength(Defs, 3);
  // the person table with its own foreign keys merged in
  TPersonDdl.MakeTableDef(ptbl, Defs[0]);
  Defs[0].ForeignKeys := TdMetadataRegistry.EntityForeignKeys(TPerson);
  TTagDdl.MakeTableDef(ttbl, Defs[1]);
  // the mapping table of the BelongsToMany relation - the owner table
  // named explicitly, the same name the def above carries
  Defs[2] := TdMetadataRegistry.LinkTableDef(TPerson, 'Tags', ptbl.Name);
  Plan := mig.PlanSchema(Defs);
  for I := 0 to Pred(Plan.Count) do
    WriteLn('  ', Plan[I]);
  mig.EnsureSchema(Defs);
```

- The whole plan is vetted before the first statement executes (the discipline of
  `MigrateDown`): the defs render first — a non-plain table name, an empty column
  list or an unmapped column refuse before anything runs — then the existing
  schema is read and compared, and only then does the execution start. A bad def
  anywhere in the list stops everything, a good table before it is not created
  either.
- Compared is the presence of the tables and of the columns — name and declared
  type. The names compare case-insensitively; the declared types are equal when
  they read the same way back on the dialect in force. Outside the date/time
  family the affinity classes decide, and the canonical catalog words of the
  servers class the way the SQLite words do: `INTEGER` accepts the database's
  `INT`, `TINYINT`, `BIGINT` (on the servers also `integer`, `bigint`),
  `TEXT` its `varchar(100)` and `CLOB` (also the servers' `character varying`),
  `REAL` its `DOUBLE` (also `double precision`); MySQL stores a `BOOLEAN` column
  as `TINYINT` and answers its catalog with it, so the def's boolean reads the
  tinyint back. The date/time family travels together — `datetime` passes for
  the def's `timestamp`, and so do the servers' canonical words (PostgreSQL's
  `timestamp without time zone`, MySQL's `timestamp`), while a `NUMERIC` column
  does not although its affinity class is the same one (the field kind of the
  result set keys on the declared word itself, `AsDateTime` on a non-date column
  refuses). Deliberately not compared: `NOT NULL`/`PRIMARY KEY` and the other
  constraints (they do not ALTER), and the extra columns the database may carry
  beyond what the entity maps.
- A missing table is created, without `IF NOT EXISTS` — the absence is checked. A
  missing column arrives as a bare `ALTER TABLE <t> ADD COLUMN <name> <type>` —
  no `NOT NULL`, which SQLite and PostgreSQL refuse without a default on a
  non-empty table (MySQL would fill its own defaults behind the diff's back).
  The rows written before the diff read the added column as NULL: zero values for
  the ordinary properties, `HasValue=False` for the nullable wrappers.
  `tests/test_schema_diff.pas` pins the CREATE and ALTER goldens, the NULL reads,
  the type-mismatch refusal, the affinity acceptance and the idempotence through
  the statement counter — over the real in-memory SQLite and over a catalog
  double for the server dialects, no live server.
- A column that is there under a declared type that reads differently refuses the
  whole run with both declarations — the diff does not alter a column type
  (SQLite cannot, the servers are not asked to), and a silent bypass would break
  the mapping of the read path:
  `Column "Rate" of table "diffperson" is declared "INTEGER" in the database but "REAL" in the definition: SQLite cannot alter a column type.`
  The server dialects answer with the same shape and their own words:
  `... is declared "INTEGER" in the database but "DOUBLE PRECISION" in the definition: the diff does not alter column types.`
- The defs are compared with the database, not with themselves: two defs of the
  same table in one list plan two `CREATE TABLE` statements, and the second one
  fails at execution. Pass every table once.
- Each statement runs through `ExecuteDdl` with its own transaction: a failing
  one stops the run, the statements before it stay applied.
- The schema reads are SELECTs in every dialect: SQLite goes through
  `PRAGMA table_info`, PostgreSQL and MySQL through `information_schema.columns`
  bound to `:table_name` and to the database in force (`current_schema()` /
  `DATABASE()`, the same scoping the version table look applies — the catalog
  answers the type as the server canonicalises it: `integer`, `double precision`,
  `timestamp without time zone`, `tinyint`). The presence look on the servers
  filters to `BASE TABLE`, so a same-named view or another schema's same-named
  table answers nothing.
- Reading the schema is a SELECT in every dialect, so `PlanSchema` and an
  up-to-date `EnsureSchema` execute no statement at all — the call is idempotent,
  and the second diff of an unchanged schema runs nothing.
- `PlanSchema(ATables)` answers the same statements without executing them — a
  `TStringList` the caller frees; for review and logs.

### Versioned migrations

`TdSQLdbMigrator` (or the generic `TdGMigrator` over any broker pair) keeps a
version table — `schema_version` by default, the name configurable through
`VersionTableName` (a plain identifier: letters, digits and underscores, no
digit first, folded to lower case; anything else, an empty name included, is
refused with `EdMigrator`; the migrator quotes the name in its own SQL the
dialect's way — double quotes, MySQL backticks — so a reserved word is a valid
name), the columns fixed (`version INTEGER PRIMARY KEY, name TEXT NOT NULL` on
SQLite and PostgreSQL, `version INT PRIMARY KEY` on MySQL — the versions are
inserted explicitly, no generated key) — and applies what the table does not
list yet. The table's presence is looked up per dialect too: `sqlite_master` at
home, `information_schema.tables` on the servers — bound to the database in force
(`current_schema()` on PostgreSQL, `DATABASE()` on MySQL) and to real tables, so
another schema's same-named table or a view answers nothing
(`tests/test_migrator.pas` pins the SQL and DDL of all three, and
`MigrateUp` over a PostgreSQL broker double). From `demos/ddl`:

```pascal
  mig := TdSQLdbMigrator.Create(con);
  up1 := TStringList.Create;
  up1.Add('create table setting (id integer primary key, ' +
    'code text not null, value text not null)');
  down1 := TStringList.Create;
  down1.Add('drop table setting');
  mig.RegisterMigration(1, 'create setting', up1, down1);
  mig.MigrateUp;
```

- The operator lists are copied at registration and stay the migrator's own:
  nothing hands the copies out, so the caller may change or free its objects
  afterwards. Blank lines in them are readability, not operators: they are
  never sent to the database. An up list without an operator is a marker
  migration — it records its version and runs nothing. A down list without an
  operator cannot undo anything, and `MigrateDown` refuses it like a missing
  one.
- `MigrateUp` applies the pending migrations ascending by number — the
  registration order does not matter, gaps between the numbers are allowed, a
  second registration of one number is refused. Numbers start at 1: 0 is the
  base version, the one without migrations, and `RegisterMigration` refuses a
  number below 1. The order is by number, not by time: a number registered
  below an already applied one (2 after {1, 3}) runs at the next `MigrateUp`.
  Applied versions no registered migration answers for are left alone —
  `MigrateDown` is the one that refuses them.
- Every migration runs in its own transaction: the operators, then the version
  row, one COMMIT. A failing migration rolls back alone — a table an earlier
  operator of the same migration created goes with it — and raises
  `Migration <n> "<name>" failed: <reason>`; the younger ones stay applied,
  and after a fix `MigrateUp` applies the corrected migration and the rest.
- `MigrateDown(AToVersion)` undoes the applied migrations above `AToVersion`,
  descending, through their down operators and transactions. The whole range is
  vetted before the first down operator runs: a migration without down
  operators (`Migration <n> "<name>" has no down operators to undo it.`) or an
  applied version nothing is registered for (`Applied migration <n> is not
  registered.`) refuses with its number and name, and nothing is undone — the
  descent never stops halfway. A negative target is refused, 0 being the base.
  A target at or above the newest applied version undoes nothing, and so does
  a database without the version table — it is left as it is, no table is
  created for a no-op.
- The errors keep their types: a failing migration raises `EdMigrator` with
  its number and name, a failing `ExecuteDdl` passes the driver's exception
  through as it is. A rollback that fails itself never hides the original
  error: the reason leads, and the rollback failure is reported alongside it.
- `MigrateUp` over an up-to-date schema executes no statement at all: the
  version look is a SELECT (the counting test in `tests/test_migrator.pas`
  runs the second call against the statement counter).
- The transaction rules of the connection apply unchanged: a call inside an
  explicit transaction is refused — every migration must own its transaction,
  a rollback could not keep to the failed one alone —, an implicit transaction
  a read left open is adopted and committed with the migration's work.
- `ExecuteDdl(ASql)` runs one statement under the same discipline; that is the
  path the `CREATE TABLE` above takes. A blank statement is refused before the
  database is touched.

### What this is not

- No live PostgreSQL/MySQL server is exercised anywhere in the DDL section — the
  dialect behavior (migrations and the schema diff) is pinned by golden strings
  and broker doubles; the diff's server runs go through a catalog double that
  answers the schema reads the way `information_schema` does.
- The schema diff is additive and idempotent: no indexes, no `NOT NULL`/`PRIMARY
  KEY` drifts of existing tables, no other constraints are compared or generated;
  destructive `ALTER`s, column renames and data migration are not done — write
  those into a migration by hand.
- Foreign keys come from the class' own `BelongsTo` declarations and the
  `BelongsToMany` link tables only: a `HasMany` without a counter-
  `BelongsTo` on the target generates no foreign key, and the target side
  of a link table is always `id`. No indexes are generated.
- Concurrent migrations of several processes are not supported.
- The migration operators carry no parameters, and the version names travel
  through the driver as raw strings — keep them ASCII.

## Custom brokers

dOPF reaches the database through two broker objects, so any layer that can drive a
`TDataSet` can drive the core — the core (`dOpf` and its sibling units in `core/`) uses
the `DB` unit and knows no SQLdb:

- `TdConnectionBroker` is the connection adapter: `Connect`/`Disconnect`,
  `StartTransaction`/`Commit`/`Rollback`/`InTransaction` and the published
  `Driver`/`Database`/`User`/... properties that the `TdGConnection` descendant
  forwards.
- `TdQueryBroker` is the dataset adapter: `SQL`/`Params`/`Fields`, the navigation,
  `Open`/`Execute`/`Post`/`Apply` and friends.

The strict-transaction guard and the `TransactionsEnded` counter live in the generic
core (`TdGQuery` and `TdGConnection`), not in a broker.

Both base classes are abstract by convention, not by keyword: every virtual method of
them raises `EdNotImplemented`, except the constructor and two query-broker members
that carry a real default — `GetLastInsertId` (reports no generated key) and
`LimitClause` (the standard `LIMIT n OFFSET m`). A member an adapter leaves as it is
fails on its first call, so a working adapter overrides everything its paths touch.
For the plain OPF — `Add`/`Modify`/`Remove`, `Get`/`Find`/`List`, `Apply` under the
default strict mode — that is:

- connection broker: `GetConnection` (the query takes its result over when it is
  created with a connection, as an OPF's internal query is, so an OPF cannot even be
  built over a connection whose broker leaves it out), `StartTransaction`, `Commit`,
  `Rollback` and `InTransaction` (asked for by `StartTransaction` and by the
  transaction checks of the query, so the default strict mode needs it — only the
  passive transaction look around a statement tolerates its absence, and counts
  nothing from then on); plus whatever the application itself calls on the
  connection: `Connect`/`Disconnect`, and each settings property it sets or reads
  (`Driver`, `Database`, ... — a getter and a setter each);
- query broker: `SetConnection` (the hand-over above), `SQL`, `Params` and `Close`
  (every statement — `SetSql` closes the query first), `UseUtf8` (whenever an entity
  is mapped to or from the statement), `Execute` (the writes), `Open`, `Count`,
  `First`, `EOF`, `Next` and `Fields` (the reads), and `Apply` — or `Commit`,
  `Rollback`, `Undo` for the OPF methods of the same names.

The contract is pinned by `TTestDOpf` in `tests/test_dopf.pas`, whose `TMyConnBroker`
and `TMyQueryBroker` are a minimal hand-written adapter (the transaction calls,
`GetConnection`/`SetConnection` and `Apply` — nothing more; the scope tests add a
counted `Post` of their own on top of it).

`brokers/dsqldbbroker.pas` is the worked example over fcl-db's SQLdb:
`TdSQLdbConnectionBroker` and `TdSQLdbQueryBroker` subclass the two brokers,
`TdSQLdbConnector = specialize TdGConnection<TdSQLdbConnectionBroker, TdLogger>` and
`TdSQLdbQuery = specialize TdGQuery<TdSQLdbQueryBroker, TdSQLdbConnector>` wire them
into the generic core, and the `TdGSQLdbOpf` / `TdGSQLdbEntityOpf` /
`TdGSQLdbSessionOpf` aliases specialize the core OPF generics with this pair. A custom
broker follows the same recipe; take the SQLdb broker as the reference for everything a
full adapter overrides, from the `UseUtf8` switch through `LastInsertIdSql` to the
criteria-pagination refusal.

## Comparison

When dOPF, and when something else:

- **Raw SQLdb (`TSQLConnection` / `TSQLQuery`):** dOPF is built on it and hands the same dataset objects back — the connection and the query stay reachable, and a statement the criteria API cannot express goes to the explicit `Search`/`List` overloads. Stay on raw SQLdb when you want every statement hand-written and no mapping at all; take dOPF when you want entities, sessions with an identity map, relations, typed criteria and migrations without writing that plumbing yourself.
- **tiOPF:** an older, pattern-heavy OPF (mediators, visitors, a GUI tier of its own) — a framework to adopt whole. dOPF is deliberately smaller: published properties, generics and two broker objects, nothing beyond the fcl-db units.
- **mORMot (2):** a much larger integrated framework — REST/SOA server, ORM, authentication, logging, dependency injection. Its ORM is geared to its own stack, and for heavy client-server and REST services it is the stronger tool. dOPF is the lean persistence layer for a Lazarus/FPC application that already sits on SQLdb datasets and wants object mapping, relations and migrations, installable from OPM with no dependencies beyond fcl-db.

The honest boundary of dOPF itself: small and mid-size applications, one developer or a small team, databases reachable through SQLdb — the sections above state what it does not do.

## FAQ

- **A column named like a reserved word breaks the generated SQL.** The OPF's own
  statements — the select of `Get`/`Find`/`List`, insert, update, delete — and the
  criteria renderer quote every field name with `FieldQuote` (empty by default); set
  `Opf.FieldQuote := '"'` (or `` ` `` for MySQL), changing it rebuilds the cached
  statements of the OPF. Table names are never quoted — so a plain-looking reserved
  word passes the identifier check and still breaks the statement: a table named
  `order` is refused by nothing, the `CREATE TABLE` (and every `SELECT` after it)
  fails at the server. Pick another name. The relation loaders — lazy, batch and
  eager — build their SQL without `FieldQuote`: a reserved word in a relation's
  table or key column is not helped by it either.
- **A write raises `EdQuery` about a missing transaction.** Strict transactions is the
  default since 4.0 — open an explicit one with `StartTransaction` or
  `RunInTransaction` (see Transactions).
- **A session `Apply` says "nothing to commit".** The session's `Apply` is `Flush` +
  `Commit`, and it refuses when after the flush no transaction is active — nothing was
  queued and none is open — instead of silently doing nothing. Open the unit of work
  with `StartTransaction` before the writes, or call `Flush` alone.
- **An `Apply` inside a `RunInTransaction` scope ends the scope's
  transaction early.** Every `Apply` — the query's, the OPF's, a session's
  (`Flush` + `Commit`) — commits the transaction it runs in, the scope's
  included: the explicit unit is over, and under the strict default the
  next write of the same callback raises `EdQuery`. The scope itself does
  not fail on its closing commit — with the SQLdb broker a commit without
  an active transaction does nothing — but the scope is no longer atomic:
  a failure after the `Apply` rolls back only what came after it, what the
  `Apply` committed stays committed. Commit in one place: either let the
  callback only write (a session calls `Flush`, not `Apply`) and the scope
  commit, or commit through `Apply` outside a scope.
- **A search the criteria API cannot express.** Keep the explicit SQL in the
  `Search`/`List` overloads that take it — `Find` takes criteria only.
- **Reading every row needs no criteria object.** Pass nil where the criteria
  goes — `Find(entity, nil)`, `Find(entity, list, nil)`, `List(list, nil)` are
  the full select, the same bare statement an empty `TdCriteria` renders (no
  WHERE, no ORDER BY, no LIMIT); the object never has to be created just to
  express "no filter".
- **`EnsureSchema` refuses my existing database over a declared type.** The diff
  compares declared types the way they read back on the dialect in force: the
  affinity classes match (`INTEGER` accepts `INT`/`TINYINT`/`BIGINT` and the
  servers' `integer`/`bigint`, `TEXT` accepts `varchar(100)`/`CLOB` and the
  servers' `character varying`, `REAL` accepts `DOUBLE`/`FLOAT` and the servers'
  `double precision`) and the date/time words travel together — on the servers
  under their canonical catalog spellings (`timestamp without time zone` on
  PostgreSQL; MySQL answers its `BOOLEAN` columns as `tinyint`). What refuses is
  a column whose class differs (an `INTEGER` def over a `TEXT` column, a
  `NUMERIC`/`DECIMAL` column under a `timestamp` def) — the diff does not alter
  a column type, so recreate the table with the column types the def carries
  (or write the ALTER by hand as a migration).
