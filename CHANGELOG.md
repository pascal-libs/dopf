# Changelog

Derived from the commit history. Since 4.0.10.0 every commit carries the
package version it sets in its message footer (`dopfrt.lpk X.Y.Z.B`) — one
section per version, the commit that bumped the package. Older work carries
no footers and is grouped by the release tags (`v3.2.0.0`, `v4.0.0.0`) and
by the themes of the stage branches; the untagged interim builds between the
4.0.0.0 tag and the first footered version are listed per commit. Dates are
the commit dates; merge commits are folded into their branches' content.

## Unreleased

- The CI matrix legs are paired through `include:`: the two plain lists
  multiplied into a four-leg cross product and made the old ubuntu-22.04
  toolchain a required leg. Both of its shapes passed in every run, but
  the shape the file documents - ubuntu-latest gates, ubuntu-22.04 allowed
  to fail - is now the shape that runs: two legs, one gate, one signal.
- The key-propagation walk refuses a write-only key receiver before the
  save (the third Claude review of the PR #28): the propagation READS a
  write property before it writes it - the unset check of
  PropagateChildForeignKeys and PropagateOwnerReferences decides whether a
  write goes to it at all - so a plain receiver publishing a setter but no
  getter passed the write-side check (IsWriteableProp alone) and died on
  GetKeyPropValue's EPropertyError mid-save, after the owner row was
  already out. The read check (IsReadableProp) now runs before the
  nullable/plain split of RequireWritableKey, for every receiver: a
  nullable wrapper is fetched through the same getter, a plain key is read
  by the same unset check. dKeyPropIsSet already answered False for an
  unreadable property, so the read-only branch let it through as "unset" -
  the same fall. One test pins it: a HasMany target whose foreign key
  publishes a setter but no getter refuses with EdOpf before the first SQL,
  naming the class, the property and the relation; verified by narrowing
  the check back to the nullable branch and watching the test die on
  EPropertyError "Cannot read property". Tests: tests/console --all
  --format=plain: 556 run, 0 errors, 0 failures. Under heaptrc the suite
  leaks the same 1470 blocks - byte for byte the round-6 baseline.
  dopfrt.lpk 4.1.23.0.
- The key-propagation walk refuses the properties it could neither write
  nor read, before the save instead of from inside it (the second Claude
  review of the PR #28): a plain write property with no setter refuses with
  EdOpf unless it already holds a key - the propagation fills unset
  properties only, so a read-only foreign key or reference carrying a key
  saves on untouched, while an unset one used to take the write and die on
  SetOrdProp's EPropertyError mid-save, after the owner row of a HasMany
  was already out (the half-written graph the walk exists to prevent); a
  nullable write property needs no setter of its own (the key travels
  through the wrapper's Value) but a getter (the wrapper instance is
  fetched through it), and refuses without one; and the READ side refuses a
  source that cannot be read - a write-only local or foreign key made
  GetKeyPropValue raise EPropertyError after the owner's own insert. The
  reachability rule follows the RTL (IsWriteableProp/IsReadableProp: every
  Get*/Set* of TypInfo raises on a ptUnknown procs slot), dKeyPropIsSet in
  dUtils decides "already holds a key" by the propagation's own rule (''
  and '0' and an unset wrapper are no key). Eight tests pin it: the
  read-only foreign key refused and the same key carrying a value saving
  through (immediate), the write-only local key refused (immediate), and in
  the deferred mode - before anything queues - the typo'd local key, the
  read-only reference and the nil-wrapper reference; the eighth, the test
  gap of the review, is the BelongsTo side of the nullable write with its
  rollback: the saved target's key lands in the OWNER's nullable wrapper
  and its row (witnessed inside the scope, before the rollback can take it
  back), the scope's rollback clears the wrapper (the nullable branch of
  ClearReference), and the retry re-propagates the new key - without the
  clear the wrapper kept the rolled-back row's key. Each fix was verified
  by reverting it and watching its tests fail: without the write-side
  refusal the read-only FK dies on EPropertyError and the deferred save
  queues on with no refusal at all, without the read-side refusal the
  write-only key dies on EPropertyError, without the wrapper clear the
  rollback test fails on the key left in the wrapper. Tests: tests/console
  --all --format=plain: 555 run, 0 errors, 0 failures. Under heaptrc the
  suite leaks the same 1470 blocks - byte for byte the round-6 baseline.
  dopfrt.lpk 4.1.22.0.
- The key-propagation refusal covers BOTH ends of the propagation and the
  actual classes, and the write learns the nullable keys (the Claude review of
  the PR #28): the pre-graph walk now checks the property the key is READ from
  as well - a HasMany/HasOne declaration's local key on the owner's class, a
  BelongsTo declaration's foreign key on the target's - a typo'd source name
  used to return no key, the propagation skipped and the row went out without
  its key, the same defect a missing write property is; and the write-side
  check runs on the ACTUAL class of every object receiving the key (each list
  element, the HasOne value, the BelongsTo target), not the declaration's - a
  subclass child carrying the property the declared class lacks used to be
  refused (a property declared only on the descendant), a foreign list element
  lacking it slipped through to an orphan row. WriteReference/ClearReference
  write and clear the nullable wrappers through the published Value (whose
  setter marks HasValue; the undo drops it with NullableClearWrapper) and
  refuse with EdOpf what they cannot deliver: KeyPropSupports (in dUtils, the
  key vocabulary next to dKeyPropValue) serves integer and AnsiString keys and
  the wrappers over them - the string kinds dKeyPropValue reads but the
  relation write builder maps no column for (ShortString, WideString,
  UnicodeString) refuse instead of travelling into the object and never into
  its row, and a nullable write property whose instance holds no wrapper
  object refuses (the entity owns its wrappers, the lazy getter creates).
  Eight tests pin the contract: the nullable foreign key carrying the owner
  key into the wrapper and the row, the nil-wrapper refusal, the
  TdNullableFloat and ShortString refusals, the typo'd local key and the
  typo'd BelongsTo foreign key, the descendant child saving through the
  declared-class gap, and the foreign list element refused by its own class
  (the plain-child test pins the earlier refusal now, which leaves even the
  owner row out). Each fix was verified by reverting it and watching its tests
  fail: the nullable write branch alone dies on the enforced foreign key of
  the positive test, the read-side checks alone let the typo'd sources through
  (the BelongsTo one with no refusal at all), the declared-class walk alone
  refuses the descendant and writes the foreign element out (NOT NULL fails
  mid-flight). Under heaptrc the suite leaks the same 1470 blocks - byte for
  byte the round-6 baseline. dopfrt.lpk 4.1.21.0.
- SaveWithRelations refuses a relation whose key-propagation property is missing
  with EdOpf instead of writing the row without its key: a pre-graph walk (the
  discipline of the round-5 pending-table refusal - nothing of the call is
  declared, queued or run before it) checks every relation the call actually
  saves for the property its propagation writes into - a HasMany/HasOne
  declaration's foreign key on the target class, a BelongsTo declaration's local
  key on the owner's class - and the refusal names the class, the property and
  the relation. The missing property used to exit the propagation silently, so
  the child row went out without its owner key (with enforced foreign keys the
  INSERT failed, without them an orphan row) - the declaration/property contract
  the README recorded but nothing enforced. The name match ignores case
  (GetPropInfo), a deliberately assigned key never saves a declaration whose
  property is absent, a nil relation value carries no intent and is never
  refused, an empty to-many list saves no child and is not checked, the
  BelongsToMany joins are not checked (their link sync writes link rows, no
  property carries a key), and the silent exit in
  TdKeyPropagationContext.WriteReference/ClearReference stays as a guard - the
  pre-graph walk leaves a missing property no way to reach it. Four tests pin
  the refusal: a HasMany target without the foreign-key property (immediate,
  nothing written), a BelongsTo owner without the reference property (immediate,
  the company row the walk would save first never goes out), the same refusal in
  the deferred mode before anything queues (the Flush runs nothing of the
  refused call), and the nil relation value saving through. Each fix was
  verified by reverting it and watching its test fail (the reverted nil-gate
  dies on the Company refusal of the nil-value save). Under heaptrc the suite
  leaks the same 1470 blocks - byte for byte the round-6 baseline; the
  pre-graph walk raises before any allocation. dopfrt.lpk 4.1.20.0.
- The relations demo shows the transaction wrapper its README section prescribes:
  `demos/relations` fills the order_items table (which stayed empty before), enables
  the enforced foreign keys as a connect-time param, and runs the cascaded delete of
  person 1 inside RunInTransaction twice - a scope whose caller fails right after
  the walk rolls the whole graph back (the counts survive: person, profile, orders,
  items), a succeeding scope commits it (the counts fall to zero). RunInTransaction
  takes a method (TdTransactionProc is "procedure of object"), so the two scopes are
  TCascadeDemo's methods; the fixture's item properties spell their columns now
  (Order_Id over order_id, Product_Name over product_name) - the save path writes
  columns from the property mapping, the same declaration/property contract the
  README spells, and the old OrderId/ProductName names wrote columns the demo's DDL
  never had. The demo exits 0 with heaptrc reporting no unfreed blocks. No library
  code changed. dopfrt.lpk 4.1.19.2.
- The README (both languages) spells the declaration/property contract of the
  related-write key propagation (the Grok review of the PR #27): the save
  writes the owner's key through the child's published property whose name is
  the declaration's foreign key - the same string the loads join the target's
  column by - so the target class must publish that property, and under the
  name convention the key then lands in exactly the declared column (the
  BelongsTo side mirrors it over the local key naming the owner's reference
  property). The sharp edge the note records: a class publishing no property
  of that name receives no key - the propagation silently skips it and the
  row is written without it. No code changed; dopfrt.lpk 4.1.19.0.
- The shared relation values are retained thread-safely, found in constant time
  and down to their last list element, and a rollback takes the propagated keys
  back (the PR #27 review, round 6). The retained-values registry lock was
  broken: GRetainedLockDepth sat in a plain var where the metadata build stack's
  twin sits in a threadvar, so a second thread reading depth > 0 skipped the
  EnterCriticalSection and worked the registry concurrently with the holder -
  corrupted list, desynced count, an unbalanced leave, exactly the hang the
  review predicted. The counter is gone: a TRTLCriticalSection is re-entrant on
  its owning thread on both platforms, and the release is nested - the last
  slot's free runs a relational entity's destructor, which releases its own
  values on the way down. The registry stopped scanning a TObjectList linearly
  (every relation value of every entity passes through it, so a session loading
  thousands of related entities paid an O(N^2) walk on the load and again on
  the free, all under one global lock): TdRetainedTable is open addressing over
  the retained pointer, linear probing, power-of-two buckets, backward-shift
  deletions, grow at three quarters - find and release are O(1). A to-many list
  that owns its children hands them to the registry at its first retain and
  owns nothing from then on: every element dies at its last holder (one Tag
  shared by two persons' Tags lists no longer dies at the first freed list),
  and the takeover happens once per entry - a repeated retain only counts its
  slot. The write context records every key the propagation wrote into an
  owner's unset reference property (TdFilledReference, remembering the write
  target that wrote it), and RollbackExecuted undoes them record by record
  before the restore - a retried write re-propagates the retried rows' keys
  instead of carrying a rolled-back row's key (with enforced foreign keys the
  retry fails loudly, without them it writes a dangling reference). Three tests
  pin the fixes: four threads piling their retains onto one shared value and
  churning transient ones while the table grows, two persons' owning lists over
  one Tag with the first holder freed before the second, and the
  rollback-retry with foreign keys enforced; each fix was verified by reverting
  it and watching its test fail. Tests: tests/console --all --format=plain:
  536 run, 0 errors, 0 failures.
- The shared relation values are retained, the different-tables refusal runs
  ahead of the queue, and an executed insert replays after a freed OPF (the
  PR #27 review, round 5). Relation values own their objects outright, so two
  entities carrying one BelongsTo target died at the first holder's destroy,
  leaving the other holders - and a deferred flush still to write the shared
  child - on freed memory: every relation-value slot retains and releases
  through the unit-level registry of dOpfRelations, and the object frees at its
  last holder. The pending-table check moved out of SaveChild into
  TdGRelationalOpf.CheckPendingWriteTables, which SaveWithRelations runs before
  anything of the call is registered: it walks every child the call would save
  and refuses when its pending write's table or the call's own earlier
  relations' table differs - a refusal can no longer leave half the graph of a
  failed save in the queue. A dying OPF's journal records hand themselves over:
  the registration re-arms to the surviving target's executor (insert, or
  update for a membership), TdWorkEntry.RestoreStatementState reports the
  context it adopts into an entry that carries none, the record marks it
  (TdWorkOp.Restored) and leaves the context to the entry - the rollback
  restores the shared insert and the retry repeats it through the surviving
  target. Four tests pin the fixes: the literal two-entities-one-person shape,
  the freed-OPF executed-insert hand-over, the graph-wide pre-queue refusal,
  and the plain rollback-retry relation write; each fix was verified by
  reverting it and watching its test fail. Tests: tests/console
  --all --format=plain: 533 run, 0 errors, 0 failures.
- The deferred relation writes are keyed by their declarations and owned by
  their OPFs (the PR #27 review, round 4). RelatedTargetOf keys the write
  target by the relation declaration, not the child's address - the child
  instance dies with its flush and a new object can take its address, and a
  target found by the old pointer wrote the new save into the old declaration's
  table; the declaration's table resolution moved onto
  TdRelationInfo.TargetTable, a method, because FPC refuses a global generic
  that references the unit's static symtable. One pending write serves one table: relations
  whose declarations resolve to the same table keep sharing the child's single
  queued entry (the one statement serves every pair), and a second relation
  whose table differs refuses with EdOpf at the save. Every key pair remembers
  the write target that added it (TdKeyPropagation.AddedBy): the new
  IdOpfWorkQueue.RetireEntriesOf, called by TdGRelationalOpf.Destroy for every
  target it owns, takes the dying OPF's pairs out of every pending entry's
  context and every journal record a rollback may restore, drops the target's
  own records, and hands an entry whose context still carries pairs another
  OPF registered to the first surviving pair's target (the kind decides the
  executor: insert, or update for the demoted membership). TdWorkContext
  carries the purge as a virtual, so the session unit stays ignorant of what
  the pairs mean. Three tests pin the fixes: the freed entry-owning OPF, the
  freed pair-registering OPF, and one staff instance saved through two
  relations whose declarations name different tables; each fix was verified by
  reverting it and watching its test fail. Tests: tests/console
  --all --format=plain: 530 run, 0 errors, 0 failures.
- The key pairs and the orderings a related-write save registers move off the
  per-OPF write targets onto the work-queue entry itself, and die with the
  Flush that ran them (the PR #27 review, round 3). The entry carries its pairs
  in a write context (the new opaque TdWorkContext base reached through
  IdOpfWorkQueue.WriteContextOf/SetWriteContext) and its WaitsFor list; the
  statement that runs consumes both into the rollback journal - the op owns
  them there and the rollback merges them back for the re-run - so a Flush
  leaves nothing behind: the WaitsFor edges used to survive every Flush, and
  the owner's delete in the ordinary save/Flush/DeleteWithCascade/Flush
  sequence sorted ahead of its children by the save's stale "children after
  me" ordering, breaking the enforced foreign keys. EnqueueDelete drops both
  when an entry becomes a delete - a save's orderings must not govern the
  delete. The write targets read the pairs handed to them for the statement
  (IdOpfStatementContext.SetStatementContext) instead of keeping their own
  accumulating list: the old FPropagations held every owner ever registered,
  including ones freed after their Flush, and a later Flush read freed memory;
  and the pairs sitting on the one queue entry let two relational OPFs sharing
  a BelongsTo target serve both owners from the first executor - each OPF kept
  its own target before, and the second's replaced the first's. A new
  FPurgingJournal guard keeps PurgeDependencies out of the journal while
  CommitExecuted, RollbackExecuted and RetireEnded clear it - the
  journal-resident WaitsFor lists widened a pre-existing dangling-read hazard.
  Three tests pin the fixes: the two-Flush save-then-cascade with loaded
  children and foreign keys enforced (both flushes keep the children before
  the owner), the flushed pairs dying with their flush (a stale pair cannot
  refill a key the caller deliberately unset), and one Person shared across
  two relational OPFs (both rows carry the key); each fix was verified by
  reverting it and watching its test fail.

- The relation-write ordering becomes dependencies instead of queue moves, the
  shared BelongsTo target serves every owner, and the executed deletes come back
  from a rollback in the order they ran (the PR #27 review, round 2). The pairs
  the related-write saves need (a BelongsTo target's statement before its owner's,
  a to-many child's after it) are registered through the new
  IdOpfWorkQueue.OrderBefore and the Flush sorts the queue by them before it runs
  - stable, the list order winning the ties - where the old physical moves let
  one pair's ordering break an earlier pair's: an owner moved ahead of its
  to-many child jumped over the BelongsTo target standing before it, its dirty
  check ran before the target had propagated the key into it, found no change
  and skipped the update - the reference never landed. RunPhase skips the
  entries of the next Flush instead of stopping at the first one: a delete an
  event requests carries its entry to the end of the queue, behind a fresh
  entry, and the walk used to drop the older statement from this very Flush
  silently - an Apply would have committed without it. RollbackExecuted
  requeues the executed deletes in their statement order (children and link
  clears before the owner) instead of the creation sequence the entries kept
  through the moves - the owner used to stand ahead of its children again after
  a rollback, and the re-run broke on the enforced foreign keys. A child
  several SaveChild calls share (two orders over one BelongsTo target) is served
  by the write target the first call created, each call adding its owner to the
  propagations - the queue holds one entry per entity, so the second call's
  executor used to replace the first call's and the first order's row was
  written with no reference. Two carried-over fixes: TdRelationWriteBuilder
  leaves the published properties that carry no column value out of the
  statements (an object property - a relation value or a plain object field -
  used to become a column, failing the write of an entity publishing one; the
  same kinds the snapshot and dSetParams skip), and CascadeInto frees the row
  instance it resolved in a finally, so a failed walk or delete no longer leaks
  it. Five tests pin the fixes: the cascade rolled back and re-flushed with
  foreign keys enforced, two orders sharing one BelongsTo target, the tracked
  child of a save whose owner has a BelongsTo target, the mid-flush event
  tracking a new entity and deleting an old one, and the object-property golden;
  each fix was verified by reverting it and watching its test fail. The README
  (both languages) describes the dependency order, the shared target and the
  rollback replay instead of the queue moves.

- The deferred relation writes keep their key and delete order in every queue
  shape. EnqueueDelete moves the entry to the end of the queue when a delete is
  requested: the delete order is the request order, not the order the entities
  were first registered - an owner tracked or inserted before its cascade queued
  the children used to delete first and break the foreign keys. The entry keeps
  its Seq (the running Flush still reaches it), the walk's own slot recovery
  absorbs the shift, and the entry of the statement executing right now stays
  where the walk sits on it. The related-write updates are forced writes:
  EnqueueUpdate carries an AForceWrite flag, and an unchanged existing child -
  its values matching the snapshot the queue took - used to skip its statement
  at Flush, so the owner key never landed, a BelongsTo target left the owner's
  reference empty, and the edits made before SaveWithRelations on an untracked
  child were lost. The flag dies when the statement ran, travels through the
  rollback journal with the registration, and once forced stays forced until
  written. TdUnitOfWork gains MoveEntryBefore: SaveChild puts its BelongsTo
  target's entry before the owner's and the to-many child's after the owner's,
  so a save over an owner already sitting in the queue lands the keys in the
  same Flush. CascadeInto frees the row instances it resolved when no identity
  map owns them (the session-less cascade leaked one fresh instance per row),
  and the relation write statements quote their column names with the OPF's
  FieldQuote - TdRelationWriteBuilder takes an AFieldQuote argument like the
  typed builders, so a reserved-word column breaks neither write path. The
  README (both languages) now says the relational OPFs' SaveWithRelations /
  DeleteWithCascade follow Deferred on the session - the old "a session does
  not offer it" contradicted the code and the tests. Five tests pin the fixes:
  the cascade over a tracked owner with foreign_keys enforced (through the
  connection's Params - SQLdb applies the pragma at connect time, while a
  pragma sent as a statement is a no-op inside its auto-started transaction),
  the unchanged HasMany child's foreign key and pre-call edit, the BelongsTo
  target of a tracked owner and of a queued insert, and the quoted statement
  golden.

- The relation write targets compile on Linux: the hand-implemented IInterface of
  the COM IdOpfWorkTarget (QueryInterface/_AddRef/_Release on
  TdRelatedWriteTarget and TdLinkSyncTarget) declared its methods stdcall, which
  matches the interface on Windows only - FPC's IInterface is cdecl on the other
  platforms and the compiler refused the classes. The three methods now take
  stdcall under {$IFDEF WINDOWS} and cdecl elsewhere.

- LoadWith eager-joins BelongsTo relations: a BelongsTo leg is a single LEFT JOIN
  of exactly the same shape as the HasMany/HasOne ones (the target's key column =
  the owner's reference column, the declaration's own sides), so the refusal
  shrinks to BelongsToMany - the only relation without a single-join shape - and
  the mixed-leg queries compose it with the other relations in one statement. The
  child loads like a HasOne one: entity-owned, not identity-map tracked, the
  first matching row wins, an order without an owner keeps the value unset, a
  reloaded parent gets this load's owner in place of the previous one, and a
  target whose row is gone leaves the relation empty. Four tests on the orders
  fixture pin the one-query eager (an owner-less order included, the relation
  marked loaded), the mixed BelongsTo+HasMany legs over one query, the marks and
  the session flavor (the tracked order comes back, the gone owner leaves the
  relation empty); the refusal test loses its BelongsTo case.

- DeleteWithCascade deletes the cascade for real: the owner's key is required (an
  unset one refuses with EdOpf - the relations are resolved by it), and the walk
  reads the database, not the loaded relation values - every HasMany/HasOne
  relation whose target is relational has its rows loaded behind the foreign key
  (the lazy loader's own SELECT), recursed into depth-first and deleted
  post-order, so the deepest rows go first and the owner's row goes last through
  the ordinary Remove. Every BelongsToMany relation of every deleted row clears
  its link rows (one DELETE of the owner's pairs; the target rows live on), every
  BelongsTo target is left alone, a plain-target relation is left to the
  database's own ON DELETE rules, rows met over two paths die once (the visited
  set of class name + framed key) and a cycle of relations ends. Under a deferred
  session the loads run at once and the deletes queue - grandchildren, children
  and owner land in the delete phase in that order, the link clears among them as
  ClearOnly jobs of the link-sync target; the entity-level facade gains the
  argument-less DeleteWithCascade next to SaveWithRelations. The cascade runs no
  transaction management of its own - wrap it in a transaction when atomicity
  matters.

- SaveWithRelations writes the whole graph: the BelongsTo targets save first and
  the owner's reference property takes the target's key (only into a still-unset
  property), the main entity writes by the rule of Save, then the HasOne targets
  and the to-many children take the owner's key into their unset foreign-key
  properties and save by their own key decisions - children absent from a loaded
  list are never deleted. A BelongsToMany relation syncs its link table to exactly
  the loaded list, the semantics of Django's `.set()`: the diff is read fresh from
  the link table, missing pairs are inserted and surplus pairs deleted per pair,
  existing pairs are never touched, a nil relation value syncs nothing and an
  empty loaded list is an explicit "no links". The related entities are written
  over class-driven statements (`TdRelationWriteBuilder` over the target class'
  published properties and the relation's own table name, executed through
  `TdRelatedWriteTarget`) - they must inherit `TdRelationalEntity`, and no session
  OPF is needed for a target class. Under a deferred session everything queues:
  the children as work-queue entries of their write targets (the foreign-key
  propagation runs at Flush, when the keys exist), the link sync as one entry of
  the delete phase whose diff recomputes itself at execution time - so it sees the
  keys the same flush's inserts have read back and re-runs cleanly after a
  rollback. The write events fire for the main entity only.

- The README in Russian: `README.ru.md` mirrors the English README section
  for section — prose translated, code and identifiers untouched — with a
  language switcher at the top of both files.
- Save on the OPF - the insert-or-update by key: an unset key (`''` or `0`
  on the first primary key property, the decision SaveWithRelations has
  made for its main entity all along) is a new row the Add path inserts
  with the generated key read back, any other value updates the row. Under
  a deferred session the decision is made at the call and the Add/Modify
  it took queue as theirs; a composite key decides by its first component,
  a table without primary keys inserts.
- Page on the OPF: `Page(list, criteria, pageIndex, pageSize, total)` runs
  two statements — `select count(*)` lands the where's row count in
  `total`, then the paged select fills the list over the same where, the
  criteria's order by and the broker's limit clause. A page index or size
  below 1 refuses with `EdOpf` naming the argument, a criteria that
  already carries a limit refuses (the page frame is the one limit of the
  statement, never a silent override), and the dialects whose pagination
  the broker refuses refuse like a criteria `Limit` does.
- Count and Exists on the OPF: `Count(criteria)` renders `select count(*)`
  over the criteria's where (nil = the whole table, the nil rule of
  Find/List), `Exists(criteria)` answers `select 1` over the same where,
  deliberately without a LIMIT clause so the statement stays portable over
  the dialects whose pagination the broker refuses. Every OPF flavor
  inherits them — plain, entity, relational and session; the bindings
  carry UseUtf8 like every criteria read.
- OPM metadata for v4.1.5.1: the update manifest regenerated by a workflow
  dispatch, the repository fragment (`dOPF.json`) rebuilt by hand against
  the tag archive — the workflow's tag event had not fired yet.
- The changelog itself: `CHANGELOG.md` derives the release notes from the
  commit history (one section per version footer, the untagged interim
  listed per commit, the tag-covered eras summarized by stage themes).
- The README front door: CI badge, the search words (Free Pascal ORM,
  Lazarus ORM, SQLite/PostgreSQL/MySQL), a Quick start section over the
  compiled Simple example, the compatibility line (FPC 3.2.2+) and an
  honest Comparison section (raw SQLdb / tiOPF / mORMot).
- The CI workflow runs a two-toolchain matrix over the runner images'
  apt toolchains: ubuntu-latest gates a release, ubuntu-22.04 joins as an
  experimental, allowed-to-fail leg.

## 4.1.5.1 — 2026-12-20

- The OPM release automated: `tools/update_opm_json.py` regenerates
  `update_dOPF.json` from the lpk version (the DownloadZipURL to the GitHub
  tag archive, the Version OPM compares installed versions against) and
  refuses a tag that does not match the lpk (`--expect-tag`);
  `tools/rebuild_opm_fragment.py` rebuilds `dOPF.json` (size, hash, date)
  from the tag archive itself, so the fragment can only be written after
  the tag exists; the `opm-update` workflow runs both on every `v*` tag
  push and creates the GitHub release with generated notes,
  `workflow_dispatch` regenerates the manifest alone.

## 4.1.5.0 — 2026-12-20

- The schema diff reaches PostgreSQL and MySQL: table presence and columns
  are read per dialect (`sqlite_master` at home, `information_schema` on
  the servers scoped to the database in force and to `BASE TABLE`), the
  plan renders in the dialect in force (identity key, AUTO_INCREMENT,
  DOUBLE PRECISION), and `SameDeclaredType` reads the servers' canonical
  catalog words the way it read the SQLite ones — including MySQL's
  BOOLEAN-stored-as-TINYINT rule, so a schema the diff itself created
  passes its own second run. The discipline is untouched: the whole plan
  vetted before the first statement, an up-to-date schema executes nothing.
  Tested over a catalog double — both server dialects with no live server;
  the README drops the SQLite-only notes.

## 4.1.4.1 — 2026-12-20

- Test fix: the batch-relation UseUtf8 test cast its list item to the
  sibling fixture class (`TTestPost`) while the facade builds `TCodecPost`
  — `EInvalidCast` before any assertion since 546a9bb; the cast now takes
  `TCodecPost`.

## 4.1.4.0 — 2026-12-19

- The criteria readers take nil as the full select: `Find`/`List` with a
  nil criteria render the same bare statement an empty `TdCriteria`
  produces (no WHERE, no ORDER BY, no LIMIT) — a full scan no longer needs
  the empty-criteria ceremony; README and FAQ carry the rule.
- The test runners are pinned together by `test_lprsync`: the GUI runner
  must register the same test suites as the console runner (merged from
  the `chore-gui-runner-units` branch between 4.1.3.0 and this bump).

## 4.1.3.0 — 2026-12-19

- Review notes: `TCountBroker` records the SQL text of every `Execute` and
  the plan-equals-executed test asserts the statement text; the README
  names the diff's self-comparison gap (two defs of one table plan two
  CREATEs — pass every table once).

## 4.1.2.0 — 2026-12-19

- The diff's declared types compared the way they read back, not by
  spelling: the affinity classes accept the database's variants (INTEGER
  over INT/TINYINT/BIGINT, TEXT over `varchar(100)`/CLOB, REAL over
  DOUBLE) and the date/time family travels together (`datetime` passes for
  the def's `timestamp`; NUMERIC does not — the result-set field kind keys
  on the declared word). An existing database whose `varchar(100)` sat
  under a TEXT def no longer refuses the whole run.

## 4.1.1.0 — 2026-12-19

- The last two hand-copied plain-identifier loops (the version table name,
  the criteria field check) ride `dIsPlainIdentifier`; the refusals and
  their messages stay as they were.

## 4.1.0.0 — 2026-12-19

- The minor version opened for the breaking API of the schema-diff branch:
  the `BelongsToMany` signature (mapping table and link columns together),
  `JoinParamName` removed, the `ALocalColumn` parameters of the join
  builders, and the declaration vetting that refuses relations it used to
  accept.

## 4.0.14.1 — 2026-12-19

- `test_schema_diff.pas` added to the test project file — the IDE held the
  unit in memory, a build from a fresh checkout registered no
  `TTestSchemaDiff`.

## 4.0.14.0 — 2026-12-19

- One plain-identifier rule vets every identifier that travels the SQL
  unquoted: `dIsPlainIdentifier` under the three validators; the relation
  declarations vet what their own loads interpolate (foreign keys and
  local keys plain on HasOne/HasMany/BelongsTo, declared target table
  names plain, the whole link-table set on a many-to-many, `ALocalColumn`
  distinct from `AForeignKey`), the select builders plain-check the join
  and select names; `LinkTableDef` takes the owner table's name
  explicitly; the FAQ names the reserved-word table case.

## 4.0.13.0 — 2026-12-19

- `RenderColumns` keeps the primary-key contract on its own: key members
  parsed once (trimmed, each named — an empty member refused), a key
  member rendered NOT NULL whatever the def says.

## 4.0.12.1 — 2026-12-19

- Test fix: the diff refusals' nothing-executed assertions read a real
  counter — the plain migrator never touched the counting query, so the
  assertion could not fail; both tests run the counting migrator now.

## 4.0.12.0 — 2026-12-19

- `PlanSchema` frees its half-built plan when the vetting refuses it (a
  drifted declared type or a bad def leaked the `TStringList`).

## 4.0.11.0 — 2026-12-19

- The version-table look of PostgreSQL/MySQL scoped to the database in
  force and to real tables (`table_schema = current_schema()` /
  `DATABASE()`, `table_type = 'BASE TABLE'`) — another schema's same-named
  table or a view no longer passes for the version table.

## 4.0.10.3 — 2026-12-19

- The migrator and the CREATE TABLE rendering open to PostgreSQL and
  MySQL: column types per dialect (BIGINT for Int64/QWord, DOUBLE
  PRECISION/DOUBLE, DATETIME for the timestamp kind — MySQL's native
  TIMESTAMP carries UTC semantics and a 1970 floor), the generated integer
  key rendered per dialect (the SQLite rowid alias, GENERATED BY DEFAULT
  AS IDENTITY on PostgreSQL, AUTO_INCREMENT on MySQL), the version table
  spelled per dialect with quoting; `MigrateUp`/`MigrateDown`/`ExecuteDdl`
  run on all three, pinned over broker doubles with no live server. The
  schema diff stays SQLite-only for now (refused by name before the first
  statement).

## 4.0.10.2 — 2026-12-18

- The migrator gains the schema diff: `EnsureSchema`/`PlanSchema` compare
  tables and columns (name and declared type, case-insensitive), create
  missing tables without `IF NOT EXISTS` (the absence is checked), add
  missing columns as bare `ADD COLUMN` (pre-existing rows read NULL),
  refuse a drifted declared type with both declarations; the whole plan is
  vetted before the first statement, an up-to-date schema executes
  nothing, each statement runs under its own transaction; `demos/ddl_diff`
  runs the whole path including the enforced foreign keys and the
  cascade; the README gains the Schema diff section.

## 4.0.10.1 — 2026-12-18

- Referential DDL from the relation declarations: `EntityForeignKeys`
  answers one FOREIGN KEY per BelongsTo (no action clauses — a parent with
  children fails loudly), `LinkTableDef` builds the BelongsToMany mapping
  table (two NOT NULL key columns, PRIMARY KEY (a, b), ON DELETE CASCADE
  both ways); both render through `TdCreateTableSql.Render`, now the
  single rendering point; the limits restated in the README (no indexes,
  the link target is always `id`).

## 4.0.10.0 — 2026-12-18

- BelongsToMany names its local column in the declaration (`ALocalColumn`)
  instead of deriving it as `<localkey>_id`: the signature takes the
  link-table columns together, `JoinParamName` is gone, the declaration is
  vetted (plain identifiers, distinct columns), and the relations tests'
  link tables load correctly — the old convention silently errored on
  real column names.

## After 4.0.0.0 — untagged interim (2026-12-14 → 2026-12-18)

The version footers start at 4.0.10.0; these commits rode the interim
package builds (4.0.9.1 was the last before the footer discipline began).

- CREATE TABLE built from the table metadata: the columns are the
  published properties the INSERT path writes, typed by the same
  `dColumnTypeSql` dispatch — a table the builder creates can never
  disagree with what the OPF writes into it.
- Versioned SQLite migrations: `TdGMigrator` keeps the version table
  (configurable name), applies each registered migration in its own
  transaction, `MigrateDown` undoes through the down operators; a repeated
  `MigrateUp` executes no statement at all.
- The migrator hardened by the review rounds: migration numbers start at 1,
  `MigrateDown` vets the whole range before the first down operator and
  refuses it when a down list is missing or blank, marker migrations
  record a version and run nothing, blank operator lines are never sent, a
  failing rollback never hides the original error, the operator lists stay
  the migrator's own copies, a reserved-word version table name is valid
  (quoted), no version table is created for a no-op.
- The CREATE TABLE builder hardened likewise: one plain-identifier name
  check on both paths (injection attempts refused by name), a
  filter-excluded key admitted only as the rowid alias, primary keys
  bypass the INSERT filters, the constraint members rendered NOT NULL.
- `RunInTransaction` commits the ownerless implicit transaction it joins
  (a preceding read left it active with nobody to commit).
- UseUtf8 reaches the whole read path: the criteria bindings and the
  relation engine hand the codec down, so Cyrillic criteria match and
  relation loads fill UTF-8 text on any system code page (found from
  production spikes).
- The stage-15 documentation checklist closed: README sections for
  relations, UseUtf8 and custom brokers plus an FAQ; the Simple example
  kept compiling word for word as `demos/opf/readme`; the relations
  example declares its four classes and is compiled from the repository as
  `tests/readme_relations.pas`; the broker stub contract and the FieldQuote
  scope stated as the code has it; the UseUtf8 tests made code-page
  independent; the relations demo re-runnable on the generated key.
- OPM metadata refreshed (`dOPF.json`).

## 4.0.0.0 — 2026-12-14

The 4.0 contract — the staged work between the `v3.2.0.0` and `v4.0.0.0`
tags, summarized by the themes of the stage branches.

- Breaking changes (stage14): StrictTransactions is the default (a write
  without an explicit transaction raises), the string criteria conditions
  removed in favor of the typed API, the deprecated Nulls switch dropped;
  the README rewritten for the 4.0 contract.
- Session identity map (stage13): one live instance per row per session —
  the row wins the state, the map wins the identity; the relation loaders
  route through the map.
- Deferred writes (stage13): the session work queue holds
  `Add`/`Modify`/`Remove`, `Flush` replays inserts, dirty-checked updates
  and deletes in enqueue order; the eviction and rollback journals
  reconcile with transactions ended outside the session; failures keep the
  queue retryable.
- Nullable wrappers (stage12): `TdNullableInt/Str/Bool/Float/Date/Time`
  make NULL explicit (a nil wrapper is NULL), mapped through the dUtils
  paths; the Nulls switch deprecated on the way.
- Session unit of work (stage11): `TdSQLdbSession` owns the OPFs it hands
  out, one per entity class; the ownership contract documented; the
  entity-query OPFs and the split query constructors reworked around it.
- Typed criteria API (stage9): `TdCriteria` renders WHERE/ORDER BY/LIMIT
  with bound parameters only; `Find`/`List` take criteria; the demos
  converted.
- Eager JOIN loading (stage8): `LoadWith` brings parents and their
  HasMany/HasOne children in ONE query; the alias forms keep inside the
  server identifier limit; composite parent keys framed without delimiter
  collisions; plain targets refused with direction to the lazy and batch
  loaders.
- Class metadata registry (stage10): relation metadata built once per
  class, keyed by class identity, builds serialized, the dependency chain
  resolved, a circular dependency reported instead of recursing;
  `UnloadRelation` added; a relation declared after the metadata is built
  is rejected.
- Batch relation loading (stage7): one `SELECT ... WHERE fk IN (...)` per
  500-key chunk, rows distributed to every owner sharing a key,
  collation-equivalent keys grouped for the case-insensitive collations,
  string keys carried.
- Read-path cache (stage6): OPF write statements cached, field-to-property
  RTTI resolved once per query, `TdGTable.Version` stamps table
  configuration changes.
- Relations foundation (the 2025 experiments carried to the end):
  relations declared per class via RTTI, the table registry, the generated
  primary key read back into the entity after INSERT, relation SQL
  generation unified in `TdRelationSelectBuilder`, `SaveWithRelations`
  deciding insert or update by the key value.
- Thread-safe connection lifecycle: `TdLogger` made thread-safe,
  connection transitions and implicit opens serialized, broker destruction
  guarded by the connection lock.
- Transactional contract (stage2): ambient transactions adopted and
  joined, writes guarded in strict mode (dataset writes, cached-update
  flushes, refreshes, Open-routed writes), SQL comments tokenized in the
  write-verb check, `Connection.CommitIfActive`; package version 3.3 on
  the way.
- Foundation fixes (stage1): SQL builders reject empty field/condition
  lists, parameters replaced only on token boundaries, `TdLogger` creates
  its file stream on activation, the query validates its owner.
- Housekeeping (2025): CI added and rewritten to build the demos and tests,
  FPCUnit tests for the core modules and the insert builder, the first
  relations experiments (TableName/TableRegistry, the RTTI fix), the
  FPC 3.3.1 internal-error workaround, dependabot checkout bumps.

## 3.2.0.0 — 2024-11-18

- The initial publication: the repository created, LICENSE and
  CONTRIBUTORS settled, the OPM metadata (`dOPF.json`, `update_dOPF.json`)
  written, version 3.2.
