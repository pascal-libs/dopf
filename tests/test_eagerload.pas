unit test_eagerload;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpfRelations, dSQLdbBroker, dOpf, dClasses,
  dOpfTableRegistry, dSqlBuilder, DB, Classes, SysUtils, Contnrs
  ;

type
  // Entities for the eager JOIN (LoadWith) relation loading tests
  { TEagerPerson }
  TEagerPerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
    FParentId: Int64;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property ParentId: Int64 read FParentId write FParentId;
  end;

  { TEagerOrder }
  TEagerOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
    FAmount: Int64;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: Int64 read FPersonId write FPersonId;
    property Amount: Int64 read FAmount write FAmount;
  end;

  { TEagerInvoice - same column shape as orders: the aliased select must
    keep the two relations apart }
  TEagerInvoice = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
    FInvoiceNumber: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: Int64 read FPersonId write FPersonId;
    property InvoiceNumber: string read FInvoiceNumber write FInvoiceNumber;
  end;

  { TEagerProfile }
  TEagerProfile = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
    FBio: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: Int64 read FPersonId write FPersonId;
    property Bio: string read FBio write FBio;
  end;

  { TEagerTag }
  TEagerTag = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TEagerMember - carries a BelongsToMany relation to prove the eager
    JOIN refuses it (no single-join shape) }
  TEagerMember = class(TdRelationalEntity)
  private
    FId: Int64;
    FUserName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property UserName: string read FUserName write FUserName;
  end;

  { TEagerDoc - string primary key parent }
  TEagerDoc = class(TdRelationalEntity)
  private
    FId: string;
    FTitle: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: string read FId write FId;
    property Title: string read FTitle write FTitle;
  end;

  { TEagerLine }
  TEagerLine = class(TdRelationalEntity)
  private
    FId: Int64;
    FDocId: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property DocId: string read FDocId write FDocId;
  end;

  { TEagerComp - parent with a composite primary key (id + code configured
    on the OPF table), for the parent-key framing test }
  TEagerComp = class(TdRelationalEntity)
  private
    FId: string;
    FCode: string;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: string read FId write FId;
    property Code: string read FCode write FCode;
    property Name: string read FName write FName;
  end;

  { TEagerCompItem }
  TEagerCompItem = class(TdRelationalEntity)
  private
    FId: Int64;
    FCompId: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property CompId: string read FCompId write FCompId;
  end;

  { TEagerPartialLine - publishes the docid key component only: a
    composite metadata key (id + docid) is then only partially published }
  TEagerPartialLine = class(TdRelationalEntity)
  private
    FDocId: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property DocId: string read FDocId write FDocId;
  end;

  { TEagerLoose - publishes no key and no foreign key column: the join
    must still project the FK and the child fill maps only the title }
  TEagerLoose = class(TdRelationalEntity)
  private
    FTitle: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Title: string read FTitle write FTitle;
  end;

  { TEagerNote - target of the long-named relations: its text column is
  longer than an eager alias may be }
  TEagerNote = class(TdRelationalEntity)
  private
    FId: Int64;
    FOwnerId: Int64;
    FTextOfTheNoteAsItWasEnteredByTheBackOfficeClerkOnDutyDuringTheAudit: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property OwnerId: Int64 read FOwnerId write FOwnerId;
    property TextOfTheNoteAsItWasEnteredByTheBackOfficeClerkOnDutyDuringTheAudit: string
      read FTextOfTheNoteAsItWasEnteredByTheBackOfficeClerkOnDutyDuringTheAudit
      write FTextOfTheNoteAsItWasEnteredByTheBackOfficeClerkOnDutyDuringTheAudit;
  end;

  { TEagerPlain - a plain target: LoadWith refuses it, its construction
    could not be dispatched through TClass }
  TEagerPlain = class(TObject)
  private
    FTitle: string;
  published
    property Title: string read FTitle write FTitle;
  end;

  { Parameter source for the condition test }
  { TEagerNameParams }
  TEagerNameParams = class(TdObject)
  private
    FName: string;
  published
    property Name: string read FName write FName;
  end;

  TEPersonOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TEagerPerson>;
  // the session-backed flavor: LoadWith over the session's identity map
  TEPersonSessionOpf = specialize TdGSQLdbRelationalSessionOpf<TEagerPerson>;
  // the session-backed flavor of the order (the BelongsTo eager tests)
  TEOrderSessionOpf = specialize TdGSQLdbRelationalSessionOpf<TEagerOrder>;
  TEOrderOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TEagerOrder>;
  TEMemberOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TEagerMember>;
  TEDocOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TEagerDoc>;
  TECompOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TEagerComp>;
  TECompEntityOpf = specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TEagerComp>;
  TEPersonEntityOpf = specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TEagerPerson>;

  { THookedPersonOpf - overrides the virtual GetFields hook the way a
    real application would, to check the eager path keeps dispatching
    through it }
  THookedPersonOpf = class(TEPersonOpf)
  public
    procedure GetFields(AEntity: TObject); override;
  end;
  { TTestEagerLoad }
  TTestEagerLoad = class(TTestCase)
  private
    FConnection: TdSQLdbConnector;
    FQueries: Integer;
    FLastLog: string;
    procedure CountQuery(const AType: TdLogType; const AMsg: string);
    procedure Exec(const ASql: string);
    procedure StartCounting;
    function OrdersOf(AEntity: TEagerPerson): TObjectList;
    function OwnerOf(AEntity: TEagerOrder): TEagerPerson;
    function LooseListOf(AEntity: TEagerOrder): TObjectList;
    function OrdersArchiveOf(AEntity: TEagerPerson): TObjectList;
    function InvoicesOf(AEntity: TEagerPerson): TObjectList;
    function ProfileOf(AEntity: TEagerPerson): TEagerProfile;
    function ChildrenOf(AEntity: TEagerPerson): TObjectList;
    function NotesOf(AEntity: TEagerPerson; const ARelationName: string): TObjectList;
    function NoteText(ANote: TObject): string;
    function FindPerson(AList: TEPersonOpf.TEntities; AId: Int64): TEagerPerson;
    function FindDoc(AList: TEDocOpf.TEntities; const AId: string): TEagerDoc;
    procedure AssertAliasesBounded(const AMsg: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestOneQueryForListWithRelation;
    procedure TestParentOrderAndDedup;
    procedure TestEmptyParentsAndEmptyChildren;
    procedure TestTwoRelationsOneQuery;
    procedure TestTwoRelationsNoCartesianDuplicates;
    procedure TestSharedPrefixAliasesStaySeparate;
    procedure TestLongNamesLoadUnderIndexAliases;
    procedure TestOneToOneEager;
    procedure TestBelongsToEager;
    procedure TestBelongsToEagerMixedWithHasMany;
    procedure TestBelongsToEagerMarksLoaded;
    procedure TestBelongsToEagerGoneOnReload;
    procedure TestEagerToOneRefreshedOnTrackedParent;
    procedure TestEagerToOneGoneOnTrackedParent;
    procedure TestSessionKeepsKeylessChildrenDistinct;
    procedure TestEagerMarksRelationsLoaded;
    procedure TestSelfReferentialHasMany;
    procedure TestStringKeysExact;
    procedure TestCompositeKeyNoDelimiterCollision;
    procedure TestPartialCompositeChildStaysUnidentified;
    procedure TestChildDedupStableAcrossParentInserts;
    procedure TestParentKeyProjectDespiteIgnored;
    procedure TestUnpublishedForeignKeyProjected;
    procedure TestSameValuedChildrenWithUnpublishedKey;
    procedure TestWrapperTableKeysReachEngine;
    procedure TestParentHydrationThroughVirtualHook;
    procedure TestConditionAndParams;
    procedure TestWrapperForward;
    procedure TestRejections;
  end;

  { TTestEagerSelectBuilder - golden strings and validation of the eager
    select builder, no database involved }
  TTestEagerSelectBuilder = class(TTestCase)
  private
    function OrdersLeg: TdEagerJoinLeg;
    function InvoicesLeg: TdEagerJoinLeg;
  published
    procedure TestAliases;
    procedure TestAliasLengthLimit;
    procedure TestLongNamesTakeIndexAliases;
    procedure TestSingleLegGolden;
    procedure TestTwoLegsGolden;
    procedure TestValidation;
    procedure TestDuplicateColumnAliasRefused;
  end;

implementation

uses
  sqlite3conn
  ;

const
  // A relation name longer than an eager alias made of it: d_ + the name
  // overshoots the default alias length limit
  LongNoteRelation = 'NotesEnteredByTheBackOfficeClerksForTheExternalAuditorsOfTheFiscalYear';
  // The enotes text column, the long published property name lowercased
  LongNoteColumn = 'textofthenoteasitwasenteredbythebackofficeclerkondutyduringtheaudit';

{ TEagerPerson }

procedure TEagerPerson.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  HasMany('Orders', TEagerOrder, 'orders', 'personid', 'id');
  // the name shares the d_Orders_ prefix of Orders: the child field
  // matching must scope to the exact alias, not the prefix
  HasMany('Orders_Archive', TEagerOrder, 'orders_archive', 'personid', 'id');
  HasMany('Invoices', TEagerInvoice, 'invoices', 'personid', 'id');
  HasOne('Profile', TEagerProfile, 'profiles', 'personid', 'id');
  // self-referential children: the target table is this entity's own table
  HasMany('Children', TEagerPerson, 'epersons', 'parentid', 'id');
  // the target publishes neither its key nor the ownerid foreign key
  HasMany('Loose', TEagerLoose, 'looses', 'ownerid', 'id');
  // declared to prove the eager JOIN refuses a plain target
  HasMany('Plain', TEagerPlain, 'looses', 'ownerid', 'id');
  // one target under two names: the short name keeps its natural table
  // alias, the long one overshoots the alias length limit with its table
  // alias alone; the target's text column overshoots it under either name
  HasMany('Notes', TEagerNote, 'enotes', 'ownerid', 'id');
  HasMany(LongNoteRelation, TEagerNote, 'enotes', 'ownerid', 'id');
end;

{ TEagerOrder }

procedure TEagerOrder.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // the BelongsTo: its eager leg joins ON epersons.id = orders.personid,
  // the declaration's own sides
  BelongsTo('Owner', TEagerPerson, 'epersons', 'id', 'personid');
  // a HasMany on the same class: the mixed-legs test eager-joins both in
  // one query
  HasMany('Loose', TEagerLoose, 'looses', 'ownerid', 'id');
end;

{ TEagerInvoice }

procedure TEagerInvoice.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // reciprocal side is not exercised in these tests
end;

{ TEagerProfile }

procedure TEagerProfile.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // reciprocal side is not exercised in these tests
end;

{ TEagerTag }

procedure TEagerTag.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // reciprocal side is not exercised in these tests
end;

{ TEagerMember }

procedure TEagerMember.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // declared to prove the eager JOIN refuses a BelongsToMany relation;
  // the mapping table's local column is named by the declaration, hence
  // membertags.id_id
  BelongsToMany('Tags', TEagerTag, 'tags', 'membertags', 'tagid', 'id_id', 'id');
end;

{ TEagerDoc }

procedure TEagerDoc.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  HasMany('Lines', TEagerLine, 'edocs_lines', 'docid', 'id');
  // the target publishes only the title, not the docid foreign key
  HasMany('Loose', TEagerLoose, 'edoc_looses', 'docid', 'id');
  // the target publishes docid but not id: its composite metadata key is
  // only partially published (see TestPartialCompositeChildStaysUnidentified)
  HasMany('Partial', TEagerPartialLine, 'edocs_lines', 'docid', 'id');
end;

{ TEagerPartialLine }

procedure TEagerPartialLine.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // belongs-to side is not exercised in these tests
end;

{ TEagerLine }

procedure TEagerLine.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // belongs-to side is not exercised in these tests
end;

{ TEagerComp }

procedure TEagerComp.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  HasMany('Items', TEagerCompItem, 'compitems', 'compid', 'id');
end;

{ TEagerCompItem }

procedure TEagerCompItem.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // belongs-to side is not exercised in these tests
end;

{ TEagerLoose }

procedure TEagerLoose.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // reciprocal side is not exercised in these tests
end;

{ TEagerNote }

procedure TEagerNote.ConfigureRelations({%H-}ARelations: TdRelationList);
begin
  // reciprocal side is not exercised in these tests
end;

{ TTestEagerLoad }

procedure THookedPersonOpf.GetFields(AEntity: TObject);
begin
  inherited GetFields(AEntity);
  if AEntity is TEagerPerson then
    TEagerPerson(AEntity).Name := 'hooked:' + TEagerPerson(AEntity).Name;
end;

procedure TTestEagerLoad.CountQuery(const AType: TdLogType; const AMsg: string);
begin
  if AType = ltSQL then
    FLastLog := AMsg;
  // TdGQuery.Open/Execute log every statement through the connection
  // logger right before it runs, so counting ltSQL records counts queries
  // without touching production code (works with no log file attached)
  if AType = ltSQL then
    if (Pos('Trying Query.Open:', AMsg) > 0) or (Pos('Trying Query.Execute:', AMsg) > 0) then
      Inc(FQueries);
end;

procedure TTestEagerLoad.Exec(const ASql: string);
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FConnection);
  try
    Q.SQL.Text := ASql;
    Q.Execute;
  finally
    Q.Free;
  end;
end;

procedure TTestEagerLoad.StartCounting;
begin
  FQueries := 0;
  FConnection.Logger.OnLogging := @CountQuery;
  FConnection.Logger.Active := True;
end;

function TTestEagerLoad.OrdersOf(AEntity: TEagerPerson): TObjectList;
begin
  Result := TObjectList(AEntity.GetRelationValue('Orders'));
end;

function TTestEagerLoad.OwnerOf(AEntity: TEagerOrder): TEagerPerson;
begin
  Result := TEagerPerson(AEntity.GetRelationValue('Owner'));
end;

function TTestEagerLoad.LooseListOf(AEntity: TEagerOrder): TObjectList;
begin
  Result := TObjectList(AEntity.GetRelationValue('Loose'));
end;

function TTestEagerLoad.OrdersArchiveOf(AEntity: TEagerPerson): TObjectList;
begin
  Result := TObjectList(AEntity.GetRelationValue('Orders_Archive'));
end;

function TTestEagerLoad.InvoicesOf(AEntity: TEagerPerson): TObjectList;
begin
  Result := TObjectList(AEntity.GetRelationValue('Invoices'));
end;

function TTestEagerLoad.ProfileOf(AEntity: TEagerPerson): TEagerProfile;
begin
  Result := TEagerProfile(AEntity.GetRelationValue('Profile'));
end;

function TTestEagerLoad.ChildrenOf(AEntity: TEagerPerson): TObjectList;
begin
  Result := TObjectList(AEntity.GetRelationValue('Children'));
end;

function TTestEagerLoad.NotesOf(AEntity: TEagerPerson;
  const ARelationName: string): TObjectList;
begin
  Result := TObjectList(AEntity.GetRelationValue(ARelationName));
end;

function TTestEagerLoad.NoteText(ANote: TObject): string;
begin
  Result := TEagerNote(ANote).TextOfTheNoteAsItWasEnteredByTheBackOfficeClerkOnDutyDuringTheAudit;
end;

function TTestEagerLoad.FindPerson(AList: TEPersonOpf.TEntities; AId: Int64): TEagerPerson;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Pred(AList.Count) do
    if AList[I].Id = AId then
      Exit(AList[I]);
end;

function TTestEagerLoad.FindDoc(AList: TEDocOpf.TEntities; const AId: string): TEagerDoc;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Pred(AList.Count) do
    if AList[I].Id = AId then
      Exit(AList[I]);
end;

// Every " AS <alias>" of the logged eager select fits dEagerAliasMaxLength
// and no two are equal: a server truncates a longer one and renames a
// repeated one, and the loader would then read the wrong fields
procedure TTestEagerLoad.AssertAliasesBounded(const AMsg: string);
var
  Aliases: TStringList;
  Rest, Alias: string;
  P, Stop: Integer;
begin
  Aliases := TStringList.Create;
  try
    Rest := AMsg;
    while Pos(' AS ', Rest) > 0 do
    begin
      Rest := Copy(Rest, Pos(' AS ', Rest) + 4, MaxInt);
      Stop := Pos(',', Rest);
      P := Pos(' FROM ', Rest);
      if (P > 0) and ((Stop = 0) or (P < Stop)) then
        Stop := P;
      AssertTrue('an alias ends at the next column or at FROM', Stop > 0);
      Alias := Copy(Rest, 1, Pred(Stop));
      AssertTrue('alias "' + Alias + '" fits the server''s identifier limit',
        Length(Alias) <= dEagerAliasMaxLength);
      AssertEquals('alias "' + Alias + '" is used once', -1, Aliases.IndexOf(Alias));
      Aliases.Add(Alias);
    end;
    AssertTrue('the eager select aliases its child columns', Aliases.Count > 0);
  finally
    Aliases.Free;
  end;
end;

procedure TTestEagerLoad.SetUp;
begin
  inherited SetUp;
  FQueries := 0;
  FConnection := TdSQLdbConnector.Create(nil);
  FConnection.Driver := 'sqlite3';
  FConnection.Database := ':memory:';
  // opt out of the strict transaction default: these tests cover the
  // ORM, not transactions
  FConnection.StrictTransactions := False;
  FConnection.Connect;

  Exec('create table epersons (id integer primary key, name varchar(100), parentid integer)');
  Exec('create table orders (id integer primary key, personid integer, amount integer)');
  Exec('create table orders_archive (id integer primary key, personid integer, amount integer)');
  Exec('create table invoices (id integer primary key, personid integer, invoicenumber varchar(100))');
  Exec('create table profiles (id integer primary key, personid integer, bio varchar(100))');
  Exec('create table members (id integer primary key, username varchar(100))');
  Exec('create table tags (id integer primary key, name varchar(100))');
  // Column names match the published property names exactly (case apart):
  // the field mapping resolves property by column name. The mapping
  // table's local column is the id_id the declaration spells out (the
  // quirky name is kept on purpose - the declaration now names it).
  Exec('create table membertags (id_id integer, tagid integer, primary key (id_id, tagid))');
  Exec('create table edocs (id varchar(20) primary key, title varchar(100))');
  Exec('create table edocs_lines (id integer primary key, docid varchar(20))');
  Exec('create table compkeys (id varchar(30) not null, code varchar(30) not null, name varchar(100), primary key (id, code))');
  Exec('create table compitems (id integer primary key, compid varchar(30))');
  Exec('create table looses (id integer primary key, ownerid integer, title varchar(100))');
  Exec('create table edoc_looses (id integer primary key, docid varchar(20), title varchar(100))');
  // the text column carries the long published property name, lowercased
  Exec('create table enotes (id integer primary key, ownerid integer, '
    + LongNoteColumn + ' varchar(200))');

  // SQLdb auto-starts a transaction on the schema statements; close it so
  // every test starts with no active transaction.
  if FConnection.InTransaction then
    FConnection.Commit;
end;

procedure TTestEagerLoad.TearDown;
begin
  if Assigned(FConnection) then
  begin
    FConnection.Logger.Active := False;
    FConnection.Logger.OnLogging := nil;
    if FConnection.Connected then
      FConnection.Disconnect;
    FreeAndNil(FConnection);
  end;
  inherited TearDown;
end;

procedure TTestEagerLoad.TestOneQueryForListWithRelation;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
  Orders: TObjectList;
begin
  // person 1 -> orders 1,2; person 2 -> order 3; person 3 -> none
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into epersons (id, name) values (2, ''bob'')');
  Exec('insert into epersons (id, name) values (3, ''carol'')');
  Exec('insert into orders (id, personid, amount) values (1, 1, 10)');
  Exec('insert into orders (id, personid, amount) values (2, 1, 20)');
  Exec('insert into orders (id, personid, amount) values (3, 2, 30)');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue('parents found', Opf.LoadWith(Persons, ['Orders']));
    AssertEquals('parents and children arrive in one query', 1, FQueries);
    AssertEquals(3, Persons.Count);

    AssertEquals('parent fields filled', 'alice', Persons[0].Name);
    Orders := OrdersOf(Persons[0]);
    AssertNotNull('orders list of person 1', Orders);
    AssertEquals(2, Orders.Count);
    AssertEquals('child fields filled from the aliased columns', 10,
      TEagerOrder(Orders[0]).Amount);
    AssertEquals(20, TEagerOrder(Orders[1]).Amount);
    AssertEquals('child belongs to its owner', 1, TEagerOrder(Orders[0]).PersonId);

    AssertEquals('orders of person 2', 1, OrdersOf(Persons[1]).Count);
    AssertEquals(30, TEagerOrder(OrdersOf(Persons[1])[0]).Amount);

    AssertNotNull('person 3 keeps a list', OrdersOf(Persons[2]));
    AssertEquals('empty relation stays an empty list', 0, OrdersOf(Persons[2]).Count);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestParentOrderAndDedup;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
begin
  // person 1 repeats once per child row: the LEFT JOIN emits three rows
  // for it, the parent must appear exactly once, in primary key order
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into epersons (id, name) values (2, ''bob'')');
  Exec('insert into orders (id, personid) values (1, 1)');
  Exec('insert into orders (id, personid) values (2, 1)');
  Exec('insert into orders (id, personid) values (3, 1)');
  Exec('insert into orders (id, personid) values (4, 2)');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Persons, ['Orders']));
    AssertEquals('one query for 4 parent rows', 1, FQueries);
    AssertEquals('each parent deduplicated', 2, Persons.Count);
    AssertEquals('parents in primary key order', 1, Persons[0].Id);
    AssertEquals(2, Persons[1].Id);
    AssertEquals('dedup kept the row data', 'alice', Persons[0].Name);
    AssertEquals('all children attached to the single parent instance', 3,
      OrdersOf(Persons[0]).Count);
    AssertEquals(1, OrdersOf(Persons[1]).Count);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestEmptyParentsAndEmptyChildren;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
begin
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  try
    // no parents at all: like List, the result is False
    StartCounting;
    AssertFalse('no parents found', Opf.LoadWith(Persons, ['Orders']));
    AssertEquals('the one query still ran', 1, FQueries);
    AssertEquals(0, Persons.Count);

    // parents exist, no child rows anywhere: empty lists, not nil
    Exec('insert into epersons (id, name) values (1, ''alice'')');
    Exec('insert into epersons (id, name) values (2, ''bob'')');
    Persons.Clear;
    StartCounting; // the inserts above are not part of the eager load
    AssertTrue(Opf.LoadWith(Persons, ['Orders']));
    AssertEquals('still one query per load', 1, FQueries);
    AssertEquals(2, Persons.Count);
    AssertNotNull('orders of person 1', OrdersOf(Persons[0]));
    AssertEquals(0, OrdersOf(Persons[0]).Count);
    AssertNotNull('orders of person 2', OrdersOf(Persons[1]));
    AssertEquals(0, OrdersOf(Persons[1]).Count);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestTwoRelationsOneQuery;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
begin
  // person 1 -> order 1 + invoice 100; person 2 -> invoice 101 only.
  // Both child tables carry id and personid columns: the relation-name
  // aliases must keep them apart
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into epersons (id, name) values (2, ''bob'')');
  Exec('insert into orders (id, personid, amount) values (1, 1, 10)');
  Exec('insert into invoices (id, personid, invoicenumber) values (100, 1, ''A-100'')');
  Exec('insert into invoices (id, personid, invoicenumber) values (101, 2, ''A-101'')');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Persons, ['Orders', 'Invoices']));
    AssertEquals('two relations still arrive in one query', 1, FQueries);
    AssertEquals(2, Persons.Count);

    AssertEquals('order of person 1', 1, OrdersOf(Persons[0]).Count);
    AssertEquals('order columns landed in the order entity', 1,
      TEagerOrder(OrdersOf(Persons[0])[0]).Id);
    AssertEquals(10, TEagerOrder(OrdersOf(Persons[0])[0]).Amount);

    AssertEquals('invoice of person 1', 1, InvoicesOf(Persons[0]).Count);
    AssertEquals('invoice columns landed in the invoice entity', 100,
      TEagerInvoice(InvoicesOf(Persons[0])[0]).Id);
    AssertEquals('A-100', TEagerInvoice(InvoicesOf(Persons[0])[0]).InvoiceNumber);

    AssertEquals('no orders for person 2', 0, OrdersOf(Persons[1]).Count);
    AssertEquals('invoice of person 2', 1, InvoicesOf(Persons[1]).Count);
    AssertEquals('A-101', TEagerInvoice(InvoicesOf(Persons[1])[0]).InvoiceNumber);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestTwoRelationsNoCartesianDuplicates;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
  Orders, Invoices: TObjectList;
begin
  // codex review round 1: two HasMany relations multiply the parent rows
  // in the result (every order x invoice combination arrives as its own
  // row); each child must be attached once, not once per cross-combination
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into epersons (id, name) values (2, ''bob'')');
  Exec('insert into orders (id, personid, amount) values (1, 1, 10)');
  Exec('insert into orders (id, personid, amount) values (2, 1, 20)');
  Exec('insert into invoices (id, personid, invoicenumber) values (100, 1, ''A-100'')');
  Exec('insert into invoices (id, personid, invoicenumber) values (101, 1, ''A-101'')');
  Exec('insert into orders (id, personid, amount) values (3, 2, 30)');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Persons, ['Orders', 'Invoices']));
    AssertEquals('still one query', 1, FQueries);
    AssertEquals(2, Persons.Count);

    Orders := OrdersOf(Persons[0]);
    AssertEquals('orders attached once, not per invoice row', 2, Orders.Count);
    AssertEquals(1, TEagerOrder(Orders[0]).Id);
    AssertEquals(2, TEagerOrder(Orders[1]).Id);
    AssertTrue('independent child instances',
      TEagerOrder(Orders[0]) <> TEagerOrder(Orders[1]));

    Invoices := InvoicesOf(Persons[0]);
    AssertEquals('invoices attached once, not per order row', 2, Invoices.Count);
    AssertEquals(100, TEagerInvoice(Invoices[0]).Id);
    AssertEquals(101, TEagerInvoice(Invoices[1]).Id);

    AssertEquals('bob keeps one order', 1, OrdersOf(Persons[1]).Count);
    AssertEquals('bob has no invoices', 0, InvoicesOf(Persons[1]).Count);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestSharedPrefixAliasesStaySeparate;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
  Orders: TObjectList;
begin
  // codex review round 4: the d_Orders_ prefix of Orders also matches the
  // d_Orders_Archive_* fields of Orders_Archive, so a prefix-based child
  // match lets the archive leg bleed into the Orders identity tuple and
  // the Cartesian rows attach the same order several times. The match is
  // exact per relation, each leg keeps its own children
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into orders (id, personid, amount) values (1, 1, 10)');
  Exec('insert into orders (id, personid, amount) values (2, 1, 20)');
  Exec('insert into orders_archive (id, personid, amount) values (10, 1, 100)');
  Exec('insert into orders_archive (id, personid, amount) values (11, 1, 110)');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Persons, ['Orders', 'Orders_Archive']));
    AssertEquals('one query', 1, FQueries);
    AssertEquals(1, Persons.Count);

    Orders := OrdersOf(Persons[0]);
    AssertEquals('orders attached once, not per archive row', 2, Orders.Count);
    AssertEquals(1, TEagerOrder(Orders[0]).Id);
    AssertEquals(2, TEagerOrder(Orders[1]).Id);
    AssertEquals(10, TEagerOrder(Orders[0]).Amount);

    Orders := OrdersArchiveOf(Persons[0]);
    AssertEquals('archive orders attached once, not per order row', 2, Orders.Count);
    AssertEquals(10, TEagerOrder(Orders[0]).Id);
    AssertEquals(11, TEagerOrder(Orders[1]).Id);
    AssertEquals(100, TEagerOrder(Orders[0]).Amount);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestLongNamesLoadUnderIndexAliases;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
  Notes: TObjectList;
  SavedMaxLength: Integer;
begin
  // codex review round 8: PostgreSQL truncates an identifier past its
  // 63-byte limit, so a longer alias would come back under a name the
  // loader never looks for. Such an alias takes its index form, and the
  // loader reads exactly the names the builder wrote: the Orders leg
  // stays natural, the Notes leg keeps its table alias but its long
  // column goes under d_1_2, the leg of the long relation name goes under
  // d_2 with its long column under d_2_2
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into epersons (id, name) values (2, ''bob'')');
  Exec('insert into orders (id, personid, amount) values (1, 1, 10)');
  Exec('insert into enotes (id, ownerid, ' + LongNoteColumn + ') values (10, 1, ''first'')');
  Exec('insert into enotes (id, ownerid, ' + LongNoteColumn + ') values (11, 1, ''second'')');
  Exec('insert into enotes (id, ownerid, ' + LongNoteColumn + ') values (12, 2, ''third'')');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Persons, ['Orders', 'Notes', LongNoteRelation]));
    AssertEquals('still one query', 1, FQueries);
    AssertAliasesBounded(FLastLog);
    AssertTrue('the long relation is joined under its index form',
      Pos('join enotes d_2 on d_2.ownerid = epersons.id', Lowercase(FLastLog)) > 0);
    AssertEquals(2, Persons.Count);

    // the leg between the two keeps all of its natural aliases
    AssertEquals('order of person 1', 1, OrdersOf(Persons[0]).Count);
    AssertEquals(10, TEagerOrder(OrdersOf(Persons[0])[0]).Amount);

    // a short relation name with a long column: the table keeps its
    // natural alias, the long column is found under its index form
    Notes := NotesOf(Persons[0], 'Notes');
    AssertEquals('notes of person 1', 2, Notes.Count);
    AssertEquals(10, TEagerNote(Notes[0]).Id);
    AssertEquals('join key under its natural alias', 1, TEagerNote(Notes[0]).OwnerId);
    AssertEquals('first', NoteText(Notes[0]));
    AssertEquals(11, TEagerNote(Notes[1]).Id);
    AssertEquals('second', NoteText(Notes[1]));

    // a relation name too long for its table alias: the whole leg under
    // its index forms
    Notes := NotesOf(Persons[0], LongNoteRelation);
    AssertEquals('notes of the long relation', 2, Notes.Count);
    AssertEquals(11, TEagerNote(Notes[1]).Id);
    AssertEquals('join key under the index-form table alias', 1,
      TEagerNote(Notes[1]).OwnerId);
    AssertEquals('second', NoteText(Notes[1]));

    Notes := NotesOf(Persons[1], 'Notes');
    AssertEquals('notes of person 2', 1, Notes.Count);
    AssertEquals('third', NoteText(Notes[0]));
    AssertEquals(1, NotesOf(Persons[1], LongNoteRelation).Count);

    // a server with a shorter identifier limit: the join keys of both
    // legs move to their index forms too, the loader must find them there
    SavedMaxLength := dEagerAliasMaxLength;
    try
      dEagerAliasMaxLength := 12;
      Persons.Clear;
      StartCounting;
      AssertTrue(Opf.LoadWith(Persons, ['Orders', 'Notes']));
      AssertEquals('one query under the shorter limit', 1, FQueries);
      AssertAliasesBounded(FLastLog);
      AssertEquals(2, Persons.Count);

      AssertEquals('order of person 1', 1, OrdersOf(Persons[0]).Count);
      AssertEquals('order found under its index-form join key', 1,
        TEagerOrder(OrdersOf(Persons[0])[0]).PersonId);
      AssertEquals(10, TEagerOrder(OrdersOf(Persons[0])[0]).Amount);

      Notes := NotesOf(Persons[0], 'Notes');
      AssertEquals(2, Notes.Count);
      AssertEquals(10, TEagerNote(Notes[0]).Id);
      AssertEquals(1, TEagerNote(Notes[0]).OwnerId);
      AssertEquals('first', NoteText(Notes[0]));
      AssertEquals(11, TEagerNote(Notes[1]).Id);
      AssertEquals('second', NoteText(Notes[1]));
      AssertEquals('third', NoteText(NotesOf(Persons[1], 'Notes')[0]));
    finally
      dEagerAliasMaxLength := SavedMaxLength;
    end;
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestOneToOneEager;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
begin
  // person 1 -> profile 1; person 2 -> profiles 2 AND 3 (a 1:1 violation:
  // the first row must win, no exception); person 3 -> no profile at all
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into epersons (id, name) values (2, ''bob'')');
  Exec('insert into epersons (id, name) values (3, ''carol'')');
  Exec('insert into profiles (id, personid, bio) values (1, 1, ''alice bio'')');
  Exec('insert into profiles (id, personid, bio) values (2, 2, ''first'')');
  Exec('insert into profiles (id, personid, bio) values (3, 2, ''second'')');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Persons, ['Profile']));
    AssertEquals('one query', 1, FQueries);
    AssertEquals(3, Persons.Count);

    AssertNotNull('profile of person 1', ProfileOf(Persons[0]));
    AssertEquals('alice bio', ProfileOf(Persons[0]).Bio);

    AssertNotNull('profile of person 2 (first row wins)', ProfileOf(Persons[1]));
    AssertEquals('first', ProfileOf(Persons[1]).Bio);

    AssertNull('no profile row leaves the value unset', ProfileOf(Persons[2]));
    AssertTrue('but the relation is marked loaded',
      Persons[2].IsRelationLoaded('Profile'));
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestBelongsToEager;
var
  Opf: TEOrderOpf;
  Orders: TEOrderOpf.TEntities;
begin
  // one query brings the orders and their owners: a BelongsTo leg joins
  // ON epersons.id = orders.personid, the declaration's own sides
  Exec('insert into epersons (id, name) values (1, ''Ada''), (2, ''Grace'')');
  Exec('insert into orders (id, personid, amount) values ' +
    '(1, 1, 100), (2, 2, 200), (3, NULL, 300)');
  Opf := TEOrderOpf.Create(FConnection, 'orders');
  Orders := TEOrderOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue('parents found', Opf.LoadWith(Orders, ['Owner']));
    AssertEquals('one query', 1, FQueries);
    AssertEquals('all three orders arrived', 3, Orders.Count);
    AssertEquals('first owner by id', 1, OwnerOf(Orders[0]).Id);
    AssertEquals('first owner by name', 'Ada', OwnerOf(Orders[0]).Name);
    AssertEquals('second owner by id', 2, OwnerOf(Orders[1]).Id);
    AssertEquals('second owner by name', 'Grace', OwnerOf(Orders[1]).Name);
    // an order without an owner keeps its BelongsTo unset
    AssertTrue('the owner-less order keeps it unset',
      OwnerOf(Orders[2]) = nil);
    // the relation is marked loaded: a later LoadRelation does not query
    StartCounting;
    Opf.LoadRelation(Orders[0], 'Owner');
    AssertEquals('no query ran for the loaded relation', 0, FQueries);
    AssertEquals('and the value stays', 'Ada', OwnerOf(Orders[0]).Name);
  finally
    Orders.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestBelongsToEagerMixedWithHasMany;
var
  Opf: TEOrderOpf;
  Orders: TEOrderOpf.TEntities;
begin
  // a BelongsTo leg and a HasMany leg of one class in ONE query: the
  // Cartesian rows of the two legs split correctly per relation
  Exec('insert into epersons (id, name) values (1, ''Ada'')');
  Exec('insert into orders (id, personid, amount) values ' +
    '(10, 1, 100), (11, 1, 110)');
  Exec('insert into looses (id, ownerid, title) values ' +
    '(1, 10, ''o10a''), (2, 10, ''o10b''), (3, 11, ''o11a'')');
  Opf := TEOrderOpf.Create(FConnection, 'orders');
  Orders := TEOrderOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue('parents found', Opf.LoadWith(Orders, ['Owner', 'Loose']));
    AssertEquals('one query', 1, FQueries);
    AssertEquals('two orders', 2, Orders.Count);
    AssertEquals('first order owner', 'Ada', OwnerOf(Orders[0]).Name);
    AssertEquals('first order loose rows', 2, LooseListOf(Orders[0]).Count);
    AssertEquals('second order owner', 'Ada', OwnerOf(Orders[1]).Name);
    AssertEquals('second order loose rows', 1, LooseListOf(Orders[1]).Count);
  finally
    Orders.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestBelongsToEagerMarksLoaded;
var
  Opf: TEOrderOpf;
  Orders: TEOrderOpf.TEntities;
begin
  Exec('insert into epersons (id, name) values (1, ''Ada'')');
  Exec('insert into orders (id, personid, amount) values (1, 1, 100)');
  Opf := TEOrderOpf.Create(FConnection, 'orders');
  Orders := TEOrderOpf.TEntities.Create;
  try
    AssertTrue(Opf.LoadWith(Orders, ['Owner']));
    AssertTrue('the relation is marked loaded', Orders[0].IsRelationLoaded('Owner'));
  finally
    Orders.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestBelongsToEagerGoneOnReload;
var
  Sess: TdSQLdbSession;
  Opf: TEOrderSessionOpf;
  L1, L2: TEOrderSessionOpf.TEntities;
begin
  // the owner row disappears between the loads: the reloaded order must
  // not keep the previous load's owner either, and the empty relation is
  // the loaded state - like a lazy load that finds no row
  Exec('insert into epersons (id, name) values (1, ''Ada'')');
  Exec('insert into orders (id, personid, amount) values (1, 1, 100)');
  TdTableRegistry.RegisterTable(TEagerOrder, 'orders'); // see above
  Sess := TdSQLdbSession.Create(FConnection);
  try
    Opf := TEOrderSessionOpf.Create(Sess);
    L1 := TEOrderSessionOpf.TEntities.Create;
    L2 := TEOrderSessionOpf.TEntities.Create;
    try
      AssertTrue(Opf.LoadWith(L1, ['Owner']));
      AssertNotNull('loaded the first time', OwnerOf(L1[0]));
      Exec('delete from epersons where id = 1');
      AssertTrue(Opf.LoadWith(L2, ['Owner']));
      AssertTrue('the tracked order comes back', L2[0] = L1[0]);
      AssertNull('a target that is gone leaves the relation empty',
        OwnerOf(L2[0]));
      AssertTrue('and the relation is marked loaded',
        L2[0].IsRelationLoaded('Owner'));
    finally
      L2.Free;
      L1.Free;
    end;
  finally
    Sess.Free;
  end;
end;

procedure TTestEagerLoad.TestEagerToOneRefreshedOnTrackedParent;
var
  Sess: TdSQLdbSession;
  Opf: TEPersonSessionOpf;
  L1, L2: TEPersonSessionOpf.TEntities;
begin
  // codex review round 8: under a session the second LoadWith brings the
  // tracked parent back. Its to-one relation still held the previous
  // load's child, so the freshly loaded one looked like a surplus
  // duplicate and was freed - the parent kept a stale relation and was
  // marked loaded. The reload must replace it, like the to-many list
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into profiles (id, personid, bio) values (1, 1, ''alice bio'')');
  // a session OPF takes its table name from the registry; registered
  // here, not in the initialization - other suites clear the registry
  TdTableRegistry.RegisterTable(TEagerPerson, 'epersons');
  Sess := TdSQLdbSession.Create(FConnection);
  try
    Opf := TEPersonSessionOpf.Create(Sess);
    L1 := TEPersonSessionOpf.TEntities.Create;
    L2 := TEPersonSessionOpf.TEntities.Create;
    try
      AssertTrue(Opf.LoadWith(L1, ['Profile']));
      AssertEquals('alice bio', ProfileOf(L1[0]).Bio);
      // the child row changes in the database between the two loads
      Exec('update profiles set bio = ''new bio'' where id = 1');
      AssertTrue(Opf.LoadWith(L2, ['Profile']));
      AssertEquals(1, L2.Count);
      AssertTrue('the tracked parent comes back', L2[0] = L1[0]);
      AssertNotNull('the parent has a profile', ProfileOf(L2[0]));
      AssertEquals('the to-one relation is refilled from the row',
        'new bio', ProfileOf(L2[0]).Bio);
    finally
      L2.Free;
      L1.Free;
    end;
  finally
    Sess.Free;
  end;
end;

procedure TTestEagerLoad.TestEagerToOneGoneOnTrackedParent;
var
  Sess: TdSQLdbSession;
  Opf: TEPersonSessionOpf;
  L1, L2: TEPersonSessionOpf.TEntities;
begin
  // The child row disappears between the loads: the reloaded parent must
  // not keep the previous load's child either, and the empty relation is
  // the loaded state - the parent stays marked loaded, like a lazy load
  // that finds no row
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into profiles (id, personid, bio) values (1, 1, ''alice bio'')');
  TdTableRegistry.RegisterTable(TEagerPerson, 'epersons'); // see above
  Sess := TdSQLdbSession.Create(FConnection);
  try
    Opf := TEPersonSessionOpf.Create(Sess);
    L1 := TEPersonSessionOpf.TEntities.Create;
    L2 := TEPersonSessionOpf.TEntities.Create;
    try
      AssertTrue(Opf.LoadWith(L1, ['Profile']));
      AssertNotNull('loaded the first time', ProfileOf(L1[0]));
      Exec('delete from profiles where id = 1');
      AssertTrue(Opf.LoadWith(L2, ['Profile']));
      AssertTrue('the tracked parent comes back', L2[0] = L1[0]);
      AssertNull('a target that is gone leaves the relation empty',
        ProfileOf(L2[0]));
      AssertTrue('and the relation is marked loaded',
        L2[0].IsRelationLoaded('Profile'));
    finally
      L2.Free;
      L1.Free;
    end;
  finally
    Sess.Free;
  end;
end;

procedure TTestEagerLoad.TestSessionKeepsKeylessChildrenDistinct;
var
  Sess: TdSQLdbSession;
  Opf: TEPersonSessionOpf;
  Persons: TEPersonSessionOpf.TEntities;
  Loose: TObjectList;
begin
  // codex review round 13: under a session a target that publishes no
  // key stays unidentified - but the empty key LoadWith handed down was
  // read as "not supplied", and a key was derived from the whole joined
  // row instead: the PARENT's id (the child columns come back aliased).
  // Every child of a parent resolved to the one tracked first, and each
  // next row overwrote it
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into looses (id, ownerid, title) values (1, 1, ''a'')');
  Exec('insert into looses (id, ownerid, title) values (2, 1, ''b'')');
  TdTableRegistry.RegisterTable(TEagerPerson, 'epersons'); // see above
  Sess := TdSQLdbSession.Create(FConnection);
  try
    Opf := TEPersonSessionOpf.Create(Sess);
    Persons := TEPersonSessionOpf.TEntities.Create;
    try
      AssertTrue(Opf.LoadWith(Persons, ['Loose']));
      AssertEquals(1, Persons.Count);
      Loose := TObjectList(Persons[0].GetRelationValue('Loose'));
      AssertEquals('both children load', 2, Loose.Count);
      AssertTrue('distinct children are distinct instances',
        Loose[0] <> Loose[1]);
      AssertTrue('one child is "a": "' + TEagerLoose(Loose[0]).Title +
        '" / "' + TEagerLoose(Loose[1]).Title + '"',
        (TEagerLoose(Loose[0]).Title = 'a') or
        (TEagerLoose(Loose[1]).Title = 'a'));
      AssertTrue('one child is "b"',
        (TEagerLoose(Loose[0]).Title = 'b') or
        (TEagerLoose(Loose[1]).Title = 'b'));
    finally
      Persons.Free;
    end;
  finally
    Sess.Free;
  end;
end;

procedure TTestEagerLoad.TestEagerMarksRelationsLoaded;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
begin
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into orders (id, personid) values (1, 1)');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  try
    AssertTrue(Opf.LoadWith(Persons, ['Orders']));
    AssertEquals(1, OrdersOf(Persons[0]).Count);

    StartCounting;
    AssertTrue('marked loaded', Persons[0].IsRelationLoaded('Orders'));
    // the per-entity lazy load must not re-query for the eager parents
    Opf.LoadRelation(Persons[0], 'Orders');
    AssertEquals('no re-query after the eager load', 0, FQueries);
    AssertEquals('value untouched', 1, OrdersOf(Persons[0]).Count);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestSelfReferentialHasMany;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
  Root, Child1, Child2: TEagerPerson;
begin
  // person 1 is the root, persons 2 and 3 point at it; the target table
  // of the Children relation is the parent table itself
  Exec('insert into epersons (id, name, parentid) values (1, ''root'', null)');
  Exec('insert into epersons (id, name, parentid) values (2, ''kid1'', 1)');
  Exec('insert into epersons (id, name, parentid) values (3, ''kid2'', 1)');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Persons, ['Children']));
    AssertEquals('one query for the self-referential join', 1, FQueries);
    AssertEquals(3, Persons.Count);

    Root := FindPerson(Persons, 1);
    Child1 := FindPerson(Persons, 2);
    Child2 := FindPerson(Persons, 3);
    AssertNotNull(Root);
    AssertEquals('both children attached to the root', 2, ChildrenOf(Root).Count);
    AssertEquals(2, TEagerPerson(ChildrenOf(Root)[0]).Id);
    AssertEquals(3, TEagerPerson(ChildrenOf(Root)[1]).Id);
    AssertEquals('childless parents keep empty lists', 0, ChildrenOf(Child1).Count);
    AssertEquals(0, ChildrenOf(Child2).Count);

    // children load shallow: their own relations stay unloaded
    AssertNull('child''s children are not loaded',
      TEagerPerson(ChildrenOf(Root)[0]).GetRelationValue('Children'));
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestStringKeysExact;
var
  Opf: TEDocOpf;
  Docs: TEDocOpf.TEntities;
  Lower, Upper: TEagerDoc;
  Lines: TObjectList;
begin
  // 'abc' and 'ABC' are distinct parents (SQLite TEXT compares byte-wise);
  // the parent deduplication must not collapse them
  Exec('insert into edocs (id, title) values (''abc'', ''lower'')');
  Exec('insert into edocs (id, title) values (''ABC'', ''upper'')');
  Exec('insert into edocs_lines (id, docid) values (1, ''abc'')');
  Exec('insert into edocs_lines (id, docid) values (2, ''ABC'')');
  Exec('insert into edocs_lines (id, docid) values (3, ''abc'')');
  Opf := TEDocOpf.Create(FConnection, 'edocs');
  Docs := TEDocOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Docs, ['Lines']));
    AssertEquals('one query', 1, FQueries);
    AssertEquals('case-distinct parents stay distinct', 2, Docs.Count);

    // parents stream in primary key order ('ABC' sorts before 'abc'),
    // look them up by id
    Lower := FindDoc(Docs, 'abc');
    Upper := FindDoc(Docs, 'ABC');
    AssertNotNull('the lower-case parent', Lower);
    AssertNotNull('the upper-case parent', Upper);
    AssertEquals('lower', Lower.Title);
    AssertEquals('upper', Upper.Title);

    Lines := TObjectList(Lower.GetRelationValue('Lines'));
    AssertNotNull('lines of the lower-case doc', Lines);
    AssertEquals(2, Lines.Count);
    AssertEquals(1, TEagerLine(Lines[0]).Id);
    AssertEquals(3, TEagerLine(Lines[1]).Id);

    Lines := TObjectList(Upper.GetRelationValue('Lines'));
    AssertNotNull('lines of the upper-case doc', Lines);
    AssertEquals(1, Lines.Count);
    AssertEquals(2, TEagerLine(Lines[0]).Id);
    AssertEquals('ABC', TEagerLine(Lines[0]).DocId);
  finally
    Docs.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestCompositeKeyNoDelimiterCollision;
var
  Opf: TECompOpf;
  Comps: TECompOpf.TEntities;
  First, Second: TEagerComp;
  Items: TObjectList;
  I: Integer;
begin
  // codex review round 1: the two parents below would collide under a
  // naive delimiter join of the composite key - ('x<char(1)>y', 'z') and
  // ('x', 'y<char(1)>z') frame into the same #1-separated string. The
  // length-prefixed encoding keeps them distinct
  Exec('insert into compkeys (id, code, name) values (''x'' || char(1) || ''y'', ''z'', ''first'')');
  Exec('insert into compkeys (id, code, name) values (''x'', ''y'' || char(1) || ''z'', ''second'')');
  Exec('insert into compitems (id, compid) values (1, ''x'' || char(1) || ''y'')');
  Exec('insert into compitems (id, compid) values (2, ''x'')');
  Opf := TECompOpf.Create(FConnection, 'compkeys');
  Opf.Table.PrimaryKeys.Clear;
  Opf.Table.PrimaryKeys.Add('id');
  Opf.Table.PrimaryKeys.Add('code');
  Comps := TECompOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Comps, ['Items']));
    AssertEquals('one query', 1, FQueries);
    AssertEquals('both parents present', 2, Comps.Count);

    First := nil;
    Second := nil;
    for I := 0 to Pred(Comps.Count) do
      if Comps[I].Name = 'first' then
        First := Comps[I]
      else if Comps[I].Name = 'second' then
        Second := Comps[I];
    AssertNotNull('the first parent', First);
    AssertNotNull('the second parent', Second);

    Items := TObjectList(First.GetRelationValue('Items'));
    AssertNotNull(Items);
    AssertEquals('its own item only', 1, Items.Count);
    AssertEquals('x' + #$01 + 'y', TEagerCompItem(Items[0]).CompId);

    Items := TObjectList(Second.GetRelationValue('Items'));
    AssertNotNull(Items);
    AssertEquals('its own item only', 1, Items.Count);
    AssertEquals('x', TEagerCompItem(Items[0]).CompId);
  finally
    Comps.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestPartialCompositeChildStaysUnidentified;
var
  Opf: TEDocOpf;
  Docs: TEDocOpf.TEntities;
  Lines: TObjectList;
begin
  // codex review round 3: the child's metadata key is composite
  // (id + docid) while the class publishes only docid - building the key
  // from the published rest merged both rows of one doc into one tracked
  // instance, the later row overwriting the earlier's values. A key
  // component the class does not publish leaves the row unidentified
  TdMetadataRegistry.MetadataFor(TEagerPartialLine).PrimaryKeys.Add('docid');
  Exec('insert into edocs (id, title) values (''abc'', ''doc'')');
  Exec('insert into edocs_lines (id, docid) values (1, ''abc'')');
  Exec('insert into edocs_lines (id, docid) values (3, ''abc'')');
  Opf := TEDocOpf.Create(FConnection, 'edocs');
  Docs := TEDocOpf.TEntities.Create;
  try
    AssertTrue(Opf.LoadWith(Docs, ['Partial']));
    AssertEquals('one parent', 1, Docs.Count);
    Lines := TObjectList(Docs[0].GetRelationValue('Partial'));
    AssertNotNull('the children list', Lines);
    AssertEquals('both rows attached', 2, Lines.Count);
    AssertTrue('unidentified rows stay distinct instances',
      Lines[0] <> Lines[1]);
  finally
    Docs.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestChildDedupStableAcrossParentInserts;
var
  Opf: TEDocOpf;
  Docs: TEDocOpf.TEntities;
  Lower, Single: TEagerDoc;
  Loose: TObjectList;
begin
  // codex review round 2: 'abc' precedes 'b' in the SQL order, but the
  // length-prefixed key of 'b' sorts first, so the sorted Seen list
  // shifts while streaming and an index-keyed attached-child set would
  // let the second parent collide with the first one's keys. The set is
  // keyed by the parent key itself; with the FK column and equal child
  // titles the tuples would even match, so the key is what tells the
  // parents apart
  Exec('insert into edocs (id, title) values (''abc'', ''lower'')');
  Exec('insert into edocs (id, title) values (''b'', ''single'')');
  Exec('insert into edoc_looses (id, docid, title) values (1, ''abc'', ''same'')');
  Exec('insert into edoc_looses (id, docid, title) values (2, ''b'', ''same'')');
  Opf := TEDocOpf.Create(FConnection, 'edocs');
  Docs := TEDocOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Docs, ['Loose']));
    AssertEquals('one query', 1, FQueries);
    AssertEquals('both parents present', 2, Docs.Count);

    Lower := FindDoc(Docs, 'abc');
    Single := FindDoc(Docs, 'b');
    AssertNotNull('the lower-case parent', Lower);
    AssertNotNull('the single-letter parent', Single);

    Loose := TObjectList(Lower.GetRelationValue('Loose'));
    AssertNotNull('child of abc', Loose);
    AssertEquals('kept despite the shifted insert', 1, Loose.Count);
    AssertEquals('same', TEagerLoose(Loose[0]).Title);

    Loose := TObjectList(Single.GetRelationValue('Loose'));
    AssertNotNull('child of b', Loose);
    AssertEquals('not swallowed as a duplicate of abc''s child', 1, Loose.Count);
    AssertEquals('same', TEagerLoose(Loose[0]).Title);
  finally
    Docs.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestParentKeyProjectDespiteIgnored;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
begin
  // codex review round 2: the table configuration can filter the primary
  // key out of the projection (WatchedFields whitelist, IgnoredFields
  // blacklist); the split still reads the key columns, so the loader adds
  // the missing keys to the select list
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into epersons (id, name) values (2, ''bob'')');
  Exec('insert into orders (id, personid) values (1, 1)');
  Exec('insert into orders (id, personid) values (2, 2)');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Opf.Table.IgnoredFields.Add('id');
  Persons := TEPersonOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Persons, ['Orders']));
    AssertEquals('one query', 1, FQueries);
    AssertEquals('both parents deduplicated', 2, Persons.Count);
    AssertEquals('the key still reaches the fill', 1, Persons[0].Id);
    AssertEquals('own order', 1, OrdersOf(Persons[0]).Count);
    AssertEquals(2, Persons[1].Id);
    AssertEquals(1, OrdersOf(Persons[1]).Count);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestUnpublishedForeignKeyProjected;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
  Loose: TObjectList;
begin
  // codex review round 2: the relation's foreign key is a table column,
  // not necessarily a published property of the target (TEagerLoose does
  // not publish ownerid); the leg still projects it, the loader reads the
  // aliased field to tell child rows from empty join misses
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into looses (id, ownerid, title) values (1, 1, ''a'')');
  Exec('insert into looses (id, ownerid, title) values (2, 1, ''b'')');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Persons, ['Loose']));
    AssertEquals('one query', 1, FQueries);
    AssertEquals(1, Persons.Count);

    Loose := TObjectList(Persons[0].GetRelationValue('Loose'));
    AssertNotNull('children loaded', Loose);
    AssertEquals(2, Loose.Count);
    AssertEquals('a', TEagerLoose(Loose[0]).Title);
    AssertEquals('b', TEagerLoose(Loose[1]).Title);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestSameValuedChildrenWithUnpublishedKey;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
  Loose: TObjectList;
begin
  // codex review round 3: TEagerLoose publishes neither its id nor the
  // ownerid foreign key, so two rows that differ only in the database id
  // project the same values; the target's key columns are projected from
  // the class metadata and keep the children apart, like the lazy load
  // would return both
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into looses (id, ownerid, title) values (1, 1, ''same'')');
  Exec('insert into looses (id, ownerid, title) values (2, 1, ''same'')');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Persons, ['Loose']));
    AssertEquals('one query', 1, FQueries);
    AssertEquals(1, Persons.Count);

    Loose := TObjectList(Persons[0].GetRelationValue('Loose'));
    AssertNotNull('children loaded', Loose);
    AssertEquals('both same-valued rows loaded', 2, Loose.Count);
    AssertEquals('same', TEagerLoose(Loose[0]).Title);
    AssertEquals('same', TEagerLoose(Loose[1]).Title);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestWrapperTableKeysReachEngine;
var
  Opf: TECompEntityOpf;
  Comps: TECompEntityOpf.TEntities;
begin
  // codex review round 5: the wrapper forwards to a shared engine whose
  // table configuration is its own; the keys configured on the wrapper
  // must reach the engine, or the split deduplicates by the default id -
  // here that would merge the two rows the composite key keeps apart
  Exec('insert into compkeys (id, code, name) values (''x'', ''a'', ''first'')');
  Exec('insert into compkeys (id, code, name) values (''x'', ''b'', ''second'')');
  Exec('insert into compitems (id, compid) values (1, ''x'')');
  Exec('insert into compitems (id, compid) values (2, ''x'')');
  Opf := TECompEntityOpf.Create(FConnection, 'compkeys');
  Opf.Table.PrimaryKeys.Clear;
  Opf.Table.PrimaryKeys.Add('id');
  Opf.Table.PrimaryKeys.Add('code');
  Comps := TECompEntityOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue(Opf.LoadWith(Comps, ['Items']));
    AssertEquals('one query', 1, FQueries);
    AssertEquals('the composite key keeps both rows apart', 2, Comps.Count);
    AssertEquals('parents in key order', 'first', Comps[0].Name);
    AssertEquals('second', Comps[1].Name);
  finally
    Comps.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestParentHydrationThroughVirtualHook;
var
  Opf: THookedPersonOpf;
  Persons: THookedPersonOpf.TEntities;
begin
  // codex review round 6: an OPF subclass can override GetFields for
  // custom hydration (List dispatches every row through it); the eager
  // parents must go through the same virtual hook, not a direct fill
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into orders (id, personid) values (1, 1)');
  Opf := THookedPersonOpf.Create(FConnection, 'epersons');
  Persons := THookedPersonOpf.TEntities.Create;
  try
    AssertTrue(Opf.LoadWith(Persons, ['Orders']));
    AssertEquals(1, Persons.Count);
    AssertEquals('parent hydrated through the overridden hook', 'hooked:alice',
      Persons[0].Name);
    AssertEquals('children keep their own fields', 1, OrdersOf(Persons[0]).Count);
    AssertEquals(1, TEagerOrder(OrdersOf(Persons[0])[0]).Id);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestConditionAndParams;
var
  Opf: TEPersonOpf;
  Persons: TEPersonOpf.TEntities;
  Params: TEagerNameParams;
begin
  Exec('insert into epersons (id, name) values (1, ''p1'')');
  Exec('insert into epersons (id, name) values (2, ''p2'')');
  Exec('insert into epersons (id, name) values (3, ''p3'')');
  Exec('insert into orders (id, personid) values (1, 2)');
  Opf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  Params := TEagerNameParams.Create;
  try
    Params.Name := 'p2';
    StartCounting;
    // parent columns are referenced qualified: the joined orders table
    // does not carry name here, but the documented rule keeps the
    // condition correct for any relation set
    AssertTrue('the matching parent was found',
      Opf.LoadWith(Persons, ['Orders'], Params, 'epersons.name like :name'));
    AssertEquals('one query', 1, FQueries);
    AssertEquals('the condition filtered the parents', 1, Persons.Count);
    AssertEquals(2, Persons[0].Id);
    AssertEquals('its children arrived too', 1, OrdersOf(Persons[0]).Count);
  finally
    Params.Free;
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestWrapperForward;
var
  Opf: TEPersonEntityOpf;
  Persons: TEPersonEntityOpf.TEntities;
begin
  Exec('insert into epersons (id, name) values (1, ''alice'')');
  Exec('insert into orders (id, personid) values (1, 1)');
  Opf := TEPersonEntityOpf.Create(FConnection, 'epersons');
  Persons := TEPersonEntityOpf.TEntities.Create;
  try
    StartCounting;
    AssertTrue('the entity wrapper forwards LoadWith', Opf.LoadWith(Persons, ['Orders']));
    AssertEquals('one query through the wrapper', 1, FQueries);
    AssertEquals(1, Persons.Count);
    AssertEquals(1, OrdersOf(Persons[0]).Count);
  finally
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestEagerLoad.TestRejections;
var
  PersonOpf: TEPersonOpf;
  MemberOpf: TEMemberOpf;
  Persons: TEPersonOpf.TEntities;
  Members: TEMemberOpf.TEntities;
begin
  PersonOpf := TEPersonOpf.Create(FConnection, 'epersons');
  Persons := TEPersonOpf.TEntities.Create;
  MemberOpf := TEMemberOpf.Create(FConnection, 'members');
  Members := TEMemberOpf.TEntities.Create;
  try
    // an unknown relation is refused like the other loaders
    try
      PersonOpf.LoadWith(Persons, ['Missing']);
      Fail('an unknown relation must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the not-found error, got: ' + E.Message,
          Pos('not found in entity', E.Message) > 0);
    end;

    try
      PersonOpf.LoadWith(Persons, []);
      Fail('an empty relation name list must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the at-least-one error, got: ' + E.Message,
          Pos('At least one relation name', E.Message) > 0);
    end;

    try
      PersonOpf.LoadWith(Persons, ['Orders', 'Orders']);
      Fail('a repeated relation name must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the listed-twice error, got: ' + E.Message,
          Pos('listed twice', E.Message) > 0);
    end;

    try
      PersonOpf.LoadWith(nil, ['Orders']);
      Fail('a nil entity list must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the not-nil error, got: ' + E.Message,
          Pos('must not be nil', E.Message) > 0);
    end;

    // no single-join shape: the message points to the batch loader
    try
      MemberOpf.LoadWith(Members, ['Tags']);
      Fail('a BelongsToMany relation must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the eager-join refusal, got: ' + E.Message,
          Pos('LoadRelationForList', E.Message) > 0);
    end;

    // a plain target cannot be constructed or identified metadata-driven
    try
      PersonOpf.LoadWith(Persons, ['Plain']);
      Fail('a plain target must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the plain-target refusal, got: ' + E.Message,
          Pos('needs TdRelationalEntity targets', E.Message) > 0);
    end;
  finally
    Persons.Free;
    Members.Free;
    PersonOpf.Free;
    MemberOpf.Free;
  end;
end;

{ TTestEagerSelectBuilder }

function TTestEagerSelectBuilder.OrdersLeg: TdEagerJoinLeg;
begin
  Result.PropertyName := 'Orders';
  Result.TableName := 'orders';
  Result.KeyColumn := 'personid';
  Result.ParentKeyColumn := 'id';
  Result.Columns := 'id,personid,amount';
end;

function TTestEagerSelectBuilder.InvoicesLeg: TdEagerJoinLeg;
begin
  Result.PropertyName := 'Invoices';
  Result.TableName := 'invoices';
  Result.KeyColumn := 'personid';
  Result.ParentKeyColumn := 'id';
  Result.Columns := 'id,personid';
end;

procedure TTestEagerSelectBuilder.TestAliases;
begin
  AssertEquals('d_Orders', TdRelationSelectBuilder.EagerAlias('Orders', 0));
  AssertEquals('d_Orders_id',
    TdRelationSelectBuilder.EagerColumnAlias('Orders', 'id', 0, 0));
end;

procedure TTestEagerSelectBuilder.TestAliasLengthLimit;
var
  Relation, Column: string;
  SavedMaxLength: Integer;
begin
  // codex review round 8: PostgreSQL truncates an identifier past its
  // 63-byte limit. d_ + the relation name is the longest natural table
  // alias, one byte more takes the index form
  Relation := StringOfChar('R', dEagerAliasMaxLength - 2);
  AssertEquals('d_' + Relation, TdRelationSelectBuilder.EagerAlias(Relation, 0));
  AssertEquals('the index form names the leg', 'd_3',
    TdRelationSelectBuilder.EagerAlias(Relation + 'R', 3));

  // d_ + relation + _ + column is the longest natural column alias
  Column := StringOfChar('c', dEagerAliasMaxLength - 2 - Length('Orders') - 1);
  AssertEquals('d_Orders_' + Column,
    TdRelationSelectBuilder.EagerColumnAlias('Orders', Column, 0, 7));
  AssertEquals('the index form names the leg and the column', 'd_3_7',
    TdRelationSelectBuilder.EagerColumnAlias('Orders', Column + 'c', 3, 7));

  // under a relation past the limit the table takes its index form, and a
  // column alias hangs on to it as long as it fits
  Column := StringOfChar('c', dEagerAliasMaxLength - 3);
  AssertEquals('d_3_id',
    TdRelationSelectBuilder.EagerColumnAlias(Relation + 'R', 'id', 3, 0));
  AssertEquals('d_3_2',
    TdRelationSelectBuilder.EagerColumnAlias(Relation + 'R', Column, 3, 2));

  // the limit is the server's: a shorter one moves short names over too
  SavedMaxLength := dEagerAliasMaxLength;
  try
    dEagerAliasMaxLength := 12;
    AssertEquals('d_Orders_id',
      TdRelationSelectBuilder.EagerColumnAlias('Orders', 'id', 0, 0));
    AssertEquals('d_0_1',
      TdRelationSelectBuilder.EagerColumnAlias('Orders', 'personid', 0, 1));
    AssertEquals('d_1', TdRelationSelectBuilder.EagerAlias('Orders_Archive', 1));
  finally
    dEagerAliasMaxLength := SavedMaxLength;
  end;
end;

procedure TTestEagerSelectBuilder.TestLongNamesTakeIndexAliases;
var
  Orders, Notes, Wide: TdEagerJoinLeg;
  LongRelation, LongColumn: string;
begin
  // three legs: a natural one, a long column under a short relation name,
  // and a relation name too long for its table alias. Every alias stays
  // inside the limit and none repeats
  LongRelation := StringOfChar('R', dEagerAliasMaxLength - 1);
  LongColumn := StringOfChar('c', dEagerAliasMaxLength - 3);
  Orders := OrdersLeg;
  Notes := OrdersLeg;
  Notes.PropertyName := 'Notes';
  Notes.TableName := 'notes';
  Notes.Columns := 'id,personid,' + LongColumn;
  Wide := Notes;
  Wide.PropertyName := LongRelation;

  AssertEquals(
    'SELECT persons.id,'
    + ' d_Orders.id AS d_Orders_id, d_Orders.personid AS d_Orders_personid,'
    + ' d_Orders.amount AS d_Orders_amount,'
    + ' d_Notes.id AS d_Notes_id, d_Notes.personid AS d_Notes_personid,'
    + ' d_Notes.' + LongColumn + ' AS d_1_2,'
    + ' d_2.id AS d_2_id, d_2.personid AS d_2_personid,'
    + ' d_2.' + LongColumn + ' AS d_2_2'
    + ' FROM persons'
    + ' LEFT JOIN orders d_Orders ON d_Orders.personid = persons.id'
    + ' LEFT JOIN notes d_Notes ON d_Notes.personid = persons.id'
    + ' LEFT JOIN notes d_2 ON d_2.personid = persons.id',
    TdRelationSelectBuilder.BuildEagerSelect('persons', 'id', [Orders, Notes, Wide]));
end;

procedure TTestEagerSelectBuilder.TestSingleLegGolden;
begin
  AssertEquals(
    'SELECT persons.id, persons.name, d_Orders.id AS d_Orders_id,'
    + ' d_Orders.personid AS d_Orders_personid, d_Orders.amount AS d_Orders_amount'
    + ' FROM persons'
    + ' LEFT JOIN orders d_Orders ON d_Orders.personid = persons.id',
    TdRelationSelectBuilder.BuildEagerSelect('persons', 'id, name', [OrdersLeg]));
end;

procedure TTestEagerSelectBuilder.TestTwoLegsGolden;
begin
  AssertEquals(
    'SELECT persons.id, persons.name, d_Orders.id AS d_Orders_id,'
    + ' d_Orders.personid AS d_Orders_personid, d_Orders.amount AS d_Orders_amount,'
    + ' d_Invoices.id AS d_Invoices_id, d_Invoices.personid AS d_Invoices_personid'
    + ' FROM persons'
    + ' LEFT JOIN orders d_Orders ON d_Orders.personid = persons.id'
    + ' LEFT JOIN invoices d_Invoices ON d_Invoices.personid = persons.id',
    TdRelationSelectBuilder.BuildEagerSelect('persons', 'id, name',
      [OrdersLeg, InvoicesLeg]));
end;

procedure TTestEagerSelectBuilder.TestValidation;
var
  Leg: TdEagerJoinLeg;
begin
  Leg := OrdersLeg;

  try
    TdRelationSelectBuilder.BuildEagerSelect('', 'id', [Leg]);
    Fail('an empty table name must be refused');
  except
    on E: EdSqlBuilder do
      AssertEquals('Table name must not be empty.', E.Message);
  end;

  try
    TdRelationSelectBuilder.BuildEagerSelect('persons', '', [Leg]);
    Fail('empty parent columns must be refused');
  except
    on E: EdSqlBuilder do
      AssertEquals('Parent column list must not be empty.', E.Message);
  end;

  try
    TdRelationSelectBuilder.BuildEagerSelect('persons', 'id', []);
    Fail('an empty join list must be refused');
  except
    on E: EdSqlBuilder do
      AssertEquals('Eager join list must not be empty.', E.Message);
  end;

  Leg.Columns := '';
  try
    TdRelationSelectBuilder.BuildEagerSelect('persons', 'id', [Leg]);
    Fail('an empty join column list must be refused');
  except
    on E: EdSqlBuilder do
      AssertEquals('Join column list must not be empty.', E.Message);
  end;

  Leg.Columns := 'id,,amount';
  try
    TdRelationSelectBuilder.BuildEagerSelect('persons', 'id', [Leg]);
    Fail('an empty name inside the join column list must be refused');
  except
    on E: EdSqlBuilder do
      AssertEquals('Join column list must not hold empty names.', E.Message);
  end;

  Leg := OrdersLeg;
  try
    TdRelationSelectBuilder.BuildEagerSelect('persons', 'id', [Leg, Leg]);
    Fail('a repeated relation name must be refused');
  except
    on E: EdSqlBuilder do
      AssertEquals('Duplicate eager join relation "Orders".', E.Message);
  end;

  Leg := OrdersLeg;
  try
    TdRelationSelectBuilder.BuildEagerSelect('persons', 'id,,name', [Leg]);
    Fail('an empty name inside the parent column list must be refused');
  except
    on E: EdSqlBuilder do
      AssertEquals('Parent column list must not hold empty names.', E.Message);
  end;

  try
    TdRelationSelectBuilder.EagerAlias('', 0);
    Fail('an empty relation name must be refused');
  except
    on E: EdSqlBuilder do
      AssertEquals('Relation name must not be empty.', E.Message);
  end;

  try
    TdRelationSelectBuilder.EagerColumnAlias('Orders', '', 0, 0);
    Fail('an empty column name must be refused');
  except
    on E: EdSqlBuilder do
      AssertEquals('Column name must not be empty.', E.Message);
  end;
end;

procedure TTestEagerSelectBuilder.TestDuplicateColumnAliasRefused;
var
  Orders, Archive: TdEagerJoinLeg;
begin
  // relation Orders with a column Archive_total and relation Orders_Archive
  // with a column total both spell d_Orders_Archive_total: a driver would
  // rename the second field and the first would answer for both relations
  Orders := OrdersLeg;
  Orders.Columns := 'id,Archive_total';
  Archive := OrdersLeg;
  Archive.PropertyName := 'Orders_Archive';
  Archive.TableName := 'orders_archive';
  Archive.Columns := 'id,total';

  try
    TdRelationSelectBuilder.BuildEagerSelect('persons', 'id', [Orders, Archive]);
    Fail('a column alias used twice must be refused');
  except
    on E: EdSqlBuilder do
      AssertEquals('Duplicate eager column alias "d_Orders_Archive_total".', E.Message);
  end;
end;

initialization
  RegisterTest(TTestEagerLoad);
  RegisterTest(TTestEagerSelectBuilder);

end.
