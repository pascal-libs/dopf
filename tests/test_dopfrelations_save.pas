unit test_dopfrelations_save;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpf, dOpfRelations, dNullable, dSQLdbBroker,
  sqlite3conn, sqldb, Classes, Contnrs
  ;

type
  { TSavePerson }
  TSavePerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
    FCompanyId: Int64;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property CompanyId: Int64 read FCompanyId write FCompanyId;
  end;

  { TSaveOrder }
  TSaveOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
    FAmount: Double;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: Int64 read FPersonId write FPersonId;
    property Amount: Double read FAmount write FAmount;
  end;

  { TSaveCompany - the BelongsTo target: a cascade of the person leaves
    the company the person references alive }
  TSaveCompany = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TSaveLine - the grandchild: a cascade of the person deletes the
    orders' lines before the orders themselves }
  TSaveLine = class(TdRelationalEntity)
  private
    FId: Int64;
    FOrderId: Int64;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property OrderId: Int64 read FOrderId write FOrderId;
  end;

  { TSaveCoupon - the BelongsToMany target of an order: a cascade of the
    person clears the orders' link rows, the coupons live on }
  TSaveCoupon = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TSaveProfile - the HasOne target: the owner's key travels into its
    personid property on the save }
  TSaveProfile = class(TdRelationalEntity)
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

  { TSaveTag - the BelongsToMany target }
  TSaveTag = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TKeylessTag - publishes no key: its target rows insert fine, but a
    link row cannot be built and the sync refuses them }
  TKeylessTag = class(TdRelationalEntity)
  private
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Name: string read FName write FName;
  end;

  { TPlainThing - a plain (non-relational) child: the save refuses it, a
    related entity is written over its metadata keys }
  TPlainThing = class(TPersistent)
  private
    FTitle: string;
  published
    property Title: string read FTitle write FTitle;
  end;

  { TSaveBareOrder - the HasMany target WITHOUT the foreign-key property:
    the bare person's declaration names personid, the class publishes no
    such property - the shape whose save used to write the child row
    without its owner key }
  TSaveBareOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FAmount: Double;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Amount: Double read FAmount write FAmount;
  end;

  { TSaveBarePerson - the owner of the missing-key tests: its HasMany
    declares the personid foreign key over the bare order, and its
    BelongsTo names the companyid reference property the class itself
    publishes neither }
  TSaveBarePerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TSaveNullableOrder - the HasMany target whose foreign key is a
    nullable wrapper: the owner's key travels into the wrapper's
    published Value, whose setter marks HasValue }
  TSaveNullableOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: TdNullableInt;
    FAmount: Double;
    function GetPersonId: TdNullableInt;
    procedure SetPersonId(AValue: TdNullableInt);
  public
    destructor Destroy; override;
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: TdNullableInt read GetPersonId write SetPersonId;
    property Amount: Double read FAmount write FAmount;
  end;

  { TSaveNullWrapOrder - the nullable foreign key whose instance holds no
    wrapper object: the plain-field getter never creates, and the entity
    owns its wrappers - the shape the write cannot deliver a key into }
  TSaveNullWrapOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: TdNullableInt; // stays nil: no lazy getter
    FAmount: Double;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: TdNullableInt read FPersonId write FPersonId;
    property Amount: Double read FAmount write FAmount;
  end;

  { TSaveFloatOrder - the foreign key wrapped over a kind no key reads
    or writes: the pre-graph walk refuses the declaration }
  TSaveFloatOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: TdNullableFloat; // stays nil: the type refusal fires first
    FAmount: Double;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: TdNullableFloat read FPersonId write FPersonId;
    property Amount: Double read FAmount write FAmount;
  end;

  { TSaveShortOrder - the foreign key of a string kind the read sees and
    the write builder maps no column for: the key would travel into the
    object and never into its row }
  TSaveShortOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: ShortString;
    FAmount: Double;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PersonId: ShortString read FPersonId write FPersonId;
    property Amount: Double read FAmount write FAmount;
  end;

  { TSaveNullablePerson - the owner of the nullable-key tests: every
    relation shares the orders table, each test sets one value }
  TSaveNullablePerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TSaveBareProfile - the HasOne target WITHOUT the foreign-key
    property: the declaration names personid, the class publishes no
    such property }
  TSaveBareProfile = class(TdRelationalEntity)
  private
    FId: Int64;
    FBio: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Bio: string read FBio write FBio;
  end;

  { TSaveRichProfile - the descendant that DOES publish the foreign key:
    the declaration's class knows nothing of it, the actual class of the
    saved value carries it }
  TSaveRichProfile = class(TSaveBareProfile)
  private
    FPersonId: Int64;
  published
    property PersonId: Int64 read FPersonId write FPersonId;
  end;

  { TSaveDeepPerson - the owner of the actual-class tests: its HasOne
    declares the bare profile, the value the test saves is the
    descendant }
  TSaveDeepPerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TSaveReadOnlyOrder - the HasMany target whose foreign key publishes
    no setter: the propagation would raise EPropertyError on it mid-save
    (the owner row already out) - the pre-graph walk refuses instead,
    unless the property already holds a key }
  TSaveReadOnlyOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
    FAmount: Double;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
    // the one way in: the class keeps its setter private, the published
    // property is read-only to the RTTI
    procedure AssignPersonId(AValue: Int64);
  published
    property Id: Int64 read FId write FId;
    property PersonId: Int64 read FPersonId;
    property Amount: Double read FAmount write FAmount;
  end;

  { TSaveWriteOnlyPerson - the owner whose local key publishes no getter
    (write-only): the propagation reads the owner's key through it and
    GetKeyPropValue would raise EPropertyError mid-save - the walk
    refuses the unreadable source }
  TSaveWriteOnlyPerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
    // the one way out: the published key property is write-only
    function ReadId: Int64;
  published
    property Id: Int64 write FId;
    property Name: string read FName write FName;
  end;

  { TSaveRoPerson - the owner of the read-only foreign-key tests: its
    HasMany targets the read-only order }
  TSaveRoPerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TSaveWriteOnlyOrder - the HasMany target whose foreign key publishes
    a setter but no getter (write-only): the propagation reads a property
    before it writes it - the unset check - so the read would raise
    EPropertyError mid-save even though the write would have worked }
  TSaveWriteOnlyOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
    FAmount: Double;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
    // the one way out: the class reads its own write-only property
    function ReadPersonId: Int64;
  published
    property Id: Int64 read FId write FId;
    property PersonId: Int64 write FPersonId;
    property Amount: Double read FAmount write FAmount;
  end;

  { TSaveWoPerson - the owner of the write-only foreign-key test }
  TSaveWoPerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  TSavePersonOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TSavePerson>;
  TSavePersonEntityOpf = specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TSavePerson>;
  TSaveOrderOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TSaveOrder>;
  TBarePersonOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TSaveBarePerson>;
  TNullablePersonOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TSaveNullablePerson>;
  TDeepPersonOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TSaveDeepPerson>;
  TRoPersonOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TSaveRoPerson>;
  TWriteOnlyPersonOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TSaveWriteOnlyPerson>;
  TWoPersonOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TSaveWoPerson>;

  { TTestSaveWithRelations - SaveWithRelations writes the whole graph the
    loaded relation values describe: the children by their own key
    decision, the BelongsToMany link table synced to the loaded list
    (Django .set()), on a real SQLite database }
  TTestSaveWithRelations = class(TTestCase)
  private
    FCon: TdSQLdbConnector;
    FOpf: TSavePersonOpf;
    procedure AssertSinglePerson(const AName: string);
    procedure AddOrdersRelation(APerson: TSavePerson);
    procedure AddTagsRelation(APerson: TSavePerson;
      const ATagIds: array of Int64);
    // Runs ASql with no result set
    procedure Exec(const ASql: string);
    // The first column of ASql's first row as an integer
    function Scalar(const ASql: string): Int64;
    // How many link rows person_tags holds for the owner AId
    function LinkCount(const AOwnerId: Int64): Int64;
  public
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestSaveNewEntityInserts;
    procedure TestSaveExistingEntityUpdates;
    procedure TestEntityOpfWrapperInsertsNewEntity;
    procedure TestSavesHasManyChildrenWithOwnerKey;
    procedure TestSavesHasOneChildWithOwnerKey;
    procedure TestBelongsToChildKeyReachesOwner;
    procedure TestBelongsToManyAddsMissingAndRemovesSurplus;
    procedure TestBelongsToManyNilValueLeavesLinks;
    procedure TestBelongsToManyEmptyListClearsLinks;
    procedure TestBelongsToManySyncIsIdempotent;
    procedure TestBelongsToManyKeylessTargetRefuses;
    procedure TestPlainTargetChildRefuses;
    procedure TestMissingChildKeyPropertyRefuses;
    procedure TestMissingOwnerReferenceRefuses;
    procedure TestNilRelationValueSkipsKeyCheck;
    procedure TestNullableForeignKeyCarriesOwnerKey;
    procedure TestNilWrapperForeignKeyRefuses;
    procedure TestWrappedFloatKeyRefuses;
    procedure TestShortStringKeyRefuses;
    procedure TestMissingOwnerLocalKeyRefuses;
    procedure TestMissingTargetKeySourceRefuses;
    procedure TestDescendantChildKeepsPropagation;
    procedure TestForeignElementRefuses;
    procedure TestReadOnlyForeignKeyRefuses;
    procedure TestReadOnlyForeignKeyHoldingKeySaves;
    procedure TestWriteOnlyLocalKeyRefuses;
    procedure TestWriteOnlyForeignKeyRefuses;
    procedure TestCascadeDeletesChildrenRecursively;
    procedure TestCascadeSparesReferencedRows;
    procedure TestCascadeRefusesOwnerWithoutKey;
    procedure TestEntityOpfCascadeForwards;
  end;

implementation

uses
  SysUtils
  ;

{ TSavePerson }

procedure TSavePerson.ConfigureRelations(ARelations: TdRelationList);
begin
  HasMany('Orders', TSaveOrder, 'orders', 'personid', 'id');
  HasOne('Profile', TSaveProfile, 'profiles', 'personid', 'id');
  BelongsToMany('Tags', TSaveTag, 'tags', 'person_tags', 'tag_id', 'person_id', 'id');
  // the company the person works for: a cascade of the person leaves it
  // alive (a BelongsTo target is referenced, not owned)
  BelongsTo('Company', TSaveCompany, 'company', 'id', 'companyid');
  // the BelongsTo whose saved target would be read by 'idx': the company
  // class publishes no such property, the key would come back empty and
  // the propagation would skip - the walk refuses the unreadable source
  BelongsTo('Company2', TSaveCompany, 'company', 'idx', 'companyid');
end;

{ TSaveOrder }

procedure TSaveOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  BelongsTo('Person', TSavePerson, 'person', 'id', 'personid');
  // the cascade of the order deletes its lines; the coupons are linked
  // over a mapping table: the links go, the coupons stay
  HasMany('Lines', TSaveLine, 'order_lines', 'orderid', 'id');
  BelongsToMany('Coupons', TSaveCoupon, 'coupons', 'order_coupons', 'couponid', 'orderid', 'id');
end;

{ TSaveCompany }

procedure TSaveCompany.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the person names this relation from its side
end;

{ TSaveLine }

procedure TSaveLine.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the order names this relation from its side
end;

{ TSaveCoupon }

procedure TSaveCoupon.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the order names this relation from its side
end;

{ TSaveProfile }

procedure TSaveProfile.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the person names this relation from its side
end;

{ TSaveTag }

procedure TSaveTag.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the person names this relation from its side
end;

{ TKeylessTag }

procedure TKeylessTag.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare
end;

{ TSaveBareOrder }

procedure TSaveBareOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the bare person names this relation from its side
end;

{ TSaveBarePerson }

procedure TSaveBarePerson.ConfigureRelations(ARelations: TdRelationList);
begin
  // the HasMany whose target publishes no personid property: the save
  // refuses instead of writing an order row without its owner key
  HasMany('Orders', TSaveBareOrder, 'orders', 'personid', 'id');
  // the BelongsTo whose reference property the owner class itself
  // publishes neither: the save refuses instead of writing a company
  // row whose key has nowhere to go
  BelongsTo('Company', TSaveCompany, 'company', 'id', 'companyid');
  // the HasMany whose local key names 'idx': the owner class publishes
  // no such property, the read would come back empty and the children
  // would go out without their owner key - the walk refuses the
  // unreadable source
  HasMany('ExtraOrders', TSaveBareOrder, 'orders', 'personid', 'idx');
end;

{ TSaveNullableOrder }

procedure TSaveNullableOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the nullable person names this relation from
  // its side
end;

function TSaveNullableOrder.GetPersonId: TdNullableInt;
begin
  // the lazy getter of the ownership contract: the entity creates its
  // wrapper on first access
  if FPersonId = nil then
    FPersonId := TdNullableInt.Create;
  Result := FPersonId;
end;

procedure TSaveNullableOrder.SetPersonId(AValue: TdNullableInt);
begin
  if FPersonId = AValue then
    Exit; // assigning the current wrapper back must not free it
  FPersonId.Free;
  FPersonId := AValue;
end;

destructor TSaveNullableOrder.Destroy;
begin
  FPersonId.Free; // the entity owns its wrapper
  inherited Destroy;
end;

{ TSaveNullWrapOrder }

procedure TSaveNullWrapOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the nullable person names this relation from
  // its side
end;

{ TSaveFloatOrder }

procedure TSaveFloatOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the nullable person names this relation from
  // its side
end;

{ TSaveShortOrder }

procedure TSaveShortOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the nullable person names this relation from
  // its side
end;

{ TSaveNullablePerson }

procedure TSaveNullablePerson.ConfigureRelations(ARelations: TdRelationList);
begin
  // four shapes of the same HasMany over one table: the nullable
  // foreign key that receives the key, the one whose instance holds no
  // wrapper, the one wrapped over an unmappable kind and the one of a
  // string kind no column carries - each test sets one value
  HasMany('Orders', TSaveNullableOrder, 'orders', 'personid', 'id');
  HasMany('NullOrders', TSaveNullWrapOrder, 'orders', 'personid', 'id');
  HasMany('FloatOrders', TSaveFloatOrder, 'orders', 'personid', 'id');
  HasMany('ShortOrders', TSaveShortOrder, 'orders', 'personid', 'id');
end;

{ TSaveBareProfile }

procedure TSaveBareProfile.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the deep person names this relation from its
  // side
end;

{ TSaveRichProfile - publishes PersonId over the bare profile }

{ TSaveDeepPerson }

procedure TSaveDeepPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  // the HasOne declared over the bare profile: the declared class
  // publishes no personid, the descendant the test saves does - the
  // declared-class check used to refuse exactly this save
  HasOne('Profile', TSaveBareProfile, 'profiles', 'personid', 'id');
end;

{ TSaveReadOnlyOrder }

procedure TSaveReadOnlyOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the read-only person names this relation from
  // its side
end;

procedure TSaveReadOnlyOrder.AssignPersonId(AValue: Int64);
begin
  // the class's own way around its read-only property
  FPersonId := AValue;
end;

{ TSaveWriteOnlyPerson }

procedure TSaveWriteOnlyPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  HasMany('Orders', TSaveOrder, 'orders', 'personid', 'id');
end;

function TSaveWriteOnlyPerson.ReadId: Int64;
begin
  // the class's own way around its write-only key
  Result := FId;
end;

{ TSaveRoPerson }

procedure TSaveRoPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  HasMany('Orders', TSaveReadOnlyOrder, 'orders', 'personid', 'id');
end;

{ TSaveWriteOnlyOrder }

procedure TSaveWriteOnlyOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the write-only person names this relation from
  // its side
end;

function TSaveWriteOnlyOrder.ReadPersonId: Int64;
begin
  Result := FPersonId;
end;

{ TSaveWoPerson }

procedure TSaveWoPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  HasMany('Orders', TSaveWriteOnlyOrder, 'orders', 'personid', 'id');
end;

{ TTestSaveWithRelations }

procedure TTestSaveWithRelations.SetUp;
var
  Q: TdSQLdbQuery;
begin
  FCon := TdSQLdbConnector.Create(nil);
  FCon.Driver := 'sqlite3';
  FCon.Database := ':memory:';
  // opt out of the strict transaction default: these tests cover the
  // relation save paths, not transactions
  FCon.StrictTransactions := False;
  FCon.Connect;
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table person (id integer primary key autoincrement, ' +
      'name varchar(100), companyid integer)';
    Q.Execute;
    // the column names are the published property names, lowercased: the
    // child writes go over class-driven statements that name the columns
    // after the properties, exactly like the typed path does
    Q.SQL.Text :=
      'create table orders (id integer primary key autoincrement, ' +
      'personid integer not null, amount decimal(10,2))';
    Q.Execute;
    Q.SQL.Text :=
      'create table profiles (id integer primary key autoincrement, ' +
      'personid integer, bio varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table tags (id integer primary key autoincrement, name varchar(100))';
    Q.Execute;
    // the link table's columns are the declaration's own (person_id,
    // tag_id) - no property coupling on the link table
    Q.SQL.Text :=
      'create table person_tags (person_id integer not null, ' +
      'tag_id integer not null, primary key (person_id, tag_id))';
    Q.Execute;
    // the cascade fixture: the company a person references, the orders'
    // lines (the grandchildren a cascade deletes first) and the orders'
    // coupons over their link table
    Q.SQL.Text :=
      'create table company (id integer primary key autoincrement, name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table order_lines (id integer primary key autoincrement, orderid integer)';
    Q.Execute;
    Q.SQL.Text :=
      'create table coupons (id integer primary key autoincrement, name varchar(100))';
    Q.Execute;
    Q.SQL.Text :=
      'create table order_coupons (orderid integer not null, ' +
      'couponid integer not null, primary key (orderid, couponid))';
    Q.Execute;
  finally
    Q.Free;
  end;
  // SQLdb auto-starts the transaction on Execute; close it so that every
  // test starts with no active transaction.
  if FCon.InTransaction then
    FCon.Commit;
  FOpf := TSavePersonOpf.Create(FCon, 'person');
end;

procedure TTestSaveWithRelations.TearDown;
begin
  FOpf.Free;
  FCon.Disconnect;
  FCon.Free;
end;

procedure TTestSaveWithRelations.AddOrdersRelation(APerson: TSavePerson);
var
  Orders: TObjectList;
  Order: TSaveOrder;
begin
  // The entity takes ownership of the relation value (OwnsObjects)
  Orders := TObjectList.Create(True);
  Order := TSaveOrder.Create;
  Order.PersonId := 0;
  Order.Amount := 42.5;
  Orders.Add(Order);
  APerson.SetRelationValue('Orders', Orders);
end;

procedure TTestSaveWithRelations.AssertSinglePerson(const AName: string);
var
  List: TSavePersonOpf.TEntities;
begin
  List := TSavePersonOpf.TEntities.Create;
  try
    FOpf.List(List);
    AssertEquals('One person row expected', 1, List.Count);
    AssertEquals('Stored name', AName, List[0].Name);
    AssertTrue('Database assigned the primary key', List[0].Id > 0);
  finally
    List.Free;
  end;
end;

procedure TTestSaveWithRelations.Exec(const ASql: string);
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := ASql;
    Q.Execute;
  finally
    Q.Free;
  end;
end;

function TTestSaveWithRelations.Scalar(const ASql: string): Int64;
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := ASql;
    Q.Open;
    Result := Q.Fields[0].AsLargeInt;
  finally
    Q.Free;
  end;
end;

function TTestSaveWithRelations.LinkCount(const AOwnerId: Int64): Int64;
begin
  Result := Scalar('select count(*) from person_tags where person_id = ' +
    IntToStr(AOwnerId));
end;

procedure TTestSaveWithRelations.AddTagsRelation(APerson: TSavePerson;
  const ATagIds: array of Int64);
var
  Tags: TObjectList;
  Tag: TSaveTag;
  I: Integer;
begin
  // the entity takes ownership of the relation value, the tags carry
  // their seeded ids directly
  Tags := TObjectList.Create(True);
  for I := 0 to High(ATagIds) do
  begin
    Tag := TSaveTag.Create;
    Tag.Id := ATagIds[I];
    Tag.Name := 'tag' + IntToStr(ATagIds[I]);
    Tags.Add(Tag);
  end;
  APerson.SetRelationValue('Tags', Tags);
end;

procedure TTestSaveWithRelations.TestSaveNewEntityInserts;
var
  Person: TSavePerson;
begin
  Person := TSavePerson.Create;
  try
    Person.Name := 'New Person';
    AddOrdersRelation(Person);
    FOpf.SaveWithRelations(Person);
    // The insert omitted the key: the database generated one and the
    // entity received it (the key children will reference, stage 7+)
    AssertTrue('Generated key assigned after SaveWithRelations',
      Person.Id > 0);
  finally
    Person.Free;
  end;
  // A new entity (unset key) must be readable back from the database
  AssertSinglePerson('New Person');
end;

procedure TTestSaveWithRelations.TestSavesHasManyChildrenWithOwnerKey;
var
  Person: TSavePerson;
  Orders: TObjectList;
  Order: TSaveOrder;
begin
  Person := TSavePerson.Create;
  try
    Person.Name := 'With Children';
    AddOrdersRelation(Person);
    Orders := TObjectList(Person.GetRelationValue('Orders'));
    Order := TSaveOrder.Create;
    Order.PersonId := 0;
    Order.Amount := 11.0;
    Orders.Add(Order);
    FOpf.SaveWithRelations(Person);
    AssertTrue('The owner row carries its generated key', Person.Id > 0);
    // both children inserted, each carrying the owner key the owner row
    // got on its own insert
    AssertEquals('Two order rows', 2, Scalar('select count(*) from orders'));
    AssertEquals('First child carries the owner key', Person.Id,
      Scalar('select personid from orders where amount > 40'));
    AssertEquals('Second child carries the owner key', Person.Id,
      Scalar('select personid from orders where amount < 40'));
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestSavesHasOneChildWithOwnerKey;
var
  Person: TSavePerson;
  Profile: TSaveProfile;
begin
  Person := TSavePerson.Create;
  try
    Person.Name := 'With Profile';
    Profile := TSaveProfile.Create;
    Profile.Bio := 'the bio';
    Person.SetRelationValue('Profile', Profile);
    FOpf.SaveWithRelations(Person);
    AssertTrue('The owner row carries its generated key', Person.Id > 0);
    AssertEquals('One profile row', 1, Scalar('select count(*) from profiles'));
    AssertEquals('The profile carries the owner key', Person.Id,
      Scalar('select personid from profiles where bio = ''the bio'''));
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestBelongsToChildKeyReachesOwner;
var
  OrderOpf: TSaveOrderOpf;
  Order: TSaveOrder;
  Person: TSavePerson;
  PersonId: Int64;
begin
  OrderOpf := TSaveOrderOpf.Create(FCon, 'orders');
  try
    Order := TSaveOrder.Create;
    Order.Amount := 5.0;
    Person := TSavePerson.Create;
    Person.Name := 'Parent';
    // the BelongsTo value rides the relation storage, not a published
    // property: SetRelationValue is how the loaders put it there too
    Order.SetRelationValue('Person', Person);
    OrderOpf.SaveWithRelations(Order);
    // the child person row went in first, its generated key reached the
    // owner's reference property, and the owner row carried it
    AssertEquals('One person row', 1, Scalar('select count(*) from person'));
    PersonId := Scalar('select id from person');
    AssertTrue('The person row got a key', PersonId > 0);
    AssertEquals('The order row references the person key', PersonId,
      Scalar('select personid from orders'));
  finally
    OrderOpf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestBelongsToManyAddsMissingAndRemovesSurplus;
var
  Person: TSavePerson;
begin
  Exec('insert into tags (name) values (''a''), (''b''), (''c'')');
  Person := TSavePerson.Create;
  try
    Person.Name := 'Tagged';
    AddTagsRelation(Person, [1]);
    FOpf.SaveWithRelations(Person);
    AssertTrue('The owner row carries its generated key', Person.Id > 0);
    AssertEquals('One link row after the first save', 1, LinkCount(Person.Id));
    // the list grows: the missing pair is added, the pair already in the
    // database is never touched
    AddTagsRelation(Person, [1, 2]);
    FOpf.SaveWithRelations(Person);
    AssertEquals('Two link rows after the growth', 2, LinkCount(Person.Id));
    // the list shrinks to a different member: the surplus pair goes, the
    // kept pair stays, and the TARGET rows all stay
    AddTagsRelation(Person, [2]);
    FOpf.SaveWithRelations(Person);
    AssertEquals('One link row after the shrink', 1, LinkCount(Person.Id));
    AssertEquals('The kept pair is the surviving member', 1,
      Scalar('select count(*) from person_tags where person_id = ' +
        IntToStr(Person.Id) + ' and tag_id = 2'));
    AssertEquals('The target rows are never deleted', 3,
      Scalar('select count(*) from tags'));
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestBelongsToManyNilValueLeavesLinks;
var
  Person: TSavePerson;
begin
  Exec('insert into tags (name) values (''a'')');
  Exec('insert into person (name) values (''Untouched'')');
  Exec('insert into person_tags (person_id, tag_id) values (1, 1)');
  Person := TSavePerson.Create;
  try
    Person.Id := 1;
    Person.Name := 'Untouched';
    // no Tags value at all: never loaded, never assigned - no intent
    FOpf.SaveWithRelations(Person);
    AssertEquals('The unassigned relation synced nothing', 1, LinkCount(1));
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestBelongsToManyEmptyListClearsLinks;
var
  Person: TSavePerson;
begin
  Exec('insert into tags (name) values (''a'')');
  Exec('insert into person (name) values (''Cleared'')');
  Exec('insert into person_tags (person_id, tag_id) values (1, 1)');
  Person := TSavePerson.Create;
  try
    Person.Id := 1;
    Person.Name := 'Cleared';
    // an assigned EMPTY list is an explicit "no links": every pair of
    // the owner goes, the target rows stay
    Person.SetRelationValue('Tags', TObjectList.Create(True));
    FOpf.SaveWithRelations(Person);
    AssertEquals('The explicit empty list removed the pair', 0, LinkCount(1));
    AssertEquals('The target row stays', 1, Scalar('select count(*) from tags'));
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestBelongsToManySyncIsIdempotent;
var
  Person: TSavePerson;
begin
  Exec('insert into tags (name) values (''a''), (''b'')');
  Person := TSavePerson.Create;
  try
    Person.Name := 'Idempotent';
    AddTagsRelation(Person, [1, 2]);
    FOpf.SaveWithRelations(Person);
    AssertEquals('Two link rows after the first save', 2, LinkCount(Person.Id));
    // the same graph saved again: the diff finds nothing to write, the
    // link table holds exactly its two pairs (the composite primary key
    // would refuse a duplicate insert)
    FOpf.SaveWithRelations(Person);
    AssertEquals('Still two rows after the second save', 2,
      LinkCount(Person.Id));
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestBelongsToManyKeylessTargetRefuses;
var
  Person: TSavePerson;
  Tags: TObjectList;
  Tag: TKeylessTag;
begin
  Person := TSavePerson.Create;
  try
    Person.Name := 'Keyless';
    Tags := TObjectList.Create(True);
    Tag := TKeylessTag.Create;
    Tag.Name := 'no id';
    Tags.Add(Tag);
    Person.SetRelationValue('Tags', Tags);
    try
      FOpf.SaveWithRelations(Person);
      Fail('a keyless target must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the key refusal, got: ' + E.Message,
          Pos('carries no key', E.Message) > 0);
    end;
    // the target row itself went in - the save stops at the link sync,
    // where the keyless row cannot be referenced
    AssertEquals('The target row was written before the refusal', 1,
      Scalar('select count(*) from tags'));
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestPlainTargetChildRefuses;
var
  Person: TSavePerson;
  Orders: TObjectList;
  Thing: TPlainThing;
begin
  // the plain child publishes no foreign-key property, so the actual-
  // class key walk refuses it now - by its own class, before anything
  // of the call runs. The save walk's relational refusal used to come
  // first here and fired mid-walk, with the owner row already written;
  // this refusal leaves even the owner out
  Person := TSavePerson.Create;
  try
    Person.Name := 'Plain Child';
    Orders := TObjectList.Create(True);
    Thing := TPlainThing.Create;
    Thing.Title := 'no keys';
    Orders.Add(Thing);
    Person.SetRelationValue('Orders', Orders);
    try
      FOpf.SaveWithRelations(Person);
      Fail('a plain target must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the plain-child refusal, got: ' + E.Message,
          (Pos('TPlainThing', E.Message) > 0) and
          (Pos('personid', E.Message) > 0) and
          (Pos('Orders', E.Message) > 0));
    end;
    AssertEquals('The owner row was never written', 0,
      Scalar('select count(*) from person'));
    AssertEquals('The child row was never written', 0,
      Scalar('select count(*) from orders'));
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestMissingChildKeyPropertyRefuses;
var
  Opf: TBarePersonOpf;
  Person: TSaveBarePerson;
  Orders: TObjectList;
  Order: TSaveBareOrder;
begin
  // the target class publishes no personid property: the save refuses
  // BEFORE its first SQL instead of writing the child row without its
  // owner key (with enforced foreign keys the INSERT would fail, with
  // none the row would be an orphan)
  Opf := TBarePersonOpf.Create(FCon, 'person');
  try
    Person := TSaveBarePerson.Create;
    try
      Person.Name := 'Bare Child';
      Orders := TObjectList.Create(True);
      Order := TSaveBareOrder.Create;
      Order.Amount := 42.5;
      Orders.Add(Order);
      Person.SetRelationValue('Orders', Orders);
      try
        Opf.SaveWithRelations(Person);
        Fail('a target without the foreign-key property must be refused');
      except
        on E: EdOpf do
          AssertTrue('Expected the foreign-key refusal, got: ' + E.Message,
            (Pos('TSaveBareOrder', E.Message) > 0) and
            (Pos('personid', E.Message) > 0) and
            (Pos('Orders', E.Message) > 0));
      end;
      AssertEquals('The owner row was never written', 0,
        Scalar('select count(*) from person'));
      AssertEquals('The child row was never written', 0,
        Scalar('select count(*) from orders'));
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestMissingOwnerReferenceRefuses;
var
  Opf: TBarePersonOpf;
  Person: TSaveBarePerson;
  Company: TSaveCompany;
begin
  // the owner class publishes no companyid reference property: the
  // saved company's key has nowhere to go, the save refuses before its
  // first SQL - the BelongsTo targets save before the owner, so the
  // refusal must beat that insert too
  Opf := TBarePersonOpf.Create(FCon, 'person');
  try
    Person := TSaveBarePerson.Create;
    try
      Person.Name := 'Bare Owner';
      Company := TSaveCompany.Create;
      Company.Name := 'ACME';
      Person.SetRelationValue('Company', Company);
      try
        Opf.SaveWithRelations(Person);
        Fail('an owner without the reference property must be refused');
      except
        on E: EdOpf do
          AssertTrue('Expected the reference refusal, got: ' + E.Message,
            (Pos('TSaveBarePerson', E.Message) > 0) and
            (Pos('companyid', E.Message) > 0) and
            (Pos('Company', E.Message) > 0));
      end;
      AssertEquals('The company row was never written', 0,
        Scalar('select count(*) from company'));
      AssertEquals('The owner row was never written', 0,
        Scalar('select count(*) from person'));
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestNilRelationValueSkipsKeyCheck;
var
  Opf: TBarePersonOpf;
  Person: TSaveBarePerson;
begin
  // the bare person's relations are declared but not set: a nil value
  // carries no intent, the key check refuses only a relation the call
  // actually saves - the save goes through
  Opf := TBarePersonOpf.Create(FCon, 'person');
  try
    Person := TSaveBarePerson.Create;
    try
      Person.Name := 'No Intent';
      Opf.SaveWithRelations(Person);
      AssertEquals('The save went through', 1,
        Scalar('select count(*) from person'));
      AssertEquals('No children without the relation value', 0,
        Scalar('select count(*) from orders'));
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestNullableForeignKeyCarriesOwnerKey;
var
  Opf: TNullablePersonOpf;
  Person: TSaveNullablePerson;
  Orders: TObjectList;
  Order: TSaveNullableOrder;
begin
  // the review's nullable shape: the foreign key is a nullable wrapper,
  // the kind the write used to skip silently (the check passed, the
  // case in WriteReference did not). The propagation writes through the
  // wrapper's published Value, whose setter marks HasValue - the row
  // carries the owner key like a plain integer key would
  Opf := TNullablePersonOpf.Create(FCon, 'person');
  try
    Person := TSaveNullablePerson.Create;
    try
      Person.Name := 'Nullable Child';
      Orders := TObjectList.Create(True);
      Order := TSaveNullableOrder.Create;
      Order.Amount := 7.5;
      Orders.Add(Order);
      Person.SetRelationValue('Orders', Orders);
      Opf.SaveWithRelations(Person);
      AssertTrue('The owner row carries its generated key', Person.Id > 0);
      AssertEquals('One order row', 1, Scalar('select count(*) from orders'));
      AssertEquals('The nullable foreign key carries the owner key',
        Person.Id, Scalar('select personid from orders where amount = 7.5'));
      AssertTrue('The wrapper marks the value', Order.PersonId.HasValue);
      AssertEquals('The wrapper carries the key', Person.Id,
        Order.PersonId.Value);
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestNilWrapperForeignKeyRefuses;
var
  Opf: TNullablePersonOpf;
  Person: TSaveNullablePerson;
  Orders: TObjectList;
  Order: TSaveNullWrapOrder;
begin
  // the nullable wrapper the instance never provides: the write has
  // nothing to write through, and the pre-graph walk refuses the save
  // instead of letting the row go out without its key - the entity owns
  // its wrappers, the lazy getter creates
  Opf := TNullablePersonOpf.Create(FCon, 'person');
  try
    Person := TSaveNullablePerson.Create;
    try
      Person.Name := 'Nil Wrapper';
      Orders := TObjectList.Create(True);
      Order := TSaveNullWrapOrder.Create;
      Order.Amount := 8.5;
      Orders.Add(Order);
      Person.SetRelationValue('NullOrders', Orders);
      try
        Opf.SaveWithRelations(Person);
        Fail('a nil wrapper must be refused');
      except
        on E: EdOpf do
          AssertTrue('Expected the nil-wrapper refusal, got: ' + E.Message,
            (Pos('TSaveNullWrapOrder', E.Message) > 0) and
            (Pos('personid', E.Message) > 0) and
            (Pos('NullOrders', E.Message) > 0) and
            (Pos('wrapper', E.Message) > 0));
      end;
      AssertEquals('The owner row was never written', 0,
        Scalar('select count(*) from person'));
      AssertEquals('The child row was never written', 0,
        Scalar('select count(*) from orders'));
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestWrappedFloatKeyRefuses;
var
  Opf: TNullablePersonOpf;
  Person: TSaveNullablePerson;
  Orders: TObjectList;
  Order: TSaveFloatOrder;
begin
  // the wrapper over a kind no key reads or writes: the check passed
  // the property's presence and the write used to skip it silently -
  // the walk refuses the declaration, naming the type
  Opf := TNullablePersonOpf.Create(FCon, 'person');
  try
    Person := TSaveNullablePerson.Create;
    try
      Person.Name := 'Float Key';
      Orders := TObjectList.Create(True);
      Order := TSaveFloatOrder.Create;
      Order.Amount := 9.5;
      Orders.Add(Order);
      Person.SetRelationValue('FloatOrders', Orders);
      try
        Opf.SaveWithRelations(Person);
        Fail('an unmappable wrapper kind must be refused');
      except
        on E: EdOpf do
          AssertTrue('Expected the float-wrapper refusal, got: ' + E.Message,
            (Pos('TSaveFloatOrder', E.Message) > 0) and
            (Pos('TdNullableFloat', E.Message) > 0) and
            (Pos('FloatOrders', E.Message) > 0));
      end;
      AssertEquals('The owner row was never written', 0,
        Scalar('select count(*) from person'));
      AssertEquals('The child row was never written', 0,
        Scalar('select count(*) from orders'));
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestShortStringKeyRefuses;
var
  Opf: TNullablePersonOpf;
  Person: TSaveNullablePerson;
  Orders: TObjectList;
  Order: TSaveShortOrder;
begin
  // the string kind the read speaks and the write builder maps no
  // column for: the key would travel into the object and never into its
  // row - the walk refuses the declaration, naming the type
  Opf := TNullablePersonOpf.Create(FCon, 'person');
  try
    Person := TSaveNullablePerson.Create;
    try
      Person.Name := 'Short Key';
      Orders := TObjectList.Create(True);
      Order := TSaveShortOrder.Create;
      Order.Amount := 10.5;
      Orders.Add(Order);
      Person.SetRelationValue('ShortOrders', Orders);
      try
        Opf.SaveWithRelations(Person);
        Fail('an unmappable string kind must be refused');
      except
        on E: EdOpf do
          AssertTrue('Expected the ShortString refusal, got: ' + E.Message,
            (Pos('TSaveShortOrder', E.Message) > 0) and
            (Pos('ShortString', E.Message) > 0) and
            (Pos('ShortOrders', E.Message) > 0));
      end;
      AssertEquals('The owner row was never written', 0,
        Scalar('select count(*) from person'));
      AssertEquals('The child row was never written', 0,
        Scalar('select count(*) from orders'));
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestMissingOwnerLocalKeyRefuses;
var
  Opf: TBarePersonOpf;
  Person: TSaveBarePerson;
  Orders: TObjectList;
  Order: TSaveBareOrder;
begin
  // the local key the read takes the owner's key by: a typo'd
  // declaration returns no key, the propagation used to skip and the
  // children went out without their owner key - the walk refuses the
  // unreadable source before its first SQL
  Opf := TBarePersonOpf.Create(FCon, 'person');
  try
    Person := TSaveBarePerson.Create;
    try
      Person.Name := 'Bare Source';
      Orders := TObjectList.Create(True);
      Order := TSaveBareOrder.Create;
      Order.Amount := 11.5;
      Orders.Add(Order);
      Person.SetRelationValue('ExtraOrders', Orders);
      try
        Opf.SaveWithRelations(Person);
        Fail('an unreadable local key must be refused');
      except
        on E: EdOpf do
          AssertTrue('Expected the local-key refusal, got: ' + E.Message,
            (Pos('TSaveBarePerson', E.Message) > 0) and
            (Pos('idx', E.Message) > 0) and
            (Pos('ExtraOrders', E.Message) > 0));
      end;
      AssertEquals('The owner row was never written', 0,
        Scalar('select count(*) from person'));
      AssertEquals('The child row was never written', 0,
        Scalar('select count(*) from orders'));
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestMissingTargetKeySourceRefuses;
var
  Person: TSavePerson;
  Company: TSaveCompany;
begin
  // the BelongsTo's foreign key names the property the saved target's
  // key is read by: a typo'd declaration returns no key and the owner
  // kept no reference - the walk refuses the unreadable source before
  // the target's insert
  Person := TSavePerson.Create;
  try
    Person.Name := 'Bare Target Source';
    Company := TSaveCompany.Create;
    Company.Name := 'ACME';
    Person.SetRelationValue('Company2', Company);
    try
      FOpf.SaveWithRelations(Person);
      Fail('an unreadable target key must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the target-key refusal, got: ' + E.Message,
          (Pos('TSaveCompany', E.Message) > 0) and
          (Pos('idx', E.Message) > 0) and
          (Pos('Company2', E.Message) > 0));
    end;
    AssertEquals('The company row was never written', 0,
      Scalar('select count(*) from company'));
    AssertEquals('The owner row was never written', 0,
      Scalar('select count(*) from person'));
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestDescendantChildKeepsPropagation;
var
  Opf: TDeepPersonOpf;
  Person: TSaveDeepPerson;
  Profile: TSaveRichProfile;
begin
  // the declaration's class knows nothing of the foreign key, the
  // descendant the value holds carries it: the walk checks the actual
  // class, so the save goes through - the declared-class check used to
  // refuse exactly this shape
  Opf := TDeepPersonOpf.Create(FCon, 'person');
  try
    Person := TSaveDeepPerson.Create;
    try
      Person.Name := 'Deep Owner';
      Profile := TSaveRichProfile.Create;
      Profile.Bio := 'rich bio';
      Person.SetRelationValue('Profile', Profile);
      Opf.SaveWithRelations(Person);
      AssertTrue('The owner row carries its generated key', Person.Id > 0);
      AssertEquals('One profile row', 1,
        Scalar('select count(*) from profiles'));
      AssertEquals('The descendant carries the owner key', Person.Id,
        Scalar('select personid from profiles where bio = ''rich bio'''));
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestForeignElementRefuses;
var
  Person: TSavePerson;
  Orders: TObjectList;
  Order: TSaveBareOrder;
begin
  // the declared class carries the foreign key, the element inside the
  // list does not: the walk refuses by the element's own class - the
  // declared-class check passed this shape and the row went out without
  // its key
  Person := TSavePerson.Create;
  try
    Person.Name := 'Foreign Element';
    Orders := TObjectList.Create(True);
    Order := TSaveBareOrder.Create;
    Order.Amount := 12.5;
    Orders.Add(Order);
    Person.SetRelationValue('Orders', Orders);
    try
      FOpf.SaveWithRelations(Person);
      Fail('a foreign element must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the foreign-element refusal, got: ' + E.Message,
          (Pos('TSaveBareOrder', E.Message) > 0) and
          (Pos('personid', E.Message) > 0) and
          (Pos('Orders', E.Message) > 0));
    end;
    AssertEquals('The owner row was never written', 0,
      Scalar('select count(*) from person'));
    AssertEquals('The child row was never written', 0,
      Scalar('select count(*) from orders'));
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestReadOnlyForeignKeyRefuses;
var
  Opf: TRoPersonOpf;
  Person: TSaveRoPerson;
  Orders: TObjectList;
  Order: TSaveReadOnlyOrder;
begin
  // the foreign key publishes no setter: the propagation writes unset
  // properties through SetOrdProp, which raises EPropertyError on a
  // read-only one - and it used to raise mid-save, with the owner row
  // already out (the half-written graph). The walk refuses before the
  // first SQL, naming the read-only property
  Opf := TRoPersonOpf.Create(FCon, 'person');
  try
    Person := TSaveRoPerson.Create;
    try
      Person.Name := 'Read-Only Key';
      Orders := TObjectList.Create(True);
      Order := TSaveReadOnlyOrder.Create;
      Order.Amount := 13.5;
      Orders.Add(Order);
      Person.SetRelationValue('Orders', Orders);
      try
        Opf.SaveWithRelations(Person);
        Fail('a read-only foreign key must be refused');
      except
        on E: EdOpf do
          AssertTrue('Expected the read-only refusal, got: ' + E.Message,
            (Pos('TSaveReadOnlyOrder', E.Message) > 0) and
            (Pos('personid', E.Message) > 0) and
            (Pos('read-only', E.Message) > 0) and
            (Pos('Orders', E.Message) > 0));
      end;
      AssertEquals('The owner row was never written', 0,
        Scalar('select count(*) from person'));
      AssertEquals('The child row was never written', 0,
        Scalar('select count(*) from orders'));
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestReadOnlyForeignKeyHoldingKeySaves;
var
  Opf: TRoPersonOpf;
  Person: TSaveRoPerson;
  Orders: TObjectList;
  Order: TSaveReadOnlyOrder;
begin
  // the same read-only foreign key, already holding a key: the
  // propagation fills unset properties only, no write ever goes to the
  // property, and the save goes through with the key the class itself
  // assigned - the shape the read-only refusal must not break
  Opf := TRoPersonOpf.Create(FCon, 'person');
  try
    Person := TSaveRoPerson.Create;
    try
      Person.Name := 'Read-Only Set';
      Orders := TObjectList.Create(True);
      Order := TSaveReadOnlyOrder.Create;
      Order.Amount := 14.5;
      Order.AssignPersonId(77);
      Orders.Add(Order);
      Person.SetRelationValue('Orders', Orders);
      Opf.SaveWithRelations(Person);
      AssertTrue('The owner row carries its generated key', Person.Id > 0);
      AssertEquals('One order row', 1, Scalar('select count(*) from orders'));
      // the key stays the one the class assigned: the read-only property
      // was never written over
      AssertEquals('The read-only key survives the save', 77,
        Scalar('select personid from orders where amount = 14.5'));
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestWriteOnlyLocalKeyRefuses;
var
  Opf: TWriteOnlyPersonOpf;
  Person: TSaveWriteOnlyPerson;
  Orders: TObjectList;
  Order: TSaveOrder;
begin
  // the owner's local key publishes no getter (write-only): the
  // propagation READS the owner's key through it, and GetKeyPropValue
  // would raise EPropertyError mid-save - after the owner's own insert.
  // The walk refuses the unreadable source before the first SQL
  Opf := TWriteOnlyPersonOpf.Create(FCon, 'person');
  try
    Person := TSaveWriteOnlyPerson.Create;
    try
      Person.Name := 'Write-Only Key';
      Orders := TObjectList.Create(True);
      Order := TSaveOrder.Create;
      Order.Amount := 15.5;
      Orders.Add(Order);
      Person.SetRelationValue('Orders', Orders);
      try
        Opf.SaveWithRelations(Person);
        Fail('a write-only local key must be refused');
      except
        on E: EdOpf do
          AssertTrue('Expected the unreadable-key refusal, got: ' + E.Message,
            (Pos('TSaveWriteOnlyPerson', E.Message) > 0) and
            (Pos('"id"', E.Message) > 0) and
            (Pos('cannot be read', E.Message) > 0) and
            (Pos('Orders', E.Message) > 0));
      end;
      AssertEquals('The owner row was never written', 0,
        Scalar('select count(*) from person'));
      AssertEquals('The child row was never written', 0,
        Scalar('select count(*) from orders'));
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestWriteOnlyForeignKeyRefuses;
var
  Opf: TWoPersonOpf;
  Person: TSaveWoPerson;
  Orders: TObjectList;
  Order: TSaveWriteOnlyOrder;
begin
  // the foreign key of the TARGET publishes a setter but no getter: the
  // setter check passes, and the propagation would still die on it -
  // it reads a property before it writes it (the unset check), and the
  // read raises EPropertyError mid-save, with the owner row already
  // out. The walk refuses the unreadable receiver before the first SQL
  Opf := TWoPersonOpf.Create(FCon, 'person');
  try
    Person := TSaveWoPerson.Create;
    try
      Person.Name := 'Write-Only FK';
      Orders := TObjectList.Create(True);
      Order := TSaveWriteOnlyOrder.Create;
      Order.Amount := 16.5;
      Orders.Add(Order);
      Person.SetRelationValue('Orders', Orders);
      try
        Opf.SaveWithRelations(Person);
        Fail('a write-only foreign key must be refused');
      except
        on E: EdOpf do
          AssertTrue('Expected the unreadable-receiver refusal, got: ' +
            E.Message,
            (Pos('TSaveWriteOnlyOrder', E.Message) > 0) and
            (Pos('"personid"', E.Message) > 0) and
            (Pos('cannot be read', E.Message) > 0) and
            (Pos('Orders', E.Message) > 0));
      end;
      AssertEquals('The owner row was never written', 0,
        Scalar('select count(*) from person'));
      AssertEquals('The child row was never written', 0,
        Scalar('select count(*) from orders'));
    finally
      Person.Free;
    end;
  finally
    Opf.Free;
  end;
end;

procedure TTestSaveWithRelations.TestSaveExistingEntityUpdates;
var
  Person: TSavePerson;
  List: TSavePersonOpf.TEntities;
begin
  Person := TSavePerson.Create;
  try
    Person.Name := 'Before';
    AddOrdersRelation(Person);
    FOpf.SaveWithRelations(Person); // inserts
  finally
    Person.Free;
  end;
  List := TSavePersonOpf.TEntities.Create;
  try
    FOpf.List(List);
    AssertEquals('One person row expected', 1, List.Count);
    List[0].Name := 'After';
    FOpf.SaveWithRelations(List[0]); // updates by the loaded key
  finally
    List.Free;
  end;
  // Still exactly one row, carrying the new name
  AssertSinglePerson('After');
end;

procedure TTestSaveWithRelations.TestEntityOpfWrapperInsertsNewEntity;
var
  EntityOpf: TSavePersonEntityOpf;
begin
  EntityOpf := TSavePersonEntityOpf.Create(FCon, 'person');
  try
    EntityOpf.Entity.Name := 'Wrapped';
    AddOrdersRelation(EntityOpf.Entity);
    EntityOpf.SaveWithRelations; // forwards to TdGRelationalOpf.SaveWithRelations
  finally
    EntityOpf.Free;
  end;
  AssertSinglePerson('Wrapped');
end;

procedure TTestSaveWithRelations.TestCascadeDeletesChildrenRecursively;
var
  Person: TSavePerson;
begin
  Exec('insert into tags (name) values (''a''), (''b'')');
  Exec('insert into person (name) values (''Cascaded'')');
  Exec('insert into orders (id, personid, amount) values (1, 1, 10), (2, 1, 20)');
  Exec('insert into order_lines (id, orderid) values (1, 1), (2, 1), (3, 2)');
  Exec('insert into profiles (personid, bio) values (1, ''the bio'')');
  Exec('insert into person_tags (person_id, tag_id) values (1, 1), (1, 2)');
  Person := TSavePerson.Create;
  try
    Person.Id := 1;
    FOpf.DeleteWithCascade(Person);
    AssertEquals('The person row is gone', 0, Scalar('select count(*) from person'));
    AssertEquals('The orders are gone', 0, Scalar('select count(*) from orders'));
    // the grandchildren went before the orders: the whole subtree is out
    AssertEquals('The lines are gone', 0,
      Scalar('select count(*) from order_lines'));
    AssertEquals('The profile is gone', 0, Scalar('select count(*) from profiles'));
    // the person's link rows went with the person
    AssertEquals('The person''s link rows are gone', 0, LinkCount(1));
    // the linked target rows live on
    AssertEquals('The tags live on', 2, Scalar('select count(*) from tags'));
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestCascadeSparesReferencedRows;
var
  Person: TSavePerson;
begin
  Exec('insert into company (id, name) values (1, ''ACME'')');
  Exec('insert into coupons (id, name) values (1, ''SPRING'')');
  Exec('insert into person (id, name, companyid) values (1, ''Employed'', 1)');
  Exec('insert into orders (id, personid, amount) values (1, 1, 10)');
  Exec('insert into order_coupons (orderid, couponid) values (1, 1)');
  Person := TSavePerson.Create;
  try
    Person.Id := 1;
    FOpf.DeleteWithCascade(Person);
    // everything the person owns went...
    AssertEquals('The person row is gone', 0, Scalar('select count(*) from person'));
    AssertEquals('The person''s orders are gone', 0, Scalar('select count(*) from orders'));
    AssertEquals('The order''s link rows are gone', 0,
      Scalar('select count(*) from order_coupons'));
    // ...everything the person and its children merely REFERENCE lives on
    AssertEquals('The company the person referenced lives on', 1,
      Scalar('select count(*) from company'));
    AssertEquals('The coupons live on', 1, Scalar('select count(*) from coupons'));
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestCascadeRefusesOwnerWithoutKey;
var
  Person: TSavePerson;
begin
  Person := TSavePerson.Create;
  try
    try
      FOpf.DeleteWithCascade(Person);
      Fail('a keyless owner must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the key refusal, got: ' + E.Message,
          Pos('carries no key', E.Message) > 0);
    end;
  finally
    Person.Free;
  end;
end;

procedure TTestSaveWithRelations.TestEntityOpfCascadeForwards;
var
  EntityOpf: TSavePersonEntityOpf;
begin
  Exec('insert into person (name) values (''Wrapped'')');
  EntityOpf := TSavePersonEntityOpf.Create(FCon, 'person');
  try
    EntityOpf.Entity.Id := 1;
    EntityOpf.DeleteWithCascade; // forwards to TdGRelationalOpf.DeleteWithCascade
  finally
    EntityOpf.Free;
  end;
  AssertEquals('The entity-level facade cascades too', 0,
    Scalar('select count(*) from person'));
end;

initialization
  RegisterTest(TTestSaveWithRelations);
end.
