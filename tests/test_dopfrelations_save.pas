unit test_dopfrelations_save;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpf, dOpfRelations, dSQLdbBroker, sqlite3conn,
  sqldb, Classes, Contnrs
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

  TSavePersonOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TSavePerson>;
  TSavePersonEntityOpf = specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TSavePerson>;
  TSaveOrderOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TSaveOrder>;
  TBarePersonOpf = specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TSaveBarePerson>;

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
        AssertTrue('Expected the relational refusal, got: ' + E.Message,
          Pos('relational', E.Message) > 0);
    end;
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
