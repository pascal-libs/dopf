unit test_dOpfRelations;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpfRelations, dOpf, dOpfTableRegistry, dSqlBuilder, Classes, SysUtils,
  fgl, Contnrs, test_clash_unit_a, test_clash_unit_b
  ;

type
  // Test entities
  { TTestPerson }
  TTestPerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TTestOrder }
  TTestOrder = class(TdRelationalEntity)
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

  { TSetupEntity - declares no relation: the fixture for declarations
    attempted after the class metadata was built }
  TSetupEntity = class(TdRelationalEntity)
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

  { TRecipeEntity - exercises the four setup methods from its recipe }
  TRecipeEntity = class(TdRelationalEntity)
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

  { TStableEntity - declares one relation in its recipe, to be repeated
    and contradicted after the build }
  TStableEntity = class(TdRelationalEntity)
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

  { TDualEntity - declares one relation twice in its recipe: the later
    declaration of a name wins while the map is still being built }
  TDualEntity = class(TdRelationalEntity)
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

  { TCycleA / TCycleB - their recipes resolve each other's metadata: the
    registry must report the cycle instead of building the classes again
    and again }
  TCycleA = class(TdRelationalEntity)
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

  TCycleB = class(TdRelationalEntity)
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

  { TMetaPerson / TMetaOrder - metadata build counters: every
    ConfigureRelations run increments GMetaBuilds, so the "built once per
    class" guarantee of TdMetadataRegistry can be asserted }
  TMetaPerson = class(TdRelationalEntity)
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

  TMetaOrder = class(TdRelationalEntity)
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

  { TMetaSlowPerson - its recipe sleeps before counting itself in: the
    pause keeps the metadata build open long enough for the other threads
    of the concurrency test to arrive while it is still in progress }
  TMetaSlowPerson = class(TdRelationalEntity)
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

  { TCtorEntity - registers its relations in its constructor: the legacy
    pattern that worked while every instance owned its relation list }
  TCtorEntity = class(TdRelationalEntity)
  public
    constructor Create; override;
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

  { TChainEntity / TChainEnd / TChainLinkOf - a dependency chain of
    metadata builds: the recipe of a link resolves the metadata of the
    next link (TNext), so building the first link nests the builds of
    every link after it. TChainLink01..TChainLink40 are one
    specialisation per link. The counter and the nested build live in the
    base class: the body of a global generic cannot reference unit-level
    symbols directly (FPC 3.2.2) }
  TChainEntity = class(TdRelationalEntity)
  protected
    // Counts the link in and nests the build of ANext (none for nil)
    procedure LinkBuilt(ANext: TClass);
  end;

  TChainEnd = class(TChainEntity)
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

  generic TChainLinkOf<TNext: TObject> = class(TChainEntity)
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

  TChainLink01 = specialize TChainLinkOf<TChainEnd>;
  TChainLink02 = specialize TChainLinkOf<TChainLink01>;
  TChainLink03 = specialize TChainLinkOf<TChainLink02>;
  TChainLink04 = specialize TChainLinkOf<TChainLink03>;
  TChainLink05 = specialize TChainLinkOf<TChainLink04>;
  TChainLink06 = specialize TChainLinkOf<TChainLink05>;
  TChainLink07 = specialize TChainLinkOf<TChainLink06>;
  TChainLink08 = specialize TChainLinkOf<TChainLink07>;
  TChainLink09 = specialize TChainLinkOf<TChainLink08>;
  TChainLink10 = specialize TChainLinkOf<TChainLink09>;
  TChainLink11 = specialize TChainLinkOf<TChainLink10>;
  TChainLink12 = specialize TChainLinkOf<TChainLink11>;
  TChainLink13 = specialize TChainLinkOf<TChainLink12>;
  TChainLink14 = specialize TChainLinkOf<TChainLink13>;
  TChainLink15 = specialize TChainLinkOf<TChainLink14>;
  TChainLink16 = specialize TChainLinkOf<TChainLink15>;
  TChainLink17 = specialize TChainLinkOf<TChainLink16>;
  TChainLink18 = specialize TChainLinkOf<TChainLink17>;
  TChainLink19 = specialize TChainLinkOf<TChainLink18>;
  TChainLink20 = specialize TChainLinkOf<TChainLink19>;
  TChainLink21 = specialize TChainLinkOf<TChainLink20>;
  TChainLink22 = specialize TChainLinkOf<TChainLink21>;
  TChainLink23 = specialize TChainLinkOf<TChainLink22>;
  TChainLink24 = specialize TChainLinkOf<TChainLink23>;
  TChainLink25 = specialize TChainLinkOf<TChainLink24>;
  TChainLink26 = specialize TChainLinkOf<TChainLink25>;
  TChainLink27 = specialize TChainLinkOf<TChainLink26>;
  TChainLink28 = specialize TChainLinkOf<TChainLink27>;
  TChainLink29 = specialize TChainLinkOf<TChainLink28>;
  TChainLink30 = specialize TChainLinkOf<TChainLink29>;
  TChainLink31 = specialize TChainLinkOf<TChainLink30>;
  TChainLink32 = specialize TChainLinkOf<TChainLink31>;
  TChainLink33 = specialize TChainLinkOf<TChainLink32>;
  TChainLink34 = specialize TChainLinkOf<TChainLink33>;
  TChainLink35 = specialize TChainLinkOf<TChainLink34>;
  TChainLink36 = specialize TChainLinkOf<TChainLink35>;
  TChainLink37 = specialize TChainLinkOf<TChainLink36>;
  TChainLink38 = specialize TChainLinkOf<TChainLink37>;
  TChainLink39 = specialize TChainLinkOf<TChainLink38>;
  TChainLink40 = specialize TChainLinkOf<TChainLink39>;

  // Two classes sharing one short class name live in their own units
  // (nested types get a qualified VMT name): test_clash_unit_a.TClashEntity
  // and test_clash_unit_b.TClashEntity.

  { TMetaBuildThread - hits the freshly cleared registry from its own thread }
  TMetaBuildThread = class(TThread)
  private
    FConsistent: Boolean;
  protected
    procedure Execute; override;
  public
    // True when every instance of the thread resolved one and the same
    // relation map holding the single declared relation
    property Consistent: Boolean read FConsistent;
  end;

  { Test classes }
  TTestRelationInfo = class(TTestCase)
  published
    procedure TestCreate;
    procedure TestProperties;
    procedure TestManyToManyCreate;
    procedure TestManyToManyRefusesNonPlainIdentifiers;
    procedure TestManyToManyRefusesEmpty;
  end;

  TTestRelationList = class(TTestCase)
  published
    procedure TestFindByProperty;
    procedure TestAddRelation;
  end;

  { TRegistryHammerThread - hammers the relation-value registry through
    the entity API from its own thread: every iteration churns one
    transient value through a full retain/release cycle (its last
    release frees it inside the destroy), keeps a growing set of local
    holders of the shared value alive (their retains force the table's
    grows while the other threads work) and frees them at the end (the
    backward-shift deletions run under the other threads' probes) }
  TRegistryHammerThread = class(TThread)
  public
    Shared: TObject; // the value every thread's holders retain, not freed here
    Holders: Integer; // how many local holders stay alive through the run
    Iterations: Integer; // how many transient churn cycles run
    Completed: Boolean;
    procedure Execute; override;
  end;

  TTestRelationalEntity = class(TTestCase)
  published
    procedure TestImplementsInterface;
    procedure TestConfigureRelations;
    procedure TestRelationSetupMethods;
    procedure TestRelationValueStorage;
    procedure TestRelationRedeclaredInRecipeReplaces;
    procedure TestRelationRedeclaredAfterBuild;
    procedure TestRelationDeclaredAfterBuildIsRejected;
    procedure TestRelationValueRegistrySurvivesThreads;
  end;

  { TTestClassMetadata - per-class metadata registry (stage 10): metadata
    built once per class, shared by all instances, loaded state per instance }
  TTestClassMetadata = class(TTestCase)
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestMetadataBuiltOncePerClass;
    procedure TestMetadataSharedAcrossInstances;
    procedure TestLoadedStateIsPerInstance;
    procedure TestClassMetadataProperties;
    procedure TestClearRegistry;
    procedure TestMetadataRejectsNonRelationalClass;
    procedure TestSameShortNameClassesKeepOwnMetadata;
    procedure TestSameShortNameClassesKeepOwnTableName;
    procedure TestCircularRecipeDependencyIsReported;
    procedure TestLongDependencyChainIsBuilt;
    procedure TestConcurrentFirstAccessBuildsOnce;
    procedure TestConstructorRegisteredRelationsDoNotGrow;
    procedure TestUnloadRelationResetsState;
  end;

  TTestRelationSelectBuilder = class(TTestCase)
  published
    procedure TestBuildOneToOneSelect;
    procedure TestBuildManyToOneSelect;
    procedure TestBuildOneToManySelect;
    procedure TestBuildManyToManySelect;
    procedure TestParamNames;
    procedure TestBuildRejectsEmptyTable;
    procedure TestBuildRejectsEmptyKeyColumn;
    procedure TestJoinSelectRejectsEmptyMappingTable;
    // batch (IN list) variants
    procedure TestBuildSelectIn;
    procedure TestBuildSelectInSingleParam;
    procedure TestBuildJoinSelectIn;
    procedure TestSelectInParamName;
    procedure TestBuildSelectInRejectsEmptyTable;
    procedure TestBuildSelectInRejectsEmptyKeyColumn;
    procedure TestBuildSelectInRejectsBadParamCount;
    procedure TestBuildJoinSelectInRejectsEmptyMappingTable;
    procedure TestBuildJoinSelectInRejectsBadParamCount;
    procedure TestJoinSelectRejectsEmptyLocalColumn;
    procedure TestJoinSelectInRejectsEmptyLocalColumn;
    procedure TestJoinSelectRejectsNonPlainLocalColumn;
    procedure TestJoinSelectVetsEveryIdentifier;
    procedure TestBuildSelectVetsItsIdentifiers;
  end;

implementation

var
  GMetaBuilds: Integer; // incremented by TMetaPerson.ConfigureRelations
  // incremented by TMetaSlowPerson.ConfigureRelations after its pause
  GMetaSlowBuilds: Integer;
  // incremented by TChainEntity.LinkBuilt, i.e. once per chain link built
  GChainBuilds: Integer;
  // Start barrier of the concurrency test: the threads count in, then
  // wait for the release flag (read/written atomically)
  GThreadsStarted: Integer;
  GThreadsReleased: Integer;

{ TTestPerson }

procedure TTestPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  HasMany('Orders', TTestOrder, 'orders', 'person_id', 'id');
end;

{ TTestOrder }

procedure TTestOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  BelongsTo('Person', TTestPerson, 'id', 'person_id');
end;

{ TSetupEntity }

procedure TSetupEntity.ConfigureRelations(ARelations: TdRelationList);
begin
  // no relations
end;

{ TRecipeEntity }

procedure TRecipeEntity.ConfigureRelations(ARelations: TdRelationList);
begin
  HasOne('Profile', TTestPerson, 'persons', 'person_id');
  HasMany('Orders', TTestOrder, 'orders', 'person_id');
  BelongsTo('Company', TTestPerson, 'persons', 'id', 'company_id');
  // the mapping table's local column is named by the declaration: the
  // owner key property (id) binds to m.person_id
  BelongsToMany('Tags', TTestOrder, 'tags', 'person_tags', 'tag_id', 'person_id', 'id');
end;

{ TStableEntity }

procedure TStableEntity.ConfigureRelations(ARelations: TdRelationList);
begin
  HasMany('Stable', TTestOrder, 'orders', 'owner_id');
end;

{ TDualEntity }

procedure TDualEntity.ConfigureRelations(ARelations: TdRelationList);
begin
  HasMany('Dual', TTestOrder, 'orders', 'owner_id');
  HasMany('Dual', TTestPerson, 'persons', 'person_id');
end;

{ TCycleA }

procedure TCycleA.ConfigureRelations(ARelations: TdRelationList);
begin
  HasMany('Items', TCycleB, 'items', 'owner_id');
  // resolves the metadata of the other class while its own is being built
  TdMetadataRegistry.MetadataFor(TCycleB);
end;

{ TCycleB }

procedure TCycleB.ConfigureRelations(ARelations: TdRelationList);
begin
  BelongsTo('Owner', TCycleA, 'owners', 'id', 'owner_id');
  TdMetadataRegistry.MetadataFor(TCycleA);
end;

{ TMetaPerson }

procedure TMetaPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  Inc(GMetaBuilds);
  HasMany('Orders', TMetaOrder, 'orders', 'person_id');
end;

{ TMetaOrder }

procedure TMetaOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // no relations
end;

{ TMetaSlowPerson }

procedure TMetaSlowPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  // A plain build finishes in microseconds, faster than the competing
  // threads line up: without the pause a lock-free registry passed the
  // concurrency fixture 25 runs out of 25, with it (and the start
  // barrier) it fails every run
  Sleep(40);
  Inc(GMetaSlowBuilds);
  HasMany('Orders', TMetaOrder, 'orders', 'person_id');
end;

{ TCtorEntity }

constructor TCtorEntity.Create;
begin
  inherited Create;
  // declared per instance before the relation map became class metadata
  HasMany('Orders', TMetaOrder, 'orders', 'owner_id');
  BelongsTo('Owner', TMetaPerson, 'persons', 'id', 'owner_id');
end;

procedure TCtorEntity.ConfigureRelations(ARelations: TdRelationList);
begin
  // the constructor registers the relations
end;

{ TChainEntity }

procedure TChainEntity.LinkBuilt(ANext: TClass);
begin
  Inc(GChainBuilds);
  if ANext <> nil then
    TdMetadataRegistry.MetadataFor(ANext); // nest the build of the next link
end;

{ TChainEnd }

procedure TChainEnd.ConfigureRelations(ARelations: TdRelationList);
begin
  LinkBuilt(nil); // the chain ends here
end;

{ TChainLinkOf }

procedure TChainLinkOf.ConfigureRelations(ARelations: TdRelationList);
begin
  LinkBuilt(TNext);
end;

{ TMetaBuildThread }

procedure TMetaBuildThread.Execute;
var
  Person: TMetaSlowPerson;
  Relations, First: TdRelationList;
  I: Integer;
begin
  First := nil;
  FConsistent := True;
  // Line up with the other threads before hitting the registry, so all
  // of them arrive while the first build is still in progress
  InterlockedIncrement(GThreadsStarted);
  while InterlockedCompareExchange(GThreadsReleased, 0, 0) = 0 do
    Sleep(1);
  for I := 0 to 199 do
  begin
    Person := TMetaSlowPerson.Create;
    try
      Relations := Person.GetRelations;
      if First = nil then
        First := Relations;
      if (Relations <> First) or (Relations.Count <> 1) then
        FConsistent := False;
    finally
      Person.Free;
    end;
  end;
end;

{ TTestRelationInfo }

procedure TTestRelationInfo.TestCreate;
var
  RelInfo: TdRelationInfo;
begin
  RelInfo := TdRelationInfo.Create('Orders', TTestOrder, 'orders', rtOneToMany, 'person_id');
  try
    AssertNotNull('RelationInfo should be created', RelInfo);
    AssertEquals('Property name', 'Orders', RelInfo.PropertyName);
    AssertEquals('Target class', TTestOrder, RelInfo.TargetClass);
    AssertEquals('Relation type', Ord(rtOneToMany), Ord(RelInfo.RelationType));
    AssertEquals('Foreign key', 'person_id', RelInfo.ForeignKey);
    AssertEquals('Local key default', 'id', RelInfo.LocalKey);
  finally
    RelInfo.Free;
  end;
end;

procedure TTestRelationInfo.TestProperties;
var
  RelInfo: TdRelationInfo;
begin
  RelInfo := TdRelationInfo.Create('Profile', TTestPerson, 'profiles', rtOneToOne, 'person_id', 'user_id');
  try
    AssertEquals('Local key custom', 'user_id', RelInfo.LocalKey);
    AssertEquals('Load strategy default', Ord(lsLazy), Ord(RelInfo.LoadStrategy));

    RelInfo.LoadStrategy := lsEager;
    AssertEquals('Load strategy changed', Ord(lsEager), Ord(RelInfo.LoadStrategy));
  finally
    RelInfo.Free;
  end;
end;

procedure TTestRelationInfo.TestManyToManyCreate;
var
  RelInfo: TdRelationInfo;
begin
  RelInfo := TdRelationInfo.Create('Tags', TTestOrder, 'tags', rtManyToMany, 'tag_id', 'id',
    'person_tags', 'person_id');
  try
    AssertEquals('Mapping table', 'person_tags', RelInfo.MappingTable);
    AssertEquals('Local column', 'person_id', RelInfo.LocalColumn);
    AssertEquals('Local key', 'id', RelInfo.LocalKey);
    AssertEquals('Foreign key', 'tag_id', RelInfo.ForeignKey);
  finally
    RelInfo.Free;
  end;
end;

procedure TTestRelationInfo.TestManyToManyRefusesNonPlainIdentifiers;
var
  Msg: string;

  // The link-table identifiers travel the relation SQL unquoted: the
  // declaration vetting answers with EdOpf and the offending name
  function Refused(const APropertyName: string; const AMappingTable, AForeignKey,
    ALocalColumn, ALocalKey: string): string;
  var
    Info: TdRelationInfo;
  begin
    Info := nil;
    try
      Info := TdRelationInfo.Create(APropertyName, TTestOrder, 'tags', rtManyToMany,
        AForeignKey, ALocalKey, AMappingTable, ALocalColumn);
      Result := '';
    except
      on E: EdOpf do
        Result := E.Message;
    end;
    Info.Free;
  end;

begin
  Msg := Refused('Tags', 'person tags', 'tag_id', 'person_id', 'id');
  AssertEquals('Mapping table "person tags" is not a plain identifier: letters, ' +
    'digits and underscores only, no digit first.', Msg);
  Msg := Refused('Tags', 'person_tags', 'tag_id', 'person;id', 'id');
  AssertEquals('Local column "person;id" is not a plain identifier: letters, ' +
    'digits and underscores only, no digit first.', Msg);
  Msg := Refused('Tags', 'person_tags', 'tag_id', '9local', 'id');
  AssertEquals('Local column "9local" is not a plain identifier: letters, ' +
    'digits and underscores only, no digit first.', Msg);
end;

procedure TTestRelationInfo.TestManyToManyRefusesEmpty;
var
  Msg: string;

  function Refused(const APropertyName: string; const ATargetTableName, AMappingTable, AForeignKey,
    ALocalColumn, ALocalKey: string): string;
  var
    Info: TdRelationInfo;
  begin
    Info := nil;
    try
      Info := TdRelationInfo.Create(APropertyName, TTestOrder, ATargetTableName, rtManyToMany,
        AForeignKey, ALocalKey, AMappingTable, ALocalColumn);
      Result := '';
    except
      on E: EdOpf do
        Result := E.Message;
    end;
    Info.Free;
  end;

begin
  Msg := Refused('Tags', 'tags', '', 'tag_id', 'person_id', 'id');
  AssertEquals('Mapping table must not be empty.', Msg);
  Msg := Refused('Tags', 'tags', 'person_tags', 'tag_id', '', 'id');
  AssertEquals('Local column must not be empty.', Msg);
  Msg := Refused('Tags', '', 'person_tags', 'tag_id', 'person_id', 'id');
  AssertEquals('Target table name must not be empty.', Msg);
  Msg := Refused('Tags', 'tags', 'person_tags', 'tag_id', 'person_id', '');
  AssertEquals('Local key must not be empty.', Msg);
end;

{ TTestRelationList }

procedure TTestRelationList.TestFindByProperty;
var
  Relations: TdRelationList;
  RelInfo: TdRelationInfo;
begin
  Relations := TdRelationList.Create;
  try
    Relations.Add(TdRelationInfo.Create('Orders', TTestOrder, 'orders', rtOneToMany, 'person_id'));
    Relations.Add(TdRelationInfo.Create('Profile', TTestPerson, 'persons', rtOneToOne, 'person_id'));

    RelInfo := Relations.FindByProperty('Orders');
    AssertNotNull('Should find Orders relation', RelInfo);
    AssertEquals('Should find correct relation', 'Orders', RelInfo.PropertyName);

    RelInfo := Relations.FindByProperty('NonExistent');
    AssertNull('Should not find non-existent relation', RelInfo);
  finally
    Relations.Free;
  end;
end;

procedure TTestRelationList.TestAddRelation;
var
  Relations: TdRelationList;
begin
  Relations := TdRelationList.Create;
  try
    AssertEquals('Initial count', 0, Relations.Count);

    Relations.Add(TdRelationInfo.Create('Orders', TTestOrder, 'orders', rtOneToMany, 'person_id'));
    AssertEquals('Count after add', 1, Relations.Count);

    Relations.Add(TdRelationInfo.Create('Profile', TTestPerson, 'persons', rtOneToOne, 'person_id'));
    AssertEquals('Count after second add', 2, Relations.Count);
  finally
    Relations.Free;
  end;
end;

{ TTestRelationalEntity }

procedure TTestRelationalEntity.TestImplementsInterface;
var
  Person: TTestPerson;
  RelEntity: IdRelationalEntity;
begin
  Person := TTestPerson.Create;
  try
    AssertTrue('Should implement IdRelationalEntity', Supports(Person, IdRelationalEntity, RelEntity));
    AssertNotNull('Interface should not be nil', RelEntity);
  finally
    Person.Free;
  end;
end;

procedure TTestRelationalEntity.TestConfigureRelations;
var
  Person: TTestPerson;
  Relations: TdRelationList;
  RelInfo: TdRelationInfo;
begin
  Person := TTestPerson.Create;
  try
    Relations := Person.GetRelations;
    AssertNotNull('Relations should be configured', Relations);
    AssertEquals('Should have one relation', 1, Relations.Count);

    RelInfo := Relations.FindByProperty('Orders');
    AssertNotNull('Should find Orders relation', RelInfo);
    AssertEquals('Relation type', Ord(rtOneToMany), Ord(RelInfo.RelationType));
    AssertEquals('Target class', TTestOrder, RelInfo.TargetClass);
    AssertEquals('Foreign key', 'person_id', RelInfo.ForeignKey);
  finally
    Person.Free;
  end;
end;

procedure TTestRelationalEntity.TestRelationSetupMethods;
var
  Entity, Entity2: TRecipeEntity;
  Relations: TdRelationList;
  RelInfo: TdRelationInfo;
begin
  // The setup methods declare relations of the class' SHARED map, so they
  // are exercised from the recipe of a class of their own
  Entity := TRecipeEntity.Create;
  try
    Relations := Entity.GetRelations;
    AssertEquals('Every setup method declared its relation', 4, Relations.Count);

    // HasOne
    RelInfo := Relations[0];
    AssertEquals('HasOne relation name', 'Profile', RelInfo.PropertyName);
    AssertEquals('HasOne relation type', Ord(rtOneToOne), Ord(RelInfo.RelationType));

    // HasMany
    RelInfo := Relations[1];
    AssertEquals('HasMany relation name', 'Orders', RelInfo.PropertyName);
    AssertEquals('HasMany relation type', Ord(rtOneToMany), Ord(RelInfo.RelationType));
    AssertEquals('HasMany target class', TTestOrder, RelInfo.TargetClass);

    // BelongsTo
    RelInfo := Relations[2];
    AssertEquals('BelongsTo relation name', 'Company', RelInfo.PropertyName);
    AssertEquals('BelongsTo relation type', Ord(rtManyToOne), Ord(RelInfo.RelationType));
    // BelongsTo: the foreign key names the TARGET key column, the local
    // key the property of this entity holding the reference
    AssertEquals('BelongsTo foreign key', 'id', RelInfo.ForeignKey);
    AssertEquals('BelongsTo local key', 'company_id', RelInfo.LocalKey);

    // BelongsToMany
    RelInfo := Relations[3];
    AssertEquals('BelongsToMany relation type', Ord(rtManyToMany), Ord(RelInfo.RelationType));
    AssertEquals('Mapping table', 'person_tags', RelInfo.MappingTable);
    // the local column is named by the declaration, the owner key property
    // comes last: m.person_id carries the value of the id property
    AssertEquals('BelongsToMany local column', 'person_id', RelInfo.LocalColumn);
    AssertEquals('BelongsToMany local key', 'id', RelInfo.LocalKey);

    // The map is class metadata: a second instance sees the same list
    Entity2 := TRecipeEntity.Create;
    try
      AssertSame('Relation map is shared by the class', Relations, Entity2.GetRelations);
    finally
      Entity2.Free;
    end;
  finally
    Entity.Free;
  end;
end;

procedure TTestRelationalEntity.TestRelationRedeclaredInRecipeReplaces;
var
  Entity: TDualEntity;
  RelInfo: TdRelationInfo;
begin
  Entity := TDualEntity.Create;
  try
    // The map is still private to the recipe while it is being built, so
    // the later declaration of a name simply replaces the earlier one
    AssertEquals('One declaration per relation name', 1, Entity.GetRelations.Count);
    RelInfo := Entity.GetRelations.FindByProperty('Dual');
    AssertNotNull('The relation is found under its name', RelInfo);
    AssertEquals('The latest declaration wins', TTestPerson, RelInfo.TargetClass);
    AssertEquals('Latest declaration details', 'person_id', RelInfo.ForeignKey);
  finally
    Entity.Free;
  end;
end;

procedure TTestRelationalEntity.TestRelationRedeclaredAfterBuild;
var
  Entity: TStableEntity;
  Published: TdRelationInfo;
begin
  Entity := TStableEntity.Create;
  try
    Published := Entity.GetRelations.FindByProperty('Stable');
    AssertNotNull('Declared by the recipe', Published);

    // The published map is never modified: repeating the declaration is a
    // no-op that keeps the very same TdRelationInfo (loaders may hold it)
    Entity.HasMany('Stable', TTestOrder, 'orders', 'owner_id');
    AssertEquals('A repeated declaration does not grow the map', 1, Entity.GetRelations.Count);
    AssertSame('The published declaration stays in place', Published,
      Entity.GetRelations.FindByProperty('Stable'));

    // A different relation under the same name cannot be registered
    try
      Entity.HasMany('Stable', TTestPerson, 'persons', 'person_id');
      Fail('A different relation under an existing name must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the already-declared error, got: ' + E.Message,
          Pos('already declared', E.Message) > 0);
    end;
    AssertEquals('The refused declaration changes nothing', 1, Entity.GetRelations.Count);
    AssertSame('The published declaration survives the refusal', Published,
      Entity.GetRelations.FindByProperty('Stable'));
  finally
    Entity.Free;
  end;
end;

procedure TTestRelationalEntity.TestRelationDeclaredAfterBuildIsRejected;
var
  Entity: TSetupEntity;
begin
  Entity := TSetupEntity.Create;
  try
    // Once the class metadata is built its map is final: loaders enumerate
    // it without a lock, so a new relation cannot be appended afterwards
    try
      Entity.HasMany('Late', TTestOrder, 'orders', 'owner_id');
      Fail('A relation declared after the class metadata was built must be refused');
    except
      on E: EdOpf do
        AssertTrue('Expected the not-declared error, got: ' + E.Message,
          Pos('not declared by ConfigureRelations', E.Message) > 0);
    end;
    AssertEquals('The refused declaration is not added', 0, Entity.GetRelations.Count);
    AssertNull('The refused relation is unknown', Entity.GetRelations.FindByProperty('Late'));
  finally
    Entity.Free;
  end;
end;

procedure TTestRelationalEntity.TestRelationValueStorage;
var
  Person: TTestPerson;
  TestOrder: TTestOrder;
begin
  Person := TTestPerson.Create;
  TestOrder := TTestOrder.Create;
  try
    // Test setting and getting relation value
    Person.SetRelationValue('TestOrder', TestOrder);

    AssertSame('Should retrieve stored relation value', TestOrder, Person.GetRelationValue('TestOrder'));

    // Test getting non-existent relation
    AssertNull('Should return nil for non-existent relation', Person.GetRelationValue('NonExistent'));
  finally
    Person.Free;
    // TestOrder will be freed automatically via TStringList.OwnsObjects
  end;
end;

procedure TRegistryHammerThread.Execute;
var
  Local: array of TTestPerson;
  Churn: TTestPerson;
  Transient: TObject;
  I, J: Integer;
begin
  Completed := False;
  try
    // the local holders pile their retains onto the shared value one
    // slot at a time, so the table grows while the other threads probe
    // and delete in it
    SetLength(Local, Holders);
    for I := 0 to Holders - 1 do
    begin
      Local[I] := TTestPerson.Create;
      Local[I].SetRelationValue('Holder', Shared);
    end;
    for I := 1 to Iterations do
    begin
      // the transient's last release frees it inside the churn
      // entity's destroy - the nested-release path, under the lock its
      // thread owns while the others hammer the same table
      Transient := TObject.Create;
      Churn := TTestPerson.Create;
      Churn.SetRelationValue('Holder', Transient);
      Churn.Free;
      // every so often one of the holders lets its slot go and takes
      // it again: deletions and re-inserts interleaved with the grows
      if (I mod 64) = 0 then
      begin
        J := (I div 64) mod Holders;
        Local[J].Free;
        Local[J] := TTestPerson.Create;
        Local[J].SetRelationValue('Holder', Shared);
      end;
    end;
    for I := 0 to Holders - 1 do
      Local[I].Free;
    Completed := True;
  except
    Completed := False;
  end;
end;

procedure TTestRelationalEntity.TestRelationValueRegistrySurvivesThreads;
const
  ThreadCount = 4;
  HolderCount = 96;
  ChurnCount = 1500;
var
  Threads: array[0..ThreadCount - 1] of TRegistryHammerThread;
  Baseline: TTestPerson;
  Shared: TObject;
  I: Integer;
begin
  // the relation-value registry is process-global, and every entity of
  // every thread retains and releases through it. The first draft
  // guarded its entry with a depth counter that sat in a plain var
  // where the metadata build stack's twin sits in a threadvar: a second
  // thread reading depth > 0 skipped the critical section and worked
  // the table concurrently with the holder - a corrupted table, a lost
  // entry (a leak under heaptrc), an access violation right here. The
  // counter is gone (a TRTLCriticalSection is re-entrant on its owning
  // thread), and these threads pile their retains onto one shared value
  // and churn transient ones at the same moment
  Shared := TObject.Create;
  Baseline := TTestPerson.Create;
  Baseline.SetRelationValue('Holder', Shared);
  for I := 0 to ThreadCount - 1 do
  begin
    Threads[I] := TRegistryHammerThread.Create(True);
    Threads[I].Shared := Shared;
    Threads[I].Holders := HolderCount;
    Threads[I].Iterations := ChurnCount;
  end;
  for I := 0 to ThreadCount - 1 do
    Threads[I].Start;
  for I := 0 to ThreadCount - 1 do
  begin
    Threads[I].WaitFor;
    AssertTrue('Thread ' + IntToStr(I) + ' survived the hammering',
      Threads[I].Completed);
    Threads[I].Free;
  end;
  // the baseline's death is the shared value's last release: the
  // registry frees it here, once - a lost entry would leak it (and its
  // baseline holder) under heaptrc
  Baseline.Free;
end;

{ TTestRelationSelectBuilder }

procedure TTestRelationSelectBuilder.TestBuildOneToOneSelect;
begin
  AssertEquals('SELECT * FROM profiles WHERE person_id = :person_id',
    TdRelationSelectBuilder.BuildSelect('profiles', 'person_id'));
end;

procedure TTestRelationSelectBuilder.TestBuildManyToOneSelect;
begin
  AssertEquals('SELECT * FROM persons WHERE id = :id',
    TdRelationSelectBuilder.BuildSelect('persons', 'id'));
end;

procedure TTestRelationSelectBuilder.TestBuildOneToManySelect;
begin
  AssertEquals('SELECT * FROM orders WHERE person_id = :person_id ORDER BY id',
    TdRelationSelectBuilder.BuildSelect('orders', 'person_id', True));
end;

procedure TTestRelationSelectBuilder.TestBuildManyToManySelect;
begin
  AssertEquals('SELECT t.* FROM tags t INNER JOIN person_tags m ON t.id = m.tag_id ' +
    'WHERE m.person_id = :person_id ORDER BY t.id',
    TdRelationSelectBuilder.BuildJoinSelect('tags', 'person_tags', 'tag_id', 'person_id'));
end;

procedure TTestRelationSelectBuilder.TestParamNames;
begin
  AssertEquals('person_id', TdRelationSelectBuilder.SelectParamName('person_id'));
end;

procedure TTestRelationSelectBuilder.TestBuildRejectsEmptyTable;
begin
  try
    TdRelationSelectBuilder.BuildSelect('', 'person_id');
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Table name must not be empty.', E.Message);
  end;
end;

procedure TTestRelationSelectBuilder.TestBuildRejectsEmptyKeyColumn;
begin
  try
    TdRelationSelectBuilder.BuildSelect('profiles', '');
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Key column must not be empty.', E.Message);
  end;
end;

procedure TTestRelationSelectBuilder.TestJoinSelectRejectsEmptyMappingTable;
begin
  try
    TdRelationSelectBuilder.BuildJoinSelect('tags', '', 'tag_id', 'person_id');
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Mapping table must not be empty.', E.Message);
  end;
end;

procedure TTestRelationSelectBuilder.TestBuildSelectIn;
begin
  AssertEquals('SELECT * FROM orders WHERE person_id IN (:person_id_0,:person_id_1,:person_id_2) ORDER BY id',
    TdRelationSelectBuilder.BuildSelectIn('orders', 'person_id', 3, True));
  AssertEquals('SELECT * FROM users WHERE id IN (:id_0,:id_1)',
    TdRelationSelectBuilder.BuildSelectIn('users', 'id', 2));
end;

procedure TTestRelationSelectBuilder.TestBuildSelectInSingleParam;
begin
  AssertEquals('SELECT * FROM orders WHERE person_id IN (:person_id_0)',
    TdRelationSelectBuilder.BuildSelectIn('orders', 'person_id', 1));
end;

procedure TTestRelationSelectBuilder.TestBuildJoinSelectIn;
begin
  AssertEquals('SELECT m.person_id AS d_owner_key, t.* FROM tags t INNER JOIN person_tags m ' +
    'ON t.id = m.tag_id WHERE m.person_id IN (:person_id_0,:person_id_1) ORDER BY t.id',
    TdRelationSelectBuilder.BuildJoinSelectIn('tags', 'person_tags', 'tag_id', 'person_id', 2));
end;

procedure TTestRelationSelectBuilder.TestSelectInParamName;
begin
  AssertEquals('person_id_0', TdRelationSelectBuilder.SelectInParamName('person_id', 0));
  AssertEquals('person_id_17', TdRelationSelectBuilder.SelectInParamName('person_id', 17));
end;

procedure TTestRelationSelectBuilder.TestBuildSelectInRejectsEmptyTable;
begin
  try
    TdRelationSelectBuilder.BuildSelectIn('', 'person_id', 1);
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Table name must not be empty.', E.Message);
  end;
end;

procedure TTestRelationSelectBuilder.TestBuildSelectInRejectsEmptyKeyColumn;
begin
  try
    TdRelationSelectBuilder.BuildSelectIn('orders', '', 1);
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Key column must not be empty.', E.Message);
  end;
end;

procedure TTestRelationSelectBuilder.TestBuildSelectInRejectsBadParamCount;
begin
  try
    TdRelationSelectBuilder.BuildSelectIn('orders', 'person_id', 0);
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Param count must be positive.', E.Message);
  end;
end;

procedure TTestRelationSelectBuilder.TestBuildJoinSelectInRejectsEmptyMappingTable;
begin
  try
    TdRelationSelectBuilder.BuildJoinSelectIn('tags', '', 'tag_id', 'person_id', 1);
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Mapping table must not be empty.', E.Message);
  end;
end;

procedure TTestRelationSelectBuilder.TestBuildJoinSelectInRejectsBadParamCount;
begin
  try
    TdRelationSelectBuilder.BuildJoinSelectIn('tags', 'person_tags', 'tag_id', 'person_id', -1);
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Param count must be positive.', E.Message);
  end;
end;

procedure TTestRelationSelectBuilder.TestJoinSelectRejectsEmptyLocalColumn;
begin
  try
    TdRelationSelectBuilder.BuildJoinSelect('tags', 'person_tags', 'tag_id', '');
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Local column must not be empty.', E.Message);
  end;
end;

procedure TTestRelationSelectBuilder.TestJoinSelectInRejectsEmptyLocalColumn;
begin
  try
    TdRelationSelectBuilder.BuildJoinSelectIn('tags', 'person_tags', 'tag_id', '', 1);
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Local column must not be empty.', E.Message);
  end;
end;

procedure TTestRelationSelectBuilder.TestJoinSelectRejectsNonPlainLocalColumn;
begin
  // the column reaches the SQL unquoted and names the bound parameter:
  // a space would end it and start something else
  try
    TdRelationSelectBuilder.BuildJoinSelect('tags', 'person_tags', 'tag_id', 'person id');
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Local column "person id" must be a plain identifier.', E.Message);
  end;
  try
    TdRelationSelectBuilder.BuildJoinSelect('tags', 'person_tags', 'tag_id', '''person_id''');
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Local column "''person_id''" must be a plain identifier.', E.Message);
  end;
  try
    TdRelationSelectBuilder.BuildJoinSelectIn('tags', 'person_tags', 'tag_id', '1st', 1);
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Local column "1st" must be a plain identifier.', E.Message);
  end;
end;

procedure TTestRelationSelectBuilder.TestJoinSelectVetsEveryIdentifier;
begin
  // every name of the join reaches the SQL unquoted: the plain
  // identifier rule covers the target table, the mapping table and the
  // foreign key, not only the local column - a builder called directly
  // refuses what the declaration vetting refuses
  try
    TdRelationSelectBuilder.BuildJoinSelect('my tags', 'person_tags', 'tag_id', 'person_id');
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Table name "my tags" must be a plain identifier.', E.Message);
  end;
  try
    TdRelationSelectBuilder.BuildJoinSelect('tags', 'person tags', 'tag_id', 'person_id');
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Mapping table "person tags" must be a plain identifier.', E.Message);
  end;
  try
    TdRelationSelectBuilder.BuildJoinSelect('tags', 'person_tags', 'tag id', 'person_id');
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Foreign key "tag id" must be a plain identifier.', E.Message);
  end;
  try
    TdRelationSelectBuilder.BuildJoinSelectIn('my tags', 'person_tags', 'tag_id', 'person_id', 1);
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Table name "my tags" must be a plain identifier.', E.Message);
  end;
  try
    TdRelationSelectBuilder.BuildJoinSelectIn('tags', 'person_tags', 'tag id', 'person_id', 1);
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Foreign key "tag id" must be a plain identifier.', E.Message);
  end;
end;

procedure TTestRelationSelectBuilder.TestBuildSelectVetsItsIdentifiers;
begin
  // the plain SELECTs interpolate the table and the key column the same
  // unquoted way
  try
    TdRelationSelectBuilder.BuildSelect('my profiles', 'id');
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Table name "my profiles" must be a plain identifier.', E.Message);
  end;
  try
    TdRelationSelectBuilder.BuildSelect('profiles', 'bad key');
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Key column "bad key" must be a plain identifier.', E.Message);
  end;
  try
    TdRelationSelectBuilder.BuildSelectIn('my profiles', 'id', 1);
    Fail('Expected exception');
  except
    on E: EdSqlBuilder do
      AssertEquals('Table name "my profiles" must be a plain identifier.', E.Message);
  end;
end;

{ TTestClassMetadata }

procedure TTestClassMetadata.SetUp;
begin
  inherited SetUp;
  TdMetadataRegistry.ClearRegistry;
  GMetaBuilds := 0;
  GMetaSlowBuilds := 0;
end;

procedure TTestClassMetadata.TearDown;
begin
  TdMetadataRegistry.ClearRegistry;
  inherited TearDown;
end;

procedure TTestClassMetadata.TestMetadataBuiltOncePerClass;
var
  People: array[0..999] of TMetaPerson;
  I: Integer;
begin
  // 1000 instances of one class share the metadata: ConfigureRelations
  // (the build counter) must run exactly once, on the first access
  for I := 0 to High(People) do
    People[I] := TMetaPerson.Create;
  try
    for I := 0 to High(People) do
    begin
      AssertNotNull('Relation map available for every instance', People[I].GetRelations);
      AssertFalse('Nothing loaded on a fresh instance', People[I].IsRelationLoaded('Orders'));
    end;
    AssertEquals('ConfigureRelations must run once per class', 1, GMetaBuilds);
  finally
    for I := 0 to High(People) do
      People[I].Free;
  end;
end;

procedure TTestClassMetadata.TestMetadataSharedAcrossInstances;
var
  P1, P2: TMetaPerson;
begin
  P1 := TMetaPerson.Create;
  P2 := TMetaPerson.Create;
  try
    AssertSame('Instances of one class share the relation map', P1.GetRelations, P2.GetRelations);
    AssertEquals('Relations configured by the recipe', 1, P1.GetRelations.Count);
  finally
    P2.Free;
    P1.Free;
  end;
end;

procedure TTestClassMetadata.TestLoadedStateIsPerInstance;
var
  P1, P2: TMetaPerson;
begin
  P1 := TMetaPerson.Create;
  P2 := TMetaPerson.Create;
  try
    AssertFalse(P1.IsRelationLoaded('Orders'));
    P1.MarkRelationLoaded('Orders');
    AssertTrue('Owner instance reports loaded', P1.IsRelationLoaded('Orders'));
    AssertFalse('Loaded state must not leak to another instance of the same class',
      P2.IsRelationLoaded('Orders'));
    // marking again is idempotent and matches names SameText-style, like
    // TdRelationList.FindByProperty does
    P1.MarkRelationLoaded('Orders');
    P1.MarkRelationLoaded('orders');
    AssertTrue(P1.IsRelationLoaded('Orders'));
  finally
    P2.Free;
    P1.Free;
  end;
end;

procedure TTestClassMetadata.TestClassMetadataProperties;
var
  Meta: TdClassMetadata;
begin
  Meta := TdMetadataRegistry.MetadataFor(TMetaPerson);
  AssertSame('Entity class round-trips', TMetaPerson, Meta.EntityClass);
  AssertEquals('Primary key defaults to the standard key', 1, Meta.PrimaryKeys.Count);
  AssertEquals('Primary key name', dDefaultPrimaryKeyName, Meta.PrimaryKeys[0]);
  // no table registered for TMetaPerson: GetTableNameForClass falls back
  // to the lowercased class name without the leading T
  AssertEquals('Table name falls back to the mangled class name', 'metaperson', Meta.TableName);
  AssertEquals('Relation map filled from ConfigureRelations', 1, Meta.Relations.Count);
  AssertEquals('Relation property name', 'Orders', Meta.Relations[0].PropertyName);
end;

procedure TTestClassMetadata.TestClearRegistry;
begin
  TdMetadataRegistry.MetadataFor(TMetaPerson);
  AssertEquals('Built on first access', 1, GMetaBuilds);

  TdMetadataRegistry.ClearRegistry;
  // The rebuilt object may well land on the address of the freed one, so
  // the build counter - not the pointer - tells a rebuild apart
  TdMetadataRegistry.MetadataFor(TMetaPerson);
  AssertEquals('ConfigureRelations runs again after the clear', 2, GMetaBuilds);
end;

procedure TTestClassMetadata.TestMetadataRejectsNonRelationalClass;
begin
  try
    TdMetadataRegistry.MetadataFor(TObject);
    Fail('MetadataFor must reject a class outside the TdRelationalEntity hierarchy');
  except
    on E: EdOpf do
      AssertTrue('Expected the relations error', Pos('TdRelationalEntity', E.Message) > 0);
  end;
end;

procedure TTestClassMetadata.TestSameShortNameClassesKeepOwnMetadata;
var
  A, B: TdClassMetadata;
  EntityA: test_clash_unit_a.TClashEntity;
  EntityB: test_clash_unit_b.TClashEntity;
begin
  // The premise: two distinct classes sharing one short class name
  AssertEquals('Premise: same short class name',
    test_clash_unit_a.TClashEntity.ClassName, test_clash_unit_b.TClashEntity.ClassName);
  AssertTrue('Premise: distinct classes',
    TClass(test_clash_unit_a.TClashEntity) <> TClass(test_clash_unit_b.TClashEntity));

  A := TdMetadataRegistry.MetadataFor(test_clash_unit_a.TClashEntity);
  B := TdMetadataRegistry.MetadataFor(test_clash_unit_b.TClashEntity);
  AssertNotSame('Classes are keyed by identity, not by class name', A, B);
  AssertEquals('The first class keeps its own relation', 'FromA', A.Relations[0].PropertyName);
  AssertEquals('The second class keeps its own relation', 'FromB', B.Relations[0].PropertyName);
  AssertSame('Lookup stays stable for the first class',
    A, TdMetadataRegistry.MetadataFor(test_clash_unit_a.TClashEntity));
  AssertSame('Lookup stays stable for the second class',
    B, TdMetadataRegistry.MetadataFor(test_clash_unit_b.TClashEntity));

  // instances resolve the map of their own class
  EntityA := test_clash_unit_a.TClashEntity.Create;
  EntityB := test_clash_unit_b.TClashEntity.Create;
  try
    AssertSame('Instance of the first class', A.Relations, EntityA.GetRelations);
    AssertSame('Instance of the second class', B.Relations, EntityB.GetRelations);
  finally
    EntityB.Free;
    EntityA.Free;
  end;
end;

procedure TTestClassMetadata.TestSameShortNameClassesKeepOwnTableName;
begin
  // The table name of the metadata is resolved per class as well: two
  // classes of one short name registered with different tables keep them
  RegisterEntityTable(test_clash_unit_a.TClashEntity, 'clash_a_table');
  RegisterEntityTable(test_clash_unit_b.TClashEntity, 'clash_b_table');
  try
    AssertEquals('The first class'' metadata names its own table', 'clash_a_table',
      TdMetadataRegistry.MetadataFor(test_clash_unit_a.TClashEntity).TableName);
    AssertEquals('The second class'' metadata names its own table', 'clash_b_table',
      TdMetadataRegistry.MetadataFor(test_clash_unit_b.TClashEntity).TableName);
  finally
    TdTableRegistry.ClearRegistry;
  end;
end;

procedure TTestClassMetadata.TestCircularRecipeDependencyIsReported;
const
  CycleError = 'Circular relation metadata';
begin
  // A's recipe resolves B's metadata and B's recipe resolves A's: the
  // second request for A must be reported, not built again (and again)
  try
    TdMetadataRegistry.MetadataFor(TCycleA);
    Fail('A circular ConfigureRelations dependency must be reported');
  except
    on E: EdOpf do
      AssertTrue('Expected the circular metadata error, got: ' + E.Message,
        Pos(CycleError, E.Message) > 0);
  end;

  // nothing half-built was left behind: the other entry point is reported
  // the same way, and a healthy class still builds
  try
    TdMetadataRegistry.MetadataFor(TCycleB);
    Fail('A circular ConfigureRelations dependency must be reported from either side');
  except
    on E: EdOpf do
      AssertTrue('Expected the circular metadata error, got: ' + E.Message,
        Pos(CycleError, E.Message) > 0);
  end;
  AssertEquals('Unrelated classes still build their metadata', 1,
    TdMetadataRegistry.MetadataFor(TMetaPerson).Relations.Count);
end;

procedure TTestClassMetadata.TestLongDependencyChainIsBuilt;
begin
  // The recipe of every chain link resolves the metadata of the next one,
  // so asking for the first link nests a build per link: a chain longer
  // than any fixed nesting limit is acyclic and must be built completely
  GChainBuilds := 0;
  TdMetadataRegistry.MetadataFor(TChainLink40);
  AssertEquals('Every link of the chain, and its end, was built', 41, GChainBuilds);

  // the links built on the way down are registered: nothing is built again
  TdMetadataRegistry.MetadataFor(TChainLink01);
  TdMetadataRegistry.MetadataFor(TChainEnd);
  AssertEquals('The links built by the chain stay registered', 41, GChainBuilds);
end;

procedure TTestClassMetadata.TestConcurrentFirstAccessBuildsOnce;
const
  ThreadCount = 8;
var
  Threads: array[0..ThreadCount - 1] of TMetaBuildThread;
  Shared: TdRelationList;
  I: Integer;
begin
  // Eight threads hit the same unregistered class at the same moment. The
  // recipe of TMetaSlowPerson stays in progress for a while, so without a
  // serialised build every thread would run it; with the lock it runs
  // once and every thread ends up with the same relation map
  GThreadsStarted := 0;
  GThreadsReleased := 0;
  for I := 0 to ThreadCount - 1 do
    Threads[I] := TMetaBuildThread.Create(True);
  for I := 0 to ThreadCount - 1 do
    Threads[I].Start;
  // wait until every thread is lined up, then release them together
  while InterlockedCompareExchange(GThreadsStarted, 0, 0) < ThreadCount do
    Sleep(1);
  InterlockedExchange(GThreadsReleased, 1);

  Shared := TdMetadataRegistry.MetadataFor(TMetaSlowPerson).Relations;
  for I := 0 to ThreadCount - 1 do
  begin
    Threads[I].WaitFor;
    AssertTrue('Thread ' + IntToStr(I) + ' saw one consistent relation map', Threads[I].Consistent);
    Threads[I].Free;
  end;
  AssertEquals('ConfigureRelations runs once even under concurrent first access', 1, GMetaSlowBuilds);
  AssertEquals('The shared map holds the single declared relation', 1, Shared.Count);
end;

procedure TTestClassMetadata.TestConstructorRegisteredRelationsDoNotGrow;
var
  Entities: array[0..49] of TCtorEntity;
  Published: TdRelationList;
  Orders, Owner: TdRelationInfo;
  I: Integer;
begin
  // A legacy entity registering its relations in its constructor must not
  // grow the shared class map on every construction - nor replace the
  // published declarations: a loader on another thread may hold them
  Published := TdMetadataRegistry.MetadataFor(TCtorEntity).Relations;
  Orders := Published.FindByProperty('Orders');
  Owner := Published.FindByProperty('Owner');
  AssertNotNull('Orders declared', Orders);
  AssertNotNull('Owner declared', Owner);

  for I := 0 to High(Entities) do
    Entities[I] := TCtorEntity.Create;
  try
    for I := 0 to High(Entities) do
    begin
      AssertSame('Every instance resolves the published map', Published, Entities[I].GetRelations);
      AssertEquals('One set of declarations regardless of the instance count', 2,
        Entities[I].GetRelations.Count);
    end;
    // the repeated constructor declarations left the published objects alone
    AssertSame('Orders declaration kept', Orders, Published.FindByProperty('Orders'));
    AssertSame('Owner declaration kept', Owner, Published.FindByProperty('Owner'));
  finally
    for I := 0 to High(Entities) do
      Entities[I].Free;
  end;
end;

procedure TTestClassMetadata.TestUnloadRelationResetsState;
var
  Person: TMetaPerson;
  Orders: TObjectList;
begin
  Person := TMetaPerson.Create;
  try
    Orders := TObjectList.Create(True);
    Person.SetRelationValue('Orders', Orders);
    Person.MarkRelationLoaded('Orders');
    AssertTrue('Loaded before the unload', Person.IsRelationLoaded('Orders'));
    AssertSame('Cached before the unload', Orders, Person.GetRelationValue('Orders'));

    Person.UnloadRelation('Orders');
    AssertFalse('The loaded flag is cleared', Person.IsRelationLoaded('Orders'));
    AssertNull('The cached value is dropped', Person.GetRelationValue('Orders'));

    // unknown and already unloaded names are harmless
    Person.UnloadRelation('Orders');
    Person.UnloadRelation('Unknown');
  finally
    Person.Free;
  end;
end;

initialization
  RegisterTest(TTestRelationInfo);
  RegisterTest(TTestRelationList);
  RegisterTest(TTestRelationalEntity);
  RegisterTest(TTestClassMetadata);
  RegisterTest(TTestRelationSelectBuilder);

end.
