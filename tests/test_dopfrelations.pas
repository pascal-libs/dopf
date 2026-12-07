unit test_dOpfRelations;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpfRelations, dSqlBuilder, Classes, SysUtils, fgl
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

  { Test classes }
  TTestRelationInfo = class(TTestCase)
  published
    procedure TestCreate;
    procedure TestProperties;
  end;

  TTestRelationList = class(TTestCase)
  published
    procedure TestFindByProperty;
    procedure TestAddRelation;
  end;

  TTestRelationalEntity = class(TTestCase)
  published
    procedure TestImplementsInterface;
    procedure TestConfigureRelations;
    procedure TestRelationSetupMethods;
    procedure TestRelationValueStorage;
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
  end;

implementation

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
    AssertFalse('Should not be loaded initially', RelInfo.Loaded);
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

    RelInfo.Loaded := True;
    AssertTrue('Loaded status changed', RelInfo.Loaded);
  finally
    RelInfo.Free;
  end;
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
  Person: TTestPerson;
  Relations: TdRelationList;
  RelInfo: TdRelationInfo;
begin
  Person := TTestPerson.Create;
  try
    Relations := Person.GetRelations;
    Relations.Clear; // Clear automatically created relations

    // Test HasOne
    Person.HasOne('Profile', TTestPerson, 'persons', 'person_id');
    AssertEquals('Should have one relation after HasOne', 1, Relations.Count);
    RelInfo := Relations[0];
    AssertEquals('HasOne relation type', Ord(rtOneToOne), Ord(RelInfo.RelationType));

    // Test HasMany
    Person.HasMany('Orders', TTestOrder, 'orders', 'person_id');
    AssertEquals('Should have two relations after HasMany', 2, Relations.Count);
    RelInfo := Relations[1];
    AssertEquals('HasMany relation type', Ord(rtOneToMany), Ord(RelInfo.RelationType));

    // Test BelongsTo
    Person.BelongsTo('Company', TTestPerson, 'persons', 'company_id');
    AssertEquals('Should have three relations after BelongsTo', 3, Relations.Count);
    RelInfo := Relations[2];
    AssertEquals('BelongsTo relation type', Ord(rtManyToOne), Ord(RelInfo.RelationType));

    // Test BelongsToMany
    Person.BelongsToMany('Tags', TTestOrder, 'tags', 'person_tags', 'tag_id', 'person_id');
    AssertEquals('Should have four relations after BelongsToMany', 4, Relations.Count);
    RelInfo := Relations[3];
    AssertEquals('BelongsToMany relation type', Ord(rtManyToMany), Ord(RelInfo.RelationType));
    AssertEquals('Mapping table', 'person_tags', RelInfo.MappingTable);
  finally
    Person.Free;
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
    'WHERE m.person_id_id = :person_id_id ORDER BY t.id',
    TdRelationSelectBuilder.BuildJoinSelect('tags', 'person_tags', 'tag_id', 'person_id'));
end;

procedure TTestRelationSelectBuilder.TestParamNames;
begin
  AssertEquals('person_id', TdRelationSelectBuilder.SelectParamName('person_id'));
  AssertEquals('person_id_id', TdRelationSelectBuilder.JoinParamName('person_id'));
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
  AssertEquals('SELECT t.*, m.person_id_id AS d_owner_key FROM tags t INNER JOIN person_tags m ' +
    'ON t.id = m.tag_id WHERE m.person_id_id IN (:person_id_id_0,:person_id_id_1) ORDER BY t.id',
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

initialization
  RegisterTest(TTestRelationInfo);
  RegisterTest(TTestRelationList);
  RegisterTest(TTestRelationalEntity);
  RegisterTest(TTestRelationSelectBuilder);

end.
