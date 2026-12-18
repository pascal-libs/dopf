unit test_readme;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpfRelations, SysUtils, readme_relations;

type
  { TTestReadme - the code of the README that lives in the repository:
    readme_relations holds the Relations block word for word }
  TTestReadme = class(TTestCase)
  published
    procedure TestRelationsBlockDeclaresWhatTheReadmeSays;
  end;

implementation

procedure TTestReadme.TestRelationsBlockDeclaresWhatTheReadmeSays;
var
  Relations: TdRelationList;
  R: TdRelationInfo;
begin
  // The README's Relations block is part of the test project, so it
  // compiles against the API - and its metadata must be what the text
  // says: the parameter sides of each relation kind
  Relations := TdMetadataRegistry.RelationsOf(readme_relations.TPerson);
  AssertEquals('the person declares three relations', 3, Relations.Count);

  R := Relations.FindByProperty('Orders');
  AssertNotNull('Orders declared', R);
  AssertTrue('HasMany(''Orders'', TOrder, ''orders'', ''person_id'', ''id'')',
    (R.RelationType = rtOneToMany) and
    (R.TargetClass = readme_relations.TOrder) and
    SameText(R.TargetTableName, 'orders') and
    SameText(R.ForeignKey, 'person_id') and SameText(R.LocalKey, 'id'));

  R := Relations.FindByProperty('Profile');
  AssertNotNull('Profile declared', R);
  AssertTrue('HasOne(''Profile'', TProfile, ''profiles'', ''person_id'', ''id'')',
    (R.RelationType = rtOneToOne) and
    (R.TargetClass = readme_relations.TProfile) and
    SameText(R.TargetTableName, 'profiles') and
    SameText(R.ForeignKey, 'person_id') and SameText(R.LocalKey, 'id'));

  R := Relations.FindByProperty('Tags');
  AssertNotNull('Tags declared', R);
  AssertTrue(
    'BelongsToMany(''Tags'', TTag, ''tags'', ''person_tags'', ''tag_id'', ''person_id'', ''id'')',
    (R.RelationType = rtManyToMany) and
    (R.TargetClass = readme_relations.TTag) and
    SameText(R.TargetTableName, 'tags') and
    SameText(R.MappingTable, 'person_tags') and
    SameText(R.ForeignKey, 'tag_id') and
    SameText(R.LocalColumn, 'person_id') and SameText(R.LocalKey, 'id'));

  Relations := TdMetadataRegistry.RelationsOf(readme_relations.TOrder);
  AssertEquals('the order declares one relation', 1, Relations.Count);
  R := Relations.FindByProperty('Person');
  AssertNotNull('Person declared', R);
  AssertTrue('BelongsTo(''Person'', TPerson, ''person'', ''id'', ''person_id'')',
    (R.RelationType = rtManyToOne) and
    (R.TargetClass = readme_relations.TPerson) and
    SameText(R.TargetTableName, 'person') and
    SameText(R.ForeignKey, 'id') and SameText(R.LocalKey, 'person_id'));

  // the two targets declare nothing of their own
  AssertEquals('the profile declares no relation', 0,
    TdMetadataRegistry.RelationsOf(readme_relations.TProfile).Count);
  AssertEquals('the tag declares no relation', 0,
    TdMetadataRegistry.RelationsOf(readme_relations.TTag).Count);
end;

initialization
  RegisterTest(TTestReadme);
end.
