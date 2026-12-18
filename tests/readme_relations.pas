unit readme_relations;

{ The "Relations" code of the README, kept compiling: its type block is
  the interface of this unit and its ConfigureRelations bodies the
  implementation, word for word. Change both together. TTestReadme
  (test_readme.pas) checks what the declarations mean. }

{$mode objfpc}{$H+}

interface

uses
  dOpfRelations;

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

implementation

procedure TPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  // HasOne/HasMany: the foreign key names the column of the TARGET table
  // that holds the owner key (orders.person_id), the local key names the
  // key property of THIS entity (id)
  HasMany('Orders', TOrder, 'orders', 'person_id', 'id');
  HasOne('Profile', TProfile, 'profiles', 'person_id', 'id');

  // BelongsToMany joins a mapping table; its columns are named by the
  // declaration - AForeignKey is the column the target joins on
  // (person_tags.tag_id), ALocalColumn the one carrying the owner key
  // (person_tags.person_id), ALocalKey the key property of THIS entity
  // whose value binds to it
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

end.
