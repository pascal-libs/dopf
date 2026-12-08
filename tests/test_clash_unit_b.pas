unit test_clash_unit_b;

{$mode objfpc}{$H+}

interface

uses
  dOpfRelations;

type
  { TClashEntity - deliberately shares its short class name with
    test_clash_unit_a.TClashEntity: the metadata registry must tell the
    two classes apart by identity, not by class name }
  TClashEntity = class(TdRelationalEntity)
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
  end;

implementation

procedure TClashEntity.ConfigureRelations(ARelations: TdRelationList);
begin
  HasMany('FromB', TClashEntity, 'clash_b', 'owner_id');
end;

end.
