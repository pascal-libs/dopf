(*
  Реестр таблиц - позволяет связать класс с именем таблицы
*)

unit dOpfTableRegistry;

{$i dopf.inc}

interface

uses
  dClasses, Classes, SysUtils;

type
  { TdTableRegistry - the register of correspondence of classes and tables.
    Registrations are keyed by the class itself: two classes of different
    units may share a short class name, each keeps its own table. }
  TdTableRegistry = class(TdObject)
  private
    FClasses: TList;         // the registered classes, by identity
    FTableNames: TStrings;   // the table name of FClasses[I]
    class var FInstance: TdTableRegistry;
    procedure Clear;
    // Position of AClass among the registered classes, -1 when absent
    function IndexOfClass(AClass: TClass): Integer;
  public
    constructor Create;
    destructor Destroy; override;

    class function Instance: TdTableRegistry;
    class procedure RegisterTable(AClass: TClass; const ATableName: string);
    class function GetTableName(AClass: TClass): string;
    class function IsRegistered(AClass: TClass): Boolean;
    class procedure ClearRegistry;

    procedure RegisterClass(aClass: TClass; const aTableName: string);
    function GetTableForClass(AClass: TClass): string;
    function HasClass(AClass: TClass): Boolean;
  end;

  { A macro for convenient registration of tables }
procedure RegisterEntityTable(AClass: TClass; const ATableName: string);

function GetTableNameForClass(AClass: TClass): string;

implementation

{ TdTableRegistry }

procedure TdTableRegistry.Clear;
begin
  FreeAndNil(FInstance);
end;

constructor TdTableRegistry.Create;
begin
  inherited Create;
  FClasses := TList.Create;
  FTableNames := TStringList.Create;
end;

destructor TdTableRegistry.Destroy;
begin
  FTableNames.Free;
  FClasses.Free;
  inherited Destroy;
end;

class function TdTableRegistry.Instance: TdTableRegistry;
begin
  if not Assigned(FInstance) then
    FInstance := TdTableRegistry.Create;
  Result := FInstance;
end;

class procedure TdTableRegistry.RegisterTable(AClass: TClass; const ATableName: string);
begin
  Instance.RegisterClass(AClass, ATableName);
end;

class function TdTableRegistry.GetTableName(AClass: TClass): string;
begin
  Result := Instance.GetTableForClass(AClass);
  if Result.IsEmpty then
  begin
    Result := LowerCase(AClass.ClassName); // fallback to class name
    Result := Copy(Result, 2, Length(Result) - 1);
  end;
end;

class function TdTableRegistry.IsRegistered(AClass: TClass): Boolean;
begin
  Result := Instance.HasClass(AClass);
end;

class procedure TdTableRegistry.ClearRegistry;
begin
  Instance.Clear;
end;

function TdTableRegistry.IndexOfClass(AClass: TClass): Integer;
begin
  Result := FClasses.IndexOf(Pointer(AClass));
end;

procedure TdTableRegistry.RegisterClass(aClass: TClass; const aTableName: string);
var
  aIndex: Integer;
begin
  aIndex := IndexOfClass(aClass);
  if aIndex < 0 then
  begin
    FClasses.Add(Pointer(aClass));
    FTableNames.Add(aTableName); // an empty name is a registration as well
  end
  else
    FTableNames[aIndex] := aTableName;
end;

function TdTableRegistry.GetTableForClass(AClass: TClass): string;
var
  Index: Integer;
begin
  Index := IndexOfClass(AClass);
  if Index >= 0 then
    Result := FTableNames[Index]
  else
    Result := '';
end;

function TdTableRegistry.HasClass(AClass: TClass): Boolean;
begin
  Result := IndexOfClass(AClass) >= 0;
end;

{ Global functions for convenience }

procedure RegisterEntityTable(AClass: TClass; const ATableName: string);
begin
  TdTableRegistry.RegisterTable(AClass, ATableName);
end;

function GetTableNameForClass(AClass: TClass): string;
begin
  Result := TdTableRegistry.GetTableName(AClass);
  if Result.IsEmpty then
  begin
    Result:=LowerCase(AClass.ClassName);
    Result := Copy(Result, 2, Length(Result) - 1); // fallback
  end;
end;

initialization

finalization
  TdTableRegistry.FInstance.Free;

end.
