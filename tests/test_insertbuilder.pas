unit test_insertbuilder;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, dsqlbuilder;

type
  { TPerson }
  TPerson = class(TObject)
  private
    FId: Int64;
    FName: string;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TPersonTable }
  TPersonTable = class(specialize TdGTable<TPerson>)
  public
    constructor Create; override;
  end;

  { TNameOnly - publishes no key: the relation write builder refuses its
    UPDATE/DELETE, the WHERE cannot carry a key value }
  TNameOnly = class(TObject)
  private
    FName: string;
  published
    property Name: string read FName write FName;
  end;

  { TWithObject - publishes an object property besides the scalars: the
    property has no column of its own, the statement must leave it out }
  TWithObject = class(TObject)
  private
    FId: Int64;
    FName: string;
    FRef: TObject;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property Ref: TObject read FRef write FRef;
  end;

  { TTestInsertBuilder }
  TTestInsertBuilder = class(TTestCase)
  published
    procedure TestMakeFields;
    procedure TestIgnoredFieldsRejected;
    procedure TestNoFieldsRejected;
    procedure TestBuildRejectsEmptyFields;
  end;

  { TTestRelationWriteBuilder - goldens of the class-driven write
    statements the relation saves go over }
  TTestRelationWriteBuilder = class(TTestCase)
  private
    function PersonPks: TStringList;
  published
    procedure TestInsertSqlWithoutKeys;
    procedure TestInsertSqlWithKeys;
    procedure TestQuotedColumnSql;
    procedure TestUpdateSql;
    procedure TestDeleteSql;
    procedure TestUnpublishedKeyRefused;
    procedure TestObjectPropertyStaysOut;
  end;

implementation

constructor TPersonTable.Create;
begin
  inherited Create;
  Name := 'person';
end;

procedure TTestInsertBuilder.TestMakeFields;
var
  table: TPersonTable;
  fields, params: string;
begin
  table := TPersonTable.Create;
  try
    specialize TdGInsertBuilder<TPersonTable>.MakeFields(table, fields, params, True);
    AssertEquals('name', fields);
    AssertEquals(':name', params);
  finally
    table.Free;
  end;
end;

procedure TTestInsertBuilder.TestIgnoredFieldsRejected;
var
  table: TPersonTable;
  fields, params: string;
begin
  // All published properties are ignored: there is nothing to select or
  // write, so the builders must reject the configuration outright
  // instead of assembling invalid SQL.
  table := TPersonTable.Create;
  try
    table.IgnoredFields.Add('Id');
    table.IgnoredFields.Add('Name');
    try
      specialize TdGSelectBuilder<TPersonTable>.MakeFields(table, fields, True);
      Fail('Expected exception');
    except
      on E: EdSqlBuilder do
        AssertEquals('Field list must not be empty.', E.Message);
    end;
    try
      specialize TdGInsertBuilder<TPersonTable>.MakeFields(table, fields, params, True);
      Fail('Expected exception');
    except
      on E: EdSqlBuilder do
        AssertEquals('Field list must not be empty.', E.Message);
    end;
    try
      specialize TdGUpdateBuilder<TPersonTable>.MakeFields(table, fields, params, True);
      Fail('Expected exception');
    except
      on E: EdSqlBuilder do
        AssertEquals('Field list must not be empty.', E.Message);
    end;
    // PK conditions are kept even when the PK field is ignored, so the
    // delete builder still has a usable condition list.
    specialize TdGDeleteBuilder<TPersonTable>.MakeParams(table, params, True);
    AssertEquals('id = :id', params);
  finally
    table.Free;
  end;
end;

procedure TTestInsertBuilder.TestNoFieldsRejected;
var
  table: TPersonTable;
  fields, params: string;
begin
  // No primary keys and all fields ignored: every builder must reject
  // the configuration instead of raising on negative SetLength.
  table := TPersonTable.Create;
  try
    table.PrimaryKeys.Clear;
    table.IgnoredFields.Add('Id');
    table.IgnoredFields.Add('Name');
    try
      specialize TdGSelectBuilder<TPersonTable>.MakeFields(table, fields, True);
      Fail('Expected exception');
    except
      on E: EdSqlBuilder do
        AssertEquals('Field list must not be empty.', E.Message);
    end;
    try
      specialize TdGInsertBuilder<TPersonTable>.MakeFields(table, fields, params, True);
      Fail('Expected exception');
    except
      on E: EdSqlBuilder do
        AssertEquals('Field list must not be empty.', E.Message);
    end;
    try
      specialize TdGUpdateBuilder<TPersonTable>.MakeFields(table, fields, params, True);
      Fail('Expected exception');
    except
      on E: EdSqlBuilder do
        AssertEquals('Field list must not be empty.', E.Message);
    end;
    try
      specialize TdGDeleteBuilder<TPersonTable>.MakeParams(table, params, True);
      Fail('Expected exception');
    except
      on E: EdSqlBuilder do
        AssertEquals('Condition list must not be empty.', E.Message);
    end;
  finally
    table.Free;
  end;
end;

procedure TTestInsertBuilder.TestBuildRejectsEmptyFields;
var
  table: TPersonTable;
  B: specialize TdGSelectBuilder<TPersonTable>;
  sql: string;
begin
  // Build must never emit invalid SQL like 'SELECT  FROM person'.
  table := TPersonTable.Create;
  B := specialize TdGSelectBuilder<TPersonTable>.Create(nil);
  try
    table.IgnoredFields.Add('Id');
    table.IgnoredFields.Add('Name');
    B.SetTable(table);
    try
      B.Build(sql, True);
      Fail('Expected exception');
    except
      on E: EdSqlBuilder do
        AssertEquals('Field list must not be empty.', E.Message);
    end;
  finally
    B.Free;
    table.Free;
  end;
end;

{ TTestRelationWriteBuilder }

function TTestRelationWriteBuilder.PersonPks: TStringList;
begin
  Result := TStringList.Create;
  Result.Add('Id');
end;

procedure TTestRelationWriteBuilder.TestInsertSqlWithoutKeys;
var
  Pks: TStringList;
begin
  // the generated-key insert: the primary keys stay out, the key comes
  // back through GetLastInsertId (the Add-path shape)
  Pks := PersonPks;
  try
    AssertEquals('INSERT INTO person (name) VALUES (:name)',
      TdRelationWriteBuilder.InsertSql(TPerson, 'person', Pks, True));
  finally
    Pks.Free;
  end;
end;

procedure TTestRelationWriteBuilder.TestInsertSqlWithKeys;
var
  Pks: TStringList;
begin
  Pks := PersonPks;
  try
    AssertEquals('INSERT INTO person (id, name) VALUES (:id, :name)',
      TdRelationWriteBuilder.InsertSql(TPerson, 'person', Pks, False));
  finally
    Pks.Free;
  end;
end;

procedure TTestRelationWriteBuilder.TestQuotedColumnSql;
var
  Pks: TStringList;
begin
  // the OPF's FieldQuote reaches the class-driven statements: a
  // reserved-word column survives the relation writes exactly like it
  // survives the typed ones ('' keeps the names bare, the shape above)
  Pks := PersonPks;
  try
    AssertEquals('INSERT INTO person ("id", "name") VALUES (:id, :name)',
      TdRelationWriteBuilder.InsertSql(TPerson, 'person', Pks, False, '"'));
    AssertEquals('UPDATE person SET "name" = :name WHERE "id" = :id',
      TdRelationWriteBuilder.UpdateSql(TPerson, 'person', Pks, True, '"'));
    AssertEquals('DELETE FROM person WHERE "id" = :id',
      TdRelationWriteBuilder.DeleteSql(TPerson, 'person', Pks, '"'));
  finally
    Pks.Free;
  end;
end;

procedure TTestRelationWriteBuilder.TestUpdateSql;
var
  Pks: TStringList;
begin
  // the dirty-update shape: the keys leave the SET and build the WHERE,
  // exactly like the typed Modify writes
  Pks := PersonPks;
  try
    AssertEquals('UPDATE person SET name = :name WHERE id = :id',
      TdRelationWriteBuilder.UpdateSql(TPerson, 'person', Pks, True));
  finally
    Pks.Free;
  end;
end;

procedure TTestRelationWriteBuilder.TestDeleteSql;
var
  Pks: TStringList;
begin
  Pks := PersonPks;
  try
    AssertEquals('DELETE FROM person WHERE id = :id',
      TdRelationWriteBuilder.DeleteSql(TPerson, 'person', Pks));
  finally
    Pks.Free;
  end;
end;

procedure TTestRelationWriteBuilder.TestUnpublishedKeyRefused;
var
  Pks: TStringList;
begin
  // a key component the class does not publish cannot carry its value:
  // the WHERE would update by the remaining components alone, refused
  // like the eager loader refuses a partially published composite key
  Pks := TStringList.Create;
  try
    Pks.Add('Id');
    try
      TdRelationWriteBuilder.UpdateSql(TNameOnly, 'nameonly', Pks, True);
      Fail('an unpublished key must be refused');
    except
      on E: EdSqlBuilder do
        AssertEquals('Condition list must not be empty.', E.Message);
    end;
    try
      TdRelationWriteBuilder.DeleteSql(TNameOnly, 'nameonly', Pks);
      Fail('an unpublished key must be refused');
    except
      on E: EdSqlBuilder do
        AssertEquals('Condition list must not be empty.', E.Message);
    end;
  finally
    Pks.Free;
  end;
end;

procedure TTestRelationWriteBuilder.TestObjectPropertyStaysOut;
var
  Pks: TStringList;
begin
  // a published object property has no column of its own: the snapshot
  // and the parameter fill skip it, and the statement used to carry a
  // column for it anyway - an entity publishing one failed its relation
  // write on the unknown column (the key keeps its WHERE entry all the
  // same)
  Pks := PersonPks;
  try
    AssertEquals('INSERT INTO person (id, name) VALUES (:id, :name)',
      TdRelationWriteBuilder.InsertSql(TWithObject, 'person', Pks, False));
    AssertEquals('UPDATE person SET name = :name WHERE id = :id',
      TdRelationWriteBuilder.UpdateSql(TWithObject, 'person', Pks, True));
    AssertEquals('DELETE FROM person WHERE id = :id',
      TdRelationWriteBuilder.DeleteSql(TWithObject, 'person', Pks));
  finally
    Pks.Free;
  end;
end;

initialization
  RegisterTest(TTestInsertBuilder);
  RegisterTest(TTestRelationWriteBuilder);
end.

