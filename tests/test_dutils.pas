unit test_dutils;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dutils, dNullable, DB, Classes;

type
  { TNullableNote - a published nullable string, the snapshot fixture }
  TNullableNote = class(TPersistent)
  private
    FNote: TdNullableStr;
    function GetNote: TdNullableStr;
  public
    destructor Destroy; override;
  published
    property Note: TdNullableStr read GetNote;
  end;

  TTestDUtils = class(TTestCase)
  published
    procedure TestParameterizeSQLNilParams;
    procedure TestParameterizeSQLTokenBoundary;
    procedure TestGetFieldsNilObject;
    procedure TestSetFieldsNilObject;
    procedure TestGetParamsNilObject;
    procedure TestSetParamsNilObject;
    procedure TestSnapshotNullableStateDistinct;
  end;

implementation

uses
  dClasses
  ;

procedure TTestDUtils.TestParameterizeSQLNilParams;
var
  S: string;
begin
  S := 'select * from t where id=:id';
  try
    dParameterizeSQL(S, nil);
    Fail('Expected exception');
  except
    on E: EdException do ;
  end;
end;

procedure TTestDUtils.TestParameterizeSQLTokenBoundary;
var
  S: string;
  P: TParams;
begin
  // A parameter whose name is a prefix of another (:user vs :username) must
  // be replaced only on token boundaries.
  P := TParams.Create(nil);
  try
    P.CreateParam(ftInteger, 'user', ptInput).AsInteger := 42;
    S := 'select * from t where user_name=:username and user_id=:user';
    dParameterizeSQL(S, P);
    AssertEquals('select * from t where user_name=:username and user_id=42', S);
  finally
    P.Free;
  end;
end;

procedure TTestDUtils.TestGetFieldsNilObject;
begin
  try
    dGetFields(nil, nil);
    Fail('Expected exception');
  except
    on E: EdException do ;
  end;
end;

procedure TTestDUtils.TestSetFieldsNilObject;
begin
  try
    dSetFields(nil, nil);
    Fail('Expected exception');
  except
    on E: EdException do ;
  end;
end;

procedure TTestDUtils.TestGetParamsNilObject;
begin
  try
    dGetParams(nil, nil);
    Fail('Expected exception');
  except
    on E: EdException do ;
  end;
end;

procedure TTestDUtils.TestSetParamsNilObject;
begin
  try
    dSetParams(nil, nil);
    Fail('Expected exception');
  except
    on E: EdException do ;
  end;
end;

function TNullableNote.GetNote: TdNullableStr;
begin
  // the getter creates the wrapper, like the mapping does
  if FNote = nil then
    FNote := TdNullableStr.Create;
  Result := FNote;
end;

destructor TNullableNote.Destroy;
begin
  FNote.Free;
  inherited Destroy;
end;

procedure TTestDUtils.TestSnapshotNullableStateDistinct;
var
  O: TNullableNote;
  NullSnap: string;
begin
  // SQL NULL and a value that reads 'null' (or 'nil', 'unsupported')
  // are different column states: the dirty check must not see them as
  // equal, whatever text the payload carries
  O := TNullableNote.Create;
  try
    NullSnap := dSnapshotValues(O); // HasValue=False
    O.Note.Value := 'null';
    AssertTrue('a NULL and the text null must differ',
      dSnapshotValues(O) <> NullSnap);
    O.Note.Clear;
    NullSnap := dSnapshotValues(O);
    O.Note.Value := 'nil';
    AssertTrue('a NULL and the text nil must differ',
      dSnapshotValues(O) <> NullSnap);
    O.Note.Clear;
    NullSnap := dSnapshotValues(O);
    O.Note.Value := 'unsupported';
    AssertTrue('a NULL and the text unsupported must differ',
      dSnapshotValues(O) <> NullSnap);
  finally
    O.Free;
  end;
end;

initialization
  RegisterTest(TTestDUtils);
end.
