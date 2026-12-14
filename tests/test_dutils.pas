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

  { TUtf8Row - a published string, the UseUtf8 fixture }
  TUtf8Row = class(TPersistent)
  private
    FName: string;
  published
    property Name: string read FName write FName;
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
    procedure TestUseUtf8StringFieldRoundTrip;
        procedure TestUseUtf8StringParamRoundTrip;
  end;

implementation

uses
  dClasses, memds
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

procedure TTestDUtils.TestUseUtf8StringFieldRoundTrip;
var
  A, B: TUtf8Row;
  DS: TMemDataset;
  Decoded: string;
begin
  // UseUtf8=True maps strings at the boundary: the write runs the
  // property through UTF8Decode into the field, the read runs the field
  // through UTF8Encode into the property. The field carries the decoded
  // text as a plain string - the system default code page - and the
  // UTF-8 property comes back out of it
  A := TUtf8Row.Create;
  B := TUtf8Row.Create;
  DS := TMemDataset.Create(nil);
  try
    DS.FieldDefs.Add('name', ftString, 100);
    DS.Open;
    DS.Append;
    A.Name := #$D0#$96; // the Cyrillic Zhe as UTF-8 bytes
    dSetFields(A, DS.Fields, True);
    // the conversion the write makes implicitly: UnicodeString -> string
    // in the system default code page
    Decoded := AnsiString(UTF8Decode(A.Name));
    AssertEquals('the field carries the property as UTF8Decode hands it to a plain string',
      Decoded, DS.FieldByName('name').AsString);
    DS.Post;
    DS.First;
    dGetFields(B, DS.Fields, True);
    // the property carries the UTF-8 encoding of the value; compare in
    // UTF-16 - FPC's = between AnsiStrings of different codepage markers
    // converts instead of comparing the equal bytes
    AssertTrue('the UTF-8 value survives the field round-trip',
      UTF8Decode(B.Name) = WideString(WideChar($0416)));
  finally
    DS.Free;
    B.Free;
    A.Free;
  end;
end;

procedure TTestDUtils.TestUseUtf8StringParamRoundTrip;
var
  A, B: TUtf8Row;
  Params: TParams;
  Decoded: string;
begin
  // the same boundary conversion through the param path: the write
  // decodes the property into the parameter, the read encodes the
  // parameter back into the property
  A := TUtf8Row.Create;
  B := TUtf8Row.Create;
  Params := TParams.Create(nil);
  try
    Params.CreateParam(ftString, 'name', ptInput);
    A.Name := #$D0#$96; // the Cyrillic Zhe as UTF-8 bytes
    dSetParams(A, Params, True);
    // the conversion the write makes implicitly, see the field test
    Decoded := AnsiString(UTF8Decode(A.Name));
    AssertEquals('the param carries the property as UTF8Decode hands it to a plain string',
      Decoded, Params.ParamByName('name').AsString);
    dGetParams(B, Params, True);
    // compare in UTF-16, see the field test
    AssertTrue('the UTF-8 value survives the param round-trip',
      UTF8Decode(B.Name) = WideString(WideChar($0416)));
  finally
    Params.Free;
    B.Free;
    A.Free;
  end;
end;

initialization
  RegisterTest(TTestDUtils);
end.
