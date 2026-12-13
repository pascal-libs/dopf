unit test_nullable;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dNullable, dOpf, dOpfRelations, dSQLdbBroker,
  sqlite3conn, sqldb, DB, Classes, SysUtils;

type
  { TNullablePerson - the nullable fixture. Each wrapper lives behind a
    lazy getter (the entity owns it), a setter that frees the previous
    wrapper, and a destructor that frees the current one. }
  TNullablePerson = class(TObject)
  private
    FId: Int64;
    FName: string;
    FAmount: TdNullableInt;
    FNote: TdNullableStr;
    FBirthday: TdNullableDate;
    FLoggedAt: TdNullableDateTime;
    function GetAmount: TdNullableInt;
    procedure SetAmount(AValue: TdNullableInt);
    function GetNote: TdNullableStr;
    procedure SetNote(AValue: TdNullableStr);
    function GetBirthday: TdNullableDate;
    procedure SetBirthday(AValue: TdNullableDate);
    function GetLoggedAt: TdNullableDateTime;
    procedure SetLoggedAt(AValue: TdNullableDateTime);
  public
    destructor Destroy; override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property Amount: TdNullableInt read GetAmount write SetAmount;
    property Note: TdNullableStr read GetNote write SetNote;
    property Birthday: TdNullableDate read GetBirthday write SetBirthday;
    property LoggedAt: TdNullableDateTime read GetLoggedAt write SetLoggedAt;
  end;

  TNullablePersonOpf = specialize TdGSQLdbEntityOpf<TNullablePerson>;

  { TNullableOrder - a relational fixture whose local key for BelongsTo is
    a nullable wrapper: the relation must load through it (Codex finding:
    GetKeyPropValue returned '' for tkClass keys, so LoadRelation and the
    batch loader silently skipped the owner). }
  TNullableOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FTitle: string;
    FPersonId: TdNullableInt;
    function GetPersonId: TdNullableInt;
    procedure SetPersonId(AValue: TdNullableInt);
  public
    destructor Destroy; override;
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Title: string read FTitle write FTitle;
    property PersonId: TdNullableInt read GetPersonId write SetPersonId;
  end;

  TNullableOrderRelOpf = specialize TdGRelationalOpf<TdSQLdbConnector,
    TdSQLdbQuery, TNullableOrder>;

  { TNullableFruit - a custom wrapper whose inner Value kind
    (tkEnumeration) is not mapped: the mapping must skip it in both
    directions instead of writing NULL (Codex finding 2). }
  TFruit = (frApple, frPear);

  TNullableFruit = class(specialize TdNullable<TFruit>)
  published
    property Value;
  end;

  TFruitBox = class(TObject)
  private
    FFruit: TNullableFruit;
    function GetFruit: TNullableFruit;
  public
    destructor Destroy; override;
  published
    property Fruit: TNullableFruit read GetFruit write FFruit;
  end;

  { TNakedIntBox - a nullable property without a lazy getter: the backing
    field stays nil until the code assigns a wrapper. TNullableInt is a
    mapped kind, so a nil wrapper writes NULL (the write path must clear
    the target instead of skipping it). }
  TNakedIntBox = class(TObject)
  private
    FAmount: TdNullableInt;
  public
    destructor Destroy; override;
  published
    property Amount: TdNullableInt read FAmount write FAmount;
  end;

  { TNakedFruitBox - a nil wrapper of an UNMAPPED kind (tkEnumeration):
    the write path must leave the property unmapped, nil wrapper or not. }
  TNakedFruitBox = class(TObject)
  private
    FFruit: TNullableFruit;
  public
    destructor Destroy; override;
  published
    property Fruit: TNullableFruit read FFruit write FFruit;
  end;

  TTestNullable = class(TTestCase)
  private
    FCon: TdSQLdbConnector;
    procedure CreatePersonTable;
    procedure CreateOrderTable;
    function RawAmountIsNull(AId: Int64): Boolean;
    function RawColumnIsNull(AId: Int64; const AColumn: string): Boolean;
  public
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // wrapper semantics
    procedure TestWrapperBareCreateHasNoValue;
    procedure TestValueAssignmentMarksHasValue;
    procedure TestValueConstructorMarksHasValue;
    procedure TestClearDropsValueAndZeroes;
    procedure TestSetterTakesOwnership;
    procedure TestSetterSelfAssignmentKeepsWrapper;
    // dUtils mapping, unit level
    procedure TestSetParamsZeroStaysZero;
    procedure TestSetParamsNoValueClearsParam;
    procedure TestSetParamsStrAndDate;
    procedure TestGetParamsFillsWrappers;
    procedure TestGetParamsNullClearsWrapper;
    procedure TestSetFieldsAndReadBack;
    procedure TestGetFieldsFillsWrappers;
    // key helpers through nullable wrappers (Codex finding 1)
    procedure TestGetKeyPropValueUnwrapsWrapper;
    procedure TestGetKeyPropValueEmptyWrapperIsEmpty;
    procedure TestSetKeyPropValueMarksWrapper;
    // unmapped inner kinds stay unmapped (Codex finding 2)
    procedure TestUnsupportedKindStaysUntouched;
    // a nil wrapper writes NULL, not "skip" (Codex finding, round 2)
    procedure TestNilWrapperWritesNull;
    // a nil wrapper of an unmapped kind stays unmapped (round 3)
    procedure TestNilUnmappedWrapperStaysUnmapped;
    // end-to-end on SQLite
    procedure TestAddZeroStoredAsZero;
    procedure TestAddNullStoredAsNull;
    procedure TestNullRoundtripThroughGet;
    procedure TestModifyWritesNull;
    procedure TestCriteriaIsNullFindsNullRow;
    procedure TestListFillsWrappersPerRow;
    procedure TestBelongsToLoadsThroughNullableKey;
    procedure TestBelongsToSkipsNullKey;
  end;

implementation

uses
  dUtils, dSqlBuilder, memds;

{ TNullablePerson }

function TNullablePerson.GetAmount: TdNullableInt;
begin
  if FAmount = nil then
    FAmount := TdNullableInt.Create;
  Result := FAmount;
end;

procedure TNullablePerson.SetAmount(AValue: TdNullableInt);
begin
  if AValue = FAmount then
    Exit; // self-assignment must not free the wrapper
  FAmount.Free;
  FAmount := AValue;
end;

function TNullablePerson.GetNote: TdNullableStr;
begin
  if FNote = nil then
    FNote := TdNullableStr.Create;
  Result := FNote;
end;

procedure TNullablePerson.SetNote(AValue: TdNullableStr);
begin
  if AValue = FNote then
    Exit;
  FNote.Free;
  FNote := AValue;
end;

function TNullablePerson.GetBirthday: TdNullableDate;
begin
  if FBirthday = nil then
    FBirthday := TdNullableDate.Create;
  Result := FBirthday;
end;

procedure TNullablePerson.SetBirthday(AValue: TdNullableDate);
begin
  if AValue = FBirthday then
    Exit;
  FBirthday.Free;
  FBirthday := AValue;
end;

function TNullablePerson.GetLoggedAt: TdNullableDateTime;
begin
  if FLoggedAt = nil then
    FLoggedAt := TdNullableDateTime.Create;
  Result := FLoggedAt;
end;

procedure TNullablePerson.SetLoggedAt(AValue: TdNullableDateTime);
begin
  if AValue = FLoggedAt then
    Exit;
  FLoggedAt.Free;
  FLoggedAt := AValue;
end;

destructor TNullablePerson.Destroy;
begin
  FreeAndNil(FAmount);
  FreeAndNil(FNote);
  FreeAndNil(FBirthday);
  FreeAndNil(FLoggedAt);
  inherited Destroy;
end;

{ TNullableOrder }

procedure TNullableOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // the local key of this BelongsTo is the nullable PersonId wrapper
  BelongsTo('Person', TNullablePerson, 'nullableperson', 'id', 'PersonId');
end;

function TNullableOrder.GetPersonId: TdNullableInt;
begin
  if FPersonId = nil then
    FPersonId := TdNullableInt.Create;
  Result := FPersonId;
end;

procedure TNullableOrder.SetPersonId(AValue: TdNullableInt);
begin
  if AValue = FPersonId then
    Exit;
  FPersonId.Free;
  FPersonId := AValue;
end;

destructor TNullableOrder.Destroy;
begin
  FreeAndNil(FPersonId);
  inherited Destroy;
end;

function TFruitBox.GetFruit: TNullableFruit;
begin
  if FFruit = nil then
    FFruit := TNullableFruit.Create;
  Result := FFruit;
end;

destructor TFruitBox.Destroy;
begin
  FreeAndNil(FFruit);
  inherited Destroy;
end;

destructor TNakedIntBox.Destroy;
begin
  FreeAndNil(FAmount);
  inherited Destroy;
end;

destructor TNakedFruitBox.Destroy;
begin
  FreeAndNil(FFruit);
  inherited Destroy;
end;

{ TTestNullable }

procedure TTestNullable.SetUp;
begin
  FCon := nil;
end;

procedure TTestNullable.TearDown;
begin
  if FCon <> nil then
  begin
    FCon.Disconnect;
    FCon.Free;
    FCon := nil;
  end;
end;

procedure TTestNullable.CreatePersonTable;
var
  Q: TdSQLdbQuery;
begin
  FCon := TdSQLdbConnector.Create(nil);
  FCon.Driver := 'sqlite3';
  FCon.Database := ':memory:';
  // opt out of the strict transaction default: these tests cover the
  // nullable wrappers, not transactions
  FCon.StrictTransactions := False;
  FCon.Connect;
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table nullableperson (id integer primary key autoincrement, ' +
      'name varchar(100), amount integer, note varchar(100), ' +
      'birthday date, loggedat timestamp)';
    Q.Execute;
  finally
    Q.Free;
  end;
  // SQLdb auto-starts the transaction on Execute; close it so that every
  // test starts with no active transaction.
  if FCon.InTransaction then
    FCon.Commit;
end;

procedure TTestNullable.CreateOrderTable;
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text :=
      'create table nullableorder (id integer primary key autoincrement, ' +
      'title varchar(100), personid integer)';
    Q.Execute;
  finally
    Q.Free;
  end;
end;

function TTestNullable.RawAmountIsNull(AId: Int64): Boolean;
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'select amount from nullableperson where id = :id';
    Q.Params.ParamByName('id').AsLargeInt := AId;
    Q.Open;
    Result := Q.Fields[0].IsNull;
    Q.Close;
  finally
    Q.Free;
  end;
end;

function TTestNullable.RawColumnIsNull(AId: Int64; const AColumn: string): Boolean;
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FCon);
  try
    // the column name is a fixed test string, never user input
    Q.SQL.Text := 'select ' + AColumn + ' from nullableperson where id = :id';
    Q.Params.ParamByName('id').AsLargeInt := AId;
    Q.Open;
    Result := Q.Fields[0].IsNull;
    Q.Close;
  finally
    Q.Free;
  end;
end;

{ wrapper semantics }

procedure TTestNullable.TestWrapperBareCreateHasNoValue;
var
  W: TdNullableInt;
begin
  W := TdNullableInt.Create;
  try
    AssertFalse('a bare wrapper has no value', W.HasValue);
    AssertEquals(0, W.Value);
  finally
    W.Free;
  end;
end;

procedure TTestNullable.TestValueAssignmentMarksHasValue;
var
  W: TdNullableInt;
begin
  W := TdNullableInt.Create;
  try
    W.Value := 42;
    AssertTrue('assigning Value marks the wrapper', W.HasValue);
    AssertEquals(42, W.Value);
  finally
    W.Free;
  end;
end;

procedure TTestNullable.TestValueConstructorMarksHasValue;
var
  W: TdNullableInt;
begin
  W := TdNullableInt.Create(7);
  try
    AssertTrue(W.HasValue);
    AssertEquals(7, W.Value);
  finally
    W.Free;
  end;
end;

procedure TTestNullable.TestClearDropsValueAndZeroes;
var
  W: TdNullableInt;
  S: TdNullableStr;
  D: TdNullableDate;
begin
  W := TdNullableInt.Create(42);
  try
    W.Clear;
    AssertFalse(W.HasValue);
    AssertEquals('Clear zeroes the stored value', 0, W.Value);
  finally
    W.Free;
  end;
  S := TdNullableStr.Create('x');
  try
    S.Clear;
    AssertFalse(S.HasValue);
    AssertEquals('', S.Value);
  finally
    S.Free;
  end;
  D := TdNullableDate.Create(EncodeDate(2026, 1, 2));
  try
    D.Clear;
    AssertFalse(D.HasValue);
    AssertEquals(0.0, D.Value);
  finally
    D.Free;
  end;
end;

procedure TTestNullable.TestSetterTakesOwnership;
var
  P: TNullablePerson;
begin
  P := TNullablePerson.Create;
  try
    P.Amount.Value := 1;
    // the setter frees the previous wrapper and adopts the new one: the
    // assignment must not leak (heaptrc run) nor lose the new value
    P.Amount := TdNullableInt.Create(5);
    AssertTrue(P.Amount.HasValue);
    AssertEquals(5, P.Amount.Value);
  finally
    P.Free;
  end;
end;

procedure TTestNullable.TestSetterSelfAssignmentKeepsWrapper;
var
  P: TNullablePerson;
begin
  P := TNullablePerson.Create;
  try
    P.Amount.Value := 5;
    // assigning the current wrapper back must not free it: an aliased
    // setter would store a dangling pointer and free it again at destroy
    P.Amount := P.Amount;
    AssertTrue('the wrapper survives its own reassignment',
      P.Amount.HasValue);
    AssertEquals(5, P.Amount.Value);
  finally
    P.Free;
  end;
end;

{ dUtils mapping, unit level }

procedure TTestNullable.TestSetParamsZeroStaysZero;
var
  P: TNullablePerson;
  Params: TParams;
begin
  // the acceptance case: Amount = 0 must travel as a real 0 even with
  // Nulls=True - the nullable branch never applies the sentinel clearing
  P := TNullablePerson.Create;
  Params := TParams.Create(nil);
  try
    P.Amount.Value := 0;
    Params.CreateParam(ftInteger, 'amount', ptInput);
    dSetParams(P, Params, True, False);
    AssertFalse('0 must not be cleared to NULL', Params.ParamByName('amount').IsNull);
    AssertEquals(0, Params.ParamByName('amount').AsInteger);
  finally
    Params.Free;
    P.Free;
  end;
end;

procedure TTestNullable.TestSetParamsNoValueClearsParam;
var
  P: TNullablePerson;
  Params: TParams;
begin
  P := TNullablePerson.Create;
  Params := TParams.Create(nil);
  try
    Params.CreateParam(ftInteger, 'amount', ptInput);
    // HasValue=False -> NULL, also with Nulls=False (the wrappers always
    // express NULL explicitly)
    dSetParams(P, Params, False, False);
    AssertTrue(Params.ParamByName('amount').IsNull);
  finally
    Params.Free;
    P.Free;
  end;
end;

procedure TTestNullable.TestSetParamsStrAndDate;
var
  P: TNullablePerson;
  Params: TParams;
begin
  P := TNullablePerson.Create;
  Params := TParams.Create(nil);
  try
    P.Note.Value := 'hello';
    P.Birthday.Value := EncodeDate(2026, 1, 2);
    Params.CreateParam(ftString, 'note', ptInput);
    Params.CreateParam(ftDate, 'birthday', ptInput);
    dSetParams(P, Params, True, False);
    AssertFalse(Params.ParamByName('note').IsNull);
    AssertEquals('hello', Params.ParamByName('note').AsString);
    AssertFalse(Params.ParamByName('birthday').IsNull);
    AssertEquals(EncodeDate(2026, 1, 2), Params.ParamByName('birthday').AsDate);
  finally
    Params.Free;
    P.Free;
  end;
end;

procedure TTestNullable.TestGetParamsFillsWrappers;
var
  P: TNullablePerson;
  Params: TParams;
begin
  P := TNullablePerson.Create;
  Params := TParams.Create(nil);
  try
    Params.CreateParam(ftInteger, 'amount', ptInput).AsInteger := 42;
    Params.CreateParam(ftString, 'note', ptInput).AsString := 'hello';
    dGetParams(P, Params, True, False);
    AssertTrue(P.Amount.HasValue);
    AssertEquals(42, P.Amount.Value);
    AssertTrue(P.Note.HasValue);
    AssertEquals('hello', P.Note.Value);
  finally
    Params.Free;
    P.Free;
  end;
end;

procedure TTestNullable.TestGetParamsNullClearsWrapper;
var
  P: TNullablePerson;
  Params: TParams;
begin
  P := TNullablePerson.Create;
  Params := TParams.Create(nil);
  try
    P.Amount.Value := 1; // a stale value the NULL must drop
    Params.CreateParam(ftInteger, 'amount', ptInput);
    Params.ParamByName('amount').Clear;
    dGetParams(P, Params, True, False);
    AssertFalse('a NULL param must drop the wrapper value', P.Amount.HasValue);
    AssertEquals('a NULL param zeroes the wrapper value', 0, P.Amount.Value);
  finally
    Params.Free;
    P.Free;
  end;
end;

procedure TTestNullable.TestSetFieldsAndReadBack;
var
  P: TNullablePerson;
  DS: TMemDataset;
begin
  P := TNullablePerson.Create;
  DS := TMemDataset.Create(nil);
  try
    DS.FieldDefs.Add('amount', ftInteger);
    DS.FieldDefs.Add('note', ftString, 100);
    DS.FieldDefs.Add('loggedat', ftDateTime);
    DS.Open;
    DS.Append;
    P.Amount.Value := 5;
    P.Note.Value := 'kept';
    P.LoggedAt.Value := EncodeDate(2026, 3, 4) + EncodeTime(10, 0, 0, 0);
    dSetFields(P, DS.Fields, True, False);
    DS.Post;
    AssertFalse('5 must not be sentinel-cleared', DS.FieldByName('amount').IsNull);
    AssertEquals(5, DS.FieldByName('amount').AsInteger);
    AssertEquals('kept', DS.FieldByName('note').AsString);
    AssertEquals(EncodeDate(2026, 3, 4) + EncodeTime(10, 0, 0, 0),
      DS.FieldByName('loggedat').AsDateTime);
  finally
    DS.Free;
    P.Free;
  end;
end;

procedure TTestNullable.TestGetFieldsFillsWrappers;
var
  P: TNullablePerson;
  DS: TMemDataset;
begin
  P := TNullablePerson.Create;
  DS := TMemDataset.Create(nil);
  try
    DS.FieldDefs.Add('amount', ftInteger);
    DS.FieldDefs.Add('note', ftString, 100);
    DS.Open;
    DS.Append;
    DS.FieldByName('amount').AsInteger := 9;
    DS.FieldByName('note').Clear; // NULL column
    DS.Post;
    DS.First;
    dGetFields(P, DS.Fields, True, False);
    AssertTrue(P.Amount.HasValue);
    AssertEquals(9, P.Amount.Value);
    AssertFalse('a NULL column must drop the wrapper value', P.Note.HasValue);
    AssertEquals('', P.Note.Value);
  finally
    DS.Free;
    P.Free;
  end;
end;

{ key helpers through nullable wrappers }

procedure TTestNullable.TestGetKeyPropValueUnwrapsWrapper;
var
  O: TNullableOrder;
begin
  O := TNullableOrder.Create;
  try
    O.PersonId.Value := 5;
    AssertEquals('a filled wrapper key unwraps to the value', '5',
      GetKeyPropValue(O, 'PersonId'));
  finally
    O.Free;
  end;
end;

procedure TTestNullable.TestGetKeyPropValueEmptyWrapperIsEmpty;
var
  O: TNullableOrder;
begin
  O := TNullableOrder.Create;
  try
    AssertEquals('an unset wrapper key reads as no key', '',
      GetKeyPropValue(O, 'PersonId'));
    O.PersonId.Value := 1;
    O.PersonId.Clear;
    AssertEquals('a cleared wrapper key reads as no key', '',
      GetKeyPropValue(O, 'PersonId'));
  finally
    O.Free;
  end;
end;

procedure TTestNullable.TestSetKeyPropValueMarksWrapper;
var
  O: TNullableOrder;
begin
  O := TNullableOrder.Create;
  try
    SetKeyPropValue(O, 'PersonId', 42);
    AssertTrue('the generated key marks the wrapper', O.PersonId.HasValue);
    AssertEquals(42, O.PersonId.Value);
  finally
    O.Free;
  end;
end;

{ unmapped inner kinds stay unmapped }

procedure TTestNullable.TestUnsupportedKindStaysUntouched;
var
  Box: TFruitBox;
  Params: TParams;
  DS: TMemDataset;
begin
  Box := TFruitBox.Create;
  Params := TParams.Create(nil);
  DS := TMemDataset.Create(nil);
  try
    Box.Fruit.Value := frPear; // HasValue=True, inner kind is tkEnumeration

    // write side: an unmapped wrapper must not clear the target value
    Params.CreateParam(ftString, 'fruit', ptInput).AsString := 'preset';
    dSetParams(Box, Params, True, False);
    AssertEquals('the unmapped wrapper must not clear the param',
      'preset', Params.ParamByName('fruit').AsString);

    DS.FieldDefs.Add('fruit', ftString, 50);
    DS.Open;
    DS.Append;
    DS.FieldByName('fruit').AsString := 'preset2';
    dSetFields(Box, DS.Fields, True, False);
    DS.Post;
    AssertEquals('the unmapped wrapper must not clear the field',
      'preset2', DS.FieldByName('fruit').AsString);

    // read side: neither a value param nor a NULL param touch the wrapper
    Box.Fruit.Clear;
    Params.ParamByName('fruit').AsString := 'value';
    dGetParams(Box, Params, True, False);
    AssertFalse('a read must not mark an unmapped wrapper',
      Box.Fruit.HasValue);
    Box.Fruit.Value := frApple;
    Params.ParamByName('fruit').Clear;
    dGetParams(Box, Params, True, False);
    AssertTrue('a NULL read must leave an unmapped wrapper alone',
      Box.Fruit.HasValue);
    AssertEquals(Ord(frApple), Ord(Box.Fruit.Value));
  finally
    DS.Free;
    Params.Free;
    Box.Free;
  end;
end;

{ a nil wrapper writes NULL, not "skip" }

procedure TTestNullable.TestNilWrapperWritesNull;
var
  Box: TNakedIntBox;
  Params: TParams;
  DS: TMemDataset;
begin
  Box := TNakedIntBox.Create;
  Params := TParams.Create(nil);
  DS := TMemDataset.Create(nil);
  try
    AssertNull('the naked box starts without a wrapper', Box.Amount);

    // params path: a reused parameter list must not keep a stale value
    Params.CreateParam(ftInteger, 'amount', ptInput).AsInteger := 7;
    dSetParams(Box, Params, True, False);
    AssertTrue('a nil wrapper must clear the param',
      Params.ParamByName('amount').IsNull);

    // dataset path: a populated row must not keep a stale value either
    DS.FieldDefs.Add('amount', ftInteger);
    DS.Open;
    DS.Append;
    DS.FieldByName('amount').AsInteger := 9;
    dSetFields(Box, DS.Fields, True, False);
    DS.Post;
    AssertTrue('a nil wrapper must clear the field',
      DS.FieldByName('amount').IsNull);

    // the read never creates a wrapper
    DS.First;
    dGetFields(Box, DS.Fields, True, False);
    AssertNull('a read must not create the wrapper', Box.Amount);
  finally
    DS.Free;
    Params.Free;
    Box.Free;
  end;
end;

procedure TTestNullable.TestNilUnmappedWrapperStaysUnmapped;
var
  Box: TNakedFruitBox;
  Params: TParams;
  DS: TMemDataset;
begin
  // the declared Fruit kind (tkEnumeration) is unmapped: the nil wrapper
  // must behave like the assigned one - skipped, not NULL
  Box := TNakedFruitBox.Create;
  Params := TParams.Create(nil);
  DS := TMemDataset.Create(nil);
  try
    AssertNull('the naked fruit box starts without a wrapper', Box.Fruit);

    Params.CreateParam(ftString, 'fruit', ptInput).AsString := 'preset';
    dSetParams(Box, Params, True, False);
    AssertEquals('a nil unmapped wrapper must not clear the param',
      'preset', Params.ParamByName('fruit').AsString);

    DS.FieldDefs.Add('fruit', ftString, 50);
    DS.Open;
    DS.Append;
    DS.FieldByName('fruit').AsString := 'preset2';
    dSetFields(Box, DS.Fields, True, False);
    DS.Post;
    AssertEquals('a nil unmapped wrapper must not clear the field',
      'preset2', DS.FieldByName('fruit').AsString);

    DS.First;
    dGetFields(Box, DS.Fields, True, False);
    AssertNull('a read must not create the wrapper', Box.Fruit);
  finally
    DS.Free;
    Params.Free;
    Box.Free;
  end;
end;

{ end-to-end on SQLite }

procedure TTestNullable.TestAddZeroStoredAsZero;
var
  Opf: TNullablePersonOpf;
begin
  CreatePersonTable;
  Opf := TNullablePersonOpf.Create(FCon, 'nullableperson');
  try
    Opf.Entity.Name := 'Zero';
    Opf.Entity.Amount.Value := 0; // 0, not NULL
    Opf.Add;
    AssertFalse('the zero amount must be stored as 0',
      RawAmountIsNull(Opf.Entity.Id));
    AssertTrue(Opf.Get);
    AssertTrue('reading 0 back keeps HasValue', Opf.Entity.Amount.HasValue);
    AssertEquals(0, Opf.Entity.Amount.Value);
  finally
    Opf.Free;
  end;
end;

procedure TTestNullable.TestAddNullStoredAsNull;
var
  Opf: TNullablePersonOpf;
begin
  CreatePersonTable;
  Opf := TNullablePersonOpf.Create(FCon, 'nullableperson');
  try
    Opf.Entity.Name := 'Null';
    Opf.Entity.Amount.Clear;
    Opf.Add;
    AssertTrue('the cleared wrapper must be stored as NULL',
      RawAmountIsNull(Opf.Entity.Id));
  finally
    Opf.Free;
  end;
end;

procedure TTestNullable.TestNullRoundtripThroughGet;
var
  Opf: TNullablePersonOpf;
  Id: Int64;
begin
  CreatePersonTable;
  Opf := TNullablePersonOpf.Create(FCon, 'nullableperson');
  try
    Opf.Entity.Name := 'Mixed';
    Opf.Entity.Amount.Clear;          // NULL
    Opf.Entity.Note.Value := 'note';  // real string
    Opf.Entity.Birthday.Value := EncodeDate(1990, 12, 31);
    Opf.Entity.LoggedAt.Clear;        // NULL
    Opf.Add;
    Id := Opf.Entity.Id;

    AssertTrue(RawColumnIsNull(Id, 'amount'));
    AssertTrue(RawColumnIsNull(Id, 'loggedat'));
    AssertFalse(RawColumnIsNull(Id, 'note'));

    Opf.Entity.Id := Id;
    AssertTrue(Opf.Get);
    AssertFalse(Opf.Entity.Amount.HasValue);
    AssertEquals(0, Opf.Entity.Amount.Value);
    AssertTrue(Opf.Entity.Note.HasValue);
    AssertEquals('note', Opf.Entity.Note.Value);
    AssertTrue(Opf.Entity.Birthday.HasValue);
    AssertEquals(EncodeDate(1990, 12, 31), Opf.Entity.Birthday.Value);
    AssertFalse(Opf.Entity.LoggedAt.HasValue);
  finally
    Opf.Free;
  end;
end;

procedure TTestNullable.TestModifyWritesNull;
var
  Opf: TNullablePersonOpf;
  Id: Int64;
begin
  CreatePersonTable;
  Opf := TNullablePersonOpf.Create(FCon, 'nullableperson');
  try
    Opf.Entity.Name := 'Modified';
    Opf.Entity.Amount.Value := 10;
    Opf.Add;
    Id := Opf.Entity.Id;

    Opf.Entity.Id := Id;
    AssertTrue(Opf.Get);
    Opf.Entity.Amount.Clear;
    Opf.Modify;
    AssertTrue('Modify must write the cleared wrapper as NULL',
      RawAmountIsNull(Id));
  finally
    Opf.Free;
  end;
end;

procedure TTestNullable.TestCriteriaIsNullFindsNullRow;
var
  Opf: TNullablePersonOpf;
  Pers: TNullablePersonOpf.TEntities;
  Crit: TdCriteria;
begin
  CreatePersonTable;
  Opf := TNullablePersonOpf.Create(FCon, 'nullableperson');
  Pers := TNullablePersonOpf.TEntities.Create;
  Crit := TdCriteria.Create;
  try
    Opf.Entity.Name := 'A';
    Opf.Entity.Amount.Value := 0;
    Opf.Add;
    Opf.Entity.Name := 'B';
    Opf.Entity.Amount.Clear;
    Opf.Add;

    Crit.IsNull('amount');
    AssertTrue(Opf.List(Pers, Crit));
    AssertEquals('only the NULL row matches IsNull', 1, Pers.Count);
    AssertEquals('B', Pers[0].Name);
  finally
    Crit.Free;
    Pers.Free;
    Opf.Free;
  end;
end;

procedure TTestNullable.TestListFillsWrappersPerRow;
var
  Opf: TNullablePersonOpf;
  Pers: TNullablePersonOpf.TEntities;
begin
  CreatePersonTable;
  Opf := TNullablePersonOpf.Create(FCon, 'nullableperson');
  Pers := TNullablePersonOpf.TEntities.Create;
  try
    Opf.Entity.Name := 'One';
    Opf.Entity.Amount.Value := 1;
    Opf.Add;
    Opf.Entity.Name := 'Two';
    Opf.Entity.Amount.Clear;
    Opf.Add;

    AssertTrue(Opf.List(Pers));
    AssertEquals(2, Pers.Count);
    AssertTrue(Pers[0].Amount.HasValue);
    AssertEquals(1, Pers[0].Amount.Value);
    AssertFalse(Pers[1].Amount.HasValue);
    AssertTrue('the rows carry their names', Pers[0].Name = 'One');
  finally
    Pers.Free;
    Opf.Free;
  end;
end;

{ relations through nullable keys (Codex finding 1, end-to-end) }

procedure TTestNullable.TestBelongsToLoadsThroughNullableKey;
var
  PersonOpf: TNullablePersonOpf;
  OrderOpf: TNullableOrderRelOpf;
  Order: TNullableOrder;
  PersonId: Int64;
begin
  CreatePersonTable;
  CreateOrderTable;
  PersonOpf := TNullablePersonOpf.Create(FCon, 'nullableperson');
  try
    PersonOpf.Entity.Name := 'Waldir';
    PersonOpf.Add;
    PersonId := PersonOpf.Entity.Id;
  finally
    PersonOpf.Free;
  end;
  OrderOpf := TNullableOrderRelOpf.Create(FCon, 'nullableorder');
  Order := TNullableOrder.Create;
  try
    Order.Title := 'First';
    Order.PersonId.Value := PersonId;
    OrderOpf.Add(Order);
    OrderOpf.LoadRelation(Order, 'Person');
    AssertTrue('the filled nullable key must load the relation',
      Order.IsRelationLoaded('Person'));
    AssertTrue('the BelongsTo target is the person',
      Order.GetRelationValue('Person') is TNullablePerson);
    AssertEquals('Waldir',
      TNullablePerson(Order.GetRelationValue('Person')).Name);
  finally
    Order.Free;
    OrderOpf.Free;
  end;
end;

procedure TTestNullable.TestBelongsToSkipsNullKey;
var
  OrderOpf: TNullableOrderRelOpf;
  Order: TNullableOrder;
begin
  CreatePersonTable;
  CreateOrderTable;
  OrderOpf := TNullableOrderRelOpf.Create(FCon, 'nullableorder');
  Order := TNullableOrder.Create;
  try
    Order.Title := 'Orphan';
    OrderOpf.Add(Order);
    OrderOpf.LoadRelation(Order, 'Person');
    AssertFalse('a NULL key must not load anything',
      Order.IsRelationLoaded('Person'));
    AssertNull('no target is stored for a NULL key',
      Order.GetRelationValue('Person'));
  finally
    Order.Free;
    OrderOpf.Free;
  end;
end;

initialization
  RegisterTest(TTestNullable);
end.
