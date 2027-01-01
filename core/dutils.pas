(*
  Duall Sistemas, Utilities Unit

  Copyright (C) 2014 Silvio Clecio

  See the file LICENSE.txt, included in this distribution,
  for details about the copyright.

  This library is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
*)

unit dUtils;

{$i dopf.inc}

interface

uses
  dClasses, DB, SysUtils, TypInfo;

type
  { Resolved mapping of query fields to entity properties: one RTTI entry
    per field, nil where the field has no matching published property.
    Built once per query and then reused for every row. }
  TdFieldProps = array of PPropInfo;

procedure dParameterizeSQL(var ASql: string; AParams: TParams);
procedure dGetFields(AObject: TObject; AFields: TFields;
  const AUseUtf8: Boolean = False); overload;
procedure dGetFields(AObject: TObject; AFields: TFields;
  const AResolved: TdFieldProps; const AUseUtf8: Boolean = False); overload;
function dResolveFields(AClass: TClass; AFields: TFields): TdFieldProps;
procedure dSetFields(APropList: PPropList; const APropCount: Integer;
  AObject: TObject; AFields: TFields;
  const AUseUtf8: Boolean = False); overload;
procedure dSetFields(AObject: TObject; AFields: TFields;
  const AUseUtf8: Boolean = False); overload;
procedure dGetParams(AObject: TObject; AParams: TParams;
  const AUseUtf8: Boolean = False);
procedure dSetParams(APropList: PPropList; const APropCount: Integer;
  AObject: TObject; AParams: TParams;
  const AUseUtf8: Boolean = False); overload;
procedure dSetParams(AObject: TObject; AParams: TParams;
  const AUseUtf8: Boolean = False); overload;
// True when the property is a nullable wrapper (dNullable): a published
// property whose class inherits TdNullableValue
function IsNullableProp(PI: PPropInfo): Boolean;
// The property's wrapper instance: the entity's wrapper getter may create
// the instance on first access; nil means the entity holds no wrapper,
// which the mapping treats as NULL
function GetNullableWrapper(AObject: TObject; PI: PPropInfo): TObject;
// Drops the wrapper's value: the stored value is zeroed and HasValue goes
// False, so the wrapper reads back deterministic after the clear
procedure NullableClearWrapper(AWrapper: TObject);

type
  // The SQL dialects the DDL rendering and the migrator speak; the
  // classification of a connector type (dDialectOfConnector) is driver
  // dependent and stays with its callers
  TdSqlDialect = (dialectSQLite, dialectPostgres, dialectMySQL);

  // The structural families the mapping carries the published properties
  // through - what a CREATE TABLE renders a column from (TdColumnDef.Kind,
  // TdCreateTableSql.Render); the per-dialect SQL type words are the
  // rendering's business. The families follow the value mapping
  // (dSetParams/dGetParams/dColumnTypeSql), the date/time family by the
  // declared property name, the nullable wrappers through their declared
  // Value type; a property the mapping does not carry answers ckNone -
  // the builders refuse it by name
  TdColumnKind = (
    ckNone,                      // unmapped: no column type for the property
    ckInteger,                   // 32-bit integers
    ckBigInteger,                // Int64/QWord
    ckBoolean,
    ckFloat,                     // the plain floats (Single/Double/Currency)
    ckDate, ckTime, ckTimestamp, // the date/time family
    ckText                       // strings, chars, enumerations, sets
  );

// The structural kind a published property (or the Value type of a
// nullable wrapper) is carried through - the structural companion of
// dColumnTypeSql, kept in one dispatch with it
function dColumnKindOf(PI: PPropInfo): TdColumnKind;

// The column type word of a structural kind in a dialect's SQL. The
// integer kinds: INTEGER (SQLite, both - its rowid alias speaks
// INTEGER), INTEGER/BIGINT (PostgreSQL: Int64/QWord become BIGINT),
// INT/BIGINT (MySQL). Boolean: INTEGER | BOOLEAN | BOOLEAN. The floats:
// REAL | DOUBLE PRECISION | DOUBLE. The date/time family carries its
// declared date/time/timestamp columns on SQLite and PostgreSQL - the
// declared types decide how the connection reads the fields back - and
// DATE/TIME/DATETIME on MySQL (its TIMESTAMP carries UTC semantics and
// a 1970 floor). Strings, chars, enumerations and sets are TEXT on all
// three. ckNone answers '' - the callers refuse it by name
function dColumnTypeSql(AKind: TdColumnKind;
  const ADialect: TdSqlDialect): string;

// Classifies a connector type by substring into a dialect, the way
// LastInsertIdSql does (the registered ConnectorType names of fcl-db
// are driver dependent, MySQL even carries the server version). True
// and ADialect when the type is known - 'sqlite', 'postgres' (the
// registered name is 'postgresql'), 'mysql'/'mariadb' - False for
// anything else
function dDialectOfConnector(const AConnectorType: string;
  out ADialect: TdSqlDialect): Boolean;

// The dialect's own word for error messages: 'sqlite', 'postgresql',
// 'mysql'
function dSqlDialectName(const ADialect: TdSqlDialect): string;

// True when AName is a plain SQL identifier: a letter or an underscore
// first, then letters, digits and underscores, nothing else - an empty
// name included out. The one rule every identifier that reaches the SQL
// unquoted travels by; the validators raise their own exception classes
// over it (the builders' EdSqlBuilder, the declarations' EdOpf), the
// rule itself lives here alone, so the sites cannot drift apart
function dIsPlainIdentifier(const AName: string): Boolean;

// The SQLite column type the mapping carries the property through - the
// same dispatch dSetParams/dGetParams write and read by: INTEGER for the
// integer kinds and Boolean, TEXT for strings, chars, enumerations and
// sets, the float kinds by their property name - the date/time family
// through the declared date/time/timestamp columns (the types the SQLite
// connection maps to the field kinds the read path converts through:
// AsDateTime on a REAL column is refused), the plain floats REAL -,
// nullable wrappers by their declared Value kind. Empty string for a
// property the mapping does not carry (an unmapped kind, or a nullable
// wrapper of one): a CREATE TABLE must reject it - the INSERT path lists
// the column and would fail on the unbound parameter later
function dColumnTypeSql(PI: PPropInfo): string;
function GetKeyPropValue(AObject: TObject; const APropName: string): string;
// The key property's value as text; False when AObject has no such key -
// the property is missing or of a kind a key cannot have, or a nullable
// wrapper that is not set. A present empty string is a value:
// GetKeyPropValue answers '' for both and cannot tell them apart
function dKeyPropValue(AObject: TObject; const APropName: string;
  out AValue: string): Boolean;
procedure SetKeyPropValue(AObject: TObject; const APropName: string;
  const AValue: Int64);
// The key vocabulary of the key helpers, read and write alike: the plain
// integer keys, AnsiString keys, and the nullable wrappers over them -
// what dKeyPropValue reads and the relation write builder carries as a
// column. Everything else is no key: dKeyPropValue reads a couple of
// string kinds the write builder maps no column for, so a ShortString or
// UnicodeString key would travel into the object and never into its row
function KeyPropSupports(PI: PPropInfo): Boolean;
// Whether a key property already holds a key, by the propagation's own
// rule: '' and '0' are "no value yet", a nil or unset nullable wrapper is
// no key. False for a property that cannot be read at all (no getter, no
// field) - nothing there a write decision could leave alone
function dKeyPropIsSet(AObject: TObject; PI: PPropInfo): Boolean;
// Frames one identity-map key component: length-prefixed, so a composite
// key ('a', 'b') stays distinct from the single key 'a:b' that contains
// the delimiter (the encoding LoadWith has always used for its row keys)
function dFrameKeyComponent(const AValue: string): string;
// Serializes the published property values of AObject into one comparable
// string: a framed (dFrameKeyComponent) name+value component per value
// property, nullable wrappers as their HasValue/Value state (a nil
// wrapper or HasValue=False serializes as no value). Non-value kinds
// (plain class references, methods) are skipped. The unit of work's
// dirty check compares two snapshots of one entity - values only, so a
// refill from an identical row never looks like a change
function dSnapshotValues(AObject: TObject): string;

implementation

uses
  dNullable;

{ Nullable wrappers (dNullable): a published property whose class
  inherits TdNullableValue carries HasValue + Value. Each mapping routine
  routes these properties through one branch before its kind dispatch:
  HasValue=False (or a nil wrapper) means NULL, and a real value travels
  as the value (a 0 stays 0, an empty string stays an empty string). }

function IsNullableProp(PI: PPropInfo): Boolean;
var
  C: TClass;
begin
  Result := PI^.PropType^.Kind = tkClass;
  if Result then
  begin
    C := GetTypeData(PI^.PropType)^.ClassType;
    Result := Assigned(C) and C.InheritsFrom(TdNullableValue);
  end;
end;

procedure NullableClearWrapper(AWrapper: TObject);
var
  VI: PPropInfo;
begin
  VI := GetPropInfo(AWrapper, 'Value');
  if Assigned(VI) then
    case VI^.PropType^.Kind of
      tkAString: SetStrProp(AWrapper, VI, '');
      tkChar, tkInteger, tkBool: SetOrdProp(AWrapper, VI, 0);
      tkInt64, tkQWord: SetInt64Prop(AWrapper, VI, 0);
      tkFloat: SetFloatProp(AWrapper, VI, 0);
    end;
  SetOrdProp(AWrapper, GetPropInfo(AWrapper, 'HasValue'), 0);
end;

function NullableKindSupported(VI: PPropInfo): Boolean;
begin
  // the kinds the published specializations produce; anything else (a
  // custom enumeration wrapper, say) stays unmapped in both directions
  case VI^.PropType^.Kind of
    tkAString, tkChar, tkInteger, tkInt64, tkQWord, tkBool, tkFloat:
      Result := True;
  else
    Result := False;
  end;
end;

function DeclaredNullableKindSupported(PI: PPropInfo): Boolean;
var
  C: TClass;
  VI: PPropInfo;
begin
  // the wrapper instance can be nil: the declared property type still
  // tells whether this nullable is mapped at all, so one property does
  // not behave differently for being untouched
  C := GetTypeData(PI^.PropType)^.ClassType;
  VI := GetPropInfo(PTypeInfo(C.ClassInfo), 'Value');
  Result := Assigned(VI) and NullableKindSupported(VI);
end;

function dColumnKindOf(PI: PPropInfo): TdColumnKind;
var
  C: TClass;
  VI: PPropInfo;
begin
  // see the interface comment: one dispatch with dColumnTypeSql below -
  // the same nullable-wrapper resolution, the same kind families
  Result := ckNone;
  if IsNullableProp(PI) then
  begin
    C := GetTypeData(PI^.PropType)^.ClassType;
    VI := GetPropInfo(PTypeInfo(C.ClassInfo), 'Value');
    if (not Assigned(VI)) or (not NullableKindSupported(VI)) then
      Exit;
    PI := VI;
  end;
  case PI^.PropType^.Kind of
    tkInteger: Result := ckInteger;
    tkInt64, tkQWord: Result := ckBigInteger;
    tkBool: Result := ckBoolean;
    tkFloat:
      // the same name dispatch the value mapping reads the dates by: the
      // declared column type decides the field kind of the result set
      case PI^.PropType^.Name of
        'TDate': Result := ckDate;
        'TTime': Result := ckTime;
        'TDateTime': Result := ckTimestamp;
      else
        Result := ckFloat;
      end;
    tkAString, tkChar, tkEnumeration, tkSet: Result := ckText;
  end;
end;

function dColumnTypeSql(AKind: TdColumnKind;
  const ADialect: TdSqlDialect): string;
begin
  // see the interface comment: the per-dialect words of the structural
  // kinds; ckNone has no word anywhere
  if AKind = ckNone then
    Exit('');
  case AKind of
    ckInteger:
      case ADialect of
        dialectSQLite, dialectPostgres: Result := 'INTEGER';
        dialectMySQL: Result := 'INT';
      end;
    ckBigInteger:
      case ADialect of
        dialectSQLite: Result := 'INTEGER';
        dialectPostgres, dialectMySQL: Result := 'BIGINT';
      end;
    ckBoolean:
      case ADialect of
        dialectSQLite: Result := 'INTEGER';
        dialectPostgres, dialectMySQL: Result := 'BOOLEAN';
      end;
    ckFloat:
      case ADialect of
        dialectSQLite: Result := 'REAL';
        dialectPostgres: Result := 'DOUBLE PRECISION';
        dialectMySQL: Result := 'DOUBLE';
      end;
    ckDate:
      case ADialect of
        dialectMySQL: Result := 'DATE';
      else
        Result := 'date';
      end;
    ckTime:
      case ADialect of
        dialectMySQL: Result := 'TIME';
      else
        Result := 'time';
      end;
    ckTimestamp:
      case ADialect of
        dialectMySQL: Result := 'DATETIME';
      else
        Result := 'timestamp';
      end;
    ckText: Result := 'TEXT';
  else
    Result := '';
  end;
end;

function dDialectOfConnector(const AConnectorType: string;
  out ADialect: TdSqlDialect): Boolean;
var
  T: string;
begin
  T := LowerCase(AConnectorType);
  if Pos('sqlite', T) > 0 then
  begin
    ADialect := dialectSQLite;
    Exit(True);
  end;
  if Pos('postgres', T) > 0 then
  begin
    ADialect := dialectPostgres;
    Exit(True);
  end;
  if (Pos('mysql', T) > 0) or (Pos('mariadb', T) > 0) then
  begin
    ADialect := dialectMySQL;
    Exit(True);
  end;
  Result := False;
end;

function dSqlDialectName(const ADialect: TdSqlDialect): string;
begin
  case ADialect of
    dialectSQLite: Result := 'sqlite';
    dialectPostgres: Result := 'postgresql';
    dialectMySQL: Result := 'mysql';
  else
    Result := '';
  end;
end;

function dIsPlainIdentifier(const AName: string): Boolean;
var
  I: Integer;
begin
  if AName = '' then
    Exit(False);
  if not (AName[1] in ['A'..'Z', 'a'..'z', '_']) then
    Exit(False);
  for I := 2 to Length(AName) do
    if not (AName[I] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) then
      Exit(False);
  Result := True;
end;

function dColumnTypeSql(PI: PPropInfo): string;
var
  C: TClass;
  VI: PPropInfo;
begin
  // see the interface comment: the kinds the value mapping writes and
  // read become the column types, nullable wrappers resolve through
  // their declared Value property (the wrapper instance may be nil)
  Result := '';
  if IsNullableProp(PI) then
  begin
    C := GetTypeData(PI^.PropType)^.ClassType;
    VI := GetPropInfo(PTypeInfo(C.ClassInfo), 'Value');
    if (not Assigned(VI)) or (not NullableKindSupported(VI)) then
      Exit;
    PI := VI;
  end;
  case PI^.PropType^.Kind of
    tkInteger, tkInt64, tkQWord, tkBool: Result := 'INTEGER';
    tkFloat:
      // the same name dispatch the value mapping reads the dates by: the
      // declared column type decides the field kind of the result set
      case PI^.PropType^.Name of
        'TDate': Result := 'date';
        'TTime': Result := 'time';
        'TDateTime': Result := 'timestamp';
      else
        Result := 'REAL';
      end;
    tkAString, tkChar, tkEnumeration, tkSet: Result := 'TEXT';
  end;
end;

function GetNullableWrapper(AObject: TObject; PI: PPropInfo): TObject;
begin
  // the entity's wrapper getter may create the instance on first access
  Result := GetObjectProp(AObject, PI);
end;

function GetNullableField(AObject: TObject; PI: PPropInfo; AField: TField;
  const AUseUtf8: Boolean): Boolean;
var
  W: TObject;
  VI: PPropInfo;
begin
  Result := IsNullableProp(PI);
  if not Result then
    Exit;
  W := GetNullableWrapper(AObject, PI);
  if not Assigned(W) then
    Exit;
  VI := GetPropInfo(W, 'Value');
  if (not Assigned(VI)) or (not NullableKindSupported(VI)) then
    Exit; // unmapped inner kind: leave the wrapper untouched
  if AField.IsNull then
  begin
    NullableClearWrapper(W);
    Exit;
  end;
  case VI^.PropType^.Kind of
    tkAString:
      if AUseUtf8 then
        SetStrProp(W, VI, UTF8Encode(AField.AsString))
      else
        SetStrProp(W, VI, AField.AsString);
    tkChar: SetOrdProp(W, VI, Ord(PChar(AField.AsString)^));
    tkInteger: SetOrdProp(W, VI, AField.AsInteger);
    tkInt64, tkQWord: SetInt64Prop(W, VI, AField.AsLargeInt);
    tkBool: SetOrdProp(W, VI, Ord(AField.AsBoolean));
    tkFloat:
      case VI^.PropType^.Name of
        'TDate': SetFloatProp(W, VI, Trunc(AField.AsDateTime));
        'TTime': SetFloatProp(W, VI, Frac(AField.AsDateTime));
        'TDateTime': SetFloatProp(W, VI, AField.AsDateTime);
      else
        SetFloatProp(W, VI, AField.AsFloat);
      end;
  end;
  SetOrdProp(W, GetPropInfo(W, 'HasValue'), 1);
end;

function GetNullableParam(AObject: TObject; PI: PPropInfo; AParam: TParam;
  const AUseUtf8: Boolean): Boolean;
var
  W: TObject;
  VI: PPropInfo;
begin
  Result := IsNullableProp(PI);
  if not Result then
    Exit;
  W := GetNullableWrapper(AObject, PI);
  if not Assigned(W) then
    Exit;
  VI := GetPropInfo(W, 'Value');
  if (not Assigned(VI)) or (not NullableKindSupported(VI)) then
    Exit; // unmapped inner kind: leave the wrapper untouched
  if AParam.IsNull then
  begin
    NullableClearWrapper(W);
    Exit;
  end;
  case VI^.PropType^.Kind of
    tkAString:
      if AUseUtf8 then
        SetStrProp(W, VI, UTF8Encode(AParam.AsString))
      else
        SetStrProp(W, VI, AParam.AsString);
    tkChar: SetOrdProp(W, VI, Ord(PChar(AParam.AsString)^));
    tkInteger: SetOrdProp(W, VI, AParam.AsInteger);
    tkInt64, tkQWord: SetInt64Prop(W, VI, AParam.AsLargeInt);
    tkBool: SetOrdProp(W, VI, Ord(AParam.AsBoolean));
    tkFloat:
      case VI^.PropType^.Name of
        'TDate': SetFloatProp(W, VI, Trunc(AParam.AsDate));
        'TTime': SetFloatProp(W, VI, Frac(AParam.AsTime));
        'TDateTime': SetFloatProp(W, VI, AParam.AsDateTime);
      else
        SetFloatProp(W, VI, AParam.AsFloat);
      end;
  end;
  SetOrdProp(W, GetPropInfo(W, 'HasValue'), 1);
end;

function SetNullableField(AObject: TObject; PI: PPropInfo; AField: TField;
  const AUseUtf8: Boolean): Boolean;
var
  W: TObject;
  VI: PPropInfo;
begin
  Result := IsNullableProp(PI);
  if not Result then
    Exit;
  W := GetNullableWrapper(AObject, PI);
  VI := nil;
  if Assigned(W) then
  begin
    VI := GetPropInfo(W, 'Value');
    if Assigned(VI) and (not NullableKindSupported(VI)) then
      Exit; // unmapped inner kind: leave the property unmapped
  end
  else if not DeclaredNullableKindSupported(PI) then
    Exit; // a nil wrapper of an unmapped kind stays unmapped too
  if (not Assigned(W)) or (not Assigned(VI)) or
    (GetOrdProp(W, GetPropInfo(W, 'HasValue')) = 0) then
  begin
    // a nil wrapper (or one without an unwrappable Value) is NULL: clear
    // the target, so a populated row never keeps a stale value
    AField.Clear;
    Exit;
  end;
  case VI^.PropType^.Kind of
    tkAString:
      if AUseUtf8 then
        AField.AsString := UTF8Decode(GetStrProp(W, VI))
      else
        AField.AsString := GetStrProp(W, VI);
    tkChar: AField.AsString := Char(GetOrdProp(W, VI));
    tkInteger: AField.AsInteger := GetOrdProp(W, VI);
    tkInt64, tkQWord: AField.AsLargeInt := GetInt64Prop(W, VI);
    tkBool: AField.AsBoolean := GetOrdProp(W, VI) <> 0;
    tkFloat:
      case VI^.PropType^.Name of
        'TDate': AField.AsDateTime := Trunc(GetFloatProp(W, VI));
        'TTime': AField.AsDateTime := Frac(GetFloatProp(W, VI));
        'TDateTime': AField.AsDateTime := GetFloatProp(W, VI);
      else
        AField.AsFloat := GetFloatProp(W, VI);
      end;
  end;
end;

function SetNullableParam(AObject: TObject; PI: PPropInfo; AParam: TParam;
  const AUseUtf8: Boolean): Boolean;
var
  W: TObject;
  VI: PPropInfo;
begin
  Result := IsNullableProp(PI);
  if not Result then
    Exit;
  W := GetNullableWrapper(AObject, PI);
  VI := nil;
  if Assigned(W) then
  begin
    VI := GetPropInfo(W, 'Value');
    if Assigned(VI) and (not NullableKindSupported(VI)) then
      Exit; // unmapped inner kind: leave the property unmapped
  end
  else if not DeclaredNullableKindSupported(PI) then
    Exit; // a nil wrapper of an unmapped kind stays unmapped too
  if (not Assigned(W)) or (not Assigned(VI)) or
    (GetOrdProp(W, GetPropInfo(W, 'HasValue')) = 0) then
  begin
    // a nil wrapper (or one without an unwrappable Value) is NULL: clear
    // the target, so a reused parameter list never keeps a stale value
    AParam.Clear;
    Exit;
  end;
  case VI^.PropType^.Kind of
    tkAString:
      if AUseUtf8 then
        AParam.AsString := UTF8Decode(GetStrProp(W, VI))
      else
        AParam.AsString := GetStrProp(W, VI);
    tkChar: AParam.AsString := Char(GetOrdProp(W, VI));
    tkInteger: AParam.AsInteger := GetOrdProp(W, VI);
    tkInt64, tkQWord: AParam.AsLargeInt := GetInt64Prop(W, VI);
    tkBool: AParam.AsBoolean := GetOrdProp(W, VI) <> 0;
    tkFloat:
      case VI^.PropType^.Name of
        'TDate': AParam.AsDate := Trunc(GetFloatProp(W, VI));
        'TTime': AParam.AsTime := Frac(GetFloatProp(W, VI));
        'TDateTime': AParam.AsDateTime := GetFloatProp(W, VI);
      else
        AParam.AsFloat := GetFloatProp(W, VI);
      end;
  end;
end;

function dKeyPropValue(AObject: TObject; const APropName: string;
  out AValue: string): Boolean;
var
  PropInfo: PPropInfo;
  W: TObject;
  VI: PPropInfo;
begin
  AValue := EmptyStr;
  // a property AObject does not have is no key
  PropInfo := GetPropInfo(AObject, APropName);
  if PropInfo = nil then
    Exit(False);

  // a nullable wrapper key: unwrap the published Value; an unset wrapper
  // is no key, so the relation loaders skip the owner like with an empty
  // scalar key
  if IsNullableProp(PropInfo) then
  begin
    W := GetNullableWrapper(AObject, PropInfo);
    if not Assigned(W) then
      Exit(False);
    if GetOrdProp(W, GetPropInfo(W, 'HasValue')) = 0 then
      Exit(False);
    VI := GetPropInfo(W, 'Value');
    if not Assigned(VI) then
      Exit(False);
    case VI^.PropType^.Kind of
      tkInteger, tkInt64, tkQWord:
        AValue := IntToStr(GetInt64Prop(W, VI));
      tkString, tkLString, tkAString, tkWString, tkUString:
        AValue := GetStrProp(W, VI);
    else
      Exit(False);
    end;
    Exit(True);
  end;

  case PropInfo^.PropType^.Kind of
    tkInteger, tkInt64, tkQWord:
      AValue := IntToStr(GetInt64Prop(AObject, PropInfo));
    // tkAString is what published AnsiString ({$H+} string) properties
    // report in objfpc mode; without it string keys came back empty
    tkString, tkLString, tkAString, tkWString, tkUString:
      AValue := GetStrProp(AObject, PropInfo);
  else
    // a kind a key cannot have
    Exit(False);
  end;
  Result := True;
end;

function GetKeyPropValue(AObject: TObject; const APropName: string): string;
begin
  // '' for no key and for a present empty string alike: the relation
  // loaders and the conditions take both as "no key"
  if not dKeyPropValue(AObject, APropName, Result) then
    Result := EmptyStr;
end;

procedure SetKeyPropValue(AObject: TObject; const APropName: string;
  const AValue: Int64);
var
  PropInfo: PPropInfo;
  W: TObject;
  VI: PPropInfo;
begin
  // symmetric to GetKeyPropValue: integer keys only, string/UUID keys
  // are managed by the caller
  PropInfo := GetPropInfo(AObject, APropName);
  if PropInfo = nil then
    Exit;

  // a nullable wrapper key: write through the published Value property,
  // which marks the wrapper (HasValue := True) like an assignment does
  if IsNullableProp(PropInfo) then
  begin
    W := GetNullableWrapper(AObject, PropInfo);
    if not Assigned(W) then
      Exit;
    VI := GetPropInfo(W, 'Value');
    if not Assigned(VI) then
      Exit;
    case VI^.PropType^.Kind of
      tkInteger, tkInt64, tkQWord:
        SetInt64Prop(W, VI, AValue);
    end;
    Exit;
  end;

  case PropInfo^.PropType^.Kind of
    tkInteger, tkInt64, tkQWord:
      SetInt64Prop(AObject, PropInfo, AValue);
  end;
end;

function KeyPropSupports(PI: PPropInfo): Boolean;
begin
  if IsNullableProp(PI) then
  begin
    // the declared property type tells: a wrapper instance the entity
    // never created is NULL, not a different key kind
    PI := GetPropInfo(PTypeInfo(GetTypeData(PI^.PropType)^.ClassType.ClassInfo),
      'Value');
    if PI = nil then
      Exit(False);
  end;
  Result := PI^.PropType^.Kind in [tkInteger, tkInt64, tkQWord, tkAString];
end;

function dKeyPropIsSet(AObject: TObject; PI: PPropInfo): Boolean;
var
  Value: string;
begin
  // whether the property holds a key by the propagation's own rule: ''
  // and '0' are "no value yet" (PropagateChildForeignKeys and its
  // BelongsTo twin), a nil or unset nullable wrapper is no key too. A
  // property that cannot be read at all (no getter, no field) holds
  // nothing the propagation could leave alone - False, so a caller
  // deciding on a write is not waved through by an unreadable property
  if not IsReadableProp(PI) then
    Exit(False);
  Result := dKeyPropValue(AObject, PI^.Name, Value) and
    (Value <> '') and (Value <> '0');
end;

function dFrameKeyComponent(const AValue: string): string;
begin
  Result := IntToStr(Length(AValue)) + ':' + AValue;
end;

function dSnapshotValues(AObject: TObject): string;
var
  C, I: Integer;
  PL: PPropList = nil;
  PI: PPropInfo;
  W: TObject;
  VI: PPropInfo;

  // one framed name+value component; FloatToStr is locale-dependent but
  // both snapshots of one comparison serialize in the same process with
  // the same settings, so the strings compare deterministically
  procedure AddComponent(const AName, AValue: string);
  begin
    Result := Result + dFrameKeyComponent(AName) +
      dFrameKeyComponent(AValue);
  end;

begin
  if not Assigned(AObject) then
    raise EdException.Create('AObject must not be nil.');
  Result := '';
  C := GetPropList(PTypeInfo(AObject.ClassInfo), PL);
  if not Assigned(PL) then
    Exit;
  try
    for I := 0 to Pred(C) do
    begin
      PI := PL^[I];
      case PI^.PropType^.Kind of
        tkAString:
          AddComponent(PI^.Name, GetStrProp(AObject, PI));
        tkChar:
          AddComponent(PI^.Name, IntToStr(GetOrdProp(AObject, PI)));
        tkInteger, tkInt64, tkQWord:
          AddComponent(PI^.Name, IntToStr(GetInt64Prop(AObject, PI)));
        tkBool:
          AddComponent(PI^.Name,
            IntToStr(Ord(GetOrdProp(AObject, PI) <> 0)));
        tkFloat:
          AddComponent(PI^.Name, FloatToStr(GetFloatProp(AObject, PI)));
        tkEnumeration:
          AddComponent(PI^.Name, GetEnumProp(AObject, PI));
        tkSet:
          AddComponent(PI^.Name, GetSetProp(AObject, PI, False));
        tkClass:
          // a nullable wrapper serializes as its HasValue/Value state,
          // every other class property carries no comparable value
          if IsNullableProp(PI) then
          begin
            // the getter may create the wrapper, like the mapping does.
            // State and payload must not collide: SQL NULL and a value
            // that reads 'null' are different column states, so every
            // present value travels with the 'v#' prefix while the bare
            // words ('nil', 'null', 'unsupported') stay reserved for
            // the wrapper state
            W := GetObjectProp(AObject, PI);
            if W = nil then
              AddComponent(PI^.Name, 'nil')
            else if GetOrdProp(W, GetPropInfo(W, 'HasValue')) = 0 then
              AddComponent(PI^.Name, 'null')
            else
            begin
              VI := GetPropInfo(W, 'Value');
              if not NullableKindSupported(VI) then
                AddComponent(PI^.Name, 'unsupported')
              else
                case VI^.PropType^.Kind of
                  tkAString:
                    AddComponent(PI^.Name, 'v#' + GetStrProp(W, VI));
                  tkChar:
                    AddComponent(PI^.Name,
                      'v#' + IntToStr(GetOrdProp(W, VI)));
                  tkInteger, tkInt64, tkQWord:
                    AddComponent(PI^.Name,
                      'v#' + IntToStr(GetInt64Prop(W, VI)));
                  tkBool:
                    AddComponent(PI^.Name,
                      'v#' + IntToStr(Ord(GetOrdProp(W, VI) <> 0)));
                  tkFloat:
                    AddComponent(PI^.Name,
                      'v#' + FloatToStr(GetFloatProp(W, VI)));
                end;
            end;
          end;
      end;
    end;
  finally
    FreeMem(PL);
  end;
end;

procedure dParameterizeSQL(var ASql: string; AParams: TParams);
var
  V: string;
  P: TParam;
  I: Integer;

  procedure Replace;
  { Replaces ':Name' case-insensitively, but only on token boundaries: the
    character following the parameter name must not be an identifier
    character (letter, digit or underscore). }
  var
    T: string;
    C: Char;
    I, J, N, L: Integer;
    Match: Boolean;
  begin
    N := Length(P.Name);
    L := Length(ASql);
    I := 1;
    T := '';
    while I <= L do
    begin
      if (N > 0) and (ASql[I] = ':') and (I + N <= L) then
      begin
        Match := True;
        for J := 1 to N do
          if UpCase(ASql[I + J]) <> UpCase(P.Name[J]) then
          begin
            Match := False;
            Break;
          end;
        if Match then
        begin
          if I + N < L then
            C := ASql[I + N + 1]
          else
            C := ' ';
          if not (C in ['A'..'Z', 'a'..'z', '0'..'9', '_']) then
          begin
            T += V;
            I += N + 1;
            Continue;
          end;
        end;
      end;
      T += ASql[I];
      Inc(I);
    end;
    ASql := T;
  end;

begin
  if not Assigned(AParams) then
    raise EdException.Create('AParams must not be nil.');
  for I := 0 to Pred(AParams.Count) do
  begin
    P := AParams[I];
    case P.DataType of
      ftString, ftDate, ftTime, ftDateTime, ftMemo, ftFixedChar, ftGuid:
        V := QuotedStr(P.AsString);
      ftFloat, ftCurrency, ftBCD:
        begin
          V := FloatToStr(P.AsFloat);
          V := StringReplace(V, ',', '.', []);
        end
    else
      V := P.AsString;
    end;
    Replace;
  end;
end;

function dResolveFields(AClass: TClass; AFields: TFields): TdFieldProps;
var
  I: Integer;
begin
  if not Assigned(AFields) then
    raise EdException.Create('AFields must not be nil.');
  Result := nil;
  SetLength(Result, AFields.Count);
  for I := 0 to Pred(AFields.Count) do
    if Assigned(AClass) then
      Result[I] := GetPropInfo(PTypeInfo(AClass.ClassInfo),
        AFields[I].FieldName)
    else
      Result[I] := nil;
end;

procedure dGetFields(AObject: TObject; AFields: TFields;
  const AResolved: TdFieldProps; const AUseUtf8: Boolean);
var
  I: Integer;
  F: TField;
  PI: PPropInfo;
begin
  if not Assigned(AObject) then
    raise EdException.Create('AObject must not be nil.');
  if not Assigned(AFields) then
    raise EdException.Create('AFields must not be nil.');
  if Length(AResolved) <> AFields.Count then
    raise EdException.Create('AResolved must match the AFields count: ' +
      'call dResolveFields for the same field list.');
  for I := 0 to Pred(AFields.Count) do
  begin
    F := AFields[I];
    PI := AResolved[I];
    if not Assigned(PI) then
      Continue;
    if GetNullableField(AObject, PI, F, AUseUtf8) then
      Continue;
    case PI^.PropType^.Kind of
      tkAString:
        if AUseUtf8 then
          SetStrProp(AObject, PI, UTF8Encode(F.AsString))
        else
          SetStrProp(AObject, PI, F.AsString);
      tkChar: SetOrdProp(AObject, PI, Ord(PChar(F.AsString)^));
      tkInteger: SetOrdProp(AObject, PI, F.AsInteger);
      tkInt64, tkQWord: SetInt64Prop(AObject, PI, F.AsLargeInt);
      tkBool: SetOrdProp(AObject, PI, Ord(F.AsBoolean));
      tkFloat:
        case PI^.PropType^.Name of
          'TDate': SetFloatProp(AObject, PI, Trunc(F.AsDateTime));
          'TTime': SetFloatProp(AObject, PI, Frac(F.AsDateTime));
          'TDateTime': SetFloatProp(AObject, PI, F.AsDateTime)
        else
          SetFloatProp(AObject, PI, F.AsFloat);
        end;
      tkEnumeration: SetEnumProp(AObject, PI, F.AsString);
      tkSet: SetSetProp(AObject, PI, F.AsString);
    end;
  end;
end;

procedure dGetFields(AObject: TObject; AFields: TFields;
  const AUseUtf8: Boolean);
begin
  // single-shot variant: resolve the fields against the class, then fill
  // (row loops resolve once per query via dResolveFields instead)
  if not Assigned(AObject) then
    raise EdException.Create('AObject must not be nil.');
  if not Assigned(AFields) then
    raise EdException.Create('AFields must not be nil.');
  dGetFields(AObject, AFields, dResolveFields(AObject.ClassType, AFields),
    AUseUtf8);
end;

procedure dSetFields(APropList: PPropList; const APropCount: Integer;
  AObject: TObject; AFields: TFields; const AUseUtf8: Boolean);
var
  F: TField;
  I: Integer;
  PI: PPropInfo;
begin
  if not Assigned(AObject) then
    raise EdException.Create('AObject must not be nil.');
  if APropCount < 1 then
    raise EdException.CreateFmt(
      'APropCount must be greater than zero. Probably, you need to publish ' +
      'the properties in the "%s" class.', [AObject.ClassName]);
  if not Assigned(APropList) then
    raise EdException.Create('APropList must not be nil.');
  if not Assigned(AFields) then
    raise EdException.Create('AFields must not be nil.');
  for I := 0 to Pred(APropCount) do
  begin
    PI := APropList^[I];
    F := AFields.FindField(PI^.Name);
    if not Assigned(F) then
      Continue;
    if SetNullableField(AObject, PI, F, AUseUtf8) then
      Continue;
    case PI^.PropType^.Kind of
      tkAString:
        if AUseUtf8 then
          F.AsString := UTF8Decode(GetStrProp(AObject, PI))
        else
          F.AsString := GetStrProp(AObject, PI);
      tkChar: F.AsString := Char(GetOrdProp(AObject, PI));
      tkInteger: F.AsInteger := GetOrdProp(AObject, PI);
      tkInt64, tkQWord: F.AsLargeInt := GetInt64Prop(AObject, PI);
      tkBool: F.AsBoolean := GetOrdProp(AObject, PI) <> 0;
      tkFloat:
        case PI^.PropType^.Name of
          'TDate': F.AsDateTime := Trunc(GetFloatProp(AObject, PI));
          'TTime': F.AsDateTime := Frac(GetFloatProp(AObject, PI));
          'TDateTime': F.AsDateTime := GetFloatProp(AObject, PI);
        else
          F.AsFloat := GetFloatProp(AObject, PI);
        end;
      tkEnumeration: F.AsString := GetEnumProp(AObject, PI);
      tkSet: F.AsString := GetSetProp(AObject, PI, False);
    end;
  end;
end;

procedure dSetFields(AObject: TObject; AFields: TFields;
  const AUseUtf8: Boolean);
var
  C: Integer;
  PL: PPropList = nil;
begin
  if not Assigned(AObject) then
    raise EdException.Create('AObject must not be nil.');
  C := GetPropList(PTypeInfo(AObject.ClassInfo), PL);
  if Assigned(PL) then
    try
      dUtils.dSetFields(PL, C, AObject, AFields, AUseUtf8);
    finally
      FreeMem(PL);
    end;
end;

procedure dGetParams(AObject: TObject; AParams: TParams;
  const AUseUtf8: Boolean);
var
  I: Integer;
  P: TParam;
  PI: PPropInfo;
begin
  if not Assigned(AObject) then
    raise EdException.Create('AObject must not be nil.');
  if not Assigned(AParams) then
    raise EdException.Create('AParams must not be nil.');
  for I := 0 to Pred(AParams.Count) do
  begin
    P := AParams[I];
    PI := GetPropInfo(PTypeInfo(AObject.ClassInfo), P.Name);
    if not Assigned(PI) then
      Continue;
    if GetNullableParam(AObject, PI, P, AUseUtf8) then
      Continue;
    case PI^.PropType^.Kind of
      tkAString:
        if AUseUtf8 then
          SetStrProp(AObject, PI, UTF8Encode(P.AsString))
        else
          SetStrProp(AObject, PI, P.AsString);
      tkChar: SetOrdProp(AObject, PI, Ord(PChar(P.AsString)^));
      tkInteger: SetOrdProp(AObject, PI, P.AsInteger);
      tkInt64, tkQWord: SetInt64Prop(AObject, PI, P.AsLargeInt);
      tkBool: SetOrdProp(AObject, PI, Ord(P.AsBoolean));
      tkFloat:
        case PI^.PropType^.Name of
          'TDate': SetFloatProp(AObject, PI, P.AsDate);
          'TTime': SetFloatProp(AObject, PI, P.AsTime);
          'TDateTime': SetFloatProp(AObject, PI, P.AsDateTime)
        else
          SetFloatProp(AObject, PI, P.AsFloat);
        end;
      tkEnumeration: SetEnumProp(AObject, PI, P.AsString);
      tkSet: SetSetProp(AObject, PI, P.AsString);
    end;
  end;
end;

procedure dSetParams(APropList: PPropList; const APropCount: Integer;
  AObject: TObject; AParams: TParams; const AUseUtf8: Boolean);
var
  P: TParam;
  I: Integer;
  PI: PPropInfo;
begin
  if not Assigned(AObject) then
    raise EdException.Create('AObject must not be nil.');
  if APropCount < 1 then
    raise EdException.CreateFmt(
      'APropCount must be greater than zero. Probably, you need to publish ' +
      'the properties in the "%s" class.', [AObject.ClassName]);
  if not Assigned(APropList) then
    raise EdException.Create('APropList must not be nil.');
  if not Assigned(AParams) then
    raise EdException.Create('AParams must not be nil.');
  for I := 0 to Pred(APropCount) do
  begin
    PI := APropList^[I];
    P := AParams.FindParam(PI^.Name);
    if not Assigned(P) then
      Continue;
    if SetNullableParam(AObject, PI, P, AUseUtf8) then
      Continue;
    case PI^.PropType^.Kind of
      tkAString:
        if AUseUtf8 then
          P.AsString := UTF8Decode(GetStrProp(AObject, PI))
        else
          P.AsString := GetStrProp(AObject, PI);
      tkChar: P.AsString := Char(GetOrdProp(AObject, PI));
      tkInteger: P.AsInteger := GetOrdProp(AObject, PI);
      tkInt64, tkQWord: P.AsLargeInt := GetInt64Prop(AObject, PI);
      tkBool: P.AsBoolean := GetOrdProp(AObject, PI) <> 0;
      tkFloat:
        case PI^.PropType^.Name of
          'TDate': P.AsDate := Trunc(GetFloatProp(AObject, PI));
          'TTime': P.AsTime := Frac(GetFloatProp(AObject, PI));
          'TDateTime': P.AsDateTime := GetFloatProp(AObject, PI);
        else
          P.AsFloat := GetFloatProp(AObject, PI);
        end;
      tkEnumeration: P.AsString := GetEnumProp(AObject, PI);
      tkSet: P.AsString := GetSetProp(AObject, PI, False);
    end;
  end;
end;

procedure dSetParams(AObject: TObject; AParams: TParams;
  const AUseUtf8: Boolean);
var
  C: Integer;
  PL: PPropList = nil;
begin
  if not Assigned(AObject) then
    raise EdException.Create('AObject must not be nil.');
  C := GetPropList(PTypeInfo(AObject.ClassInfo), PL);
  if Assigned(PL) then
    try
      dUtils.dSetParams(PL, C, AObject, AParams, AUseUtf8);
    finally
      FreeMem(PL);
    end;
end;

end.
