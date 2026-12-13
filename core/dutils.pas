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

const
  dNullParam: string = 'null';
  dNullStr: string = '';
  dNullChar: Char = #0;
  dNullInt: Integer = 0;
  dNullInt64: Int64 = 0;
  dNullFloat: Double = 0;
  dNullBoolean: Boolean = False;
  dNullDate: TDate = 0;
  dNullTime: TTime = 0;
  dNullDateTime: TDateTime = 0;
  dNullEnum: string = '';
  dNullSet: string = '';

procedure dParameterizeSQL(var ASql: string; AParams: TParams;
  const ANulls: Boolean = False);
procedure dGetFields(AObject: TObject; AFields: TFields;
  const ANulls: Boolean = False; const AUseUtf8: Boolean = False); overload;
procedure dGetFields(AObject: TObject; AFields: TFields;
  const AResolved: TdFieldProps; const ANulls: Boolean = False;
  const AUseUtf8: Boolean = False); overload;
function dResolveFields(AClass: TClass; AFields: TFields): TdFieldProps;
procedure dSetFields(APropList: PPropList; const APropCount: Integer;
  AObject: TObject; AFields: TFields; const ANulls: Boolean = False;
  const AUseUtf8: Boolean = False); overload;
procedure dSetFields(AObject: TObject; AFields: TFields;
  const ANulls: Boolean = False; const AUseUtf8: Boolean = False); overload;
procedure dGetParams(AObject: TObject; AParams: TParams;
  const ANulls: Boolean = False; const AUseUtf8: Boolean = False);
procedure dSetParams(APropList: PPropList; const APropCount: Integer;
  AObject: TObject; AParams: TParams; const ANulls: Boolean = False;
  const AUseUtf8: Boolean = False); overload;
procedure dSetParams(AObject: TObject; AParams: TParams;
  const ANulls: Boolean = False; const AUseUtf8: Boolean = False); overload;
function GetKeyPropValue(AObject: TObject; const APropName: string): string;
// The key property's value as text; False when AObject has no such key -
// the property is missing or of a kind a key cannot have, or a nullable
// wrapper that is not set. A present empty string is a value:
// GetKeyPropValue answers '' for both and cannot tell them apart
function dKeyPropValue(AObject: TObject; const APropName: string;
  out AValue: string): Boolean;
procedure SetKeyPropValue(AObject: TObject; const APropName: string;
  const AValue: Int64);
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
  HasValue=False (or a nil wrapper) means NULL regardless of the Nulls
  switch, and a real value never trips the sentinel comparisons (a 0
  stays 0, an empty string stays an empty string). }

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

procedure dParameterizeSQL(var ASql: string; AParams: TParams;
  const ANulls: Boolean);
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
  if ANulls then
    for I := 0 to Pred(AParams.Count) do
    begin
      P := AParams[I];
      case P.DataType of
        ftString, ftDate, ftTime, ftDateTime, ftMemo, ftFixedChar, ftGuid:
          if P.IsNull then
            V := dNullParam
          else
            V := QuotedStr(P.AsString);
        ftFloat, ftCurrency, ftBCD:
          if P.IsNull then
            V := dNullParam
          else
          begin
            V := FloatToStr(P.AsFloat);
            V := StringReplace(V, ',', '.', []);
          end;
      else
        if P.IsNull then
          V := dNullParam
        else
          V := P.AsString;
      end;
      Replace;
    end
  else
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
  const AResolved: TdFieldProps; const ANulls: Boolean;
  const AUseUtf8: Boolean);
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
  if ANulls then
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
          begin
            if F.IsNull then
              SetStrProp(AObject, PI, dNullStr)
            else
              SetStrProp(AObject, PI, UTF8Encode(F.AsString));
          end
          else
          begin
            if F.IsNull then
              SetStrProp(AObject, PI, dNullStr)
            else
              SetStrProp(AObject, PI, F.AsString);
          end;
        tkChar:
          if F.IsNull then
            SetOrdProp(AObject, PI, Ord(dNullChar))
          else
            SetOrdProp(AObject, PI, Ord(PChar(F.AsString)^));
        tkInteger:
          if F.IsNull then
            SetOrdProp(AObject, PI, dNullInt)
          else
            SetOrdProp(AObject, PI, F.AsInteger);
        tkInt64, tkQWord:
          if F.IsNull then
            SetInt64Prop(AObject, PI, dNullInt64)
          else
            SetInt64Prop(AObject, PI, F.AsLargeInt);
        tkBool:
          if F.IsNull then
            SetOrdProp(AObject, PI, Ord(dNullBoolean))
          else
            SetOrdProp(AObject, PI, Ord(F.AsBoolean));
        tkFloat:
          case PI^.PropType^.Name of
            'TDate':
              if F.IsNull then
                SetFloatProp(AObject, PI, dNullDate)
              else
                SetFloatProp(AObject, PI, Trunc(F.AsDateTime));
            'TTime':
              if F.IsNull then
                SetFloatProp(AObject, PI, dNullTime)
              else
                SetFloatProp(AObject, PI, Frac(F.AsDateTime));
            'TDateTime':
              if F.IsNull then
                SetFloatProp(AObject, PI, dNullDateTime)
              else
                SetFloatProp(AObject, PI, F.AsDateTime)
          else
            if F.IsNull then
              SetFloatProp(AObject, PI, dNullFloat)
            else
              SetFloatProp(AObject, PI, F.AsFloat);
          end;
        tkEnumeration:
          if F.IsNull then
            SetEnumProp(AObject, PI, dNullEnum)
          else
            SetEnumProp(AObject, PI, F.AsString);
        tkSet:
          if F.IsNull then
            SetSetProp(AObject, PI, dNullSet)
          else
            SetSetProp(AObject, PI, F.AsString);
      end;
    end
  else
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

procedure dGetFields(AObject: TObject; AFields: TFields; const ANulls: Boolean;
  const AUseUtf8: Boolean);
begin
  // single-shot variant: resolve the fields against the class, then fill
  // (row loops resolve once per query via dResolveFields instead)
  if not Assigned(AObject) then
    raise EdException.Create('AObject must not be nil.');
  if not Assigned(AFields) then
    raise EdException.Create('AFields must not be nil.');
  dGetFields(AObject, AFields, dResolveFields(AObject.ClassType, AFields),
    ANulls, AUseUtf8);
end;

procedure dSetFields(APropList: PPropList; const APropCount: Integer;
  AObject: TObject; AFields: TFields; const ANulls: Boolean;
  const AUseUtf8: Boolean);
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
  if ANulls then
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
          begin
            F.AsString := UTF8Decode(GetStrProp(AObject, PI));
            if F.AsString = dNullStr then
              F.Clear;
          end
          else
          begin
            F.AsString := GetStrProp(AObject, PI);
            if F.AsString = dNullStr then
              F.Clear;
          end;
        tkChar:
          begin
            F.AsString := Char(GetOrdProp(AObject, PI));
            if F.AsString = dNullChar then
              F.Clear;
          end;
        tkInteger:
          begin
            F.AsInteger := GetOrdProp(AObject, PI);
            if F.AsInteger = dNullInt then
              F.Clear;
          end;
        tkInt64, tkQWord:
          begin
            F.AsLargeInt := GetInt64Prop(AObject, PI);
            if F.AsLargeInt = dNullInt64 then
              F.Clear;
          end;
        tkBool:
          begin
            F.AsBoolean := GetOrdProp(AObject, PI) <> 0;
            if F.AsBoolean = dNullBoolean then
              F.Clear;
          end;
        tkFloat:
          case PI^.PropType^.Name of
            'TDate':
              begin
                F.AsDateTime := Trunc(GetFloatProp(AObject, PI));
                if F.AsDateTime = dNullDate then
                  F.Clear;
              end;
            'TTime':
              begin
                F.AsDateTime := Frac(GetFloatProp(AObject, PI));
                if F.AsDateTime = dNullTime then
                  F.Clear;
              end;
            'TDateTime':
              begin
                F.AsDateTime := GetFloatProp(AObject, PI);
                if F.AsDateTime = dNullDateTime then
                  F.Clear;
              end
          else
            F.AsFloat := GetFloatProp(AObject, PI);
            if F.AsFloat = dNullFloat then
              F.Clear;
          end;
        tkEnumeration:
          begin
            F.AsString := GetEnumProp(AObject, PI);
            if F.AsString = dNullEnum then
              F.Clear;
          end;
        tkSet:
          begin
            F.AsString := GetSetProp(AObject, PI, False);
            if F.AsString = dNullSet then
              F.Clear;
          end;
      end;
    end
  else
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

procedure dSetFields(AObject: TObject; AFields: TFields; const ANulls: Boolean;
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
      dUtils.dSetFields(PL, C, AObject, AFields, ANulls, AUseUtf8);
    finally
      FreeMem(PL);
    end;
end;

procedure dGetParams(AObject: TObject; AParams: TParams; const ANulls: Boolean;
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
  if ANulls then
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
          begin
            if P.IsNull then
              SetStrProp(AObject, PI, dNullStr)
            else
              SetStrProp(AObject, PI, UTF8Encode(P.AsString));
          end
          else
          begin
            if P.IsNull then
              SetStrProp(AObject, PI, dNullStr)
            else
              SetStrProp(AObject, PI, P.AsString);
          end;
        tkChar:
          if P.IsNull then
            SetOrdProp(AObject, PI, Ord(dNullChar))
          else
            SetOrdProp(AObject, PI, Ord(PChar(P.AsString)^));
        tkInteger:
          if P.IsNull then
            SetOrdProp(AObject, PI, dNullInt)
          else
            SetOrdProp(AObject, PI, P.AsInteger);
        tkInt64, tkQWord:
          if P.IsNull then
            SetInt64Prop(AObject, PI, dNullInt64)
          else
            SetInt64Prop(AObject, PI, P.AsLargeInt);
        tkBool:
          if P.IsNull then
            SetOrdProp(AObject, PI, Ord(dNullBoolean))
          else
            SetOrdProp(AObject, PI, Ord(P.AsBoolean));
        tkFloat:
          case PI^.PropType^.Name of
            'TDate':
              if P.IsNull then
                SetFloatProp(AObject, PI, dNullDate)
              else
                SetFloatProp(AObject, PI, P.AsDate);
            'TTime':
              if P.IsNull then
                SetFloatProp(AObject, PI, dNullTime)
              else
                SetFloatProp(AObject, PI, P.AsTime);
            'TDateTime':
              if P.IsNull then
                SetFloatProp(AObject, PI, dNullDateTime)
              else
                SetFloatProp(AObject, PI, P.AsDateTime)
          else
            if P.IsNull then
              SetFloatProp(AObject, PI, dNullFloat)
            else
              SetFloatProp(AObject, PI, P.AsFloat);
          end;
        tkEnumeration:
          if P.IsNull then
            SetEnumProp(AObject, PI, dNullEnum)
          else
            SetEnumProp(AObject, PI, P.AsString);
        tkSet:
          if P.IsNull then
            SetSetProp(AObject, PI, dNullSet)
          else
            SetSetProp(AObject, PI, P.AsString);
      end;
    end
  else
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
  AObject: TObject; AParams: TParams; const ANulls: Boolean;
  const AUseUtf8: Boolean);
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
  if ANulls then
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
          begin
            P.AsString := UTF8Decode(GetStrProp(AObject, PI));
            if P.AsString = dNullStr then
              P.Clear;
          end
          else
          begin
            P.AsString := GetStrProp(AObject, PI);
            if P.AsString = dNullStr then
              P.Clear;
          end;
        tkChar:
          begin
            P.AsString := Char(GetOrdProp(AObject, PI));
            if P.AsString = dNullChar then
              P.Clear;
          end;
        tkInteger:
          begin
            P.AsInteger := GetOrdProp(AObject, PI);
            if P.AsInteger = dNullInt then
              P.Clear;
          end;
        tkInt64, tkQWord:
          begin
            P.AsLargeInt := GetInt64Prop(AObject, PI);
            if P.AsLargeInt = dNullInt64 then
              P.Clear;
          end;
        tkBool:
          begin
            P.AsBoolean := GetOrdProp(AObject, PI) <> 0;
            if P.AsBoolean = dNullBoolean then
              P.Clear;
          end;
        tkFloat:
          case PI^.PropType^.Name of
            'TDate':
              begin
                P.AsDate := Trunc(GetFloatProp(AObject, PI));
                if P.AsDate = dNullDate then
                  P.Clear;
              end;
            'TTime':
              begin
                P.AsTime := Frac(GetFloatProp(AObject, PI));
                if P.AsTime = dNullTime then
                  P.Clear;
              end;
            'TDateTime':
              begin
                P.AsDateTime := GetFloatProp(AObject, PI);
                if P.AsDateTime = dNullDateTime then
                  P.Clear;
              end
          else
            P.AsFloat := GetFloatProp(AObject, PI);
            if P.AsFloat = dNullFloat then
              P.Clear;
          end;
        tkEnumeration:
          begin
            P.AsString := GetEnumProp(AObject, PI);
            if P.AsString = dNullEnum then
              P.Clear;
          end;
        tkSet:
          begin
            P.AsString := GetSetProp(AObject, PI, False);
            if P.AsString = dNullSet then
              P.Clear;
          end;
      end;
    end
  else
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

procedure dSetParams(AObject: TObject; AParams: TParams; const ANulls: Boolean;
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
      dUtils.dSetParams(PL, C, AObject, AParams, ANulls, AUseUtf8);
    finally
      FreeMem(PL);
    end;
end;

end.
