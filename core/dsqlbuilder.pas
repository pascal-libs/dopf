(*
  Duall Sistemas, SQL Builder Classes

  Copyright (C) 2014 Silvio Clecio

  See the file LICENSE.txt, included in this distribution,
  for details about the copyright.

  This library is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
*)

unit dSqlBuilder;

{$i dopf.inc}

interface

uses
  dClasses, dUtils, Classes, SysUtils, TypInfo;

type
  EdTable = class(EdException);

  EdSqlBuilder = class(EdException);

  { TdVersionStrings }

  { String list that keeps a version counter in sync with its content:
    TdGTable stamps table configuration changes for the SQL caches. }
  TdVersionStrings = class(TStringList)
  private
    FVersion: PInteger;
  public
    constructor Create(AVersion: PInteger); reintroduce;
  protected
    procedure Changed; override;
  end;

  { TdGTable }

  generic TdGTable<T> = class(TdObject)
  private
    FPrimaryKeys: TStrings;
    FPropCount: Integer;
    FPropList: PPropList;
    FName: string;
    FIgnoredFields: TStrings;
    FWatchedFields: Tstrings;
    FVersion: Integer;
    procedure SetName(const AValue: string);
  public
    constructor Create; virtual;
    destructor Destroy; override;
    property PropCount: Integer read FPropCount;
    property PropList: PPropList read FPropList;
    // Bumped on every change that affects the generated SQL: the table name
    // and the content of the three lists. SQL caches compare it to drop
    // stale statements.
    property Version: Integer read FVersion;
  published
    property Name: string read FName write SetName;
    property PrimaryKeys: TStrings read FPrimaryKeys;
    property IgnoredFields: TStrings read FIgnoredFields;
    property WatchedFields: TStrings read FWatchedFields;
  end;

  { TdSqlBuilder }

  TdSqlBuilder = class(TdComponent)
  public
    procedure Build(out ASql: string;
      const ACondition: Boolean = True; AFieldQuote: String = ''); virtual; abstract;
  end;

  { TdGSqlBuilder }

  generic TdGSqlBuilder<T> = class(TdSqlBuilder)
  private
    FTable: T;
  protected
    procedure CheckTableName; virtual;
  public
    procedure SetTable(ATable: T);
  end;

  { TdGSelectBuilder }

  generic TdGSelectBuilder<T> = class(specialize TdGSqlBuilder<T>)
  public
    class function MakeFields(ATable: T; out AFields: string;
      const AIgnoreWildcard: Boolean; AFieldQuote: String = ''): Boolean; virtual;
    procedure Build(out ASql: string;
      const AIgnoreWildcard: Boolean = True; AFieldQuote: String = ''); override;
  end;

  { TdGInsertBuilder }

  generic TdGInsertBuilder<T> = class(specialize TdGSqlBuilder<T>)
  public
    class function MakeFields(ATable: T; out AFields, AParams: string;
      const AIgnorePrimaryKeys: Boolean; AFieldQuote: String = ''): Boolean; virtual;
    procedure Build(out ASql: string;
      const AIgnorePrimaryKeys: Boolean = True; AFieldQuote: String = ''); override;
  end;

  { TdGUpdateBuilder }

  generic TdGUpdateBuilder<T> = class(specialize TdGSqlBuilder<T>)
  public
    class function MakeFields(ATable: T; out AFields, AParams: string;
      const AIgnorePrimaryKeys: Boolean; AFieldQuote: String = ''): Boolean; virtual;
    procedure Build(out ASql: string;
      const AIgnorePrimaryKeys: Boolean = True; AFieldQuote: String = ''); override;
  end;

  { TdGDeleteBuilder }

  generic TdGDeleteBuilder<T> = class(specialize TdGSqlBuilder<T>)
  public
    class function MakeParams(ATable: T; out AParams: string;
      const AIgnoreProperties: Boolean; AFieldQuote: String = ''): Boolean; virtual;
    procedure Build(out ASql: string;
      const AIgnoreProperties: Boolean = True; AFieldQuote: String = ''); override;
  end;

const
  // Field name under which the batch join select (BuildJoinSelectIn)
  // exposes the mapping table's local key: it tells which owner entity each
  // result row belongs to. The column is selected FIRST, before t.*, so a
  // FindField by this name resolves to the mapping key even when the target
  // table pulls in a column of the same name (the driver then renames the
  // target's copy, never ours).
  dBatchOwnerKeyField = 'd_owner_key';

  // Prefix of the joined-table aliases and the aliased result columns of
  // the eager select (BuildEagerSelect): a HasMany('Orders', ...) leg is
  // joined as "LEFT JOIN orders d_Orders" and its columns arrive as
  // d_Orders_id, d_Orders_personid, ... Same d_-family as
  // dBatchOwnerKeyField: a parent property named like a column alias would
  // receive the child value (a documented limitation of the eager path).
  // Past dEagerAliasMaxLength an alias takes its index form: the leg's
  // table becomes d_<leg index>, a column alias that is still too long
  // d_<leg index>_<column index>. An index form never meets a natural
  // alias - a relation name is an identifier and does not start with a
  // digit
  dEagerAliasPrefix = 'd_';

type
  { TdEagerJoinLeg - one LEFT JOIN leg of the eager select
    (TdRelationSelectBuilder.BuildEagerSelect): a relation of the FROM
    table joined by its own key columns, its columns aliased under the
    relation name. }
  TdEagerJoinLeg = record
    // The relation's property name: the joined-table alias and the aliased
    // result columns are derived from it (d_Orders, d_Orders_id, ...) as
    // long as they fit dEagerAliasMaxLength
    PropertyName: string;
    // The joined (target) table
    TableName: string;
    // Column of the joined table the leg matches on (HasMany: the target
    // column holding the owner key, orders.personid)
    KeyColumn: string;
    // Column of the FROM table KeyColumn references (the relation's local
    // key property, persons.id)
    ParentKeyColumn: string;
    // Plain comma-separated list of the joined table's columns (the target
    // entity's published properties, no spaces); each is selected as
    // <alias>.<column> AS <alias>_<column>. The order is part of the
    // contract: an alias past dEagerAliasMaxLength carries the column's
    // index in this list
    Columns: string;
  end;

  { TdRelationSelectBuilder - SELECT builder for relation queries }

  TdRelationSelectBuilder = class(TdObject)
  public
    class function BuildSelect(const ATargetTable, AKeyColumn: string;
      const AOrderById: Boolean = False): string;
    class function BuildJoinSelect(const ATargetTable, AMappingTable, AForeignKey, ALocalKey: string): string;
    class function SelectParamName(const AKeyColumn: string): string;
    class function JoinParamName(const ALocalKey: string): string;
    // Batch variants: an IN (...) list with <AParamCount> individually named
    // placeholders (see SelectInParamName) instead of a single parameter.
    class function SelectInParamName(const AKeyColumn: string; const AIndex: Integer): string;
    class function BuildSelectIn(const ATargetTable, AKeyColumn: string;
      const AParamCount: Integer; const AOrderById: Boolean = False): string;
    class function BuildJoinSelectIn(const ATargetTable, AMappingTable, AForeignKey,
      ALocalKey: string; const AParamCount: Integer): string;
    // Eager variants: the parents and their children of one query, the
    // child columns aliased per relation (see TdEagerJoinLeg). The parent
    // columns are emitted table-qualified (a joined child table may carry
    // same-named columns); the statement ends after the JOINs - a caller
    // condition and the ordering sit between it and the tail.
    //
    // EagerAlias is the joined-table alias of leg ALegIndex (d_Orders),
    // EagerColumnAlias the alias of its column AColumnIndex (d_Orders_id):
    // the names BuildEagerSelect emits and the eager loader looks its
    // child fields up by. Past dEagerAliasMaxLength they take their index
    // form (see dEagerAliasPrefix) - ALegIndex is the leg's position in
    // the join list, AColumnIndex the column's in the leg's column list
    class function EagerAlias(const APropertyName: string;
      const ALegIndex: Integer): string;
    class function EagerColumnAlias(const APropertyName, AColumn: string;
      const ALegIndex, AColumnIndex: Integer): string;
    class function BuildEagerSelect(const ATable, AParentColumns: string;
      const AJoins: array of TdEagerJoinLeg): string;
  end;

var
  dDefaultPrimaryKeyName: ShortString = 'id';
  // Longest eager alias, in bytes, a server keeps as it was written. The
  // default is PostgreSQL's identifier limit: the server truncates a
  // longer alias silently, and the eager loader would look the child
  // columns up by names that never come back. Lower it for a server with
  // a shorter limit (Firebird 3: 31)
  dEagerAliasMaxLength: Integer = 63;

implementation

{ TdVersionStrings }

constructor TdVersionStrings.Create(AVersion: PInteger);
begin
  inherited Create;
  FVersion := AVersion;
end;

procedure TdVersionStrings.Changed;
begin
  inherited Changed;
  // any content change can alter the generated SQL
  if Assigned(FVersion) then
    Inc(FVersion^);
end;

{ TdGTable }

constructor TdGTable.Create;
begin
  inherited Create;
  FPropCount := GetPropList(PTypeInfo(T.ClassInfo), FPropList);
  FPrimaryKeys := TdVersionStrings.Create(@FVersion);
  FPrimaryKeys.Add(dDefaultPrimaryKeyName);
  FIgnoredFields := TdVersionStrings.Create(@FVersion);
  FWatchedFields := TdVersionStrings.Create(@FVersion);
end;

destructor TdGTable.Destroy;
begin
  if Assigned(FPropList) then
    FreeMem(FPropList);
  FPrimaryKeys.Free;
  FIgnoredFields.Free;
  FWatchedFields.Free;
  inherited Destroy;
end;

procedure TdGTable.SetName(const AValue: string);
begin
  if Trim(AValue) = '' then
    Exit;
  if AValue <> FName then
  begin
    FName := LowerCase(AValue);
    Inc(FVersion);
  end;
end;

{ TdGSqlBuilder }

procedure TdGSqlBuilder.CheckTableName;
begin
  if Trim(FTable.Name) = '' then
    raise EdSqlBuilder.Create('Table name must not be empty.');
end;

procedure TdGSqlBuilder.SetTable(ATable: T);
begin
  FTable := ATable;
end;

{ TdGSelectBuilder }

class function TdGSelectBuilder.MakeFields(ATable: T; out AFields: string;
  const AIgnoreWildcard: Boolean; AFieldQuote: String): Boolean;
var
  N: string;
  I: Integer;
begin
  Result := (ATable <> nil) and Assigned(ATable.PropList);
  if not Result then
    Exit;
  if not AIgnoreWildcard then
  begin
    AFields := '*';
    Exit;
  end;
  AFields:=EmptyStr;
  for I := 0 to Pred(ATable.PropCount) do
  begin
    N := ATable.PropList^[I]^.Name;
    if (ATable.WatchedFields.Count<>0) and (ATable.WatchedFields.IndexOf(N) = -1) then
      Continue;
    if ATable.IgnoredFields.IndexOf(N) > -1 then
      Continue;
    AFields += AFieldQuote + N + AFieldQuote + ', ';
  end;
  if AFields <> '' then
    SetLength(AFields, Length(AFields) - 2);
  AFields := LowerCase(AFields);
  if AFields = '' then
    raise EdSqlBuilder.Create('Field list must not be empty.');
end;

procedure TdGSelectBuilder.Build(out ASql: string; const AIgnoreWildcard: Boolean;
  AFieldQuote: String);
var
  FS: string;
begin
  if MakeFields(FTable, FS, AIgnoreWildcard, aFieldQuote) then
  begin
    CheckTableName;
    ASql := 'SELECT ' + FS + ' FROM ' + FTable.Name;
  end;
end;

{ TdGInsertBuilder }

class function TdGInsertBuilder.MakeFields(ATable: T; out AFields, AParams: string;
  const AIgnorePrimaryKeys: Boolean; AFieldQuote: String): Boolean;
var
  N: string;
  I: Integer;
begin
  AFields := '';
  AParams := '';
  Result := (ATable <> nil) and Assigned(ATable.PropList);
  if not Result then
    Exit;
  for I := 0 to Pred(ATable.PropCount) do
  begin
    N := ATable.PropList^[I]^.Name;
    if (ATable.IgnoredFields.IndexOf(N) > -1) or
      (AIgnorePrimaryKeys and (ATable.PrimaryKeys.IndexOf(N) > -1)) or
      ((ATable.WatchedFields.Count <> 0) and (ATable.WatchedFields.IndexOf(N) = -1))  then
      Continue;
    AFields += AFieldQuote + N + AFieldQuote + ', ';
    AParams += ':' + N + ', ';
  end;
  if AFields <> '' then
    SetLength(AFields, Length(AFields) - 2);
  if AParams <> '' then
    SetLength(AParams, Length(AParams) - 2);
  AFields := LowerCase(AFields);
  AParams := LowerCase(AParams);
  // AParams is built in lockstep with AFields: one check covers both.
  if AFields = '' then
    raise EdSqlBuilder.Create('Field list must not be empty.');
end;

procedure TdGInsertBuilder.Build(out ASql: string; const AIgnorePrimaryKeys: Boolean;
  AFieldQuote: String);
var
  FS, PS: string;
begin
  if MakeFields(FTable, FS, PS, AIgnorePrimaryKeys, AFieldQuote) then
  begin
    CheckTableName;
    ASql := 'INSERT INTO ' + FTable.Name + ' (' + FS + ') ' +
      'VALUES (' + PS + ')';
  end;
end;

{ TdGUpdateBuilder }

class function TdGUpdateBuilder.MakeFields(ATable: T; out AFields, AParams: string;
  const AIgnorePrimaryKeys: Boolean; AFieldQuote: String): Boolean;
var
  N, P: string;
  I, X: Integer;
begin
  AFields := '';
  AParams := '';
  Result := (ATable <> nil) and Assigned(ATable.PropList);
  if not Result then
    Exit;
  for I := 0 to Pred(ATable.PropCount) do
  begin
    N := ATable.PropList^[I]^.Name;
    X := ATable.PrimaryKeys.IndexOf(N);
    if X > -1 then
    begin
      P := ATable.PrimaryKeys[X];
      AParams += AFieldQuote + P + AFieldQuote + ' = :' + P + ' AND ';
      if AIgnorePrimaryKeys then
        Continue;
    end;
    if (ATable.WatchedFields.Count <> 0) and (ATable.WatchedFields.IndexOf(N) = -1) then
      Continue;
    if ATable.IgnoredFields.IndexOf(N) > -1 then
      Continue;
    AFields += AFieldQuote + N + AFieldQuote + ' = :' + N + ', '
  end;
  if AFields <> '' then
    SetLength(AFields, Length(AFields) - 2);
  AFields := LowerCase(AFields);
  if AParams <> '' then
    SetLength(AParams, Length(AParams) - 5);
  AParams := LowerCase(AParams);
  if AFields = '' then
    raise EdSqlBuilder.Create('Field list must not be empty.');
  if AParams = '' then
    raise EdSqlBuilder.Create('Condition list must not be empty.');
end;

procedure TdGUpdateBuilder.Build(out ASql: string; const AIgnorePrimaryKeys: Boolean;
  AFieldQuote: String);
var
  FS, PS: string;
begin
  if MakeFields(FTable, FS, PS, AIgnorePrimaryKeys, AFieldQuote) then
  begin
    CheckTableName;
    ASQL := 'UPDATE ' + FTable.Name + ' SET ' + FS + ' WHERE ' + PS;
  end;
end;

{ TdGDeleteBuilder }

class function TdGDeleteBuilder.MakeParams(ATable: T; out AParams: string;
  const AIgnoreProperties: Boolean; AFieldQuote: String): Boolean;
var
  N, P: string;
  I, X: Integer;
begin
  AParams := '';
  Result := (ATable <> nil) and Assigned(ATable.PropList);
  if not Result then
    Exit;
  for I := 0 to Pred(ATable.PropCount) do
  begin
    N := ATable.PropList^[I]^.Name;
    X := ATable.PrimaryKeys.IndexOf(N);
    if X > -1 then
    begin
      P := ATable.PrimaryKeys[X];
      AParams += AFieldQuote + P + AFieldQuote + ' = :' + P + ' AND ';
    end
    else
    begin
      if (ATable.WatchedFields.Count <> 0) and (ATable.WatchedFields.IndexOf(N) = -1) then
        Continue;
      if ATable.IgnoredFields.IndexOf(N) > -1 then
        Continue;
      if not AIgnoreProperties then
        AParams += AFieldQuote + N + AFieldQuote + ' = :' + N + ' AND ';
    end;
  end;
  if AParams <> '' then
    SetLength(AParams, Length(AParams) - 5);
  AParams := LowerCase(AParams);
  if AParams = '' then
    raise EdSqlBuilder.Create('Condition list must not be empty.');
end;

procedure TdGDeleteBuilder.Build(out ASql: string; const AIgnoreProperties: Boolean;
  AFieldQuote: String);
var
  PS: string;
begin
  if MakeParams(FTable, PS, AIgnoreProperties, AFieldQuote) then
  begin
    CheckTableName;
    ASQL := 'DELETE FROM ' + FTable.Name + ' WHERE ' + PS;
  end;
end;

{ TdRelationSelectBuilder }

class function TdRelationSelectBuilder.SelectParamName(const AKeyColumn: string): string;
begin
  Result := AKeyColumn;
end;

class function TdRelationSelectBuilder.JoinParamName(const ALocalKey: string): string;
begin
  // The mapping table holds the local side under <localkey>_id (core convention).
  Result := ALocalKey + '_id';
end;

class function TdRelationSelectBuilder.BuildSelect(const ATargetTable, AKeyColumn: string;
  const AOrderById: Boolean): string;
begin
  if Trim(ATargetTable) = '' then
    raise EdSqlBuilder.Create('Table name must not be empty.');
  if Trim(AKeyColumn) = '' then
    raise EdSqlBuilder.Create('Key column must not be empty.');
  Result := 'SELECT * FROM ' + ATargetTable + ' WHERE ' + AKeyColumn + ' = :' + AKeyColumn;
  if AOrderById then
    Result := Result + ' ORDER BY id';
end;

class function TdRelationSelectBuilder.BuildJoinSelect(const ATargetTable, AMappingTable, AForeignKey,
  ALocalKey: string): string;
begin
  if Trim(ATargetTable) = '' then
    raise EdSqlBuilder.Create('Table name must not be empty.');
  if Trim(AMappingTable) = '' then
    raise EdSqlBuilder.Create('Mapping table must not be empty.');
  if Trim(AForeignKey) = '' then
    raise EdSqlBuilder.Create('Foreign key must not be empty.');
  if Trim(ALocalKey) = '' then
    raise EdSqlBuilder.Create('Local key must not be empty.');
  Result := 'SELECT t.* FROM ' + ATargetTable + ' t INNER JOIN ' + AMappingTable + ' m ' +
    'ON t.id = m.' + AForeignKey + ' WHERE m.' + JoinParamName(ALocalKey) +
    ' = :' + JoinParamName(ALocalKey) + ' ORDER BY t.id';
end;

class function TdRelationSelectBuilder.SelectInParamName(const AKeyColumn: string;
  const AIndex: Integer): string;
begin
  Result := AKeyColumn + '_' + IntToStr(AIndex);
end;

class function TdRelationSelectBuilder.BuildSelectIn(const ATargetTable, AKeyColumn: string;
  const AParamCount: Integer; const AOrderById: Boolean): string;
var
  I: Integer;
begin
  if Trim(ATargetTable) = '' then
    raise EdSqlBuilder.Create('Table name must not be empty.');
  if Trim(AKeyColumn) = '' then
    raise EdSqlBuilder.Create('Key column must not be empty.');
  if AParamCount < 1 then
    raise EdSqlBuilder.Create('Param count must be positive.');
  Result := 'SELECT * FROM ' + ATargetTable + ' WHERE ' + AKeyColumn + ' IN (:' +
    SelectInParamName(AKeyColumn, 0);
  for I := 1 to Pred(AParamCount) do
    Result := Result + ',:' + SelectInParamName(AKeyColumn, I);
  Result := Result + ')';
  if AOrderById then
    Result := Result + ' ORDER BY id';
end;

class function TdRelationSelectBuilder.BuildJoinSelectIn(const ATargetTable, AMappingTable,
  AForeignKey, ALocalKey: string; const AParamCount: Integer): string;
var
  I: Integer;
  LocalColumn: string;
begin
  if Trim(ATargetTable) = '' then
    raise EdSqlBuilder.Create('Table name must not be empty.');
  if Trim(AMappingTable) = '' then
    raise EdSqlBuilder.Create('Mapping table must not be empty.');
  if Trim(AForeignKey) = '' then
    raise EdSqlBuilder.Create('Foreign key must not be empty.');
  if Trim(ALocalKey) = '' then
    raise EdSqlBuilder.Create('Local key must not be empty.');
  if AParamCount < 1 then
    raise EdSqlBuilder.Create('Param count must be positive.');
  // Same mapping-table convention as BuildJoinSelect: the local side lives
  // under <localkey>_id. That column is carried through the result as the
  // FIRST field under the dBatchOwnerKeyField name, so the batch loader can
  // group rows by owner with a plain FindField even when the target table
  // has a column of the same name (t.* cannot shadow an earlier column).
  LocalColumn := JoinParamName(ALocalKey);
  Result := 'SELECT m.' + LocalColumn + ' AS ' + dBatchOwnerKeyField +
    ', t.* FROM ' + ATargetTable + ' t INNER JOIN ' + AMappingTable + ' m ' +
    'ON t.id = m.' + AForeignKey + ' WHERE m.' + LocalColumn + ' IN (:' +
    SelectInParamName(LocalColumn, 0);
  for I := 1 to Pred(AParamCount) do
    Result := Result + ',:' + SelectInParamName(LocalColumn, I);
  Result := Result + ') ORDER BY t.id';
end;

class function TdRelationSelectBuilder.EagerAlias(const APropertyName: string;
  const ALegIndex: Integer): string;
begin
  if Trim(APropertyName) = '' then
    raise EdSqlBuilder.Create('Relation name must not be empty.');
  Result := dEagerAliasPrefix + APropertyName;
  // longer than the server keeps it: the index form, which the loader
  // derives from the same leg index
  if Length(Result) > dEagerAliasMaxLength then
    Result := dEagerAliasPrefix + IntToStr(ALegIndex);
end;

class function TdRelationSelectBuilder.EagerColumnAlias(const APropertyName,
  AColumn: string; const ALegIndex, AColumnIndex: Integer): string;
begin
  if Trim(AColumn) = '' then
    raise EdSqlBuilder.Create('Column name must not be empty.');
  Result := EagerAlias(APropertyName, ALegIndex) + '_' + AColumn;
  if Length(Result) > dEagerAliasMaxLength then
    Result := dEagerAliasPrefix + IntToStr(ALegIndex) + '_' + IntToStr(AColumnIndex);
end;

class function TdRelationSelectBuilder.BuildEagerSelect(const ATable,
  AParentColumns: string; const AJoins: array of TdEagerJoinLeg): string;
var
  I, J: Integer;
  Qualified: string;
  Emitted: array of string;

  // Appends AColumns (comma-separated, optional spaces) to AList as
  // ATable-qualified columns; raises when a list holds an empty name.
  // The columns are qualified because the JOIN legs bring tables that may
  // carry same-named columns: an unqualified parent column would be
  // ambiguous
  procedure AppendQualifiedColumns(var AList: string; const AColumns: string);
  var
    Rest, Column: string;
    P: Integer;
  begin
    Rest := AColumns;
    while Rest <> '' do
    begin
      P := Pos(',', Rest);
      if P = 0 then
      begin
        Column := Rest;
        Rest := '';
      end
      else
      begin
        Column := Copy(Rest, 1, Pred(P));
        Delete(Rest, 1, P);
      end;
      Column := Trim(Column);
      if Column = '' then
        raise EdSqlBuilder.Create('Parent column list must not hold empty names.');
      if AList <> '' then
        AList := AList + ', ';
      AList := AList + ATable + '.' + Column;
    end;
  end;

  // Appends AColumns (a plain comma-separated list without spaces) to
  // AResult as the select items of leg ALegIndex, the relation
  // APropertyName's table columns under their aliases:
  //   d_Orders.id AS d_Orders_id, d_Orders.personid AS d_Orders_personid
  // Raises when a list holds an empty column name, and when a column would
  // reuse the alias of another one (Emitted keeps the aliases so far)
  procedure AppendAliasedColumns(var AResult: string; const AColumns,
    APropertyName: string; const ALegIndex: Integer);
  var
    Rest, Column, Alias, TableAlias: string;
    P, ColumnIndex, K: Integer;
  begin
    TableAlias := EagerAlias(APropertyName, ALegIndex);
    Rest := AColumns;
    ColumnIndex := 0;
    while Rest <> '' do
    begin
      P := Pos(',', Rest);
      if P = 0 then
      begin
        Column := Rest;
        Rest := '';
      end
      else
      begin
        Column := Copy(Rest, 1, Pred(P));
        Delete(Rest, 1, P);
      end;
      Column := Trim(Column);
      if Column = '' then
        raise EdSqlBuilder.Create('Join column list must not hold empty names.');
      Alias := EagerColumnAlias(APropertyName, Column, ALegIndex, ColumnIndex);
      // The eager loader finds a child field by its alias: under a second
      // column of the same name the driver renames one of them, and the
      // other would answer for both. The names can really meet - relation
      // Orders with a column Archive_total and relation Orders_Archive
      // with a column total both spell d_Orders_Archive_total
      for K := 0 to High(Emitted) do
        if SameText(Emitted[K], Alias) then
          raise EdSqlBuilder.CreateFmt('Duplicate eager column alias "%s".', [Alias]);
      SetLength(Emitted, Length(Emitted) + 1);
      Emitted[High(Emitted)] := Alias;
      Inc(ColumnIndex);
      if AResult <> '' then
        AResult := AResult + ', ';
      AResult := AResult + TableAlias + '.' + Column + ' AS ' + Alias;
    end;
  end;

begin
  if Trim(ATable) = '' then
    raise EdSqlBuilder.Create('Table name must not be empty.');
  if Trim(AParentColumns) = '' then
    raise EdSqlBuilder.Create('Parent column list must not be empty.');
  if Length(AJoins) < 1 then
    raise EdSqlBuilder.Create('Eager join list must not be empty.');
  for I := 0 to High(AJoins) do
  begin
    EagerAlias(AJoins[I].PropertyName, I); // raises on an empty relation name
    if Trim(AJoins[I].TableName) = '' then
      raise EdSqlBuilder.Create('Join table name must not be empty.');
    if Trim(AJoins[I].KeyColumn) = '' then
      raise EdSqlBuilder.Create('Join key column must not be empty.');
    if Trim(AJoins[I].ParentKeyColumn) = '' then
      raise EdSqlBuilder.Create('Join parent key column must not be empty.');
    if Trim(AJoins[I].Columns) = '' then
      raise EdSqlBuilder.Create('Join column list must not be empty.');
    // Duplicate relation names would emit the same alias twice
    for J := 0 to Pred(I) do
      if AJoins[J].PropertyName = AJoins[I].PropertyName then
        raise EdSqlBuilder.CreateFmt('Duplicate eager join relation "%s".',
          [AJoins[I].PropertyName]);
  end;

  Qualified := '';
  AppendQualifiedColumns(Qualified, AParentColumns);
  Result := 'SELECT ' + Qualified;
  for I := 0 to High(AJoins) do
    AppendAliasedColumns(Result, AJoins[I].Columns, AJoins[I].PropertyName, I);
  Result := Result + ' FROM ' + ATable;
  for I := 0 to High(AJoins) do
    Result := Result + ' LEFT JOIN ' + AJoins[I].TableName + ' ' +
      EagerAlias(AJoins[I].PropertyName, I) + ' ON ' + EagerAlias(AJoins[I].PropertyName, I) +
      '.' + AJoins[I].KeyColumn + ' = ' + ATable + '.' + AJoins[I].ParentKeyColumn;
end;

end.
