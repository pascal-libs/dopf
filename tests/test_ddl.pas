unit test_ddl;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, dNullable, dSqlBuilder;

type
  TShade = (shLight, shDark);
  TShades = set of TShade;

  { TKitchenSink - one published property of every mapped kind: the
    reference DDL of the builder is written against this entity }
  TKitchenSink = class(TObject)
  private
    FId: Integer;
    FCode: Int64;
    FFlag: Boolean;
    FRate: Double;
    FStamp: TDateTime;
    FDay: TDate;
    FMoment: TTime;
    FInitial: Char;
    FTitle: string;
    FShade: TShade;
    FShades: TShades;
    FNote: TdNullableStr;
    FQty: TdNullableInt;
    FSeen: TdNullableDateTime;
  published
    property Id: Integer read FId write FId;
    property Code: Int64 read FCode write FCode;
    property Flag: Boolean read FFlag write FFlag;
    property Rate: Double read FRate write FRate;
    property Stamp: TDateTime read FStamp write FStamp;
    property Day: TDate read FDay write FDay;
    property Moment: TTime read FMoment write FMoment;
    property Initial: Char read FInitial write FInitial;
    property Title: string read FTitle write FTitle;
    property Shade: TShade read FShade write FShade;
    property Shades: TShades read FShades write FShades;
    property Note: TdNullableStr read FNote write FNote;
    property Qty: TdNullableInt read FQty write FQty;
    property Seen: TdNullableDateTime read FSeen write FSeen;
  end;

  { TUnsupported - a published property the mapping does not carry }
  TUnsupported = class(TObject)
  private
    FId: Integer;
    FOwner: TObject;
  published
    property Id: Integer read FId write FId;
    property Owner: TObject read FOwner write FOwner;
  end;

  { TMembership - a composite key }
  TMembership = class(TObject)
  private
    FPersonId: Integer;
    FTagId: Integer;
  published
    property PersonId: Integer read FPersonId write FPersonId;
    property TagId: Integer read FTagId write FTagId;
  end;

  { TNaturalKey - a single non-integer primary key }
  TNaturalKey = class(TObject)
  private
    FCode: string;
  published
    property Code: string read FCode write FCode;
  end;

  { TWord - a column named like a reserved word }
  TWord = class(TObject)
  private
    FId: Integer;
    FOrder: string;
  published
    property Id: Integer read FId write FId;
    property Order: string read FOrder write FOrder;
  end;

  TSinkTable = class(specialize TdGTable<TKitchenSink>)
  public
    constructor Create; override;
  end;

  TSinkDdl = specialize TdGCreateTableBuilder<TSinkTable>;

  TUnsupportedTable = class(specialize TdGTable<TUnsupported>)
  public
    constructor Create; override;
  end;

  TUnsupportedDdl = specialize TdGCreateTableBuilder<TUnsupportedTable>;

  TMembershipTable = class(specialize TdGTable<TMembership>)
  public
    constructor Create; override;
  end;

  TMembershipDdl = specialize TdGCreateTableBuilder<TMembershipTable>;

  TNaturalKeyTable = class(specialize TdGTable<TNaturalKey>)
  public
    constructor Create; override;
  end;

  TNaturalKeyDdl = specialize TdGCreateTableBuilder<TNaturalKeyTable>;

  TWordTable = class(specialize TdGTable<TWord>)
  public
    constructor Create; override;
  end;

  TWordDdl = specialize TdGCreateTableBuilder<TWordTable>;

  { TAnyNameTable - a table whose name the test sets: nothing from the
    constructor, so the empty name is reachable too }
  TAnyNameTable = class(specialize TdGTable<TWord>)
  end;

  TAnyNameDdl = specialize TdGCreateTableBuilder<TAnyNameTable>;

  { TTestDdl }
  TTestDdl = class(TTestCase)
  published
    procedure TestKitchenSinkSql;
    procedure TestCompositeKeySql;
    procedure TestNonIntegerSingleKeySql;
    procedure TestIgnoredFieldsExcluded;
    procedure TestWatchedFieldsAllowlist;
    procedure TestIgnoredKeyRetained;
    procedure TestWatchedFieldsWithoutKeyRetainsKey;
    procedure TestFilteredCompositeKeyRejected;
    procedure TestFilteredNonIntegerKeyRejected;
    procedure TestNullableKeyColumnNotNull;
    procedure TestUnknownKeyRejected;
    procedure TestUnsupportedPropertyRejected;
    procedure TestReservedWordQuoted;
    procedure TestQuotedConstraint;
    procedure TestEmptyColumnListRejected;
    procedure TestBuildIfNotExists;
    procedure TestBuildThroughBaseType;
    procedure TestNilTable;
    procedure TestEmptyTableNameRejected;
    procedure TestTableNameMustBePlainIdentifier;
  end;

implementation

constructor TSinkTable.Create;
begin
  inherited Create;
  Name := 'kitchen_sink';
end;

constructor TUnsupportedTable.Create;
begin
  inherited Create;
  Name := 'unsupported';
end;

constructor TMembershipTable.Create;
begin
  inherited Create;
  Name := 'membership';
end;

constructor TNaturalKeyTable.Create;
begin
  inherited Create;
  Name := 'natural_key';
end;

constructor TWordTable.Create;
begin
  inherited Create;
  Name := 'word';
end;

procedure TTestDdl.TestKitchenSinkSql;
var
  table: TSinkTable;
begin
  // The exact reference DDL: every mapped kind, lowercase column names,
  // NOT NULL on the ordinary properties, nullable wrappers without it,
  // the single integer key inlined as the rowid alias
  table := TSinkTable.Create;
  try
    AssertEquals(
      'CREATE TABLE kitchen_sink (id INTEGER PRIMARY KEY, ' +
      'code INTEGER NOT NULL, flag INTEGER NOT NULL, rate REAL NOT NULL, ' +
      'stamp timestamp NOT NULL, day date NOT NULL, moment time NOT NULL, ' +
      'initial TEXT NOT NULL, title TEXT NOT NULL, shade TEXT NOT NULL, ' +
      'shades TEXT NOT NULL, note TEXT, qty INTEGER, seen timestamp)',
      TSinkDdl.Sql(table));
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestCompositeKeySql;
var
  table: TMembershipTable;
begin
  // A composite key stays out of the columns (both members are ordinary
  // NOT NULL columns) and comes back as the table constraint
  table := TMembershipTable.Create;
  try
    table.PrimaryKeys.Clear;
    table.PrimaryKeys.Add('PersonId');
    table.PrimaryKeys.Add('TagId');
    AssertEquals(
      'CREATE TABLE membership (personid INTEGER NOT NULL, ' +
      'tagid INTEGER NOT NULL, PRIMARY KEY (personid, tagid))',
      TMembershipDdl.Sql(table));
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestNonIntegerSingleKeySql;
var
  table: TNaturalKeyTable;
begin
  // A single non-integer key is not a rowid alias: an ordinary NOT NULL
  // column plus the table constraint, no generated key
  table := TNaturalKeyTable.Create;
  try
    table.PrimaryKeys.Clear;
    table.PrimaryKeys.Add('Code');
    AssertEquals(
      'CREATE TABLE natural_key (code TEXT NOT NULL, PRIMARY KEY (code))',
      TNaturalKeyDdl.Sql(table));
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestIgnoredFieldsExcluded;
var
  table: TSinkTable;
  Sql: string;
begin
  table := TSinkTable.Create;
  try
    table.IgnoredFields.Add('Rate');
    table.IgnoredFields.Add('Shades');
    Sql := TSinkDdl.Sql(table);
    AssertTrue('rate is dropped', Pos(' rate REAL', Sql) = 0);
    AssertTrue('shades is dropped', Pos(' shades TEXT', Sql) = 0);
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestWatchedFieldsAllowlist;
var
  table: TSinkTable;
begin
  // A non-empty WatchedFields is an allowlist, like in every builder
  table := TSinkTable.Create;
  try
    table.WatchedFields.Add('Title');
    table.WatchedFields.Add('Id');
    AssertEquals(
      'CREATE TABLE kitchen_sink (id INTEGER PRIMARY KEY, ' +
      'title TEXT NOT NULL)',
      TSinkDdl.Sql(table));
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestIgnoredKeyRetained;
var
  table: TSinkTable;
  Sql: string;
begin
  // The rowid alias stays in whatever the filters do - and it is the
  // one key the filters may exclude: SQLite assigns it, and the INSERT
  // path leaves it out on purpose, that is the generated-key case. The
  // generated key of Add would have nothing to read back otherwise
  table := TSinkTable.Create;
  try
    table.IgnoredFields.Add('Id');
    table.IgnoredFields.Add('Rate');
    Sql := TSinkDdl.Sql(table);
    AssertTrue('id is kept', Pos('id INTEGER PRIMARY KEY', Sql) > 0);
    AssertTrue('rate is dropped', Pos(' rate REAL', Sql) = 0);
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestWatchedFieldsWithoutKeyRetainsKey;
var
  table: TSinkTable;
begin
  // The allowlist of the INSERT builder, but without the key: the
  // rowid alias is still the first column
  table := TSinkTable.Create;
  try
    table.WatchedFields.Add('Title');
    AssertEquals(
      'CREATE TABLE kitchen_sink (id INTEGER PRIMARY KEY, ' +
      'title TEXT NOT NULL)',
      TSinkDdl.Sql(table));
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestFilteredCompositeKeyRejected;
var
  table: TMembershipTable;
  Refusal: string;
begin
  // A key the filters exclude is admitted only as the rowid alias: a
  // composite key has none, and the INSERT path would leave the
  // excluded member NOT NULL without a value - Add could not insert a
  // row. Rejected by name, whichever filter excludes the member
  table := TMembershipTable.Create;
  Refusal :=
    'Primary key column "TagId" is excluded by IgnoredFields/' +
    'WatchedFields: only the rowid alias (a single integer key) may ' +
    'be excluded, the INSERT path leaves every other key column ' +
    'without a value.';
  try
    table.PrimaryKeys.Clear;
    table.PrimaryKeys.Add('PersonId');
    table.PrimaryKeys.Add('TagId');
    // the allowlist keeps one member, the ignore list drops the other
    table.WatchedFields.Add('PersonId');
    table.IgnoredFields.Add('TagId');
    try
      TMembershipDdl.Sql(table);
      Fail('Expected EdSqlBuilder for the ignored member');
    except
      on E: EdSqlBuilder do
        AssertEquals(Refusal, E.Message);
    end;
    // nothing ignored: the member is missing from the allowlist
    table.IgnoredFields.Clear;
    try
      TMembershipDdl.Sql(table);
      Fail('Expected EdSqlBuilder for the member off the allowlist');
    except
      on E: EdSqlBuilder do
        AssertEquals(Refusal, E.Message);
    end;
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestFilteredNonIntegerKeyRejected;
var
  table: TNaturalKeyTable;
begin
  // A single non-integer key is no rowid alias either: ignored, it
  // would be a NOT NULL column the INSERT path never fills - rejected
  // by name like a composite member
  table := TNaturalKeyTable.Create;
  try
    table.PrimaryKeys.Clear;
    table.PrimaryKeys.Add('Code');
    table.IgnoredFields.Add('Code');
    try
      TNaturalKeyDdl.Sql(table);
      Fail('Expected EdSqlBuilder');
    except
      on E: EdSqlBuilder do
        AssertEquals(
          'Primary key column "Code" is excluded by IgnoredFields/' +
          'WatchedFields: only the rowid alias (a single integer key) may ' +
          'be excluded, the INSERT path leaves every other key column ' +
          'without a value.',
          E.Message);
    end;
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestNullableKeyColumnNotNull;
var
  table: TSinkTable;
  I: Integer;
begin
  // A nullable wrapper as a key never inlines as the rowid alias (its
  // kind is tkClass): it takes the table constraint, and NOT NULL is
  // forced on it there - SQLite lets a NULL pass a non-INTEGER PRIMARY
  // KEY column, a key must not be NULL. Every other property is
  // ignored, so the key column stands alone in the statement
  table := TSinkTable.Create;
  try
    table.PrimaryKeys.Clear;
    table.PrimaryKeys.Add('Qty');
    for I := 0 to Pred(table.PropCount) do
      if not SameText(table.PropList^[I]^.Name, 'Qty') then
        table.IgnoredFields.Add(table.PropList^[I]^.Name);
    AssertEquals(
      'CREATE TABLE kitchen_sink (qty INTEGER NOT NULL, PRIMARY KEY (qty))',
      TSinkDdl.Sql(table));
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestUnknownKeyRejected;
var
  table: TSinkTable;
begin
  // A key naming no published property would reach the table constraint
  // and render a PRIMARY KEY over a missing column: rejected by name
  table := TSinkTable.Create;
  try
    table.PrimaryKeys.Clear;
    table.PrimaryKeys.Add('Ghost');
    TSinkDdl.Sql(table);
    Fail('Expected EdSqlBuilder');
  except
    on E: EdSqlBuilder do
      AssertEquals(
        'Primary key column "Ghost" has no matching published property.',
        E.Message);
  end;
end;

procedure TTestDdl.TestUnsupportedPropertyRejected;
var
  table: TUnsupportedTable;
begin
  // A property the mapping does not carry is rejected with its name:
  // the INSERT of this table lists the column and would fail later -
  // the DDL says so before the first row is written
  table := TUnsupportedTable.Create;
  try
    TUnsupportedDdl.Sql(table);
    Fail('Expected EdSqlBuilder');
  except
    on E: EdSqlBuilder do
      AssertEquals('Property "Owner" has no column type mapping.',
        E.Message);
  end;
end;

procedure TTestDdl.TestReservedWordQuoted;
var
  table: TWordTable;
begin
  // The column quote is AFieldQuote, like in every builder; the table
  // name is never quoted
  table := TWordTable.Create;
  try
    AssertEquals(
      'CREATE TABLE word ("id" INTEGER PRIMARY KEY, "order" TEXT NOT NULL)',
      TWordDdl.Sql(table, '"'));
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestQuotedConstraint;
var
  table: TMembershipTable;
begin
  table := TMembershipTable.Create;
  try
    table.PrimaryKeys.Clear;
    table.PrimaryKeys.Add('PersonId');
    table.PrimaryKeys.Add('TagId');
    AssertEquals(
      'CREATE TABLE membership ("personid" INTEGER NOT NULL, ' +
      '"tagid" INTEGER NOT NULL, PRIMARY KEY ("personid", "tagid"))',
      TMembershipDdl.Sql(table, '"'));
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestEmptyColumnListRejected;
var
  table: TSinkTable;
  I: Integer;
begin
  // Every published property ignored and no keys left to retain:
  // there is nothing to create
  table := TSinkTable.Create;
  try
    table.PrimaryKeys.Clear;
    for I := 0 to Pred(table.PropCount) do
      table.IgnoredFields.Add(table.PropList^[I]^.Name);
    TSinkDdl.Sql(table);
    Fail('Expected EdSqlBuilder');
  except
    on E: EdSqlBuilder do
      AssertEquals('Column list must not be empty.', E.Message);
  end;
end;

procedure TTestDdl.TestBuildIfNotExists;
var
  table: TSinkTable;
  Ddl: TSinkDdl;
  Sql: string;
begin
  // The instance path of the family: Build over SetTable, the Boolean
  // flag rendering CREATE TABLE IF NOT EXISTS; the plain form matches
  // the class function
  table := TSinkTable.Create;
  Ddl := TSinkDdl.Create(nil);
  try
    Ddl.SetTable(table);
    Ddl.Build(Sql);
    AssertEquals(TSinkDdl.Sql(table), Sql);
    Ddl.Build(Sql, True);
    AssertEquals(
      'CREATE TABLE IF NOT EXISTS kitchen_sink (id INTEGER PRIMARY KEY, ' +
      'code INTEGER NOT NULL, flag INTEGER NOT NULL, rate REAL NOT NULL, ' +
      'stamp timestamp NOT NULL, day date NOT NULL, moment time NOT NULL, ' +
      'initial TEXT NOT NULL, title TEXT NOT NULL, shade TEXT NOT NULL, ' +
      'shades TEXT NOT NULL, note TEXT, qty INTEGER, seen timestamp)',
      Sql);
  finally
    Ddl.Free;
    table.Free;
  end;
end;

procedure TTestDdl.TestBuildThroughBaseType;
var
  table: TSinkTable;
  Ddl: TSinkDdl;
  Base: TdSqlBuilder;
  Sql: string;
begin
  // The flag of the family's virtual Build has no meaning of its own:
  // the base names it ACondition and defaults it to True, and a call
  // through the base type takes that default - for this builder CREATE
  // TABLE IF NOT EXISTS. The builders are used through their own
  // types, where the flag is the opt-in
  table := TSinkTable.Create;
  Ddl := TSinkDdl.Create(nil);
  try
    Ddl.SetTable(table);
    Base := Ddl;
    Base.Build(Sql);
    AssertTrue('the base default renders IF NOT EXISTS',
      Pos('CREATE TABLE IF NOT EXISTS ', Sql) = 1);
    Base.Build(Sql, False);
    AssertEquals('the flag passed explicitly', TSinkDdl.Sql(table), Sql);
  finally
    Ddl.Free;
    table.Free;
  end;
end;

procedure TTestDdl.TestNilTable;
var
  Ddl: TSinkDdl;
  Sql: string;
begin
  // A nil table: '' from both paths - there is nothing to build (an
  // out parameter starts empty), and ExecuteDdl refuses the blank
  // statement
  AssertEquals('Sql of a nil table', '', TSinkDdl.Sql(nil));
  Ddl := TSinkDdl.Create(nil);
  try
    Sql := 'untouched';
    Ddl.Build(Sql);
    AssertEquals('Build without a table', '', Sql);
  finally
    Ddl.Free;
  end;
end;

procedure TTestDdl.TestEmptyTableNameRejected;
var
  table: TAnyNameTable;
  Ddl: TAnyNameDdl;
  Sql: string;
begin
  // The empty name is refused by both paths, with the message of the
  // family's CheckTableName
  table := TAnyNameTable.Create;
  Ddl := TAnyNameDdl.Create(nil);
  try
    try
      TAnyNameDdl.Sql(table);
      Fail('Expected EdSqlBuilder from Sql');
    except
      on E: EdSqlBuilder do
        AssertEquals('Table name must not be empty.', E.Message);
    end;
    Ddl.SetTable(table);
    try
      Ddl.Build(Sql);
      Fail('Expected EdSqlBuilder from Build');
    except
      on E: EdSqlBuilder do
        AssertEquals('Table name must not be empty.', E.Message);
    end;
  finally
    Ddl.Free;
    table.Free;
  end;
end;

procedure TTestDdl.TestTableNameMustBePlainIdentifier;
const
  // an injection attempt, a space, a self-quoted name, a schema-qualified
  // one, a digit first
  BadNames: array[0..4] of string = ('foo; drop table x', 'a b', '"order"',
    'main.person', '1table');
var
  table: TAnyNameTable;
  Ddl: TAnyNameDdl;
  Sql: string;
  Bad: string;
begin
  // The table name reaches the statement unquoted: a plain identifier
  // only, the rule of the criteria field names - and Sql and Build
  // refuse it through one and the same check
  table := TAnyNameTable.Create;
  Ddl := TAnyNameDdl.Create(nil);
  try
    Ddl.SetTable(table);
    for Bad in BadNames do
    begin
      table.Name := Bad;
      try
        TAnyNameDdl.Sql(table);
        Fail('Expected EdSqlBuilder from Sql for "' + Bad + '"');
      except
        on E: EdSqlBuilder do
          AssertEquals('Sql refuses "' + Bad + '"',
            'Table name must be a plain identifier: "' + Bad + '".',
            E.Message);
      end;
      try
        Ddl.Build(Sql);
        Fail('Expected EdSqlBuilder from Build for "' + Bad + '"');
      except
        on E: EdSqlBuilder do
          AssertEquals('Build refuses "' + Bad + '"',
            'Table name must be a plain identifier: "' + Bad + '".',
            E.Message);
      end;
    end;
  finally
    Ddl.Free;
    table.Free;
  end;
end;

initialization
  RegisterTest(TTestDdl);
end.
