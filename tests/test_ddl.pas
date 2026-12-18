unit test_ddl;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, dNullable, dUtils, dSqlBuilder,
  dOpf, dOpfRelations;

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

  { The relation fixtures of the DDL resolvers: TdMetadataRegistry reads
    the foreign keys out of the BelongsTo declaration and the mapping
    table out of the BelongsToMany one. Dedicated classes, so the class
    metadata of the other suites stays untouched }

  { TFkTag - the BelongsTo target, and the join target of the link table }
  TFkTag = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TFkWord - a TEXT-key target: the link column carries what the keys
    carry, strings included }
  TFkWord = class(TdRelationalEntity)
  private
    FId: string;
    FTitle: string;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: string read FId write FId;
    property Title: string read FTitle write FTitle;
  end;

  { TFkNoId - a target without the id property the loader joins on }
  TFkNoId = class(TdRelationalEntity)
  private
    FCode: string;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Code: string read FCode write FCode;
  end;

  { TFkBad - the refusals: a link keyed through an unmapped property, one
    keyed through a missing property, one keyed to a target without id }
  TFkBad = class(TdRelationalEntity)
  private
    FId: Int64;
    FObj: TObject;
    FCode: string;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Obj: TObject read FObj write FObj;
    property Code: string read FCode write FCode;
  end;

  { TFkPerson - one BelongsTo (the person table's foreign key) and two
    BelongsToMany relations (an integer-keyed and a TEXT-keyed link) }
  TFkPerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
    FTagId: Int64;
    FCode: string;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property TagId: Int64 read FTagId write FTagId;
    property Code: string read FCode write FCode;
  end;

  TFkPersonTable = class(specialize TdGTable<TFkPerson>)
  public
    constructor Create; override;
  end;

  TFkPersonDdl = specialize TdGCreateTableBuilder<TFkPersonTable>;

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
    procedure TestMakeTableDefMatchesSql;
    procedure TestRenderForeignKeyActions;
    procedure TestRenderRefusesNonPlainNames;
    procedure TestRenderColumnsForcesKeyNotNull;
    procedure TestRenderColumnsRefusesEmptyKeyMember;
    procedure TestEntityForeignKeys;
    procedure TestLinkTableDefSql;
    procedure TestLinkTableDefTextKey;
    procedure TestLinkTableDefRefusals;
    procedure TestRelationDeclarationVetsEveryIdentifier;
    procedure TestLinkTableDefOwnerTableName;
    procedure TestDialectTypeMap;
    procedure TestRenderPostgres;
    procedure TestRenderMySQL;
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

{ The relation fixtures: only the person declares; the targets carry no
  relations of their own }

procedure TFkTag.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the person names this relation from its side
end;

procedure TFkWord.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare
end;

procedure TFkNoId.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare
end;

procedure TFkBad.ConfigureRelations(ARelations: TdRelationList);
begin
  // the link keys the resolvers must refuse
  BelongsToMany('Unmapped', TFkWord, 'fk_words', 'badlink', 'word_id', 'objcol', 'Obj');
  BelongsToMany('Missing', TFkWord, 'fk_words', 'badlink2', 'word_id', 'col2', 'NoSuchProp');
  BelongsToMany('NoTargetId', TFkNoId, 'fknoid', 'badlink3', 'code', 'col3', 'Id');
end;

procedure TFkPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  BelongsTo('Tag', TFkTag, 'fk_tags', 'id', 'tagid');
  BelongsToMany('Tags', TFkTag, 'fk_tags', 'fkperson_tags', 'tag_id', 'person_id', 'id');
  BelongsToMany('Words', TFkWord, 'fk_words', 'fkperson_words', 'word_id', 'person_code', 'Code');
end;

constructor TFkPersonTable.Create;
begin
  inherited Create;
  Name := 'fkperson';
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

procedure TTestDdl.TestMakeTableDefMatchesSql;
var
  table: TSinkTable;
  Def: TdTableDef;
  Cols: string;
begin
  // the def and the render answer exactly what Sql does: one path, no
  // drift - and the def carries no foreign keys, the entity metadata
  // knows no relations
  table := TSinkTable.Create;
  try
    AssertTrue('MakeTableDef builds', TSinkDdl.MakeTableDef(table, Def));
    AssertEquals('Table name carries', 'kitchen_sink', Def.Name);
    AssertEquals('No foreign keys from the entity metadata', 0,
      Length(Def.ForeignKeys));
    AssertEquals('The render of the def is the Sql of the table',
      TSinkDdl.Sql(table),
      TdCreateTableSql.Render(Def, dialectSQLite, False, ''));
    AssertTrue('MakeColumns builds', TSinkDdl.MakeColumns(table, Cols));
    AssertEquals('RenderColumns is MakeColumns',
      Cols, TdCreateTableSql.RenderColumns(Def, dialectSQLite, ''));
  finally
    table.Free;
  end;
end;

procedure TTestDdl.TestRenderForeignKeyActions;
var
  Def: TdTableDef;
begin
  // the foreign keys render after the columns; fkNoAction carries no
  // clause at all (NO ACTION is the SQL default), the other actions
  // render their words on both ON DELETE and ON UPDATE
  Def.Name := 'orders';
  SetLength(Def.Columns, 3);
  Def.Columns[0].Name := 'id';
  Def.Columns[0].Kind := ckInteger;
  Def.Columns[0].NotNull := False;
  Def.Columns[0].PkInline := True;
  Def.Columns[1].Name := 'person_id';
  Def.Columns[1].Kind := ckInteger;
  Def.Columns[1].NotNull := True;
  Def.Columns[1].PkInline := False;
  Def.Columns[2].Name := 'note';
  Def.Columns[2].Kind := ckText;
  Def.Columns[2].NotNull := False;
  Def.Columns[2].PkInline := False;
  Def.PrimaryKeys := '';
  SetLength(Def.ForeignKeys, 3);
  Def.ForeignKeys[0].Columns := 'person_id';
  Def.ForeignKeys[0].RefTable := 'persons';
  Def.ForeignKeys[0].RefColumns := 'id';
  Def.ForeignKeys[0].OnDelete := fkNoAction;
  Def.ForeignKeys[0].OnUpdate := fkNoAction;
  Def.ForeignKeys[1].Columns := 'person_id';
  Def.ForeignKeys[1].RefTable := 'persons';
  Def.ForeignKeys[1].RefColumns := 'id';
  Def.ForeignKeys[1].OnDelete := fkCascade;
  Def.ForeignKeys[1].OnUpdate := fkSetNull;
  Def.ForeignKeys[2].Columns := 'code,region';
  Def.ForeignKeys[2].RefTable := 'regions';
  Def.ForeignKeys[2].RefColumns := 'code,region';
  Def.ForeignKeys[2].OnDelete := fkRestrict;
  Def.ForeignKeys[2].OnUpdate := fkSetDefault;
  AssertEquals(
    'CREATE TABLE orders (`id` INTEGER PRIMARY KEY, `person_id` INTEGER NOT NULL, ' +
    '`note` TEXT' +
    ', FOREIGN KEY (`person_id`) REFERENCES persons (`id`)' +
    ', FOREIGN KEY (`person_id`) REFERENCES persons (`id`) ON DELETE CASCADE ON UPDATE SET NULL' +
    ', FOREIGN KEY (`code`, `region`) REFERENCES regions (`code`, `region`) ON DELETE RESTRICT ON UPDATE SET DEFAULT)',
    TdCreateTableSql.Render(Def, dialectSQLite, False, '`'));
end;

procedure TTestDdl.TestRenderRefusesNonPlainNames;
var
  Def: TdTableDef;
begin
  // the table name and the reference tables reach the statement
  // unquoted: the render applies the plain-identifier rule the entity
  // path applies - same messages
  Def.Name := 'bad table';
  SetLength(Def.Columns, 1);
  Def.Columns[0].Name := 'id';
  Def.Columns[0].Kind := ckInteger;
  Def.Columns[0].NotNull := False;
  Def.Columns[0].PkInline := True;
  Def.PrimaryKeys := '';
  SetLength(Def.ForeignKeys, 0);
  try
    TdCreateTableSql.Render(Def, dialectSQLite, False, '');
    Fail('Expected EdSqlBuilder for the table name');
  except
    on E: EdSqlBuilder do
      AssertEquals('Table name must be a plain identifier: "bad table".',
        E.Message);
  end;
  Def.Name := 'orders';
  SetLength(Def.ForeignKeys, 1);
  Def.ForeignKeys[0].Columns := 'person_id';
  Def.ForeignKeys[0].RefTable := 'main.persons';
  Def.ForeignKeys[0].RefColumns := 'id';
  Def.ForeignKeys[0].OnDelete := fkNoAction;
  Def.ForeignKeys[0].OnUpdate := fkNoAction;
  try
    TdCreateTableSql.Render(Def, dialectSQLite, False, '');
    Fail('Expected EdSqlBuilder for the reference table');
  except
    on E: EdSqlBuilder do
      AssertEquals(
        'Foreign key reference table must be a plain identifier: "main.persons".',
        E.Message);
  end;
  Def.ForeignKeys[0].RefTable := 'persons';
  Def.ForeignKeys[0].Columns := '';
  try
    TdCreateTableSql.Render(Def, dialectSQLite, False, '');
    Fail('Expected EdSqlBuilder for the empty column list');
  except
    on E: EdSqlBuilder do
      AssertEquals('Foreign key column list must not be empty.', E.Message);
  end;
end;

procedure TTestDdl.TestRenderColumnsForcesKeyNotNull;
var
  Def: TdTableDef;
begin
  // a key member is NOT NULL whatever the def says: SQLite implies
  // nothing on the table constraint, so a hand-built def that forgot
  // the NotNull renders the documented shape all the same - and the
  // members of the constraint are trimmed, a spaced list renders the
  // same SQL
  Def.Name := 'orders';
  SetLength(Def.Columns, 2);
  Def.Columns[0].Name := 'Code';
  Def.Columns[0].Kind := ckText;
  Def.Columns[0].NotNull := False;
  Def.Columns[0].PkInline := False;
  Def.Columns[1].Name := 'Region';
  Def.Columns[1].Kind := ckText;
  Def.Columns[1].NotNull := False;
  Def.Columns[1].PkInline := False;
  Def.PrimaryKeys := 'code,region';
  SetLength(Def.ForeignKeys, 0);
  AssertEquals(
    'CREATE TABLE orders (code TEXT NOT NULL, region TEXT NOT NULL, ' +
    'PRIMARY KEY (code, region))',
    TdCreateTableSql.Render(Def, dialectSQLite, False, ''));
  Def.PrimaryKeys := ' code , region ';
  AssertEquals('The constraint renders the trimmed members',
    'CREATE TABLE orders (code TEXT NOT NULL, region TEXT NOT NULL, ' +
    'PRIMARY KEY (code, region))',
    TdCreateTableSql.Render(Def, dialectSQLite, False, ''));
end;

procedure TTestDdl.TestRenderColumnsRefusesEmptyKeyMember;
var
  Def: TdTableDef;
begin
  // 'a,,b' is a def bug: refused instead of rendered as PRIMARY KEY
  // (a,,b) - the SQL that clause would produce is a syntax error at the
  // server, the refusal carries the def's name instead
  Def.Name := 'orders';
  SetLength(Def.Columns, 2);
  Def.Columns[0].Name := 'code';
  Def.Columns[0].Kind := ckText;
  Def.Columns[0].NotNull := True;
  Def.Columns[0].PkInline := False;
  Def.Columns[1].Name := 'region';
  Def.Columns[1].Kind := ckText;
  Def.Columns[1].NotNull := True;
  Def.Columns[1].PkInline := False;
  Def.PrimaryKeys := 'code,,region';
  SetLength(Def.ForeignKeys, 0);
  try
    TdCreateTableSql.Render(Def, dialectSQLite, False, '');
    Fail('Expected EdSqlBuilder for the empty key member');
  except
    on E: EdSqlBuilder do
      AssertEquals('Primary key column list must not carry an empty name.',
        E.Message);
  end;
end;

procedure TTestDdl.TestEntityForeignKeys;
var
  FKs: TdForeignKeyDefs;
  tbl: TFkPersonTable;
  Def: TdTableDef;
begin
  // one FOREIGN KEY per BelongsTo declaration of the class' own map,
  // no action clauses; the target without relations answers none
  FKs := TdMetadataRegistry.EntityForeignKeys(TFkPerson);
  AssertEquals('One foreign key of the one BelongsTo', 1, Length(FKs));
  AssertEquals('The reference property is the column', 'tagid', FKs[0].Columns);
  AssertEquals('The declared target table', 'fk_tags', FKs[0].RefTable);
  AssertEquals('The matched target column', 'id', FKs[0].RefColumns);
  AssertTrue('No ON DELETE clause', FKs[0].OnDelete = fkNoAction);
  AssertTrue('No ON UPDATE clause', FKs[0].OnUpdate = fkNoAction);

  AssertEquals('The target declares no foreign key', 0,
    Length(TdMetadataRegistry.EntityForeignKeys(TFkTag)));

  // the merge the schema assembly does: the entity def plus the class'
  // own foreign keys, rendered through the one path
  tbl := TFkPersonTable.Create;
  try
    AssertTrue('MakeTableDef builds', TFkPersonDdl.MakeTableDef(tbl, Def));
    Def.ForeignKeys := TdMetadataRegistry.EntityForeignKeys(TFkPerson);
    AssertEquals(
      'CREATE TABLE fkperson (id INTEGER PRIMARY KEY, name TEXT NOT NULL, ' +
      'tagid INTEGER NOT NULL, code TEXT NOT NULL' +
      ', FOREIGN KEY (tagid) REFERENCES fk_tags (id))',
      TdCreateTableSql.Render(Def, dialectSQLite, False, ''));
  finally
    tbl.Free;
  end;
end;

procedure TTestDdl.TestLinkTableDefSql;
var
  Def: TdTableDef;
begin
  // the mapping table of the integer-keyed relation: the two key columns
  // NOT NULL, PRIMARY KEY over both, two ON DELETE CASCADE foreign keys -
  // the local column references the owner table's key, the target column
  // the id the loader joins on
  Def := TdMetadataRegistry.LinkTableDef(TFkPerson, 'Tags');
  AssertEquals('The declared mapping table', 'fkperson_tags', Def.Name);
  AssertEquals(
    'CREATE TABLE fkperson_tags (person_id INTEGER NOT NULL, ' +
    'tag_id INTEGER NOT NULL, PRIMARY KEY (person_id, tag_id)' +
    ', FOREIGN KEY (person_id) REFERENCES fkperson (id) ON DELETE CASCADE' +
    ', FOREIGN KEY (tag_id) REFERENCES fk_tags (id) ON DELETE CASCADE)',
    TdCreateTableSql.Render(Def, dialectSQLite, False, ''));
end;

procedure TTestDdl.TestLinkTableDefTextKey;
var
  Def: TdTableDef;
begin
  // the TEXT-keyed link: the column types come from the key properties
  // of each side, strings carry as TEXT - and the render quotes the
  // columns with AFieldQuote
  Def := TdMetadataRegistry.LinkTableDef(TFkPerson, 'Words');
  AssertEquals('The declared mapping table', 'fkperson_words', Def.Name);
  AssertTrue('The local column is TEXT', Def.Columns[0].Kind = ckText);
  AssertTrue('The target column is TEXT', Def.Columns[1].Kind = ckText);
  AssertEquals(
    'CREATE TABLE fkperson_words (`person_code` TEXT NOT NULL, ' +
    '`word_id` TEXT NOT NULL, PRIMARY KEY (`person_code`, `word_id`)' +
    ', FOREIGN KEY (`person_code`) REFERENCES fkperson (`code`) ON DELETE CASCADE' +
    ', FOREIGN KEY (`word_id`) REFERENCES fk_words (`id`) ON DELETE CASCADE)',
    TdCreateTableSql.Render(Def, dialectSQLite, False, '`'));
end;

procedure TTestDdl.TestLinkTableDefRefusals;
begin
  // not a BelongsToMany relation at all
  try
    TdMetadataRegistry.LinkTableDef(TFkPerson, 'Tag');
    Fail('Expected EdOpf for a BelongsTo relation');
  except
    on E: EdOpf do
      AssertEquals(
        'Relation "Tag" of class "TFkPerson" is not a BelongsToMany relation: ' +
        'no mapping table to define.', E.Message);
  end;
  try
    TdMetadataRegistry.LinkTableDef(TFkPerson, 'Missing');
    Fail('Expected EdOpf for an unknown relation');
  except
    on E: EdOpf do
      AssertEquals(
        'Relation "Missing" of class "TFkPerson" is not a BelongsToMany relation: ' +
        'no mapping table to define.', E.Message);
  end;
  // the local key names no published property
  try
    TdMetadataRegistry.LinkTableDef(TFkBad, 'Missing');
    Fail('Expected EdOpf for a missing key property');
  except
    on E: EdOpf do
      AssertEquals(
        'Local key property "NoSuchProp" of class "TFkBad" has no published property.',
        E.Message);
  end;
  // the local key is an unmapped property
  try
    TdMetadataRegistry.LinkTableDef(TFkBad, 'Unmapped');
    Fail('Expected EdOpf for an unmapped key property');
  except
    on E: EdOpf do
      AssertEquals('Property "Obj" has no column type mapping.', E.Message);
  end;
  // the target publishes no id: nothing to join on, nothing to type from
  try
    TdMetadataRegistry.LinkTableDef(TFkBad, 'NoTargetId');
    Fail('Expected EdOpf for a target without id');
  except
    on E: EdOpf do
      AssertEquals(
        'Target class "TFkNoId" of relation "NoTargetId" publishes no "id" property.',
        E.Message);
  end;
end;

procedure TTestDdl.TestRelationDeclarationVetsEveryIdentifier;
var
  R: TdRelationInfo;
begin
  // every type vets what its own loads interpolate unquoted: the
  // foreign key and the local key on all of them, a declared target
  // table name travelling the FROM the same way - a many-to-many
  // refuses the non-plain target table outright and the same name in
  // the two link-table columns
  try
    TdRelationInfo.Create('Tag', TFkTag, 'fk_tags', rtManyToOne, 'bad key');
    Fail('Expected EdOpf for a non-plain foreign key');
  except
    on E: EdOpf do
      AssertEquals('Foreign key "bad key" is not a plain identifier: ' +
        'letters, digits and underscores only, no digit first.', E.Message);
  end;
  try
    TdRelationInfo.Create('Tag', TFkTag, 'fk_tags', rtManyToOne, 'id', '2nd');
    Fail('Expected EdOpf for a digit-first local key');
  except
    on E: EdOpf do
      AssertEquals('Local key "2nd" is not a plain identifier: letters, ' +
        'digits and underscores only, no digit first.', E.Message);
  end;
  try
    TdRelationInfo.Create('Tag', TFkTag, 'my table', rtManyToOne, 'id');
    Fail('Expected EdOpf for a non-plain target table name');
  except
    on E: EdOpf do
      AssertEquals('Target table name "my table" is not a plain ' +
        'identifier: letters, digits and underscores only, no digit first.',
        E.Message);
  end;
  // an empty target table name stays legal on the loadable one-side
  // relations: the table registry resolves it, as it always has
  R := TdRelationInfo.Create('Tag', TFkTag, '', rtManyToOne, 'id');
  R.Free;
  try
    TdRelationInfo.Create('Tags', TFkTag, 'my table', rtManyToMany, 'tag_id',
      'id', 'person_tags', 'person_id');
    Fail('Expected EdOpf for a non-plain many-to-many target table');
  except
    on E: EdOpf do
      AssertEquals('Target table name "my table" is not a plain ' +
        'identifier: letters, digits and underscores only, no digit first.',
        E.Message);
  end;
  try
    TdRelationInfo.Create('Tags', TFkTag, 'tags', rtManyToMany, 'tag_id',
      'id', 'person_tags', 'tag_id');
    Fail('Expected EdOpf for the same name in the two link columns');
  except
    on E: EdOpf do
      AssertEquals('Local column "tag_id" and foreign key "tag_id" must ' +
        'differ: the link table carries the owner key and the target key ' +
        'as two distinct columns.', E.Message);
  end;
end;

procedure TTestDdl.TestLinkTableDefOwnerTableName;
var
  Def: TdTableDef;
begin
  // the caller's explicit owner table name wins over the registry: the
  // def the entity's CREATE TABLE carries is the name the link's
  // foreign key references; the empty name keeps the registry
  // resolution, the fallback here (TestLinkTableDefSql pins its golden)
  Def := TdMetadataRegistry.LinkTableDef(TFkPerson, 'Tags', 'people');
  AssertEquals('The explicit owner table name', 'people',
    Def.ForeignKeys[0].RefTable);
  AssertEquals('The key column is untouched', 'person_id',
    Def.ForeignKeys[0].Columns);
  Def := TdMetadataRegistry.LinkTableDef(TFkPerson, 'Tags', '');
  AssertEquals('The registry fallback', 'fkperson',
    Def.ForeignKeys[0].RefTable);
end;

procedure TTestDdl.TestDialectTypeMap;
begin
  // the type words of the structural kinds per dialect: integers are
  // INTEGER everywhere on SQLite, BIGINT for Int64/QWord on the
  // servers, MySQL spells its own INT/BOOLEAN/DOUBLE and turns the
  // declared date/time family into DATE/TIME/DATETIME (its TIMESTAMP
  // carries UTC semantics and a 1970 floor); the strings stay TEXT
  AssertEquals('INTEGER', dColumnTypeSql(ckInteger, dialectSQLite));
  AssertEquals('INTEGER', dColumnTypeSql(ckBigInteger, dialectSQLite));
  AssertEquals('INTEGER', dColumnTypeSql(ckInteger, dialectPostgres));
  AssertEquals('BIGINT', dColumnTypeSql(ckBigInteger, dialectPostgres));
  AssertEquals('INT', dColumnTypeSql(ckInteger, dialectMySQL));
  AssertEquals('BIGINT', dColumnTypeSql(ckBigInteger, dialectMySQL));
  AssertEquals('INTEGER', dColumnTypeSql(ckBoolean, dialectSQLite));
  AssertEquals('BOOLEAN', dColumnTypeSql(ckBoolean, dialectPostgres));
  AssertEquals('BOOLEAN', dColumnTypeSql(ckBoolean, dialectMySQL));
  AssertEquals('REAL', dColumnTypeSql(ckFloat, dialectSQLite));
  AssertEquals('DOUBLE PRECISION', dColumnTypeSql(ckFloat, dialectPostgres));
  AssertEquals('DOUBLE', dColumnTypeSql(ckFloat, dialectMySQL));
  AssertEquals('date', dColumnTypeSql(ckDate, dialectSQLite));
  AssertEquals('date', dColumnTypeSql(ckDate, dialectPostgres));
  AssertEquals('DATE', dColumnTypeSql(ckDate, dialectMySQL));
  AssertEquals('time', dColumnTypeSql(ckTime, dialectSQLite));
  AssertEquals('time', dColumnTypeSql(ckTime, dialectPostgres));
  AssertEquals('TIME', dColumnTypeSql(ckTime, dialectMySQL));
  AssertEquals('timestamp', dColumnTypeSql(ckTimestamp, dialectSQLite));
  AssertEquals('timestamp', dColumnTypeSql(ckTimestamp, dialectPostgres));
  AssertEquals('DATETIME', dColumnTypeSql(ckTimestamp, dialectMySQL));
  AssertEquals('TEXT', dColumnTypeSql(ckText, dialectSQLite));
  AssertEquals('TEXT', dColumnTypeSql(ckText, dialectPostgres));
  AssertEquals('TEXT', dColumnTypeSql(ckText, dialectMySQL));
  AssertEquals('', dColumnTypeSql(ckNone, dialectSQLite));
  AssertEquals('', dColumnTypeSql(ckNone, dialectMySQL));
end;

procedure TTestDdl.TestRenderPostgres;
var
  table: TSinkTable;
  word: TWordTable;
  Def: TdTableDef;
  WordDef: TdTableDef;
begin
  // the PostgreSQL dialect: BIGINT for the Int64 key and the wrapper,
  // BOOLEAN and DOUBLE PRECISION, the declared date/time words kept -
  // and the generated key as the SQL-standard identity, BY DEFAULT so a
  // hand-assigned key stays possible like AIgnorePrimaryKeys wants (the
  // broker reads the sequence with lastval())
  table := TSinkTable.Create;
  try
    AssertTrue('sink def builds', TSinkDdl.MakeTableDef(table, Def));
    AssertEquals(
      'CREATE TABLE kitchen_sink (id INTEGER GENERATED BY DEFAULT AS ' +
      'IDENTITY PRIMARY KEY, code BIGINT NOT NULL, flag BOOLEAN NOT NULL, ' +
      'rate DOUBLE PRECISION NOT NULL, stamp timestamp NOT NULL, ' +
      'day date NOT NULL, moment time NOT NULL, initial TEXT NOT NULL, ' +
      'title TEXT NOT NULL, shade TEXT NOT NULL, shades TEXT NOT NULL, ' +
      'note TEXT, qty INTEGER, seen timestamp)',
      TdCreateTableSql.Render(Def, dialectPostgres, False, ''));
  finally
    table.Free;
  end;
  // the reserved-word column keeps its quotes in the server dialects
  word := TWordTable.Create;
  try
    AssertTrue('word def builds', TWordDdl.MakeTableDef(word, WordDef));
    AssertEquals(
      'CREATE TABLE word ("id" INTEGER GENERATED BY DEFAULT AS IDENTITY ' +
      'PRIMARY KEY, "order" TEXT NOT NULL)',
      TdCreateTableSql.Render(WordDef, dialectPostgres, False, '"'));
  finally
    word.Free;
  end;
end;

procedure TTestDdl.TestRenderMySQL;
var
  table: TSinkTable;
  word: TWordTable;
  Def: TdTableDef;
  WordDef: TdTableDef;
begin
  // the MySQL dialect: INT/BIGINT, BOOLEAN, DOUBLE, the date/time
  // family as DATE/TIME/DATETIME - and the generated key as
  // AUTO_INCREMENT (LAST_INSERT_ID() is in the broker already)
  table := TSinkTable.Create;
  try
    AssertTrue('sink def builds', TSinkDdl.MakeTableDef(table, Def));
    AssertEquals(
      'CREATE TABLE kitchen_sink (id INT AUTO_INCREMENT PRIMARY KEY, ' +
      'code BIGINT NOT NULL, flag BOOLEAN NOT NULL, rate DOUBLE NOT NULL, ' +
      'stamp DATETIME NOT NULL, day DATE NOT NULL, moment TIME NOT NULL, ' +
      'initial TEXT NOT NULL, title TEXT NOT NULL, shade TEXT NOT NULL, ' +
      'shades TEXT NOT NULL, note TEXT, qty INT, seen DATETIME)',
      TdCreateTableSql.Render(Def, dialectMySQL, False, ''));
  finally
    table.Free;
  end;
  word := TWordTable.Create;
  try
    AssertTrue('word def builds', TWordDdl.MakeTableDef(word, WordDef));
    AssertEquals(
      'CREATE TABLE word (`id` INT AUTO_INCREMENT PRIMARY KEY, ' +
      '`order` TEXT NOT NULL)',
      TdCreateTableSql.Render(WordDef, dialectMySQL, False, '`'));
  finally
    word.Free;
  end;
end;

initialization
  RegisterTest(TTestDdl);
end.
