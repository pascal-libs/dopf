unit test_criteria;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpf, dSQLdbBroker, dSqlBuilder, DB, Classes, SysUtils;

type
  // Entities for the typed criteria tests
  { TCrPerson }

  TCrPerson = class(TObject)
  private
    FId: Int64;
    FName: string;
    FAge: Int64;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property Age: Int64 read FAge write FAge;
  end;

  TCrPersonOpf = specialize TdGSQLdbEntityOpf<TCrPerson>;

  { TTestCriteria - typed criteria: builder etalons (no DB) and SQLite
    integration through the OPF Find/List criteria overloads }

  TTestCriteria = class(TTestCase)
  private
    FConnection: TdSQLdbConnector;
    procedure Exec(const ASql: string);
    procedure SeedPersons;
    procedure CheckWhere(ACriteria: TdCriteria; const AExpected: string;
      const AFieldQuote: String = '');
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // builder etalons
    procedure TestWhereSingleEq;
    procedure TestWhereQuoted;
    procedure TestWhereImplicitAnd;
    procedure TestWhereOrConnector;
    procedure TestWhereAndOrPrecedence;
    procedure TestWhereGroupParens;
    procedure TestWhereAndGroupInsideOr;
    procedure TestWhereAllOperators;
    procedure TestWhereEmptyCriteria;
    procedure TestBuildOrderBy;
    procedure TestValidationErrors;
    procedure TestApplyBindingsCreatesAndRefills;
    procedure TestBaseBrokerLimitClause;
    // SQLite integration
    procedure TestFindFillsEntity;
    procedure TestFindLikeOrderByDesc;
    procedure TestPaginationPages;
    procedure TestInBatch;
    procedure TestIsNull;
    procedure TestFindListFillsEntityAndList;
    procedure TestFindNilCriteriaSelectsAll;
    procedure TestFindEmptyCriteriaSelectsAll;
    procedure TestCountWholeTable;
    procedure TestCountWithCriteria;
    procedure TestCountGoldenSql;
    procedure TestExistsTrueAndFalse;
    procedure TestExistsNilCriteria;
    procedure TestPageTotalAndRows;
    procedure TestPageBeyondLast;
    procedure TestPageRefusals;
    procedure TestSqliteLimitClause;
    procedure TestLimitClauseClassification;
  end;

implementation

uses
  sqlite3conn
  ;

{ TTestCriteria }

procedure TTestCriteria.Exec(const ASql: string);
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(FConnection);
  try
    Q.SQL.Text := ASql;
    Q.Execute;
  finally
    Q.Free;
  end;
end;

procedure TTestCriteria.SeedPersons;
var
  I: Integer;
begin
  // age of every third person stays NULL
  for I := 1 to 12 do
    if I mod 3 = 0 then
      Exec(Format('insert into persons (id, name, age) values (%d, ''person_%d'', null)',
        [I, I]))
    else
      Exec(Format('insert into persons (id, name, age) values (%d, ''person_%d'', %d)',
        [I, I, I * 10]));
end;

procedure TTestCriteria.CheckWhere(ACriteria: TdCriteria;
  const AExpected: string; const AFieldQuote: String);
var
  B: TdParamBindings;
begin
  AssertEquals('where fragment', AExpected,
    TdCriteriaBuilder.BuildWhere(ACriteria, AFieldQuote, B));
end;

procedure TTestCriteria.SetUp;
begin
  inherited SetUp;
  FConnection := TdSQLdbConnector.Create(nil);
  FConnection.Driver := 'sqlite3';
  FConnection.Database := ':memory:';
  // opt out of the strict transaction default: these tests cover the
  // ORM, not transactions
  FConnection.StrictTransactions := False;
  FConnection.Connect;

  Exec('create table persons (id integer primary key, name varchar(100), age integer)');

  // SQLdb auto-starts a transaction on the schema statements; close it so
  // every test starts with no active transaction.
  if FConnection.InTransaction then
    FConnection.Commit;
end;

procedure TTestCriteria.TearDown;
begin
  if Assigned(FConnection) then
  begin
    if FConnection.Connected then
      FConnection.Disconnect;
    FreeAndNil(FConnection);
  end;
  inherited TearDown;
end;

{ builder etalons }

procedure TTestCriteria.TestWhereSingleEq;
var
  Crit: TdCriteria;
  B: TdParamBindings;
begin
  Crit := TdCriteria.Create;
  try
    Crit.Eq('name', 'Silvio');
    CheckWhere(Crit, 'name = :d_c0');
    TdCriteriaBuilder.BuildWhere(Crit, '', B);
    AssertEquals('binding count', 1, Length(B));
    AssertEquals('binding name', 'd_c0', B[0].Name);
    AssertEquals('binding type', Ord(ftString), Ord(B[0].DataType));
    AssertEquals('binding value', 'Silvio', B[0].Value);
  finally
    Crit.Free;
  end;
end;

procedure TTestCriteria.TestWhereQuoted;
var
  Crit: TdCriteria;
begin
  Crit := TdCriteria.Create;
  try
    Crit.Eq('name', 'Silvio');
    CheckWhere(Crit, '"name" = :d_c0', '"');
  finally
    Crit.Free;
  end;
end;

procedure TTestCriteria.TestWhereImplicitAnd;
var
  Crit: TdCriteria;
begin
  Crit := TdCriteria.Create;
  try
    Crit.Eq('id', 1).Eq('age', 3);
    CheckWhere(Crit, 'id = :d_c0 AND age = :d_c1');
  finally
    Crit.Free;
  end;
end;

procedure TTestCriteria.TestWhereOrConnector;
var
  Crit: TdCriteria;
begin
  Crit := TdCriteria.Create;
  try
    Crit.Eq('id', 1).Or_.Eq('age', 3);
    CheckWhere(Crit, 'id = :d_c0 OR age = :d_c1');
  finally
    Crit.Free;
  end;
end;

procedure TTestCriteria.TestWhereAndOrPrecedence;
var
  Crit: TdCriteria;
begin
  Crit := TdCriteria.Create;
  try
    // AND binds tighter: (id = 1 AND age = 2) OR (id = 3 AND age = 4)
    Crit.Eq('id', 1).Eq('age', 2).Or_.Eq('id', 3).And_.Eq('age', 4);
    CheckWhere(Crit,
      'id = :d_c0 AND age = :d_c1 OR id = :d_c2 AND age = :d_c3');
  finally
    Crit.Free;
  end;
end;

procedure TTestCriteria.TestWhereGroupParens;
var
  Crit: TdCriteria;
begin
  Crit := TdCriteria.Create;
  try
    // an OR group inside AND context takes parens
    Crit.Eq('id', 1).Group(TdCriteria.Create.Eq('age', 2).Or_.Eq('age', 3));
    CheckWhere(Crit, 'id = :d_c0 AND (age = :d_c1 OR age = :d_c2)');
  finally
    Crit.Free;
  end;
end;

procedure TTestCriteria.TestWhereAndGroupInsideOr;
var
  Crit: TdCriteria;
begin
  Crit := TdCriteria.Create;
  try
    // an AND group inside OR context renders bare: AND binds tighter
    Crit.Eq('id', 1).Or_.Group(TdCriteria.Create.Eq('age', 2).Eq('age', 3));
    CheckWhere(Crit, 'id = :d_c0 OR age = :d_c1 AND age = :d_c2');
  finally
    Crit.Free;
  end;
end;

procedure TTestCriteria.TestWhereAllOperators;
var
  Crit: TdCriteria;
  B: TdParamBindings;

  procedure Check(const AExpected: string);
  begin
    AssertEquals('where fragment', AExpected,
      TdCriteriaBuilder.BuildWhere(Crit, '', B));
  end;

begin
  Crit := TdCriteria.Create;
  try
    Crit.Ne('id', 1);
    Check('id <> :d_c0');
  finally
    Crit.Free;
  end;
  Crit := TdCriteria.Create;
  try
    Crit.Gt('age', 1);
    Check('age > :d_c0');
  finally
    Crit.Free;
  end;
  Crit := TdCriteria.Create;
  try
    Crit.Gte('age', 1);
    Check('age >= :d_c0');
  finally
    Crit.Free;
  end;
  Crit := TdCriteria.Create;
  try
    Crit.Lt('age', 1);
    Check('age < :d_c0');
  finally
    Crit.Free;
  end;
  Crit := TdCriteria.Create;
  try
    Crit.Lte('age', 1);
    Check('age <= :d_c0');
  finally
    Crit.Free;
  end;
  Crit := TdCriteria.Create;
  try
    Crit.Like('name', 'W%');
    Check('name LIKE :d_c0');
  finally
    Crit.Free;
  end;
  Crit := TdCriteria.Create;
  try
    Crit.In_('id', [1, 2]);
    Check('id IN (:d_c0_0, :d_c0_1)');
    TdCriteriaBuilder.BuildWhere(Crit, '', B);
    AssertEquals('in binding count', 2, Length(B));
    AssertEquals('in first value', 1, B[0].Value);
    AssertEquals('in second value', 2, B[1].Value);
  finally
    Crit.Free;
  end;
  Crit := TdCriteria.Create;
  try
    Crit.IsNull('age');
    Check('age IS NULL');
  finally
    Crit.Free;
  end;
  Crit := TdCriteria.Create;
  try
    Crit.IsNotNull('age');
    Check('age IS NOT NULL');
  finally
    Crit.Free;
  end;
end;

procedure TTestCriteria.TestWhereEmptyCriteria;
var
  Crit: TdCriteria;
  B: TdParamBindings;
begin
  AssertEquals('nil criteria', '',
    TdCriteriaBuilder.BuildWhere(nil, '', B));
  AssertEquals('binding count of nil criteria', 0, Length(B));
  Crit := TdCriteria.Create;
  try
    CheckWhere(Crit, '');
    AssertEquals('binding count of empty criteria', 0, Length(B));
  finally
    Crit.Free;
  end;
end;

procedure TTestCriteria.TestBuildOrderBy;
var
  Crit: TdCriteria;
  S: string;
begin
  Crit := TdCriteria.Create;
  try
    AssertEquals('no ordering', '',
      TdCriteriaBuilder.BuildOrderBy(Crit, ''));
    Crit.OrderBy('name');
    S := TdCriteriaBuilder.BuildOrderBy(Crit, '');
    AssertEquals('asc default', 'name asc', S);
    Crit.OrderBy('id', False);
    S := TdCriteriaBuilder.BuildOrderBy(Crit, '');
    AssertEquals('asc and desc', 'name asc, id desc', S);
    AssertEquals('quoted', '"name" asc, "id" desc',
      TdCriteriaBuilder.BuildOrderBy(Crit, '"'));
  finally
    Crit.Free;
  end;
end;

procedure TTestCriteria.TestValidationErrors;
var
  Crit, Sub: TdCriteria;
begin
  Crit := TdCriteria.Create;
  Sub := TdCriteria.Create;
  try
    // a field name must be a plain identifier
    try
      Crit.Eq('person.name', 1);
      Fail('Expected EdSqlBuilder for a dotted field');
    except
      on E: EdSqlBuilder do ;
    end;
    try
      Crit.Eq('', 1);
      Fail('Expected EdSqlBuilder for an empty field');
    except
      on E: EdSqlBuilder do ;
    end;
    try
      Crit.Eq('na me', 1);
      Fail('Expected EdSqlBuilder for a spaced field');
    except
      on E: EdSqlBuilder do ;
    end;
    // a value must not be null: IsNull/IsNotNull express that
    try
      Crit.Eq('id', Null);
      Fail('Expected EdSqlBuilder for a null value');
    except
      on E: EdSqlBuilder do ;
    end;
    try
      Crit.Eq('id', Unassigned);
      Fail('Expected EdSqlBuilder for an unassigned value');
    except
      on E: EdSqlBuilder do ;
    end;
    // an IN list must not be empty
    try
      Crit.In_('id', []);
      Fail('Expected EdSqlBuilder for an empty IN list');
    except
      on E: EdSqlBuilder do ;
    end;
    // the limit must not be negative
    try
      Crit.Limit(-1, 0);
      Fail('Expected EdSqlBuilder for a negative limit');
    except
      on E: EdSqlBuilder do ;
    end;
    try
      Crit.Limit(1, -5);
      Fail('Expected EdSqlBuilder for a negative offset');
    except
      on E: EdSqlBuilder do ;
    end;
    // a group must hold at least one term
    try
      Crit.Group(nil);
      Fail('Expected EdSqlBuilder for a nil group');
    except
      on E: EdSqlBuilder do ;
    end;
    try
      Crit.Group(Sub);
      Fail('Expected EdSqlBuilder for an empty group');
    except
      on E: EdSqlBuilder do ;
    end;
  finally
    Sub.Free;
    Crit.Free;
  end;
end;

procedure TTestCriteria.TestApplyBindingsCreatesAndRefills;
var
  Crit: TdCriteria;
  B: TdParamBindings;
  Params: TParams;
  P: TParam;
begin
  Crit := TdCriteria.Create;
  Params := TParams.Create(nil);
  try
    Crit.Eq('name', 'Silvio').Eq('id', 7);
    TdCriteriaBuilder.BuildWhere(Crit, '', B);
    TdCriteriaBuilder.ApplyBindings(B, Params);
    P := Params.FindParam('d_c0');
    AssertNotNull('d_c0 created', P);
    AssertEquals('d_c0 value', 'Silvio', P.AsString);
    AssertEquals('d_c0 type', Ord(ftString), Ord(P.DataType));
    P := Params.FindParam('d_c1');
    AssertNotNull('d_c1 created', P);
    AssertEquals('d_c1 value', 7, P.AsInteger);
    AssertEquals('d_c1 type', Ord(ftInteger), Ord(P.DataType));
    // applying again fills the existing params, never duplicates them
    TdCriteriaBuilder.ApplyBindings(B, Params);
    AssertEquals('no duplicates', 2, Params.Count);
    AssertEquals('value intact', 'Silvio', Params.FindParam('d_c0').AsString);
  finally
    Params.Free;
    Crit.Free;
  end;
end;

procedure TTestCriteria.TestBaseBrokerLimitClause;
var
  Broker: TdQueryBroker;
begin
  // The neutral contract: the base broker emits the standard clause, so
  // custom brokers keep the pagination working without overrides.
  Broker := TdQueryBroker.Create;
  try
    AssertEquals('count and offset', 'LIMIT 10 OFFSET 20',
      Broker.LimitClause(10, 20));
    AssertEquals('count only', 'LIMIT 10', Broker.LimitClause(10, 0));
    AssertEquals('zero count', 'LIMIT 0', Broker.LimitClause(0, 0));
  finally
    Broker.Free;
  end;
end;

{ SQLite integration }

procedure TTestCriteria.TestFindFillsEntity;
var
  Opf: TCrPersonOpf;
  E: TCrPerson;
  Crit: TdCriteria;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  E := TCrPerson.Create;
  Crit := TdCriteria.Create;
  try
    Crit.Eq('name', 'person_3');
    AssertTrue('found', Opf.Find(E, Crit));
    AssertEquals('id', 3, E.Id);
    AssertEquals('name', 'person_3', E.Name);
  finally
    Crit.Free;
    E.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestFindLikeOrderByDesc;
var
  Opf: TCrPersonOpf;
  Persons: TCrPersonOpf.TEntities;
  Crit: TdCriteria;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  Persons := TCrPersonOpf.TEntities.Create;
  Crit := TdCriteria.Create;
  try
    // person_1 matches person_1, person_10..12; newest id first
    Crit.Like('name', 'person_1%').OrderBy('id', False);
    AssertTrue('found', Opf.List(Persons, Crit));
    AssertEquals('count', 4, Persons.Count);
    AssertEquals('first', 12, Persons[0].Id);
    AssertEquals('second', 11, Persons[1].Id);
    AssertEquals('third', 10, Persons[2].Id);
    AssertEquals('fourth', 1, Persons[3].Id);
  finally
    Crit.Free;
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestPaginationPages;
var
  Opf: TCrPersonOpf;
  Persons: TCrPersonOpf.TEntities;
  Crit: TdCriteria;
  I: Integer;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  Persons := TCrPersonOpf.TEntities.Create;
  Crit := TdCriteria.Create;
  try
    Crit.Limit(5, 0);
    AssertTrue('page 1', Opf.List(Persons, Crit));
    AssertEquals('page 1 count', 5, Persons.Count);
    for I := 0 to 4 do
      AssertEquals('page 1 row', I + 1, Persons[I].Id);
    Persons.Clear;
    Crit.Free;
    Crit := TdCriteria.Create;
    Crit.Limit(5, 5);
    AssertTrue('page 2', Opf.List(Persons, Crit));
    AssertEquals('page 2 count', 5, Persons.Count);
    for I := 0 to 4 do
      AssertEquals('page 2 row', I + 6, Persons[I].Id);
    Persons.Clear;
    Crit.Free;
    Crit := TdCriteria.Create;
    Crit.Limit(5, 10);
    AssertTrue('page 3', Opf.List(Persons, Crit));
    AssertEquals('page 3 count', 2, Persons.Count);
    AssertEquals('page 3 row 1', 11, Persons[0].Id);
    AssertEquals('page 3 row 2', 12, Persons[1].Id);
    // pages never overlap: a criteria select stays stable without ORDER BY
  finally
    Crit.Free;
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestInBatch;
var
  Opf: TCrPersonOpf;
  Persons: TCrPersonOpf.TEntities;
  Crit: TdCriteria;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  Persons := TCrPersonOpf.TEntities.Create;
  Crit := TdCriteria.Create;
  try
    Crit.In_('id', [2, 5, 7]);
    AssertTrue('found', Opf.List(Persons, Crit));
    AssertEquals('count', 3, Persons.Count);
    AssertEquals('row 1', 2, Persons[0].Id);
    AssertEquals('row 2', 5, Persons[1].Id);
    AssertEquals('row 3', 7, Persons[2].Id);
  finally
    Crit.Free;
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestIsNull;
var
  Opf: TCrPersonOpf;
  Persons: TCrPersonOpf.TEntities;
  Crit: TdCriteria;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  Persons := TCrPersonOpf.TEntities.Create;
  Crit := TdCriteria.Create;
  try
    Crit.IsNull('age');
    AssertTrue('found', Opf.List(Persons, Crit));
    AssertEquals('count', 4, Persons.Count);
    AssertEquals('row 1', 3, Persons[0].Id);
    AssertEquals('row 2', 6, Persons[1].Id);
    AssertEquals('row 3', 9, Persons[2].Id);
    AssertEquals('row 4', 12, Persons[3].Id);
  finally
    Crit.Free;
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestFindListFillsEntityAndList;
var
  Opf: TCrPersonOpf;
  E: TCrPerson;
  Persons: TCrPersonOpf.TEntities;
  Crit: TdCriteria;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  E := TCrPerson.Create;
  Persons := TCrPersonOpf.TEntities.Create;
  Crit := TdCriteria.Create;
  try
    Crit.Eq('name', 'person_2');
    AssertTrue('found', Opf.Find(E, Persons, Crit));
    AssertEquals('entity id', 2, E.Id);
    AssertEquals('list count', 1, Persons.Count);
    AssertEquals('list id', 2, Persons[0].Id);
  finally
    Crit.Free;
    Persons.Free;
    E.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestFindNilCriteriaSelectsAll;
var
  Opf: TCrPersonOpf;
  E: TCrPerson;
  Persons: TCrPersonOpf.TEntities;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  E := TCrPerson.Create;
  Persons := TCrPersonOpf.TEntities.Create;
  try
    // nil criteria is the full select: no where, no order by - the rows
    // come back in the engine's scan order, the seed inserts ids 1..12
    AssertTrue('entity and list filled', Opf.Find(E, Persons, nil));
    AssertEquals('count', 12, Persons.Count);
    AssertEquals('first row', 1, Persons[0].Id);
    AssertEquals('entity filled', 1, E.Id);
    AssertEquals('entity name', 'person_1', E.Name);
    Persons.Clear;
    AssertTrue('entity-level list filled', Opf.Find(Persons, nil));
    AssertEquals('list count', 12, Persons.Count);
    AssertTrue('entity filled', Opf.Find(E, nil));
    AssertEquals('entity id', 1, E.Id);
  finally
    Persons.Free;
    E.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestFindEmptyCriteriaSelectsAll;
var
  Opf: TCrPersonOpf;
  E: TCrPerson;
  Persons: TCrPersonOpf.TEntities;
  Crit: TdCriteria;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  E := TCrPerson.Create;
  Persons := TCrPersonOpf.TEntities.Create;
  Crit := TdCriteria.Create;
  try
    // the empty criteria keeps its behavior: the same full select
    AssertTrue('entity and list filled', Opf.Find(E, Persons, Crit));
    AssertEquals('count', 12, Persons.Count);
    AssertEquals('first row', 1, Persons[0].Id);
    AssertEquals('entity filled', 1, E.Id);
    // the list fills append: the reuse starts from an empty list
    Persons.Clear;
    AssertTrue('list filled', Opf.List(Persons, Crit));
    AssertEquals('list count', 12, Persons.Count);
  finally
    Crit.Free;
    Persons.Free;
    E.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestCountWholeTable;
var
  Opf: TCrPersonOpf;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  try
    AssertEquals('whole table', 12, Opf.Count);
    AssertEquals('nil criteria', 12, Opf.Count(nil));
  finally
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestCountWithCriteria;
var
  Opf: TCrPersonOpf;
  Crit: TdCriteria;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  Crit := TdCriteria.Create;
  try
    Crit.Eq('id', 5);
    AssertEquals('single row', 1, Opf.Count(Crit));
    Crit.Free;
    Crit := TdCriteria.Create;
    Crit.Like('name', 'person_1%');
    AssertEquals('like family', 4, Opf.Count(Crit));
    Crit.Free;
    Crit := TdCriteria.Create;
    Crit.IsNull('age');
    AssertEquals('null ages', 4, Opf.Count(Crit));
  finally
    Crit.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestCountGoldenSql;
var
  Opf: TCrPersonOpf;
  Crit: TdCriteria;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  Crit := TdCriteria.Create;
  try
    Crit.Eq('id', 5);
    Opf.Count(Crit);
    // TStrings.Text ends every line with a line break, the last one too
    AssertEquals('count sql', 'select count(*) from persons' + LineEnding +
      'where id = :d_c0' + LineEnding, Opf.Query.SQL.Text);
  finally
    Crit.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestExistsTrueAndFalse;
var
  Opf: TCrPersonOpf;
  Crit: TdCriteria;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  Crit := TdCriteria.Create;
  try
    Crit.Eq('id', 7);
    AssertTrue('existing row', Opf.Exists(Crit));
    Crit.Free;
    Crit := TdCriteria.Create;
    Crit.Eq('id', 99);
    AssertFalse('missing row', Opf.Exists(Crit));
  finally
    Crit.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestExistsNilCriteria;
var
  Opf: TCrPersonOpf;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  try
    AssertTrue('non-empty table', Opf.Exists(nil));
  finally
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestPageTotalAndRows;
var
  Opf: TCrPersonOpf;
  Persons: TCrPersonOpf.TEntities;
  Crit: TdCriteria;
  Total: Int64;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  Persons := TCrPersonOpf.TEntities.Create;
  Crit := TdCriteria.Create;
  try
    // person_1 matches person_1 and person_10..12 - a four-row family,
    // newest id first, three to a page
    Crit.Like('name', 'person_1%').OrderBy('id', False);
    AssertTrue('page 1 has rows', Opf.Page(Persons, Crit, 1, 3, Total));
    AssertEquals('page 1 total', 4, Total);
    AssertEquals('page 1 rows', 3, Persons.Count);
    AssertEquals('page 1 row 1', 12, Persons[0].Id);
    AssertEquals('page 1 row 2', 11, Persons[1].Id);
    AssertEquals('page 1 row 3', 10, Persons[2].Id);
    Persons.Clear;
    AssertTrue('page 2 has rows', Opf.Page(Persons, Crit, 2, 3, Total));
    AssertEquals('page 2 total', 4, Total);
    AssertEquals('page 2 rows', 1, Persons.Count);
    AssertEquals('page 2 row 1', 1, Persons[0].Id);
  finally
    Crit.Free;
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestPageBeyondLast;
var
  Opf: TCrPersonOpf;
  Persons: TCrPersonOpf.TEntities;
  Crit: TdCriteria;
  Total: Int64;
begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  Persons := TCrPersonOpf.TEntities.Create;
  Crit := TdCriteria.Create;
  try
    Crit.OrderBy('id', True);
    AssertFalse('page beyond the last is empty', Opf.Page(Persons, Crit, 5, 5, Total));
    AssertEquals('total still counted', 12, Total);
    AssertEquals('list stays empty', 0, Persons.Count);
  finally
    Crit.Free;
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestPageRefusals;
var
  Opf: TCrPersonOpf;
  Persons: TCrPersonOpf.TEntities;
  Crit: TdCriteria;
  Total: Int64;

  procedure CheckRefused(const AMessage: string;
    APage, APageSize: Integer);
  begin
    try
      Opf.Page(Persons, Crit, APage, APageSize, Total);
      Fail('Expected EdOpf: ' + AMessage);
    except
      on E: EdOpf do
        AssertEquals('refusal', AMessage, E.Message);
    end;
  end;

begin
  SeedPersons;
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  Persons := TCrPersonOpf.TEntities.Create;
  Crit := TdCriteria.Create;
  try
    CheckRefused('Page index must be 1 or higher, got 0.', 0, 5);
    CheckRefused('Page size must be 1 or higher, got 0.', 1, 0);
    Crit.Limit(5, 0);
    CheckRefused(
      'The criteria already carries a limit; a Page call frames its own.',
      1, 5);
  finally
    Crit.Free;
    Persons.Free;
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestSqliteLimitClause;
var
  Opf: TCrPersonOpf;
begin
  Opf := TCrPersonOpf.Create(FConnection, 'persons');
  try
    // the SQLdb broker classifies sqlite as a standard LIMIT/OFFSET dialect
    AssertEquals('sqlite clause', 'LIMIT 5',
      Opf.Query.Broker.LimitClause(5, 0));
    AssertEquals('sqlite clause with offset', 'LIMIT 5 OFFSET 10',
      Opf.Query.Broker.LimitClause(5, 10));
  finally
    Opf.Free;
  end;
end;

procedure TTestCriteria.TestLimitClauseClassification;

  procedure CheckAccepted(const AConnectorType: string);
  begin
    // must not raise
    TdSQLdbQueryBroker.CheckLimitClauseSupported(AConnectorType);
  end;

  procedure CheckRefused(const AConnectorType: string);
  begin
    try
      TdSQLdbQueryBroker.CheckLimitClauseSupported(AConnectorType);
      Fail('Expected EdQuery for connector type "' + AConnectorType + '"');
    except
      on E: EdQuery do ;
    end;
  end;

begin
  // The classification is by substring (LastInsertIdSql style): MySQL
  // reports several spellings. Everything without a LIMIT/OFFSET syntax
  // is refused with EdQuery - its Search path takes the explicit SQL.
  CheckAccepted('sqlite');
  CheckAccepted('sqlite3');
  CheckAccepted('mysql');
  CheckAccepted('mysql50');
  CheckAccepted('mariadb');
  CheckAccepted('postgresql');
  CheckRefused('mssql');
  CheckRefused('firebird');
  CheckRefused('oracle');
  CheckRefused('odbc');
  CheckRefused('');
end;

initialization
  RegisterTest(TTestCriteria);

end.
