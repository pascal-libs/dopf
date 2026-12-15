unit test_transactions;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dopf, dSQLdbBroker, sqlite3conn, sqldb, Classes;

type
  TPerson = class(TObject)
  private
    FId: Int64;
    FName: string;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  TPersonOpf = specialize TdGSQLdbEntityOpf<TPerson>;

  TTestTransactions = class(TTestCase)
  private
    FCon: TdSQLdbConnector;
    FOpf: TPersonOpf;
    procedure AssertRowCount(AExpected: Integer);
    // The bodies of the tests on an Apply inside a scope: the write, the
    // Apply that ends the scope's transaction, then what the scope makes
    // of what follows
    procedure AddApplyAndRaiseProc;
    procedure AddApplyAddProc;
    // The inner scope of the nested-scope tests: it joins the outer's
    procedure InnerScopeProc;
    procedure InnerScopeThenFailProc;
  public
    procedure AddPersonProc;
    procedure AddPersonAndRaiseProc;
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestStrictTransactionsIsTheDefault;
    procedure TestApplyAfterAddCommitsAutoStartedTransaction;
    procedure TestApplyWithoutTransactionIgnored;
    procedure TestApplyStrictWithoutTransactionRaises;
    procedure TestApplyStrictRequiresExplicitTransaction;
    procedure TestStrictWriteRequiresExplicitTransaction;
    procedure TestStrictPostWithAutoApplyRequiresExplicit;
    procedure TestStrictOpenWithWriteStatementRequiresExplicit;
    procedure TestStrictRefreshWithPendingEditRequiresExplicit;
    procedure TestStrictRunInTransactionAfterRead;
    procedure TestStrictRunInTransactionAfterReadRollsBack;
    procedure TestExplicitTransactionApplyCommits;
    procedure TestRunInTransactionCommits;
    procedure TestRunInTransactionRollsBack;
    procedure TestRunInTransactionJoinsAmbientTransaction;
    procedure TestRunInTransactionCommitsAmbientImplicitTransaction;
    procedure TestRunInTransactionJoinRollsBackAmbient;
    procedure TestNestedRunInTransactionCommitsWithOuter;
    procedure TestNestedRunInTransactionRollsBackWithOuter;
    procedure TestCommitIfActiveClosesReadTransaction;
    procedure TestConnectionCountsTransactionEnds;
    // An Apply inside a scope ends the scope's transaction (the README FAQ)
    procedure TestApplyInsideScopeStaysCommittedOnFailure;
    procedure TestStrictWriteAfterApplyInsideScopeIsRefused;
  end;

implementation

uses
  SysUtils
  ;

procedure TTestTransactions.SetUp;
var
  Q: TdSQLdbQuery;
begin
  FCon := TdSQLdbConnector.Create(nil);
  FCon.Driver := 'sqlite3';
  FCon.Database := ':memory:';
  FCon.Connect;
  Q := TdSQLdbQuery.Create(FCon);
  try
    FCon.StartTransaction; // strict default: the DDL runs in an explicit one
    Q.SQL.Text :=
      'create table person (id integer primary key autoincrement, name varchar(100))';
    Q.Execute;
  finally
    Q.Free;
  end;
  // close it so that every test starts with no active transaction.
  if FCon.InTransaction then
    FCon.Commit;
  FOpf := TPersonOpf.Create(FCon, 'person');
end;

procedure TTestTransactions.TearDown;
begin
  FOpf.Free;
  FCon.Disconnect;
  FCon.Free;
end;

procedure TTestTransactions.AddPersonProc;
begin
  FOpf.Entity.Name := 'Committed';
  FOpf.Add;
end;

procedure TTestTransactions.AddPersonAndRaiseProc;
begin
  FOpf.Entity.Name := 'RolledBack';
  FOpf.Add;
  raise Exception.Create('boom');
end;

procedure TTestTransactions.AssertRowCount(AExpected: Integer);
var
  pers: TPersonOpf.TEntities;
begin
  pers := TPersonOpf.TEntities.Create;
  try
    FOpf.List(pers);
    AssertEquals(AExpected, pers.Count);
  finally
    pers.Free;
  end;
end;

procedure TTestTransactions.TestStrictTransactionsIsTheDefault;
var
  C: TdSQLdbConnector;
begin
  // dOPF 4.0: a fresh connection starts strict; the compatibility mode
  // needs the explicit StrictTransactions := False (the SetUp of this
  // suite's tests and the DDL above work with the strict default too)
  C := TdSQLdbConnector.Create(nil);
  try
    AssertTrue(C.StrictTransactions);
  finally
    C.Free;
  end;
end;

procedure TTestTransactions.TestApplyAfterAddCommitsAutoStartedTransaction;
begin
  // SQLdb starts the shared transaction implicitly on the first statement.
  FCon.StrictTransactions := False; // the compatibility mode under test
  FOpf.Entity.Name := 'AutoCommit';
  FOpf.Add;
  AssertTrue(FCon.InTransaction);
  FOpf.Apply;
  AssertFalse(FCon.InTransaction);
  AssertRowCount(1);
end;

procedure TTestTransactions.TestApplyWithoutTransactionIgnored;
begin
  FCon.StrictTransactions := False; // the compatibility mode under test
  FOpf.Entity.Name := 'AutoCommit';
  FOpf.Add;
  FCon.Commit; // leave no active transaction
  AssertFalse(FCon.InTransaction);
  FOpf.Apply; // compatibility mode: ignored without exception
  AssertRowCount(1);
end;

procedure TTestTransactions.TestApplyStrictWithoutTransactionRaises;
begin
  FCon.StrictTransactions := True;
  try
    try
      FOpf.Apply;
      Fail('Expected exception');
    except
      on E: EdQuery do
        AssertTrue(Pos('requires an active transaction', E.Message) > 0);
    end;
  finally
    FCon.StrictTransactions := False;
  end;
  AssertRowCount(0);
end;

procedure TTestTransactions.TestApplyStrictRequiresExplicitTransaction;
var
  pers: TPersonOpf.TEntities;
begin
  FCon.StrictTransactions := True;
  try
    pers := TPersonOpf.TEntities.Create;
    try
      FOpf.List(pers); // a read auto-starts the implicit transaction
    finally
      pers.Free;
    end;
    AssertTrue(FCon.InTransaction);
    AssertFalse(FCon.ExplicitTransaction);
    try
      FOpf.Apply; // may not commit an implicit transaction in strict mode
      Fail('Expected exception');
    except
      on E: EdQuery do
        AssertTrue(Pos('explicit transaction', E.Message) > 0);
    end;
    FCon.StartTransaction; // adopts the implicit transaction
    FOpf.Apply;
    AssertFalse(FCon.InTransaction);
  finally
    FCon.StrictTransactions := False;
  end;
end;

procedure TTestTransactions.TestStrictWriteRequiresExplicitTransaction;
begin
  FCon.StrictTransactions := True;
  try
    try
      FOpf.Entity.Name := 'Blocked';
      FOpf.Add;
      Fail('Expected exception');
    except
      on E: EdQuery do
        AssertTrue(Pos('explicit transaction', E.Message) > 0);
    end;
    AssertRowCount(0);
    // with an explicit transaction the same write works
    FCon.StartTransaction;
    FOpf.Entity.Name := 'Allowed';
    FOpf.Add;
    FOpf.Apply;
    AssertRowCount(1);
  finally
    FCon.StrictTransactions := False;
  end;
end;

procedure TTestTransactions.TestStrictPostWithAutoApplyRequiresExplicit;
var
  Qy: TdSQLdbQuery;
begin
  Qy := TdSQLdbQuery.Create(FCon);
  try
    (Qy.DataSet as TSQLQuery).Options := [sqoAutoApplyUpdates];
    Qy.SQL.Text := 'select * from person';
    Qy.Open;
    FCon.StrictTransactions := True;
    try
      Qy.Append;
      Qy.Field('name').AsString := 'Blocked';
      try
        Qy.Post; // with sqoAutoApplyUpdates Post itself writes
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('explicit transaction', E.Message) > 0);
      end;
      Qy.Cancel;
    finally
      FCon.StrictTransactions := False;
    end;
  finally
    Qy.Free;
  end;
  AssertRowCount(0);
end;

procedure TTestTransactions.TestStrictOpenWithWriteStatementRequiresExplicit;
var
  Qy: TdSQLdbQuery;
begin
  FCon.StrictTransactions := True;
  try
    Qy := TdSQLdbQuery.Create(FCon);
    try
      Qy.SQL.Text := 'select * from person';
      Qy.Open; // plain reads stay allowed
      Qy.Close;
      Qy.SQL.Text := 'insert into person (name) values (''Blocked'')';
      try
        Qy.Open;
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('write statement', E.Message) > 0);
      end;
      try
        Qy.Active := True; // same path via the property
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('write statement', E.Message) > 0);
      end;
      Qy.SQL.Text := 'insert' + LineEnding + 'into person (name) ' +
        'values (''Blocked'')'; // whitespace between the verb and the rest
      try
        Qy.Open;
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('write statement', E.Message) > 0);
      end;
      Qy.SQL.Text := '-- report query' + LineEnding +
        'insert into person (name) values (''Blocked'')'; // line comment
      try
        Qy.Open;
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('write statement', E.Message) > 0);
      end;
      Qy.SQL.Text := '/* nightly */ update person set name = ''X'''; // block comment
      try
        Qy.Active := True;
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('write statement', E.Message) > 0);
      end;
      Qy.SQL.Text := '/* outer /* inner */ tail */ insert into person ' +
        '(name) values (''Blocked'')'; // nested block comment (PostgreSQL)
      try
        Qy.Open;
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('write statement', E.Message) > 0);
      end;
      Qy.SQL.Text := 'insert/* note */ into person (name) ' +
        'values (''Blocked'')'; // inline comment right after the verb
      try
        Qy.Open;
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('write statement', E.Message) > 0);
      end;
    finally
      Qy.Free;
    end;
  finally
    FCon.StrictTransactions := False;
  end;
  AssertRowCount(0);
end;

procedure TTestTransactions.TestStrictRefreshWithPendingEditRequiresExplicit;
var
  Qy: TdSQLdbQuery;
begin
  FCon.StrictTransactions := False; // the seed write runs in compatibility mode
  FOpf.Entity.Name := 'seed';
  FOpf.Add;
  FCon.Commit; // leave no transaction
  Qy := TdSQLdbQuery.Create(FCon);
  try
    (Qy.DataSet as TSQLQuery).Options := [sqoAutoApplyUpdates];
    Qy.SQL.Text := 'select * from person';
    FCon.StrictTransactions := True;
    try
      Qy.Open;
      Qy.Refresh; // no pending edits: a plain re-read stays allowed
      Qy.Edit;
      Qy.Field('name').AsString := 'Renamed';
      try
        Qy.Refresh; // would post (and write) the pending edit
        Fail('Expected exception');
      except
        on E: EdQuery do
          AssertTrue(Pos('explicit transaction', E.Message) > 0);
      end;
      Qy.Cancel;
      FCon.StartTransaction; // explicit unit (adopts the read transaction)
      Qy.Edit;
      Qy.Field('name').AsString := 'Renamed';
      Qy.Refresh; // allowed inside the explicit transaction
      Qy.Close;
      FOpf.Apply;
    finally
      FCon.StrictTransactions := False;
    end;
  finally
    Qy.Free;
  end;
end;

procedure TTestTransactions.TestStrictRunInTransactionAfterRead;
var
  pers: TPersonOpf.TEntities;
begin
  // The trap of dOPF 4.0: a read auto-starts SQLdb's implicit transaction.
  // It is nobody's - but the scope joined it and declared it explicit, so
  // its write went through the strict guard, and on success it left the
  // transaction open as if an owner would commit it. There was no owner:
  // the connection ended with a rollback, the row was gone. An implicit
  // transaction is adopted by the scope, like StartTransaction does, and
  // committed by it
  FCon.StrictTransactions := True;
  try
    pers := TPersonOpf.TEntities.Create;
    try
      FOpf.List(pers); // a read auto-starts the implicit transaction
    finally
      pers.Free;
    end;
    AssertTrue('the read left a transaction open', FCon.InTransaction);
    AssertFalse('an implicit one: nobody started it', FCon.ExplicitTransaction);
    FCon.RunInTransaction(@AddPersonProc); // the write: past the strict guard
    AssertFalse('the scope committed the transaction it adopted',
      FCon.InTransaction);
    AssertFalse(FCon.ExplicitTransaction);
    AssertRowCount(1); // committed, not left open for a rollback
  finally
    FCon.StrictTransactions := False;
  end;
end;

procedure TTestTransactions.TestStrictRunInTransactionAfterReadRollsBack;
var
  pers: TPersonOpf.TEntities;
begin
  // adopted, joined or started: a failing scope rolls the whole
  // transaction back and re-raises
  FCon.StrictTransactions := True;
  try
    pers := TPersonOpf.TEntities.Create;
    try
      FOpf.List(pers); // a read auto-starts the implicit transaction
    finally
      pers.Free;
    end;
    try
      FCon.RunInTransaction(@AddPersonAndRaiseProc);
      Fail('Expected exception');
    except
      on E: Exception do
        AssertTrue(E.Message = 'boom');
    end;
    AssertFalse(FCon.InTransaction);
    AssertRowCount(0);
  finally
    FCon.StrictTransactions := False;
  end;
end;

procedure TTestTransactions.TestExplicitTransactionApplyCommits;
begin
  FCon.StartTransaction;
  try
    FOpf.Entity.Name := 'Explicit';
    FOpf.Add;
    AssertTrue(FCon.InTransaction);
    FOpf.Apply;
  except
    FCon.Rollback;
    raise;
  end;
  AssertFalse(FCon.InTransaction);
  AssertRowCount(1);
end;

procedure TTestTransactions.TestRunInTransactionCommits;
begin
  FCon.RunInTransaction(@AddPersonProc);
  AssertRowCount(1);
end;

procedure TTestTransactions.TestRunInTransactionRollsBack;
begin
  try
    FCon.RunInTransaction(@AddPersonAndRaiseProc);
    Fail('Expected exception');
  except
    on E: Exception do
      AssertTrue(E.Message = 'boom');
  end;
  AssertRowCount(0);
end;

procedure TTestTransactions.TestRunInTransactionJoinsAmbientTransaction;
begin
  // An explicit transaction has an owner: the scope joins it and leaves
  // it open on success - the owner commits
  FCon.StartTransaction;
  FOpf.Entity.Name := 'ambient';
  FOpf.Add;
  FCon.RunInTransaction(@AddPersonProc); // joins it
  AssertTrue(FCon.InTransaction); // still open for the owner
  AssertTrue(FCon.ExplicitTransaction);
  FOpf.Apply; // commits both writes
  AssertRowCount(2);
end;

procedure TTestTransactions.TestRunInTransactionCommitsAmbientImplicitTransaction;
begin
  // An implicit transaction has no owner, whatever started it - here a
  // write in the compatibility mode. The scope adopts it together with
  // what ran in it before, and commits both
  FCon.StrictTransactions := False; // the ambient write must auto-start one
  FOpf.Entity.Name := 'ambient';
  FOpf.Add; // auto-starts the shared transaction
  AssertTrue(FCon.InTransaction);
  AssertFalse(FCon.ExplicitTransaction);
  FCon.RunInTransaction(@AddPersonProc); // adopts it
  AssertFalse('the scope committed the transaction it adopted',
    FCon.InTransaction);
  AssertRowCount(2);
end;

procedure TTestTransactions.TestRunInTransactionJoinRollsBackAmbient;
begin
  FCon.StrictTransactions := False; // the ambient write must auto-start one
  FOpf.Entity.Name := 'ambient';
  FOpf.Add; // auto-starts the shared transaction
  try
    FCon.RunInTransaction(@AddPersonAndRaiseProc);
    Fail('Expected exception');
  except
    on E: Exception do
      AssertTrue(E.Message = 'boom');
  end;
  AssertFalse(FCon.InTransaction);
  AssertRowCount(0); // the ambient write was rolled back too
end;

procedure TTestTransactions.TestNestedRunInTransactionCommitsWithOuter;
begin
  // the transaction of the outer scope is explicit: the inner scope
  // joins it and commits nothing itself
  FCon.RunInTransaction(@InnerScopeProc);
  AssertFalse(FCon.InTransaction);
  AssertRowCount(1);
end;

procedure TTestTransactions.TestNestedRunInTransactionRollsBackWithOuter;
begin
  // what the inner scope wrote is still the outer's to roll back
  try
    FCon.RunInTransaction(@InnerScopeThenFailProc);
    Fail('Expected exception');
  except
    on E: Exception do
      AssertTrue(E.Message = 'outer boom');
  end;
  AssertFalse(FCon.InTransaction);
  AssertRowCount(0);
end;

procedure TTestTransactions.TestCommitIfActiveClosesReadTransaction;
var
  pers: TPersonOpf.TEntities;
begin
  pers := TPersonOpf.TEntities.Create;
  try
    FOpf.List(pers); // the read auto-starts the shared transaction
  finally
    pers.Free;
  end;
  AssertTrue(FCon.InTransaction);
  FCon.CommitIfActive; // closes it, no-op when there is none
  FCon.CommitIfActive;
  AssertFalse(FCon.InTransaction);
end;

procedure TTestTransactions.TestConnectionCountsTransactionEnds;
var
  Q: TdSQLdbQuery;
  Ended: Integer;
begin
  // the session's journals stamp what they record with this count - the
  // transaction a record was made in - so a rollback restores the
  // records of the transaction it ends alone. The connection counts a
  // transaction as ended when it looks and one it saw active is not
  // anymore: its queries look before and after their statements and
  // after their transaction calls, the connection looks in its own
  Ended := FCon.TransactionsEnded; // the DDL transaction of SetUp ended
  Q := TdSQLdbQuery.Create(FCon);
  try
    Q.SQL.Text := 'select count(*) from person';
    Q.Open;
    AssertEquals('a transaction that started is no end', Ended,
      FCon.TransactionsEnded);
    // ended through the connection: seen at once
    FCon.Commit;
    AssertEquals('a commit through the connection is seen at once',
      Ended + 1, FCon.TransactionsEnded);
    // ended through the QUERY, and the next one started by a statement
    // before anything asked: the end is counted all the same
    Q.Open;
    Q.Commit;
    AssertEquals('an end through a query is counted', Ended + 2,
      FCon.TransactionsEnded);
    Q.Open;
    AssertEquals('a statement opening the next one adds no end', Ended + 2,
      FCon.TransactionsEnded);
    Q.Rollback;
    AssertEquals('a rollback through a query is counted', Ended + 3,
      FCon.TransactionsEnded);
    // a rollback through the connection counts like a commit
    FCon.StartTransaction;
    FCon.Rollback;
    AssertEquals(Ended + 4, FCon.TransactionsEnded);
    // the retaining variants keep the transaction: nothing ends
    FCon.StartTransaction;
    FCon.CommitRetaining;
    AssertTrue(FCon.InTransaction);
    AssertEquals('a retaining commit ends nothing', Ended + 4,
      FCon.TransactionsEnded);
    FCon.Rollback;
    AssertEquals(Ended + 5, FCon.TransactionsEnded);
  finally
    Q.Free;
  end;
end;

procedure TTestTransactions.AddApplyAndRaiseProc;
begin
  AddPersonProc;
  FOpf.Apply; // ends the transaction the scope is responsible for
  raise Exception.Create('boom');
end;

procedure TTestTransactions.AddApplyAddProc;
begin
  AddPersonProc;
  FOpf.Apply; // ends the transaction the scope is responsible for
  AddPersonProc;
end;

procedure TTestTransactions.InnerScopeProc;
begin
  FCon.RunInTransaction(@AddPersonProc); // joins the transaction of the outer
end;

procedure TTestTransactions.InnerScopeThenFailProc;
begin
  FCon.RunInTransaction(@AddPersonProc); // joined: commits nothing itself
  AssertTrue('the inner scope left the transaction to its owner',
    FCon.InTransaction);
  raise Exception.Create('outer boom');
end;

procedure TTestTransactions.TestApplyInsideScopeStaysCommittedOnFailure;
begin
  // The README FAQ: an Apply inside the scope ends the transaction the
  // scope is responsible for. The scope's rollback then has nothing to
  // undo - what the Apply committed is committed for good, although the
  // scope reports a failure
  FCon.StrictTransactions := True;
  try
    try
      FCon.RunInTransaction(@AddApplyAndRaiseProc);
      Fail('Expected exception');
    except
      on E: Exception do
        AssertTrue(E.Message = 'boom');
    end;
    AssertFalse(FCon.InTransaction);
    AssertRowCount(1); // the Apply's row survived the scope's rollback
  finally
    FCon.StrictTransactions := False;
  end;
end;

procedure TTestTransactions.TestStrictWriteAfterApplyInsideScopeIsRefused;
begin
  // ...and after that Apply no explicit transaction is active anymore:
  // under the strict default the next write of the same body is refused.
  // The scope itself does not fail on its closing commit - the SQLdb
  // broker commits nothing without an active transaction
  FCon.StrictTransactions := True;
  try
    try
      FCon.RunInTransaction(@AddApplyAddProc);
      Fail('Expected exception');
    except
      on E: EdQuery do
        AssertTrue(Pos('explicit transaction', E.Message) > 0);
    end;
    AssertFalse(FCon.InTransaction);
    AssertRowCount(1); // the row before the Apply; the refused one is not there
  finally
    FCon.StrictTransactions := False;
  end;
end;

initialization
  RegisterTest(TTestTransactions);
end.
