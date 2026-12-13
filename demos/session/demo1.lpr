program demo1;

{$mode objfpc}{$H+}

uses
{$IFDEF DEBUG}
  heaptrc,
{$ENDIF}
  dOpf, dSQLdbBroker, dSqlBuilder, person, sysutils, sqlite3conn;

type
  // one alias per entity class: the typed entry point of the session
  // (FPC 3.2.2 has no generic methods and no repeatable constrained
  // generic routine forward, so a Sess.Opf<TPerson> accessor is not
  // available - see the README's Sessions section)
  TPersonOpf = specialize TdGSQLdbSessionOpf<TPerson>;

var
  _con: TdSQLdbConnector = nil;

function con: TdSQLdbConnector;
begin
  if not Assigned(_con) then
  begin
    _con := TdSQLdbConnector.Create(nil);
    _con.Logger.Active := True;
    _con.Logger.FileName := 'OUTPUT.LOG';
    _con.Driver := 'sqlite3';
    _con.Database := 'session_demo.sqlite3';
  end;
  Result := _con;
end;

procedure CreateTables;
var
  Q: TdSQLdbQuery;
begin
  Q := TdSQLdbQuery.Create(con);
  try
    con.StartTransaction; // strict default: the DDL runs in an explicit one
    Q.SQL.Text :=
      'CREATE TABLE IF NOT EXISTS person (' +
      '  id INTEGER PRIMARY KEY AUTOINCREMENT,' +
      '  name VARCHAR(100) NOT NULL)';
    Q.Execute;
  finally
    Q.Free;
  end;
  if con.InTransaction then
    con.Commit;
end;

procedure ShowList(pers: TPersonOpf.TEntities);
var
  i: TPerson;
begin
  for i in pers do
    WriteLn('Record: ', i.Id, ', ', i.Name);
  pers.Clear;
end;

procedure ShowEntity(Opf: TPersonOpf);
begin
  WriteLn('Record: ', Opf.Entity.Id, ', ', Opf.Entity.Name);
end;

const
  Names: array[0..3] of string = ('Silvio', 'Waldir', 'Ana', 'Marina');

var
  i: Integer;
  pers: TPersonOpf.TEntities;
  Sess: TdSQLdbSession;
  Opf: TPersonOpf;
  crit: TdCriteria;
begin
  CreateTables;
  // the session owns every OPF it hands out and scopes the transaction;
  // the OPFs are freed with it - there is no Opf.Free below
  Sess := TdSQLdbSession.Create(con);
  pers := TPersonOpf.TEntities.Create;
  try
    // one OPF per entity class per session: the first Create registers
    // it, every later lookup (FindOpf) returns the same instance
    Opf := TPersonOpf.Create(Sess);

    Sess.StartTransaction;
    try
      WriteLn('Empty table');
      Opf.Empty;
      WriteLn('Done.');

      WriteLn('Add persons (the database generates the keys)');
      for i := Low(Names) to High(Names) do
      begin
        Opf.Entity.Name := Names[i];
        Opf.Add;
        ShowEntity(Opf);
      end;
      WriteLn('Done.');

      WriteLn('Names containing "a", ordered by id descending');
      crit := TdCriteria.Create;
      try
        crit.Like('name', '%a%').OrderBy('id', False);
        Opf.List(pers, crit);
        ShowList(pers);
      finally
        crit.Free;
      end;
      WriteLn('Done.');

      WriteLn('Page 2 of the id order, 2 rows per page');
      crit := TdCriteria.Create;
      try
        crit.OrderBy('id').Limit(2, 2);
        Opf.List(pers, crit);
        ShowList(pers);
      finally
        crit.Free;
      end;
      WriteLn('Done.');

      Sess.Commit; // the unit of work lands in the database
    except
      Sess.Rollback;
      raise;
    end;

    WriteLn('A rolled-back unit of work');
    Sess.StartTransaction;
    Opf.Entity.Name := 'Never Seen';
    Opf.Add;
    WriteLn('Added inside the transaction, then rolled back');
    Sess.Rollback;
    crit := TdCriteria.Create;
    try
      crit.Eq('name', 'Never Seen');
      if Opf.Find(crit) then
        WriteLn('Unexpectedly found!')
      else
        WriteLn('Not found, as expected.');
    finally
      crit.Free;
    end;
    WriteLn('Done.');

    ReadLn;
  finally
    pers.Free;
    Sess.Free; // frees the OPFs it created; the connection stays open
  end;

  FreeAndNil(_con);

{$IFDEF DEBUG}
  DeleteFile('HEAP.TXT');
  SetHeapTraceOutput('HEAP.TXT');
  Sleep(1000);
{$ENDIF}
end.
