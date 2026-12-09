program demo1;

{$mode objfpc}{$H+}

uses
{$IFDEF DEBUG}
  heaptrc,
{$ENDIF}
  dOpf, dSQLdbBroker, dSqlBuilder, person, sysutils, sqlite3conn;

type
  Topf = specialize TdGSQLdbEntityOpf<TPerson>;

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
    _con.Database := '..\data.sqlite3';
  end;
  Result := _con;
end;

procedure ShowList(opf: Topf; pers: Topf.TEntities);
var
  i: TPerson;
begin
  for i in pers do
    WriteLn('Record: ', i.Id, ', ', i.Name);
  pers.Clear;
end;

procedure ShowEntity(opf: Topf);
begin
  WriteLn('Record: ', opf.Entity.Id, ', ', opf.Entity.Name);
end;

const
  Names: array[0..7] of string = (
    'Silvio', 'Waldir', 'Ana', 'Marina',
    'Waldir Paim', 'Anna', 'Silvana', 'Jonas');

var
  i: Integer;
  pers: Topf.TEntities;
  opf: Topf;
  crit: TdCriteria;
begin
  opf := Topf.Create(con, 'person');
  pers := Topf.TEntities.Create;
  try
    con.StartTransaction;
    try
      WriteLn('Empty table');
      opf.Empty;
      WriteLn('Done.');

      WriteLn('Add persons (the database generates the keys)');
      for i := Low(Names) to High(Names) do
      begin
        opf.Entity.Name := Names[i];
        opf.Add;
        ShowEntity(opf);
      end;
      WriteLn('Done.');

      WriteLn('Names containing "a", ordered by id descending');
      crit := TdCriteria.Create;
      try
        crit.Like('name', '%a%').OrderBy('id', False);
        opf.List(pers, crit);
        ShowList(opf, pers);
      finally
        crit.Free;
      end;
      WriteLn('Done.');

      WriteLn('Page 2 of the id order, 3 rows per page');
      crit := TdCriteria.Create;
      try
        crit.OrderBy('id').Limit(3, 3);
        opf.List(pers, crit);
        ShowList(opf, pers);
      finally
        crit.Free;
      end;
      WriteLn('Done.');

      WriteLn('Persons with id 1, 3 or 5');
      crit := TdCriteria.Create;
      try
        crit.In_('id', [1, 3, 5]);
        opf.List(pers, crit);
        ShowList(opf, pers);
      finally
        crit.Free;
      end;
      WriteLn('Done.');

      WriteLn('Find Waldir by name');
      crit := TdCriteria.Create;
      try
        crit.Eq('name', 'Waldir');
        if opf.Find(crit) then
          ShowEntity(opf)
        else
          WriteLn('Not found.');
      finally
        crit.Free;
      end;
      WriteLn('Done.');

      opf.Apply; // commits the unit of work
    except
      con.Rollback;
      raise;
    end;

    ReadLn;
  finally
    pers.Free;
    opf.Free;
  end;

  FreeAndNil(_con);

{$IFDEF DEBUG}
  DeleteFile('HEAP.TXT');
  SetHeapTraceOutput('HEAP.TXT');
  Sleep(1000);
{$ENDIF}
end.
