program demo1;

{$mode objfpc}{$H+}

uses
  dOpf, dSQLdbBroker, dSqlBuilder, dbutils, person, sysutils;

type
  Topf = specialize TdGSQLdbEntityOpf<TPerson>;

var
  i: TPerson;
  pers: Topf.TEntities;
  opf: Topf;
  crit: TdCriteria;
begin
  opf := Topf.Create(dbutils.con, 'person');
  pers := Topf.TEntities.Create;
  try
    dbutils.con.StartTransaction; // strict default: the writes need one
    try
      WriteLn('Empty table');
      opf.Empty;
      WriteLn('Done.');

      WriteLn('Add Silvio Clécio');
      opf.Entity.Name := 'Silvio Clécio';
      opf.Add;
      WriteLn('Done.');

      WriteLn('Add Anonymous');
      opf.Entity.Id := 1000;
      opf.Entity.Name := 'Anonymous';
      opf.Add(False);
      WriteLn('Done.');

      WriteLn('Add Waldir');
      opf.Entity.Id := 1001;
      opf.Entity.Name := 'Waldir';
      opf.Add(False);
      WriteLn('Done.');

      WriteLn('Add João Morais');
      opf.Entity.Name := 'João Morais';
      opf.Add;
      WriteLn('Done.');

      WriteLn('Add Sven Barth');
      opf.Entity.Name := 'Sven Barth';
      opf.Add;
      WriteLn('Done.');

      WriteLn('Modify name of Waldir to Waldir Paim');
      opf.Entity.Id := 1001;
      opf.Entity.Name := 'Waldir Paim';
      opf.Modify;
      WriteLn('Done.');

      WriteLn('Remove Anonymous');
      opf.Entity.Id := 1000;
      opf.Remove;
      WriteLn('Done.');

      WriteLn('Get Waldir Paim');
      opf.Entity.Id := 1001;
      opf.Get;
      WriteLn(opf.Entity.Id, ', ', opf.Entity.Name);
      WriteLn('Done.');

      WriteLn('Find Silvio Clécio by name');
      crit := TdCriteria.Create;
      try
        crit.Eq('name', 'Silvio Clécio');
        opf.Find(crit);
      finally
        crit.Free;
      end;
      WriteLn(opf.Entity.Id, ', ', opf.Entity.Name);
      WriteLn('Done.');

      WriteLn('Search for names containing "a"');
      crit := TdCriteria.Create;
      try
        crit.Like('name', '%a%');
        opf.Find(pers, crit);
      finally
        crit.Free;
      end;
      for i in pers do
        WriteLn(i.Id, ', ', i.Name);
      pers.Clear;
      WriteLn('Done.');

      WriteLn('List all');
      opf.List(pers);
      for i in pers do
        WriteLn(i.Id, ', ', i.Name);
      pers.Clear;
      WriteLn('Done.');

      WriteLn('Search for names containing "a" (order by id DESC)');
      crit := TdCriteria.Create;
      try
        crit.Like('name', '%a%').OrderBy('id', False);
        opf.Find(pers, crit);
      finally
        crit.Free;
      end;
      for i in pers do
        WriteLn(i.Id, ', ', i.Name);
      pers.Clear;
      WriteLn('Done.');

      opf.Apply; // commits the transaction
    except
      dbutils.con.Rollback;
      raise;
    end;
  finally
    pers.Free;
    opf.Free;
  end;

  ReadLn;
end.

