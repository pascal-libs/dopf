program demo1;

{$mode objfpc}{$H+}

uses
  dOpf, dSQLdbBroker, dSqlBuilder, dbutils, person, sysutils;

type
  Topf = specialize TdGSQLdbOpf<TPerson>;

var
  i, per: TPerson;
  pers: Topf.TEntities;
  opf: Topf;
  crit: TdCriteria;
begin
  opf := Topf.Create(dbutils.con, 'person');
  pers := Topf.TEntities.Create;
  per := TPerson.Create;
  try
    dbutils.con.StartTransaction; // strict default: the writes need one
    try
      WriteLn('Empty table');
      opf.Empty;
      WriteLn('Done.');

      WriteLn('Add Silvio Clécio');
      per.Name := 'Silvio Clécio';
      opf.Add(per);
      WriteLn('Done.');

      WriteLn('Add Anonymous');
      per.Id := 1000;
      per.Name := 'Anonymous';
      opf.Add(per, False);
      WriteLn('Done.');

      WriteLn('Add Waldir');
      per.Id := 1001;
      per.Name := 'Waldir';
      opf.Add(per, False);
      WriteLn('Done.');

      WriteLn('Add João Morais');
      per.Name := 'João Morais';
      opf.Add(per);
      WriteLn('Done.');

      WriteLn('Add Sven Barth');
      per.Name := 'Sven Barth';
      opf.Add(per);
      WriteLn('Done.');

      WriteLn('Modify name of Waldir to Waldir Paim');
      per.Id := 1001;
      per.Name := 'Waldir Paim';
      opf.Modify(per);
      WriteLn('Done.');

      WriteLn('Remove Anonymous');
      per.Id := 1000;
      opf.Remove(per);
      WriteLn('Done.');

      WriteLn('Get Waldir Paim');
      per.Id := 1001;
      opf.Get(per);
      WriteLn(per.Id, ', ', per.Name);
      WriteLn('Done.');

      WriteLn('Find Silvio Clécio by name');
      crit := TdCriteria.Create;
      try
        crit.Eq('name', 'Silvio Clécio');
        opf.Find(per, crit);
      finally
        crit.Free;
      end;
      WriteLn(per.Id, ', ', per.Name);
      WriteLn('Done.');

      WriteLn('Search for names containing "a"');
      crit := TdCriteria.Create;
      try
        crit.Like('name', '%a%');
        opf.Find(per, pers, crit);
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
        opf.Find(per, pers, crit);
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
    per.Free;
    pers.Free;
    opf.Free;
  end;

  ReadLn;
end.

