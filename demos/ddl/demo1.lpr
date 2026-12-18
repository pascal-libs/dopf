{ The "DDL and migrations" example of the README, kept compiling: a
  clean in-memory database - MigrateUp creates the setting table, the
  builder creates the person table from the entity's metadata, the OPF
  runs the CRUD cycle over it and MigrateDown(0) undoes the migration.
  Restartable: :memory: keeps nothing, demos/data.sqlite3 is never
  touched. Change README.md and this file together. }
program demo1;

{$mode objfpc}{$H+}

uses
  dOpf, dSQLdbBroker, dOpfMigrator, dSqlBuilder, Classes, SysUtils,
  sqlite3conn;

type
  TPerson = class(TObject)
  private
    FId: Int64;
    FName: string;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  TPersonTable = specialize TdGTable<TPerson>;
  TPersonDdl = specialize TdGCreateTableBuilder<TPersonTable>;
  Topf = specialize TdGSQLdbEntityOpf<TPerson>;

var
  con: TdSQLdbConnector;
  mig: TdSQLdbMigrator;
  up1, down1: TStringList;
  tbl: TPersonTable;
  opf: Topf;
  waldirId: Int64;
begin
  con := TdSQLdbConnector.Create(nil);
  mig := nil;
  tbl := nil;
  opf := nil;
  up1 := nil;
  down1 := nil;
  try
    con.Driver := 'sqlite3';
    con.Database := ':memory:';
    con.Connect;

    WriteLn('MigrateUp (migration 1 creates the setting table)');
    mig := TdSQLdbMigrator.Create(con);
    up1 := TStringList.Create;
    up1.Add('create table setting (id integer primary key, ' +
      'code text not null, value text not null)');
    down1 := TStringList.Create;
    down1.Add('drop table setting');
    mig.RegisterMigration(1, 'create setting', up1, down1);
    mig.MigrateUp;
    WriteLn('Done.');

    WriteLn('CreateTable person from the metadata');
    tbl := TPersonTable.Create;
    tbl.Name := 'person';
    mig.ExecuteDdl(TPersonDdl.Sql(tbl));
    WriteLn('Done.');

    WriteLn('CRUD over the created table');
    opf := Topf.Create(con, 'person');
    con.StartTransaction;
    try
      opf.Entity.Name := 'Waldir';
      opf.Add; // the database generates the key, the entity receives it
      waldirId := opf.Entity.Id;
      WriteLn('Done. Id = ', waldirId);

      WriteLn('Get Waldir');
      opf.Entity.Id := waldirId;
      opf.Entity.Name := '';
      if opf.Get then
        WriteLn(opf.Entity.Id, ', ', opf.Entity.Name)
      else
        WriteLn('Not found.');
      WriteLn('Done.');

      WriteLn('Modify name of Waldir to Waldir Paim');
      opf.Entity.Id := waldirId;
      opf.Entity.Name := 'Waldir Paim';
      opf.Modify;
      WriteLn('Done.');

      WriteLn('Remove Waldir');
      opf.Entity.Id := waldirId;
      opf.Remove;
      WriteLn('Done.');

      con.Commit;
    except
      con.Rollback;
      raise;
    end;

    WriteLn('MigrateDown(0)');
    mig.MigrateDown(0);
    WriteLn('Done.');
  finally
    opf.Free;
    tbl.Free;
    up1.Free;
    down1.Free;
    mig.Free;
    con.Free;
  end;

  ReadLn;
end.
