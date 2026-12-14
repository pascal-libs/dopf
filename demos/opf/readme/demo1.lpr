{ The "Simple example" of the README, kept compiling: the code of
  README.md word for word - the database path included, this file sits
  two folders below demos/ as the example assumes. Change both together. }
program demo1;

{$mode objfpc}{$H+}

uses
  dOpf, dSQLdbBroker, sqlite3conn, sysutils;

type
  TPerson = class(TObject)
  private
    FId: Int64;
    FName: string;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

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
    _con.Database := '../../data.sqlite3';
  end;
  Result := _con;
end;

var
  i: TPerson;
  pers: Topf.TEntities;
  opf: Topf;
  waldirId, anonId: Int64;
begin
  opf := Topf.Create(con, 'person');
  pers := Topf.TEntities.Create;
  try
    con.StartTransaction;
    try
      WriteLn('Empty table');
      opf.Empty;
      WriteLn('Done.');

      WriteLn('Add Waldir');
      opf.Entity.Name := 'Waldir';
      opf.Add; // the database generates the key, the entity receives it
      waldirId := opf.Entity.Id;
      WriteLn('Done. Id = ', waldirId);

      WriteLn('Add Anonymous');
      opf.Entity.Name := 'Anonymous';
      opf.Add;
      anonId := opf.Entity.Id;
      WriteLn('Done. Id = ', anonId);

      WriteLn('Modify name of Waldir to Waldir Paim');
      opf.Entity.Id := waldirId;
      opf.Entity.Name := 'Waldir Paim';
      opf.Modify;
      WriteLn('Done.');

      WriteLn('Remove Anonymous');
      opf.Entity.Id := anonId;
      opf.Remove;
      WriteLn('Done.');

      opf.Apply; // commits the transaction
    except
      con.Rollback;
      raise;
    end;

    WriteLn('Get Waldir Paim');
    opf.Entity.Id := waldirId;
    if opf.Get then
      WriteLn(opf.Entity.Id, ', ', opf.Entity.Name)
    else
      WriteLn('Not found.');
    WriteLn('Done.');

    WriteLn('Search for names containing "a" (order by id DESC)');
    opf.Entity.Name := '%a%';
    opf.Search(pers, nil,
      'select * from person where name like (:name) order by id desc');
    for i in pers do
      WriteLn(i.Id, ', ', i.Name);
    pers.Clear;
    WriteLn('Done.');
  finally
    pers.Free;
    opf.Free;
  end;

  ReadLn;

  FreeAndNil(_con);

end.
