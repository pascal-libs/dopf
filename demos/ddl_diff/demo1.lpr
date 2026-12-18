{ The "Schema diff" example of the README, kept compiling: a clean
  in-memory database - EnsureSchema creates the person, tag and mapping
  tables from the entity and relation metadata (the plan is printed
  first), the OPF runs the CRUD cycle with the foreign keys and the
  link table, the enforced foreign key refuses a link row without its
  person, the cascade removes the link rows with their tag, and
  MigrateDown(0) undoes the one migration. Restartable: :memory: keeps
  nothing, demos/data.sqlite3 is never touched. Change README.md and
  this file together. }
program demo1;

{$mode objfpc}{$H+}

uses
  dOpf, dOpfRelations, dOpfTableRegistry, dSQLdbBroker, dOpfMigrator,
  dSqlBuilder, Classes, SysUtils, SQLdb, sqlite3conn;

type
  { The table names are registered, so the resolvers name the same
    tables the OPFs open: GetTableNameForClass answers the registration,
    not the class-name fallback }

  TTag = class(TdRelationalEntity)
  private
    FId: Int64;
    FWord: string;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Word: string read FWord write FWord;
  end;

  TPerson = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
    FTagId: Int64;
  public
    procedure ConfigureRelations(ARelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property TagId: Int64 read FTagId write FTagId;
  end;

  TPersonTable = specialize TdGTable<TPerson>;
  TPersonDdl = specialize TdGCreateTableBuilder<TPersonTable>;
  TTagTable = specialize TdGTable<TTag>;
  TTagDdl = specialize TdGCreateTableBuilder<TTagTable>;
  Topf = specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TPerson>;

procedure TTag.ConfigureRelations(ARelations: TdRelationList);
begin
  // nothing to declare: the person names these relations from its side
end;

procedure TPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  BelongsTo('Tag', TTag, 'tags', 'id', 'TagId');
  BelongsToMany('Tags', TTag, 'tags', 'person_tags', 'tag_id', 'person_id', 'id');
end;

var
  con: TdSQLdbConnector;
  mig: TdSQLdbMigrator;
  opf: Topf;
  ptbl: TPersonTable;
  ttbl: TTagTable;
  Defs: array of TdTableDef;
  Plan: TStringList;
  Q: TdSQLdbQuery;
  up1, down1: TStringList;
  waldirId: Int64;
  I: Integer;
begin
  con := TdSQLdbConnector.Create(nil);
  mig := nil;
  opf := nil;
  ptbl := nil;
  ttbl := nil;
  up1 := nil;
  down1 := nil;
  Q := nil;
  try
    con.Driver := 'sqlite3';
    con.Database := ':memory:';
    // SQLite enforces foreign keys only when the connection asks for
    // it: the caller's explicit decision, the library never changes the
    // connection state silently. The SQLite3Connection way is a
    // connect-time param - applied outside every transaction, where a
    // foreign_keys pragma would be a no-op
    (con.Broker.Connection as TSQLConnection).Params.Text := 'foreign_keys=ON';
    con.Connect;

    RegisterEntityTable(TPerson, 'persons');
    RegisterEntityTable(TTag, 'tags');

    WriteLn('The diff plan of a clean database');
    mig := TdSQLdbMigrator.Create(con);
    ptbl := TPersonTable.Create;
    ptbl.Name := 'persons';
    ttbl := TTagTable.Create;
    ttbl.Name := 'tags';
    SetLength(Defs, 3);
    // the person table with its own foreign keys merged in
    TPersonDdl.MakeTableDef(ptbl, Defs[0]);
    Defs[0].ForeignKeys := TdMetadataRegistry.EntityForeignKeys(TPerson);
    TTagDdl.MakeTableDef(ttbl, Defs[1]);
    // the mapping table of the BelongsToMany relation - the owner table
    // named explicitly, the same name the def above carries, so the
    // link's foreign key points where the schema really has the person
    Defs[2] := TdMetadataRegistry.LinkTableDef(TPerson, 'Tags', ptbl.Name);
    Plan := mig.PlanSchema(Defs);
    for I := 0 to Pred(Plan.Count) do
      WriteLn('  ', Plan[I]);
    Plan.Free;
    mig.EnsureSchema(Defs);
    WriteLn('Done.');

    WriteLn('CRUD with the foreign keys');
    opf := Topf.Create(con, 'persons');
    Q := TdSQLdbQuery.Create(con);
    con.StartTransaction;
    try
      Q.SQL.Text := 'insert into tags (id, word) values (1, ''pascal'')';
      Q.Execute;
      // the person's BelongsTo key references the existing tag: the
      // foreign key of the persons table insists on it
      opf.Entity.Name := 'Waldir';
      opf.Entity.TagId := 1;
      opf.Add; // the database generates the key, the entity receives it
      waldirId := opf.Entity.Id;
      Q.SQL.Text := 'insert into person_tags (person_id, tag_id) values ' +
        '(' + IntToStr(waldirId) + ', 1)';
      Q.Execute;
      con.Commit;
    except
      con.Rollback;
      raise;
    end;
    // the link table loads through the declaration: the person's tags
    opf.LoadRelation('Tags');
    for I := 0 to Pred(opf.GetRelatedObjectList('Tags').Count) do
      WriteLn('  tag: ', TTag(opf.GetRelatedObjectList('Tags')[I]).Word);
    WriteLn('Done.');

    WriteLn('A link row without its person is refused');
    con.StartTransaction;
    try
      Q.SQL.Text := 'insert into person_tags (person_id, tag_id) values (999, 1)';
      Q.Execute;
      con.Commit;
      WriteLn('  NOT refused - foreign key enforcement is off?');
    except
      on E: Exception do
      begin
        con.Rollback;
        WriteLn('  refused: ', E.Message);
      end;
    end;

    WriteLn('A referenced tag is not deletable (the foreign key of the ' +
      'persons table carries no action clause)');
    con.StartTransaction;
    try
      Q.SQL.Text := 'delete from tags where id = 1';
      Q.Execute;
      con.Commit;
      WriteLn('  NOT refused - foreign key enforcement is off?');
    except
      on E: Exception do
      begin
        con.Rollback;
        WriteLn('  refused: ', E.Message);
      end;
    end;

    WriteLn('After the person is gone, deleting the tag cascades the ' +
      'link rows');
    opf.Entity.Id := waldirId;
    con.StartTransaction;
    try
      opf.Remove;
      Q.SQL.Text := 'delete from tags where id = 1';
      Q.Execute;
      con.Commit;
    except
      con.Rollback;
      raise;
    end;
    Q.SQL.Text := 'select count(*) as n from person_tags';
    Q.Open;
    WriteLn('  link rows left: ', Q.Field('n').AsInteger);
    Q.Close;
    WriteLn('Done.');

    WriteLn('MigrateUp and MigrateDown(0) of the one migration');
    up1 := TStringList.Create;
    up1.Add('create table setting (id integer primary key, ' +
      'code text not null, value text not null)');
    down1 := TStringList.Create;
    down1.Add('drop table setting');
    mig.RegisterMigration(1, 'create setting', up1, down1);
    mig.MigrateUp;
    mig.MigrateDown(0);
    WriteLn('Done.');
  finally
    Q.Free;
    down1.Free;
    up1.Free;
    ttbl.Free;
    ptbl.Free;
    opf.Free;
    mig.Free;
    con.Free;
  end;

  ReadLn;
end.
