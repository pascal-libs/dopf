program console;

{$mode objfpc}{$H+}

uses
  Classes, consoletestrunner,
  test_insertbuilder, test_dclasses, test_dopf, test_dutils,
  test_transactions, test_dOpfRelations, test_dOpfTableRegistry,
  test_dOpfRelations_Extended, test_dOpfRelations_save, test_lastinsertid,
  test_readpath, test_batchload, test_eagerload, test_criteria, test_session,
  test_nullable, test_session_uow, test_readme, test_ddl, test_migrator,
  test_schema_diff, test_lprsync
  ;
type

  { TMyTestRunner }

  TMyTestRunner = class(TTestRunner)
  protected
  // override the protected methods of TTestRunner to customize its behavior
  end;

var
  Application: TMyTestRunner;

begin
  Application := TMyTestRunner.Create(nil);
  Application.Initialize;
  Application.Title:='FPCUnit Console test runner';
  Application.Run;
  Application.Free;
end.

