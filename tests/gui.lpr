program gui;

{$mode objfpc}{$H+}

uses
  Interfaces, Forms, GuiTestRunner,
  test_insertbuilder, test_dclasses, test_dopf, test_dutils,
  test_transactions, test_dOpfRelations, test_dOpfTableRegistry,
  test_dOpfRelations_Extended, test_dOpfRelations_save, test_lastinsertid,
  test_readpath, test_batchload, test_eagerload, test_criteria, test_session,
  test_nullable, test_session_uow, test_readme, test_ddl, test_migrator,
  test_schema_diff, test_lprsync;

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TGuiTestRunner, TestRunner);
  Application.Run;
end.

