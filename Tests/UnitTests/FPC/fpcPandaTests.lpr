program fpcPandaTests;

{$mode delphiunicode}{$H+}

uses
    Interfaces
  , Forms
  , GuiTestRunner
{$I panda.Tests.FPC.Suites.inc}
  ;

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TGuiTestRunner, TestRunner);
  Application.Run;
end.

