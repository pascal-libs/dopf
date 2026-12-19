unit test_lprsync;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, Classes, SysUtils;

type

  { TTestLprSync - the two runners must register the same test suites:
    console.lpr is the source of truth every stage's check runs, gui.lpr
    is only built, so a suite missed in one uses clause ships untested or
    unrunnable without any failing build - this test pins the test_* sets
    of both runner projects together }

  TTestLprSync = class(TTestCase)
  published
    procedure TestGuiRunnerRegistersTheSameSuitesAsConsole;
  end;

implementation

const
  // The source path the compiler saw for this unit: lazbuild hands the
  // compiler absolute paths, so the tests directory is located from here
  // and from the executable as a fallback - never from the current
  // directory, the console runner is run from the repository root.
  CompiledInPath = {$I %FILE%};

function IsIdentChar(ACh: char): boolean;
begin
  Result := ACh in ['a'..'z', 'A'..'Z', '0'..'9', '_'];
end;

{ The test_* units of a runner's uses clause as a sorted set. The scan
  is word-based and comment-aware (the mode and resource directives of
  the runner files are skipped as comments) and stops at the semicolon
  that closes the clause. }
function SuitesOf(const ASource: string): TStringList;
var
  I: integer;
  InBraceComment, InLineComment, InUses: boolean;
  Word: string;
begin
  Result := TStringList.Create;
  Result.Sorted := True;
  Result.Duplicates := dupIgnore;
  InBraceComment := False;
  InLineComment := False;
  InUses := False;
  Word := '';
  I := 1;
  while I <= Length(ASource) do
  begin
    if InBraceComment then
    begin
      if ASource[I] = '}' then
        InBraceComment := False;
    end
    else if InLineComment then
    begin
      if ASource[I] in [#10, #13] then
        InLineComment := False;
    end
    else if ASource[I] = '{' then
      InBraceComment := True
    else if (ASource[I] = '/') and (I < Length(ASource)) and
      (ASource[I + 1] = '/') then
      InLineComment := True
    else if IsIdentChar(ASource[I]) then
      Word := Word + ASource[I]
    else
    begin
      if Word <> '' then
      begin
        if InUses and (Pos('test_', LowerCase(Word)) = 1) then
          Result.Add(LowerCase(Word));
        if LowerCase(Word) = 'uses' then
          InUses := True;
        Word := '';
      end;
      if InUses and (ASource[I] = ';') then
        Exit;
    end;
    Inc(I);
  end;
end;

function SuitesOfFile(const APath: string): TStringList;
var
  Source: TStringList;
begin
  Source := TStringList.Create;
  try
    Source.LoadFromFile(APath);
    Result := SuitesOf(Source.Text);
  finally
    Source.Free;
  end;
end;

{ Walks up from a seed directory until one holding both runner projects
  is found; the compiled-in source path seeds the search, the
  executable's directory is the fallback. }
function FindTestsDir: string;

  function WalkUp(const ASeed: string): string;
  var
    Dir: string;
  begin
    Result := '';
    Dir := ExcludeTrailingPathDelimiter(ASeed);
    while Dir <> '' do
    begin
      if FileExists(Dir + DirectorySeparator + 'console.lpr') and
        FileExists(Dir + DirectorySeparator + 'gui.lpr') then
        Exit(Dir);
      Dir := ExtractFileDir(Dir);
    end;
  end;

begin
  Result := WalkUp(ExtractFileDir(CompiledInPath));
  if Result = '' then
    Result := WalkUp(ExtractFileDir(ExpandFileName(ParamStr(0))));
end;

procedure TTestLprSync.TestGuiRunnerRegistersTheSameSuitesAsConsole;
var
  TestsDir, Diff: string;
  ConsoleUnits, GuiUnits: TStringList;
  Each: string;
begin
  TestsDir := FindTestsDir;
  AssertTrue(Format('cannot locate the tests directory from %s or %s - ' +
    'the runners console.lpr and gui.lpr must sit together',
    [ExtractFileDir(CompiledInPath),
    ExtractFileDir(ExpandFileName(ParamStr(0)))]), TestsDir <> '');
  ConsoleUnits := SuitesOfFile(TestsDir + DirectorySeparator + 'console.lpr');
  GuiUnits := SuitesOfFile(TestsDir + DirectorySeparator + 'gui.lpr');
  try
    AssertTrue('the scan of console.lpr yielded no suites',
      ConsoleUnits.Count > 0);
    AssertTrue('the scan of gui.lpr yielded no suites', GuiUnits.Count > 0);
    Diff := '';
    for Each in ConsoleUnits do
      if GuiUnits.IndexOf(Each) < 0 then
        Diff := Diff + LineEnding + '  only in console.lpr: ' + Each;
    for Each in GuiUnits do
      if ConsoleUnits.IndexOf(Each) < 0 then
        Diff := Diff + LineEnding + '  only in gui.lpr: ' + Each;
    AssertTrue('the runners register different suites:' + Diff, Diff = '');
  finally
    ConsoleUnits.Free;
    GuiUnits.Free;
  end;
end;

initialization
  RegisterTest(TTestLprSync);
end.
