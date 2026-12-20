unit TestPluralMerge;

{ Unit tests for msgids that are used both without and with a plural form.

  _('%d file') and ngettext('%d file', '%d files', n) in the same source gave two entries with the
  msgid "%d file", one of them with a msgid_plural, which GNU msgfmt refuses as a "duplicate
  message definition". Now they are one entry, with the plural form. Two different plural forms
  for the same msgid give a warning, and the first one is kept. A msgid with a context is a
  different msgid.

  Each test writes a unit with the given statements to a temporary directory, extracts it with
  TXGetText and reads the resulting default.po. }

interface

uses
  SysUtils,
  Classes,
  TestFramework,
  poparser,
  xgettext,
  gnugettext;

type
  TTestPluralMerge = class(TTestCase)
  private
    FDir: string;
    FPo: TPoEntryList;
    // the warnings of the last extraction
    FWarnings: TStringList;
    procedure HandleWarning(WarningType: TWarningType; const Msg, Line: string;
      const Filename: string; LineNumber: Integer);
    procedure Extract(const _Statements: array of string);
    // the number of entries in default.po, without the header
    function EntryCount: Integer;
    // checks that there is an entry for _MsgId with _Locations source locations
    procedure CheckEntry(const _MsgId: string; _Locations: Integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestSingularThenPlural;
    procedure TestPluralThenSingular;
    procedure TestSamePluralTwice;
    procedure TestDifferentPlurals;
    procedure TestContextKeptApart;
  end;

implementation

const
  PluralFile = '%d file'#12'%d files';

{ TTestPluralMerge }

procedure TTestPluralMerge.SetUp;
begin
  inherited;
  FDir := IncludeTrailingPathDelimiter(GetEnvironmentVariable('TEMP')) + 'PluralMergeTest\';
  ForceDirectories(FDir);
  FPo := nil;
  FWarnings := TStringList.Create;
  // the warnings are compared with their English texts
  UseLanguage('en');
end;

procedure TTestPluralMerge.TearDown;
begin
  FreeAndNil(FPo);
  FreeAndNil(FWarnings);
  DeleteFile(FDir + 'Plurals.pas');
  DeleteFile(FDir + 'default.po');
  RemoveDir(FDir);
  inherited;
end;

procedure TTestPluralMerge.Extract(const _Statements: array of string);
var
  Source: TStringList;
  i: Integer;
  xg: TXGetText;
begin
  Source := TStringList.Create;
  try
    Source.Add('unit Plurals;');
    Source.Add('');
    Source.Add('interface');
    Source.Add('');
    Source.Add('implementation');
    Source.Add('');
    Source.Add('uses');
    Source.Add('  gnugettext;');
    Source.Add('');
    Source.Add('procedure Test(N: Integer);');
    Source.Add('var');
    Source.Add('  S: string;');
    Source.Add('begin');
    for i := 0 to High(_Statements) do
      Source.Add('  ' + _Statements[i]);
    Source.Add('end;');
    Source.Add('');
    Source.Add('end.');
    Source.SaveToFile(FDir + 'Plurals.pas');
  finally
    Source.Free;
  end;
  DeleteFile(FDir + 'default.po');

  xg := TXGetText.Create;
  try
    xg.AddBaseDirectory(FDir);
    xg.filemasks.Add('Plurals.pas');
    xg.NoWildcards := True;
    xg.DestinationPath := FDir;
    xg.OnWarning := HandleWarning;
    FWarnings.Clear;
    xg.Execute;
  finally
    xg.Free;
  end;

  FreeAndNil(FPo);
  FPo := TPoEntryList.Create;
  FPo.LoadFromFile(FDir + 'default.po');
end;

procedure TTestPluralMerge.HandleWarning(WarningType: TWarningType;
  const Msg, Line: string; const Filename: string; LineNumber: Integer);
begin
  FWarnings.Add(IntToStr(LineNumber) + ': ' + Msg);
end;

function TTestPluralMerge.EntryCount: Integer;
var
  Entry: TPoEntry;
begin
  Result := 0;
  Entry := FPo.FindFirst;
  while Entry <> nil do begin
    if Entry.MsgId <> '' then
      Inc(Result);
    Entry := FPo.FindNext(Entry);
  end;
end;

procedure TTestPluralMerge.CheckEntry(const _MsgId: string; _Locations: Integer);
var
  Entry: TPoEntry;
  i, Locations: Integer;
begin
  Entry := FPo.Find(_MsgId);
  CheckNotNull(Entry, 'no entry for msgid ' + StringReplace(_MsgId, #12, '|', []));
  Locations := 0;
  for i := 0 to Entry.AutoCommentList.Count - 1 do
    if Copy(Entry.AutoCommentList[i], 1, 3) = '#: ' then
      Inc(Locations);
  CheckEquals(_Locations, Locations, Entry.AutoCommentList.Text);
end;

procedure TTestPluralMerge.TestSingularThenPlural;
begin
  Extract(['S := _(''%d file'');', 'S := ngettext(''%d file'', ''%d files'', N);']);
  CheckEquals(1, EntryCount);
  CheckEntry(PluralFile, 2);
  CheckEquals(0, FWarnings.Count, FWarnings.Text);
end;

procedure TTestPluralMerge.TestPluralThenSingular;
begin
  Extract(['S := ngettext(''%d file'', ''%d files'', N);', 'S := _(''%d file'');']);
  CheckEquals(1, EntryCount);
  CheckEntry(PluralFile, 2);
  CheckEquals(0, FWarnings.Count, FWarnings.Text);
end;

procedure TTestPluralMerge.TestSamePluralTwice;
begin
  Extract(['S := ngettext(''%d file'', ''%d files'', N);',
    'S := ngettext(''%d file'', ''%d files'', N + 1);', 'S := _(''%d file'');']);
  CheckEquals(1, EntryCount);
  CheckEntry(PluralFile, 3);
  CheckEquals(0, FWarnings.Count, FWarnings.Text);
end;

procedure TTestPluralMerge.TestDifferentPlurals;
begin
  Extract(['S := ngettext(''%d file'', ''%d files'', N);',
    'S := ngettext(''%d file'', ''%d filez'', N);']);
  CheckEquals(1, EntryCount);
  CheckEntry(PluralFile, 2);
  CheckEquals(1, FWarnings.Count, FWarnings.Text);
  CheckTrue(Pos('different plural forms, "%d files" and "%d filez"', FWarnings[0]) > 0,
    FWarnings.Text);
  // the warning names the line of the second use (line 15 of the unit)
  CheckTrue(Copy(FWarnings[0], 1, 4) = '15: ', FWarnings.Text);
end;

procedure TTestPluralMerge.TestContextKeptApart;
begin
  Extract(['S := pgettext(''menu'', ''%d file'');', 'S := ngettext(''%d file'', ''%d files'', N);']);
  CheckEquals(2, EntryCount);
  CheckEntry('menu'#4'%d file', 1);
  CheckEntry(PluralFile, 1);
  CheckEquals(0, FWarnings.Count, FWarnings.Text);
end;

initialization
  RegisterTest(TTestPluralMerge.Suite);
end.
