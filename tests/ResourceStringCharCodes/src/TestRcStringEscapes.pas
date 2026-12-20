unit TestRcStringEscapes;

{ Unit tests for the extraction of RC files: the decoding of their strings (TTestRcStringEscapes)
  and the scanner that finds them (TTestRcFiles).

  The msgid must be the string that the resource compiler puts into the string table, or the
  translation is not found at runtime. The extractor decoded only \n, \r, \t and \f (as #26) and
  dropped the backslash of every other escape, and it ended a string at a doubled quote.

  It now decodes as brcc32 and Microsoft's rc.exe do where they agree (\\, "", \n, \r, \t, \T,
  octal and hex escapes), like brcc32 where only brcc32 knows an escape (\", \a, \b, \v, \N, \R)
  and keeps the backslash of an unknown escape, as rc.exe does (brcc32 refuses one). Every escape
  of #12 (\f, \014, \x0C) stays as written, since #12 is the PluralSplitter. A string with #0 is
  not extracted, since GNU msgfmt cuts a msgid there. Octal and hex escapes are bytes, converted
  together with the ANSI code page. \r and \R are not tested here, since #13 is dropped when the
  .po file is written, by design.

  The scanner took the first quoted string of every line that did not start with #, also in
  comments, commented-out entries and resources other than string tables, and the text before it
  as the name. It now extracts only the entries of STRINGTABLE blocks, skips comments and
  preprocessor lines, joins adjacent string literals, takes the name from the text before the
  string (also on a line before it, without the L of a wide string) and a // comment on the line
  where the string ends as a comment for the translator, as for resource strings.

  Each test writes an RC file to a temporary directory, extracts it with TXGetText and reads the
  resulting default.po. }

interface

uses
  SysUtils,
  Classes,
  TestFramework,
  poparser,
  xgettext;

type
  TRcTestCase = class(TTestCase)
  protected
    FDir: string;
    FPo: TPoEntryList;
    // the warnings of the last extraction, as '<line number>: <message> [<line>]'
    FWarnings: TStringList;
    procedure HandleWarning(WarningType: TWarningType; const Msg, Line: string;
      const Filename: string; LineNumber: Integer);
    procedure SetUp; override;
    procedure TearDown; override;
    procedure ExtractLines(const _Lines: array of string; _CodePage: Integer = 0);
    procedure CheckMsgId(const _MsgId: string);
    function MsgIds: string;
    procedure CheckAutoComment(const _MsgId, _Comment: string);
    procedure CheckNoAutoComment(const _MsgId, _Comment: string);
  end;

  TTestRcStringEscapes = class(TRcTestCase)
  private
    procedure Extract(const _Strings: array of string; _CodePage: Integer = 0);
    procedure CheckDecoded(const _RcString, _MsgId: string);
  published
    procedure TestPlainString;
    procedure TestProgrammersName;
    procedure TestBackslash;
    procedure TestDoubledQuote;
    procedure TestEscapedQuote;
    procedure TestNamedEscapes;
    procedure TestUpperCaseNamedEscapes;
    procedure TestBrcc32Escapes;
    procedure TestOctal;
    procedure TestOctalAnsiCodePage;
    procedure TestEscapesOfMultiByteCharacter;
    procedure TestHex;
    procedure TestUnknownEscapeKeepsBackslash;
    procedure TestFormFeedKeepsBackslash;
    procedure TestNulNotExtracted;
    procedure TestEscapedBackslashAtEnd;
    procedure TestSeveralStrings;
  end;

  TTestRcFiles = class(TRcTestCase)
  published
    procedure TestBugReportFile;
    procedure TestOnlyStringTables;
    procedure TestBlockCommentInStringTable;
    procedure TestCommentMarkersInString;
    procedure TestCommentOnSameLineOnly;
    procedure TestBraces;
    procedure TestPreprocessorLinesInStringTable;
    procedure TestWideString;
    procedure TestIdOnPreviousLine;
    procedure TestIdExpression;
    procedure TestAdjacentLiterals;
    procedure TestWarningNamesEntryLine;
    procedure TestBlockCommentOnPreprocessorLine;
    procedure TestContinuedPreprocessorLine;
    procedure TestIdWithoutStringBeforeEnd;
    procedure TestCommaAfterString;
  end;

implementation

function Visible(const _s: string): string;
var
  i: Integer;
begin
  Result := '';
  for i := 1 to Length(_s) do
    if (_s[i] < ' ') or (_s[i] = #127) then
      Result := Result + '#' + IntToStr(Ord(_s[i]))
    else
      Result := Result + _s[i];
end;

{ TRcTestCase }

procedure TRcTestCase.SetUp;
begin
  inherited;
  FDir := IncludeTrailingPathDelimiter(GetEnvironmentVariable('TEMP')) + 'RcStringEscapesTest\';
  ForceDirectories(FDir);
  FPo := nil;
  FWarnings := TStringList.Create;
end;

procedure TRcTestCase.TearDown;
begin
  FreeAndNil(FPo);
  FreeAndNil(FWarnings);
  DeleteFile(FDir + 'Strings.rc');
  DeleteFile(FDir + 'default.po');
  RemoveDir(FDir);
  inherited;
end;

procedure TRcTestCase.HandleWarning(WarningType: TWarningType; const Msg, Line: string;
  const Filename: string; LineNumber: Integer);
begin
  FWarnings.Add(IntToStr(LineNumber) + ': ' + Msg + ' [' + Line + ']');
end;

procedure TRcTestCase.ExtractLines(const _Lines: array of string; _CodePage: Integer = 0);
// _CodePage is the ANSI code page during the extraction, 0 for the system's
var
  Source: TStringList;
  i: Integer;
  xg: TXGetText;
  OldCodePage: Integer;
begin
  Source := TStringList.Create;
  try
    for i := 0 to High(_Lines) do
      Source.Add(_Lines[i]);
    Source.SaveToFile(FDir + 'Strings.rc');
  finally
    Source.Free;
  end;
  DeleteFile(FDir + 'default.po');

  OldCodePage := DefaultSystemCodePage;
  xg := TXGetText.Create;
  try
    xg.AddBaseDirectory(FDir);
    xg.filemasks.Add('Strings.rc');
    xg.NoWildcards := True;
    xg.AllowNonAscii := True;
    xg.DestinationPath := FDir;
    xg.OnWarning := HandleWarning;
    FWarnings.Clear;
    if _CodePage <> 0 then
      DefaultSystemCodePage := _CodePage;
    xg.Execute;
  finally
    DefaultSystemCodePage := OldCodePage;
    xg.Free;
  end;

  FreeAndNil(FPo);
  FPo := TPoEntryList.Create;
  FPo.LoadFromFile(FDir + 'default.po');
end;

procedure TRcTestCase.CheckMsgId(const _MsgId: string);
var
  Entry: TPoEntry;
  s: string;
begin
  Entry := FPo.Find(_MsgId);
  if Entry = nil then begin
    // list what was extracted
    s := '';
    Entry := FPo.FindFirst;
    while Entry <> nil do begin
      if Entry.MsgId <> '' then
        s := s + ' [' + Visible(Entry.MsgId) + ']';
      Entry := FPo.FindNext(Entry);
    end;
    Fail('no entry for msgid [' + Visible(_MsgId) + '], found:' + s);
  end;
end;

function TRcTestCase.MsgIds: string;
// all msgids but the header's, sorted, separated by |
var
  Entry: TPoEntry;
  sl: TStringList;
begin
  sl := TStringList.Create;
  try
    sl.CaseSensitive := True;
    sl.Duplicates := dupAccept;
    sl.Sorted := True;
    Entry := FPo.FindFirst;
    while Entry <> nil do begin
      if Entry.MsgId <> '' then
        sl.Add(Visible(Entry.MsgId));
      Entry := FPo.FindNext(Entry);
    end;
    sl.Delimiter := '|';
    sl.StrictDelimiter := True;
    Result := sl.DelimitedText;
  finally
    sl.Free;
  end;
end;

procedure TRcTestCase.CheckAutoComment(const _MsgId, _Comment: string);
var
  Entry: TPoEntry;
begin
  CheckMsgId(_MsgId);
  Entry := FPo.Find(_MsgId);
  CheckTrue(Entry.AutoCommentList.IndexOf('#. ' + _Comment) >= 0,
    'comments of [' + Visible(_MsgId) + ']: ' + Entry.AutoCommentList.Text);
end;

procedure TRcTestCase.CheckNoAutoComment(const _MsgId, _Comment: string);
var
  Entry: TPoEntry;
begin
  CheckMsgId(_MsgId);
  Entry := FPo.Find(_MsgId);
  CheckTrue(Entry.AutoCommentList.IndexOf('#. ' + _Comment) < 0,
    'comments of [' + Visible(_MsgId) + ']: ' + Entry.AutoCommentList.Text);
end;

{ TTestRcStringEscapes }

procedure TTestRcStringEscapes.Extract(const _Strings: array of string; _CodePage: Integer = 0);
var
  Lines: array of string;
  i: Integer;
begin
  SetLength(Lines, Length(_Strings) + 3);
  Lines[0] := 'STRINGTABLE';
  Lines[1] := 'BEGIN';
  for i := 0 to High(_Strings) do
    Lines[i + 2] := '  ' + IntToStr(i + 1) + ', ' + _Strings[i];
  Lines[High(Lines)] := 'END';
  ExtractLines(Lines, _CodePage);
end;

procedure TTestRcStringEscapes.CheckDecoded(const _RcString, _MsgId: string);
begin
  Extract([_RcString]);
  CheckMsgId(_MsgId);
end;

procedure TTestRcStringEscapes.TestPlainString;
begin
  CheckDecoded('"plain"', 'plain');
end;

procedure TTestRcStringEscapes.TestProgrammersName;
var
  Entry: TPoEntry;
begin
  Extract(['"hello"']);
  Entry := FPo.Find('hello');
  CheckNotNull(Entry, 'no entry for hello');
  CheckTrue(Pos('Programmer''s name: 1', Entry.AutoCommentList.Text) > 0,
    'comment: ' + Entry.AutoCommentList.Text);
end;

procedure TTestRcStringEscapes.TestBackslash;
begin
  CheckDecoded('"back\\slash"', 'back\slash');
end;

procedure TTestRcStringEscapes.TestDoubledQuote;
begin
  CheckDecoded('"doubled""quote"', 'doubled"quote');
  CheckDecoded('"""quoted"""', '"quoted"');
end;

procedure TTestRcStringEscapes.TestEscapedQuote;
begin
  CheckDecoded('"quote\"inside"', 'quote"inside');
end;

procedure TTestRcStringEscapes.TestNamedEscapes;
begin
  CheckDecoded('"a\nb\tc"', 'a'#10'b'#9'c');
end;

procedure TTestRcStringEscapes.TestUpperCaseNamedEscapes;
begin
  CheckDecoded('"a\Nb\Tc"', 'a'#10'b'#9'c');
  // a path that is not written with \\
  CheckDecoded('"C:\Temp\new"', 'C:'#9'emp'#10'ew');
end;

procedure TTestRcStringEscapes.TestBrcc32Escapes;
begin
  // \b is #10 with brcc32, not #8
  CheckDecoded('"1\a2\A3\b4\B5\v6\V7"', '1'#7'2'#7'3'#10'4'#10'5'#11'6'#11'7');
end;

procedure TTestRcStringEscapes.TestOctal;
begin
  CheckDecoded('"oct\101x"', 'octAx');
  // at most three digits
  CheckDecoded('"\0101"', #8'1');
  // fewer than three digits
  CheckDecoded('"\7x"', #7'x');
  CheckDecoded('"\18"', #1'8');
end;

procedure TTestRcStringEscapes.TestOctalAnsiCodePage;
begin
  // a byte above 127 is a character of the ANSI code page, as with the resource compilers
  CheckDecoded('"\344\xE4"', string(AnsiString(AnsiChar($E4))) + string(AnsiString(AnsiChar($E4))));
end;

procedure TTestRcStringEscapes.TestEscapesOfMultiByteCharacter;
begin
  // the bytes are converted together, as by the resource compiler: in code page 932 (Shift-JIS),
  // $82 $A0 is U+3042
  Extract(['"\x82\xA0"'], 932);
  CheckMsgId(Char($3042));
end;

procedure TTestRcStringEscapes.TestHex;
begin
  CheckDecoded('"hex\x41x"', 'hexAx');
  CheckDecoded('"\X41"', 'A');
  // at most two digits
  CheckDecoded('"\x414"', 'A4');
end;

procedure TTestRcStringEscapes.TestUnknownEscapeKeepsBackslash;
begin
  CheckDecoded('"unknown\qx"', 'unknown\qx');
  CheckDecoded('"C:\Data\Q"', 'C:\Data\Q');
end;

procedure TTestRcStringEscapes.TestFormFeedKeepsBackslash;
begin
  // #12 is the PluralSplitter, so all spellings of it stay as written
  CheckDecoded('"ff\fx\Fy"', 'ff\fx\Fy');
  CheckDecoded('"a\014b\14c\x0Cd\xc"', 'a\014b\14c\x0Cd\xc');
end;

procedure TTestRcStringEscapes.TestNulNotExtracted;
var
  Entry: TPoEntry;
  s: string;
begin
  // GNU msgfmt would cut the msgid at the #0
  Extract(['"a\0b"', '"c\x00d"', '"e\xg"', '"ok"']);
  CheckMsgId('ok');
  s := '';
  Entry := FPo.FindFirst;
  while Entry <> nil do begin
    if (Entry.MsgId <> '') and (Entry.MsgId <> 'ok') then
      s := s + ' [' + Visible(Entry.MsgId) + ']';
    Entry := FPo.FindNext(Entry);
  end;
  CheckEquals('', s, 'extracted');
end;

procedure TTestRcStringEscapes.TestEscapedBackslashAtEnd;
begin
  CheckDecoded('"trail\\"', 'trail\');
end;

procedure TTestRcStringEscapes.TestSeveralStrings;
begin
  Extract(['"first\\"', '"second""s"', '"third\q"']);
  CheckMsgId('first\');
  CheckMsgId('second"s');
  CheckMsgId('third\q');
end;

{ TTestRcFiles }

procedure TTestRcFiles.TestBugReportFile;
begin
  // the RC file of the bug report, with the names of the constants that test.pas declares
  ExtractLines([
    '#include "test.pas";',
    '',
    '/*'#9,
    #9,
    #9'NOTES:',
    #9'    -You have to use a "\n" for a newline',
    #9'    -To use a literal "&" symbol you have to write "&&"',
    #9'    -The buttons MUST have an "&" symbol indicating the shortcut to use (with the ALT key).',
    #9'         If possible these letters should be different for each button.',
    #9'    -Comments begin with "//"',
    #9'    -To leave one string empty it''s necesary to put exactly "LeaveStrEmpty" as'
      + ' it''s value.',
    #9,
    '*/'#9,
    '',
    'STRINGTABLE LANGUAGE LANG_ENGLISH , SUBLANG_ENGLISH_US',
    '{',
    '//    LIntEmptyString , "''11#!#!!#$ EmPtY STriNG!!##||@@@''"; // DO NOT TRANSLATE',
    '//    LIntEmptyString , ""; // DO NOT TRANSLATE',
    '    LIntEmptyString , "LeaveStrEmpty"; //DO NOT TRANSLATE',
    '',
    '    LRRowSec       , "Row"; //DO NOT TRANSLATE',
    '',
    '//{WINDOW TITLES}',
    '//    LWindowTitleProcess         , "Install / Uninstall"; //',
    '    LWindowTitleBase            , "Installation"; // This is the background window title',
    '    LWindowTitleBrwsrRegister   , "Install"; // This is the Browser window title'
      + ' when registering the product',
    '    LWindowTitleBrwsrUnRegister , "Uninstall"; // This is the Browser window title'
      + ' when un-registering the product',
    '    LWindowTitleErrorConn       , "Internet Connection"; // This is the'
      + ' "connection warning" window title',
    '',
    '}']);
  // the strings that brcc32 compiles
  CheckEquals('Install|Installation|Internet Connection|LeaveStrEmpty|Row|Uninstall', MsgIds);
  CheckAutoComment('LeaveStrEmpty', 'Programmer''s name: LIntEmptyString');
  CheckAutoComment('LeaveStrEmpty', 'DO NOT TRANSLATE');
  CheckAutoComment('Row', 'Programmer''s name: LRRowSec');
  CheckAutoComment('Installation', 'Programmer''s name: LWindowTitleBase');
  CheckAutoComment('Installation', 'This is the background window title');
  CheckAutoComment('Internet Connection', 'This is the "connection warning" window title');
end;

procedure TTestRcFiles.TestOnlyStringTables;
begin
  ExtractLines([
    '// see "comment text"',
    'MAINICON ICON "app.ico"',
    'DATA1 RCDATA "file.bin"',
    'IDD_ABOUT DIALOG 0, 0, 200, 100',
    'CAPTION "About"',
    'FONT 8, "MS Shell Dlg"',
    'BEGIN',
    '  CONTROL "&OK", 1, "Button", 0, 10, 10, 50, 14',
    'END',
    'STRINGTABLE',
    'BEGIN',
    '  IDS_ONE, "one"',
    'END',
    'MENU1 MENU',
    'BEGIN',
    '  MENUITEM "&Open", 100',
    'END',
    'STRINGTABLE',
    'BEGIN',
    '  IDS_TWO, "two"',
    'END']);
  CheckEquals('one|two', MsgIds);
end;

procedure TTestRcFiles.TestBlockCommentInStringTable;
begin
  ExtractLines([
    'STRINGTABLE',
    'BEGIN',
    '  IDS_ONE, "one" /* IDS_X, "x" */',
    '  /* IDS_Y, "y"',
    '  IDS_Z, "z" */ IDS_TWO, "two"',
    'END']);
  CheckEquals('one|two', MsgIds);
  CheckAutoComment('two', 'Programmer''s name: IDS_TWO');
end;

procedure TTestRcFiles.TestCommentMarkersInString;
begin
  ExtractLines([
    'STRINGTABLE',
    'BEGIN',
    '  IDS_ONE, "a // b /* c"',
    '  IDS_TWO, "two"',
    'END']);
  CheckEquals('a // b /* c|two', MsgIds);
end;

procedure TTestRcFiles.TestCommentOnSameLineOnly;
begin
  ExtractLines([
    'STRINGTABLE',
    'BEGIN',
    '  // before one',
    '  IDS_ONE, "one"',
    '  IDS_TWO, "two" // after two',
    '  IDS_THREE, "three"',
    'END']);
  CheckEquals('one|three|two', MsgIds);
  CheckNoAutoComment('one', 'before one');
  CheckAutoComment('two', 'after two');
  CheckNoAutoComment('three', 'after two');
end;

procedure TTestRcFiles.TestBraces;
begin
  ExtractLines([
    'STRINGTABLE DISCARDABLE',
    '{',
    '  IDS_ONE "one"',
    '}',
    'STRINGTABLE',
    'LANGUAGE LANG_GERMAN, SUBLANG_GERMAN',
    'BEGIN',
    '  IDS_TWO, "two"',
    'END']);
  CheckEquals('one|two', MsgIds);
  CheckAutoComment('one', 'Programmer''s name: IDS_ONE');
end;

procedure TTestRcFiles.TestPreprocessorLinesInStringTable;
begin
  ExtractLines([
    '#define IDS_ONE 1',
    'STRINGTABLE',
    'BEGIN',
    '#ifdef SOMETHING',
    '  IDS_ONE, "one"',
    '#else',
    '  IDS_ONE, "other one"',
    '#endif',
    'END']);
  CheckEquals('one|other one', MsgIds);
end;

procedure TTestRcFiles.TestWideString;
begin
  ExtractLines(['STRINGTABLE', 'BEGIN', '  IDS_WIDE, L"wide"', '  IDS_LOWER, l"lower"', 'END']);
  CheckEquals('lower|wide', MsgIds);
  CheckAutoComment('wide', 'Programmer''s name: IDS_WIDE');
  CheckAutoComment('lower', 'Programmer''s name: IDS_LOWER');
end;

procedure TTestRcFiles.TestIdOnPreviousLine;
begin
  ExtractLines(['STRINGTABLE', 'BEGIN', '  IDS_NEXTLINE,', '    "on the next line"', 'END']);
  CheckAutoComment('on the next line', 'Programmer''s name: IDS_NEXTLINE');
end;

procedure TTestRcFiles.TestIdExpression;
begin
  ExtractLines(['STRINGTABLE', 'BEGIN', '  IDS_BASE  +'#9'1 , "expression"', 'END']);
  CheckAutoComment('expression', 'Programmer''s name: IDS_BASE + 1');
end;

procedure TTestRcFiles.TestAdjacentLiterals;
begin
  ExtractLines([
    'STRINGTABLE',
    'BEGIN',
    '  IDS_PARTS, "first " "second"',
    '  IDS_LINES, "one "',
    '    "two"',
    '  IDS_NEXT, "next"',
    'END']);
  CheckEquals('first second|next|one two', MsgIds);
  CheckAutoComment('one two', 'Programmer''s name: IDS_LINES');
end;

procedure TTestRcFiles.TestWarningNamesEntryLine;
begin
  ExtractLines([
    'STRINGTABLE',
    'BEGIN',
    '  IDS_A, "x\0y"',
    '  IDS_B, "b"',
    '  IDS_C, "z\0"',
    'END']);
  CheckEquals('b', MsgIds);
  CheckEquals(
    '3: String contains #0 and was not extracted. [IDS_A, "x\0y"]'#13#10
    + '5: String contains #0 and was not extracted. [IDS_C, "z\0"]'#13#10,
    FWarnings.Text);
end;

procedure TTestRcFiles.TestBlockCommentOnPreprocessorLine;
begin
  ExtractLines([
    'STRINGTABLE',
    'BEGIN',
    '#include "res.h" /* old entries:',
    '  IDS_OLD, "obsolete"',
    '*/',
    '#define A "/*" // and /* not here',
    '  IDS_NEW, "new"',
    'END']);
  CheckEquals('new', MsgIds);
end;

procedure TTestRcFiles.TestContinuedPreprocessorLine;
begin
  ExtractLines([
    'STRINGTABLE',
    'BEGIN',
    '#define MSG "a" \',
    '   "b" \',
    '   "c"',
    '  IDS_ONE, "one"',
    'END']);
  CheckEquals('one', MsgIds);
  CheckAutoComment('one', 'Programmer''s name: IDS_ONE');
end;

procedure TTestRcFiles.TestIdWithoutStringBeforeEnd;
begin
  ExtractLines([
    'STRINGTABLE',
    'BEGIN',
    '  IDS_X',
    'END',
    'STRINGTABLE',
    '{',
    '  IDS_Y',
    '}',
    'STRINGTABLE',
    'BEGIN',
    '  IDS_ONE, "one"',
    'END']);
  CheckAutoComment('one', 'Programmer''s name: IDS_ONE');
end;

procedure TTestRcFiles.TestCommaAfterString;
begin
  ExtractLines([
    'STRINGTABLE',
    'BEGIN',
    '  IDS_A, "a",',
    '  IDS_B, "b"',
    'END']);
  CheckEquals('a|b', MsgIds);
  CheckAutoComment('b', 'Programmer''s name: IDS_B');
end;

initialization
  RegisterTest(TTestRcStringEscapes.Suite);
  RegisterTest(TTestRcFiles.Suite);
end.
