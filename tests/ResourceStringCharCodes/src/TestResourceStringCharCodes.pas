unit TestResourceStringCharCodes;

{ Unit tests for the extraction of resource strings that start with character codes.

  The extractor started a resource string at its first quote, so character codes before it were
  dropped, e.g. #8 in  s = #8'abc';  Only codes of exactly three characters such as #34 were
  skipped to find the name of the constant, and they were lost from the string too. Other codes
  also hid the name, so the entry got no "Programmer's name for it" comment. The codes may be
  separated from the quote and from each other by spaces and a '+'.

  A string that ends at the end of its line, followed by the semicolon on a line of its own, gave
  the warning "This line is not connected with the previous line using a plus (+)", which is only
  meant for a following string without the '+'. And an identifier on a line of its own, with the
  string on the next line, did not become the "Programmer's name" of the string.

  Each test writes a unit with resource strings to a temporary directory, extracts it with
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
  TTestResourceStringCharCodes = class(TTestCase)
  private
    FDir: string;
    FPo: TPoEntryList;
    // the warnings of the last extraction
    FWarnings: TStringList;
    procedure HandleWarning(WarningType: TWarningType; const Msg, Line: string;
      const Filename: string; LineNumber: Integer);
    function HasWarning(const _Text: string): Boolean;
    procedure Extract(const _ResourceStrings: array of string);
    procedure CheckEntry(const _MsgId, _ConstName: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestPlainString;
    procedure TestCodeAfterQuotedString;
    procedure TestOneDigitCodeBeforeQuote;
    procedure TestTwoDigitCodeBeforeQuote;
    procedure TestThreeDigitCodeBeforeQuote;
    procedure TestHexCodeBeforeQuote;
    procedure TestSeveralCodesBeforeQuote;
    procedure TestCodesWithPlus;
    procedure TestReportedCase;
    procedure TestSeveralStrings;
    procedure TestSemicolonOnOwnLine;
    procedure TestSemicolonAfterEmptyAndCommentLines;
    procedure TestMissingPlusWarns;
    procedure TestPlusBeforeCommentLines;
    procedure TestReportedSemicolonCase;
    procedure TestIdentifierOnOwnLine;
    procedure TestIdentifierOnOwnLineBeforeComment;
    procedure TestIdentifierNotCarriedOver;
    procedure TestIdentifierBeforeExpression;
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

{ TTestResourceStringCharCodes }

procedure TTestResourceStringCharCodes.SetUp;
begin
  inherited;
  FDir := IncludeTrailingPathDelimiter(GetEnvironmentVariable('TEMP')) + 'ResourceStringCharCodesTest\';
  ForceDirectories(FDir);
  FPo := nil;
  FWarnings := TStringList.Create;
  // the warnings are compared with their English texts
  UseLanguage('en');
end;

procedure TTestResourceStringCharCodes.TearDown;
begin
  FreeAndNil(FPo);
  FreeAndNil(FWarnings);
  DeleteFile(FDir + 'Strings.pas');
  DeleteFile(FDir + 'default.po');
  RemoveDir(FDir);
  inherited;
end;

procedure TTestResourceStringCharCodes.Extract(const _ResourceStrings: array of string);
var
  Source: TStringList;
  i: Integer;
  xg: TXGetText;
begin
  Source := TStringList.Create;
  try
    Source.Add('unit Strings;');
    Source.Add('');
    Source.Add('interface');
    Source.Add('');
    Source.Add('resourcestring');
    for i := 0 to High(_ResourceStrings) do
      Source.Add('  ' + _ResourceStrings[i]);
    Source.Add('');
    Source.Add('implementation');
    Source.Add('');
    Source.Add('end.');
    Source.SaveToFile(FDir + 'Strings.pas');
  finally
    Source.Free;
  end;
  DeleteFile(FDir + 'default.po');

  xg := TXGetText.Create;
  try
    xg.AddBaseDirectory(FDir);
    xg.filemasks.Add('Strings.pas');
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

procedure TTestResourceStringCharCodes.HandleWarning(WarningType: TWarningType;
  const Msg, Line: string; const Filename: string; LineNumber: Integer);
begin
  FWarnings.Add(IntToStr(LineNumber) + ': ' + Msg);
end;

function TTestResourceStringCharCodes.HasWarning(const _Text: string): Boolean;
begin
  Result := Pos(_Text, FWarnings.Text) > 0;
end;

procedure TTestResourceStringCharCodes.CheckEntry(const _MsgId, _ConstName: string);
var
  Entry: TPoEntry;
begin
  Entry := FPo.Find(_MsgId);
  CheckNotNull(Entry, 'no entry for msgid ' + Visible(_MsgId));
  CheckTrue(Pos('Programmer''s name for it: ' + _ConstName, Entry.AutoCommentList.Text) > 0,
    'comment of ' + Visible(_MsgId) + ': ' + Entry.AutoCommentList.Text);
end;

procedure TTestResourceStringCharCodes.TestPlainString;
begin
  Extract(['sPlain = ''plain'';']);
  CheckEntry('plain', 'sPlain');
end;

procedure TTestResourceStringCharCodes.TestCodeAfterQuotedString;
begin
  Extract(['sAfter = ''after''#8;']);
  CheckEntry('after'#8, 'sAfter');
end;

procedure TTestResourceStringCharCodes.TestOneDigitCodeBeforeQuote;
begin
  Extract(['sBackspace = #8''abc'';']);
  CheckEntry(#8'abc', 'sBackspace');
end;

procedure TTestResourceStringCharCodes.TestTwoDigitCodeBeforeQuote;
begin
  Extract(['sQuoted = #34''quoted''#34;']);
  CheckEntry('"quoted"', 'sQuoted');
end;

procedure TTestResourceStringCharCodes.TestThreeDigitCodeBeforeQuote;
begin
  Extract(['sDel = #127''abc'';']);
  CheckEntry(#127'abc', 'sDel');
end;

procedure TTestResourceStringCharCodes.TestHexCodeBeforeQuote;
begin
  Extract(['sHex = #$7F''abc'';']);
  CheckEntry(#127'abc', 'sHex');
end;

procedure TTestResourceStringCharCodes.TestSeveralCodesBeforeQuote;
begin
  Extract(['sTabs = #9#$9''abc'';']);
  CheckEntry(#9#9'abc', 'sTabs');
end;

procedure TTestResourceStringCharCodes.TestCodesWithPlus;
begin
  Extract(['sPlus = #9 + ''abc'';', 'sPlus2 = #9 + #10+''def'';']);
  CheckEntry(#9'abc', 'sPlus');
  CheckEntry(#9#10'def', 'sPlus2');
end;

procedure TTestResourceStringCharCodes.TestReportedCase;
begin
  Extract(['sUnderscoreDelimited = ''Underscore delimited'';',
    'sValidGridChars = #8'' !"#$%&''''()*+,-./09:;<=>?@ABYZ[\]^_`abyz{|}~''#127;']);
  CheckEntry('Underscore delimited', 'sUnderscoreDelimited');
  CheckEntry(#8' !"#$%&''()*+,-./09:;<=>?@ABYZ[\]^_`abyz{|}~'#127, 'sValidGridChars');
end;

procedure TTestResourceStringCharCodes.TestSeveralStrings;
begin
  Extract(['sFirst = #8''first'';', 'sSecond = ''second'';', 'sThird = #9''third'';']);
  CheckEntry(#8'first', 'sFirst');
  CheckEntry('second', 'sSecond');
  CheckEntry(#9'third', 'sThird');
end;

const
  NotConnected = 'not connected with the previous line';

procedure TTestResourceStringCharCodes.TestSemicolonOnOwnLine;
begin
  Extract(['sOne = ''one''', ';', 'sTwo = ''two'' +', '''more''', '  ;', 'sThree = ''three'';']);
  CheckEquals(0, FWarnings.Count, FWarnings.Text);
  CheckEntry('one', 'sOne');
  CheckEntry('twomore', 'sTwo');
  CheckEntry('three', 'sThree');
end;

procedure TTestResourceStringCharCodes.TestSemicolonAfterEmptyAndCommentLines;
begin
  Extract(['sOne = ''one''', '', '// a comment', '{ another one }', ';', 'sTwo = ''two'';']);
  CheckEquals(0, FWarnings.Count, FWarnings.Text);
  CheckEntry('one', 'sOne');
  CheckEntry('two', 'sTwo');
end;

procedure TTestResourceStringCharCodes.TestPlusBeforeCommentLines;
begin
  // the next part of the string after a '+' may follow several comment lines
  Extract(['sOne = ''one'' +', '// c1', '// c2', '', '''two'';', 'sNext = ''next'';']);
  CheckEquals(0, FWarnings.Count, FWarnings.Text);
  CheckEntry('onetwo', 'sOne');
  CheckEntry('next', 'sNext');
end;

procedure TTestResourceStringCharCodes.TestMissingPlusWarns;
begin
  // a string on the next line without a '+' is still an error
  Extract(['sOne = ''one''', '''two'';']);
  CheckTrue(HasWarning(NotConnected), FWarnings.Text);
  Extract(['sOne = ''one''', '', '#9''two'';']);
  CheckTrue(HasWarning(NotConnected), FWarnings.Text);
end;

procedure TTestResourceStringCharCodes.TestReportedSemicolonCase;
begin
  Extract(['sDetailedErrorFormat =', '''Message:''#13#10+', '''%s''#13#10', ';',
    'sNext = ''next'';']);
  CheckEquals(0, FWarnings.Count, FWarnings.Text);
  // #13 is removed when extracting
  CheckEntry('Message:'#10'%s'#10, 'sDetailedErrorFormat');
  CheckEntry('next', 'sNext');
end;

procedure TTestResourceStringCharCodes.TestIdentifierOnOwnLine;
begin
  Extract(['sOne =', '''one'';', 'sTwo =', '#9''two'';']);
  CheckEntry('one', 'sOne');
  CheckEntry(#9'two', 'sTwo');
end;

procedure TTestResourceStringCharCodes.TestIdentifierOnOwnLineBeforeComment;
begin
  Extract(['sOne = // the first', '{ a comment }', '''one'';']);
  CheckEntry('one', 'sOne');
end;

procedure TTestResourceStringCharCodes.TestIdentifierNotCarriedOver;
var
  Entry: TPoEntry;
begin
  // the identifier on its own line belongs to the next string only
  Extract(['sOne =', 'sTwo = ''two'';', 'sThree = ''three'' +', '''more'';']);
  CheckEntry('two', 'sTwo');
  CheckEntry('threemore', 'sThree');
  Entry := FPo.Find('two');
  CheckEquals(0, Pos('sOne', Entry.AutoCommentList.Text), Entry.AutoCommentList.Text);
end;

procedure TTestResourceStringCharCodes.TestIdentifierBeforeExpression;
var
  Entry: TPoEntry;
begin
  // the string is only part of the value, so it does not get the name
  Extract(['sMsg =', 'sLineBreak + ''Hello'';', 'sNext = ''next'';']);
  Entry := FPo.Find('Hello');
  CheckNotNull(Entry, 'no entry for Hello');
  CheckEquals(0, Pos('sMsg', Entry.AutoCommentList.Text), Entry.AutoCommentList.Text);
  CheckEntry('next', 'sNext');
end;

initialization
  RegisterTest(TTestResourceStringCharCodes.Suite);
end.
