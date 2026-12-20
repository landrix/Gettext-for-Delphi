unit TestFormExtraction;

{ Unit tests for the extraction of strings from form files (.dfm, .fmx).

  The cases come from the test forms of an old working copy: captions that Delphi wraps into
  several '+' lines, character codes (#13#10, umlauts, other non-ASCII characters), the lines of a
  memo, among them a wrapped one, and a FireMonkey form with buttons, nested labels and a main
  menu.

  Each test writes a form file to a temporary directory below the project's tmp\, extracts it
  with TXGetText (with non-ASCII characters allowed, as with --nonascii) and reads the resulting
  default.po. }

interface

uses
  SysUtils,
  Classes,
  TestFramework,
  poparser,
  ignoredetector,
  xgettext;

type
  TTestFormExtraction = class(TTestCase)
  private
    FDir: string;
    FFile: string;
    FPo: TPoEntryList;
    FWarnings: TStringList;
    procedure WriteFile(const _Filename: string; const _Lines: array of string);
    // OnWarning handler, adds '<file name>:<line number>: <line>' to FWarnings
    procedure HandleWarning(WarningType: TWarningType; const Msg, Line: string;
      const Filename: string; LineNumber: Integer);
    procedure Extract(const _Filename: string; const _Lines: array of string);
    // the entry for _MsgId, fails if there is none
    function CheckEntry(const _MsgId: string): TPoEntry;
    procedure CheckNoEntry(const _MsgId: string);
    // checks that the entry for _MsgId has the comment '#. ' + _Comment
    procedure CheckComment(const _MsgId, _Comment: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestWrappedCaption;
    procedure TestCaptionOverSeveralLines;
    procedure TestCaptionWithLineBreak;
    procedure TestUmlautCharCodes;
    procedure TestMemoLines;
    procedure TestWrappedMemoLine;
    procedure TestFmxTexts;
    procedure TestFmxNonAsciiCharCodes;
    procedure TestFmxNumbersNotExtracted;
    procedure TestWarningLineAfterPascalFile;
    procedure TestDelphiFilemasksIncludeFmx;
    procedure TestCommentsWithoutExtraDots;
    procedure TestCollectionItemNameIgnored;
    procedure TestPropertyAfterSimilarNameIgnored;
  end;

implementation

{ TTestFormExtraction }

procedure TTestFormExtraction.SetUp;
begin
  inherited;
  // the exe is in tests\ResourceStringCharCodes, the project's tmp\ two levels up
  FDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\..\tmp\FormExtractionTest\');
  ForceDirectories(FDir);
  FFile := '';
  FPo := nil;
  FWarnings := TStringList.Create;
end;

procedure TTestFormExtraction.TearDown;
begin
  FreeAndNil(FPo);
  FreeAndNil(FWarnings);
  if FFile <> '' then
    DeleteFile(FDir + FFile);
  DeleteFile(FDir + 'default.po');
  RemoveDir(FDir);
  inherited;
end;

procedure TTestFormExtraction.WriteFile(const _Filename: string; const _Lines: array of string);
var
  Source: TStringList;
  i: Integer;
begin
  Source := TStringList.Create;
  try
    for i := 0 to High(_Lines) do
      Source.Add(_Lines[i]);
    Source.SaveToFile(FDir + _Filename);
  finally
    Source.Free;
  end;
end;

procedure TTestFormExtraction.HandleWarning(WarningType: TWarningType; const Msg, Line: string;
  const Filename: string; LineNumber: Integer);
begin
  FWarnings.Add(ExtractFileName(Filename) + ':' + IntToStr(LineNumber) + ': ' + Line);
end;

procedure TTestFormExtraction.Extract(const _Filename: string; const _Lines: array of string);
var
  xg: TXGetText;
begin
  WriteFile(_Filename, _Lines);
  FFile := _Filename;
  DeleteFile(FDir + 'default.po');

  xg := TXGetText.Create;
  try
    xg.AddBaseDirectory(FDir);
    xg.filemasks.Add(_Filename);
    xg.NoWildcards := True;
    xg.AllowNonAscii := True;
    xg.DestinationPath := FDir;
    xg.Execute;
  finally
    xg.Free;
  end;

  FreeAndNil(FPo);
  FPo := TPoEntryList.Create;
  FPo.LoadFromFile(FDir + 'default.po');
end;

function TTestFormExtraction.CheckEntry(const _MsgId: string): TPoEntry;
begin
  Result := FPo.Find(_MsgId);
  CheckNotNull(Result, 'no entry for msgid "' + _MsgId + '"');
end;

procedure TTestFormExtraction.CheckNoEntry(const _MsgId: string);
begin
  CheckNull(FPo.Find(_MsgId), 'unexpected entry for msgid "' + _MsgId + '"');
end;

procedure TTestFormExtraction.CheckComment(const _MsgId, _Comment: string);
var
  Entry: TPoEntry;
begin
  Entry := CheckEntry(_MsgId);
  CheckTrue(Entry.AutoCommentList.IndexOf('#. ' + _Comment) >= 0,
    'comment "#. ' + _Comment + '" missing in:'#13#10 + Entry.AutoCommentList.Text);
end;

procedure TTestFormExtraction.TestWrappedCaption;
begin
  // a long caption starts on a line of its own and is split into '+' parts
  Extract('Wrapped.dfm', [
    'object Form1: TForm1',
    '  Caption = ''Form1''',
    '  object l_Test: TLabel',
    '    Caption = ',
    '      ''Dies ist die ''#220''berschrift, und sie ist sehr lang, damit es einen '' +',
    '      ''Umbruch in der DFM-Datei gibt''',
    '  end',
    'end']);
  CheckEntry('Dies ist die ' + Char($DC) + 'berschrift, und sie ist sehr lang, damit es einen '
    + 'Umbruch in der DFM-Datei gibt');
  CheckComment('Form1', 'Form1..Caption');
end;

procedure TTestFormExtraction.TestCaptionOverSeveralLines;
begin
  Extract('SeveralLines.dfm', [
    'object Form1: TForm1',
    '  object l_VeryLongCaption: TLabel',
    '    Caption = ',
    '      ''Dies ist die ''#220''berschrift, und sie ist seeeeeeeeeehr seeeeeeeeeeh'' +',
    '      ''r seeeeeeeeeehr seeeeeeeeeehr lang, damit es mehr als einen Umbr'' +',
    '      ''uch in der DFM-Datei gibt.''',
    '    WordWrap = True',
    '  end',
    'end']);
  CheckEntry('Dies ist die ' + Char($DC) + 'berschrift, und sie ist seeeeeeeeeehr '
    + 'seeeeeeeeeehr seeeeeeeeeehr seeeeeeeeeehr lang, damit es mehr als einen Umbruch in '
    + 'der DFM-Datei gibt.');
end;

procedure TTestFormExtraction.TestCaptionWithLineBreak;
begin
  // #13#10 becomes one line break (\n in the po file)
  Extract('LineBreak.dfm', [
    'object Form1: TForm1',
    '  object l_short: TLabel',
    '    Caption = ''Kurze''#13#10#220''berschrift''',
    '  end',
    'end']);
  CheckEntry('Kurze'#10 + Char($DC) + 'berschrift');
  CheckComment('Kurze'#10 + Char($DC) + 'berschrift', 'Form1..l_short..Caption');
end;

procedure TTestFormExtraction.TestUmlautCharCodes;
begin
  Extract('Umlauts.dfm', [
    'object Form1: TForm1',
    '  object Memo: TMemo',
    '    Lines.Strings = (',
    '      ''and an ''#252''ml''#228''ut'')',
    '  end',
    'end']);
  CheckEntry('and an ' + Char($FC) + 'ml' + Char($E4) + 'ut');
end;

procedure TTestFormExtraction.TestMemoLines;
begin
  // every line of Lines.Strings is a msgid of its own, trailing spaces included
  Extract('MemoLines.dfm', [
    'object Form1: TForm1',
    '  object m_memo: TMemo',
    '    Lines.Strings = (',
    '      ''first line''',
    '      ''second line''',
    '      ''and a ''',
    '      ''veeeeeeeeeeeeerrrrrrrrrrrrrrrrrrrrrrrrrryyyyyyyyyyyyy''',
    '      ''yyyyyy long line at the end that should get wrapped.'')',
    '    TabOrder = 0',
    '  end',
    'end']);
  CheckEntry('first line');
  CheckEntry('second line');
  CheckEntry('and a ');
  CheckEntry('veeeeeeeeeeeeerrrrrrrrrrrrrrrrrrrrrrrrrryyyyyyyyyyyyy');
  CheckEntry('yyyyyy long line at the end that should get wrapped.');
  CheckNoEntry('and a veeeeeeeeeeeeerrrrrrrrrrrrrrrrrrrrrrrrrryyyyyyyyyyyyy');
end;

procedure TTestFormExtraction.TestWrappedMemoLine;
begin
  // a long line of Lines.Strings starts on a line of its own and is split into '+' parts; it
  // is one msgid, and the lines around it are not affected
  Extract('WrappedMemoLine.dfm', [
    'object Form1: TForm1',
    '  object Memo: TMemo',
    '    Lines.Strings = (',
    '      ''third line''',
    '      ',
    '        ''and a veeeeeeeeeeeeerrrrrrrrrrrrrrrrrrrrrrrrrryyyyyyyyyyyyyyyyyy'' +',
    '        ''yyy long line at the end that should get wrapped.''',
    '      ''last line'')',
    '    WordWrap = False',
    '  end',
    'end']);
  CheckEntry('third line');
  CheckEntry('and a veeeeeeeeeeeeerrrrrrrrrrrrrrrrrrrrrrrrrryyyyyyyyyyyyyyyyyyyyy long line at the '
    + 'end that should get wrapped.');
  CheckEntry('last line');
end;

procedure TTestFormExtraction.TestFmxTexts;
begin
  Extract('Calculator.fmx', [
    'object f_Calculator: Tf_Calculator',
    '  Caption = ''Calculator''',
    '  object b_CE: TButton',
    '    Text = ''CE''',
    '  end',
    '  object p_Display: TPanel',
    '    object r_Display: TRectangle',
    '      object l_Calculation: TLabel',
    '        TextSettings.HorzAlign = Trailing',
    '        Text = ''Calculation''',
    '      end',
    '    end',
    '  end',
    '  object TheMainMenu: TMainMenu',
    '    object mi_View: TMenuItem',
    '      Text = ''&View''',
    '      object mi_Standard: TMenuItem',
    '        Text = ''Standard''',
    '      end',
    '    end',
    '  end',
    'end']);
  CheckComment('Calculator', 'f_Calculator..Caption');
  CheckComment('CE', 'f_Calculator..b_CE..Text');
  CheckComment('Calculation', 'f_Calculator..p_Display..r_Display..l_Calculation..Text');
  CheckComment('&View', 'f_Calculator..TheMainMenu..mi_View..Text');
  CheckComment('Standard', 'f_Calculator..TheMainMenu..mi_View..mi_Standard..Text');
end;

procedure TTestFormExtraction.TestFmxNonAsciiCharCodes;
begin
  // character codes above 255 too (square root sign)
  Extract('NonAscii.fmx', [
    'object f_Calculator: Tf_Calculator',
    '  object b_PlusMinus: TButton',
    '    Text = #177',
    '  end',
    '  object b_SQRT: TButton',
    '    Text = #8730',
    '  end',
    'end']);
  CheckEntry(Char($B1));
  CheckEntry(Char($221A));
end;

procedure TTestFormExtraction.TestFmxNumbersNotExtracted;
begin
  // texts without a letter (the digit buttons) are not extracted; '1/x' is
  Extract('Numbers.fmx', [
    'object f_Calculator: Tf_Calculator',
    '  object b_1: TButton',
    '    Text = ''1''',
    '  end',
    '  object b_0: TButton',
    '    Text = ''0''',
    '  end',
    '  object b_DivideBy: TButton',
    '    Text = ''1/x''',
    '  end',
    'end']);
  CheckNoEntry('1');
  CheckNoEntry('0');
  CheckEntry('1/x');
end;

procedure TTestFormExtraction.TestWarningLineAfterPascalFile;
var
  xg: TXGetText;
begin
  // A warning about a form file gives the line of the form file, not the last line of the
  // Pascal file read before it. Without AllowNonAscii, each non-ASCII msgid gives a warning.
  WriteFile('WarnFirst.pas', [
    'unit WarnFirst;',
    'interface',
    'resourcestring',
    '  SFirst = ''Gr''#246''n'';',
    'implementation',
    'end.']);
  WriteFile('WarnSecond.dfm', [
    'object Form1: TForm1',
    '  Caption = ''Plain''',
    '  object Label1: TLabel',
    '    Caption = ''Bl''#228''tter''',
    '  end',
    'end']);
  try
    xg := TXGetText.Create;
    try
      xg.AddBaseDirectory(FDir);
      xg.filemasks.Add('WarnFirst.pas');
      xg.filemasks.Add('WarnSecond.dfm');
      xg.NoWildcards := True;
      xg.DestinationPath := FDir;
      xg.OnWarning := HandleWarning;
      xg.Execute;
    finally
      xg.Free;
    end;
    CheckEquals(
      'WarnFirst.pas:4: SFirst = ''Gr''#246''n'';'#13#10
      + 'WarnSecond.dfm:4: Caption = ''Bl''#228''tter'''#13#10,
      FWarnings.Text);
  finally
    DeleteFile(FDir + 'WarnFirst.pas');
    DeleteFile(FDir + 'WarnSecond.dfm');
  end;
end;

procedure TTestFormExtraction.TestDelphiFilemasksIncludeFmx;
var
  xg: TXGetText;
begin
  // the wildcards of --delphi (AddDelphiFilemasks) find FireMonkey forms too
  WriteFile('Masks.fmx', [
    'object f_Masks: Tf_Masks',
    '  object b_Ok: TButton',
    '    Text = ''From the fmx file''',
    '  end',
    'end']);
  WriteFile('Masks.dfm', [
    'object Form1: TForm1',
    '  Caption = ''From the dfm file''',
    'end']);
  try
    DeleteFile(FDir + 'default.po');
    xg := TXGetText.Create;
    try
      xg.AddBaseDirectory(FDir);
      xg.AddDelphiFilemasks;
      xg.AllowNonAscii := True;
      xg.DestinationPath := FDir;
      xg.Execute;
    finally
      xg.Free;
    end;
    FPo := TPoEntryList.Create;
    FPo.LoadFromFile(FDir + 'default.po');
    CheckEntry('From the dfm file');
    CheckComment('From the fmx file', 'f_Masks..b_Ok..Text');
  finally
    DeleteFile(FDir + 'Masks.fmx');
    DeleteFile(FDir + 'Masks.dfm');
  end;
end;

procedure TTestFormExtraction.TestCommentsWithoutExtraDots;
begin
  // The lines of a value that starts on a line of its own, and the lines of Lines.Strings, are
  // indented deeper than the property; that must not add dots to the comment. A collection item
  // names its collection.
  Extract('Dots.dfm', [
    'object Form1: TForm1',
    '  object l_Test: TLabel',
    '    Caption = ',
    '      ''Wrapped '' +',
    '      ''caption''',
    '  end',
    '  object m_memo: TMemo',
    '    Lines.Strings = (',
    '      ''memo line''',
    '      ',
    '        ''wrapped memo '' +',
    '        ''line'')',
    '  end',
    '  object lv: TListView',
    '    Columns = <',
    '      item',
    '        Caption = ''Column caption''',
    '      end>',
    '  end',
    'end']);
  CheckComment('Wrapped caption', 'Form1..l_Test..Caption');
  CheckComment('memo line', 'Form1..m_memo..Lines.Strings');
  CheckComment('wrapped memo line', 'Form1..m_memo..Lines.Strings');
  CheckComment('Column caption', 'Form1..lv..Columns..Caption');
end;

procedure TTestFormExtraction.TestCollectionItemNameIgnored;
var
  Entry: TPoEntry;
begin
  // the ignore detector takes the Name of a collection item for a component name, also with the
  // comment naming the collection
  Extract('ItemName.dfm', [
    'object Form1: TForm1',
    '  object Query1: TQuery',
    '    Params = <',
    '      item',
    '        Name = ''CustomerID''',
    '      end',
    '      item',
    '        Name = ''Customer name''',
    '        DisplayName = ''Customer name shown''',
    '      end>',
    '  end',
    'end']);
  CheckComment('CustomerID', 'Form1..Query1..Params..Name');
  Entry := CheckEntry('CustomerID');
  CheckFalse(IsProbablyTranslatable(Entry, nil, nil), 'CustomerID taken as translatable');
  CheckTrue(Entry.UserCommentList.IndexOf('#  Seems like a component name') >= 0,
    'reason missing in:'#13#10 + Entry.UserCommentList.Text);
  // a text in another property of the item stays translatable
  Entry := CheckEntry('Customer name shown');
  CheckTrue(IsProbablyTranslatable(Entry, nil, nil), 'DisplayName taken as not translatable');
end;

procedure TTestFormExtraction.TestPropertyAfterSimilarNameIgnored;
var
  Entry: TPoEntry;
begin
  // The ignore detector checks the last name of the comment; an earlier name that starts with the
  // same word (the collection Values, the component ValueEdit) must not hide it.
  Extract('SimilarName.dfm', [
    'object Form1: TForm1',
    '  object X: TSomething',
    '    Values = <',
    '      item',
    '        Value = ''first value''',
    '      end>',
    '  end',
    '  object ValueEdit: TSomething',
    '    Value = ''second value''',
    '  end',
    'end']);
  CheckComment('first value', 'Form1..X..Values..Value');
  Entry := CheckEntry('first value');
  CheckFalse(IsProbablyTranslatable(Entry, nil, nil), 'value of the collection item taken as translatable');
  CheckTrue(Entry.UserCommentList.IndexOf('#  Seems like a propertie Value') >= 0,
    'reason missing in:'#13#10 + Entry.UserCommentList.Text);
  Entry := CheckEntry('second value');
  CheckFalse(IsProbablyTranslatable(Entry, nil, nil), 'value of ValueEdit taken as translatable');
end;

initialization
  RegisterTest(TTestFormExtraction.Suite);
end.
