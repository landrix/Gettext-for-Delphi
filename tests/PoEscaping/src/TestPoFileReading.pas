unit TestPoFileReading;

{ Unit tests for reading whole .po files with TPoEntryList.LoadFromFile (and so
  TPoParser.ReadNextEntry): a UTF-8 byte order mark, and obsolete (#~) entries, which are kept
  and written back by SaveToFile.

  Each test writes a .po file to a temporary directory below the project's tmp\ and loads it. }

interface

uses
  SysUtils,
  StrUtils,
  Classes,
  TestFramework,
  poparser;

type
  TTestPoFileReading = class(TTestCase)
  private
    FDir: string;
    FPo: TPoEntryList;
    // writes _Text (lines separated by #13#10) as UTF-8 to test.po, with a byte order mark if
    // _WithBom is True, and loads it into FPo
    procedure Load(const _Text: string; _WithBom: Boolean);
    procedure CheckTranslation(const _MsgId, _MsgStr: string);
    // saves FPo to test.out.po and returns the file's text
    function SaveAndRead: string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestWithoutBom;
    procedure TestBomBeforeComment;
    procedure TestBomBeforeMsgid;
    procedure TestBomBeforeEmptyLine;
    procedure TestObsoleteEntriesRead;
    procedure TestObsoleteEntriesWrittenAtEnd;
    procedure TestObsoleteEntryAtEndOfFile;
    procedure TestCommentOnlyBlockIsNoObsoleteEntry;
    procedure TestClearRemovesObsoleteEntries;
    procedure TestObsoleteEntryUsedAgainIsLeftOut;
    procedure TestDuplicateObsoleteEntryWrittenOnce;
    procedure TestObsoleteEntryWithOtherContextKept;
  end;

implementation

const
  Header =
    'msgid ""'#13#10
    + 'msgstr ""'#13#10
    + '"Content-Type: text/plain; charset=UTF-8\n"'#13#10
    + #13#10;

function Entries: string;
begin
  Result :=
    'msgid "Hello"'#13#10
    + 'msgstr "Hallo"'#13#10
    + #13#10
    + 'msgid "Leaves"'#13#10
    + 'msgstr "Bl' + Char($E4) + 'tter"'#13#10;
end;

function Obsolete1: string;
begin
  Result :=
    '#, fuzzy'#13#10
    + '#~ msgid "Leaves"'#13#10
    + '#~ msgstr "Bl' + Char($E4) + 'tter"';
end;

const
  Obsolete2 =
    '# translator comment'#13#10
    + '#~ msgid ""'#13#10
    + '#~ "Long "'#13#10
    + '#~ "text"'#13#10
    + '#~ msgstr "Langer Text"';

// the number of times _Sub occurs in _s
function CountOf(const _Sub, _s: string): Integer;
var
  p: Integer;
begin
  Result := 0;
  p := Pos(_Sub, _s);
  while p > 0 do begin
    Inc(Result);
    p := PosEx(_Sub, _s, p + Length(_Sub));
  end;
end;

{ TTestPoFileReading }

procedure TTestPoFileReading.SetUp;
begin
  inherited;
  // the exe is in tests\PoEscaping, the project's tmp\ two levels up
  FDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\..\tmp\PoFileReadingTest\');
  ForceDirectories(FDir);
  FPo := nil;
end;

procedure TTestPoFileReading.TearDown;
begin
  FreeAndNil(FPo);
  DeleteFile(FDir + 'test.po');
  DeleteFile(FDir + 'test.out.po');
  RemoveDir(FDir);
  inherited;
end;

procedure TTestPoFileReading.Load(const _Text: string; _WithBom: Boolean);
const
  Bom: array[0..2] of Byte = ($EF, $BB, $BF);
var
  Bytes: TBytes;
  fs: TFileStream;
begin
  Bytes := TEncoding.UTF8.GetBytes(_Text);
  fs := TFileStream.Create(FDir + 'test.po', fmCreate);
  try
    if _WithBom then
      fs.WriteBuffer(Bom, SizeOf(Bom));
    if Length(Bytes) > 0 then
      fs.WriteBuffer(Bytes[0], Length(Bytes));
  finally
    fs.Free;
  end;
  FreeAndNil(FPo);
  FPo := TPoEntryList.Create;
  FPo.LoadFromFile(FDir + 'test.po');
end;

procedure TTestPoFileReading.CheckTranslation(const _MsgId, _MsgStr: string);
var
  Entry: TPoEntry;
begin
  Entry := FPo.Find(_MsgId);
  CheckNotNull(Entry, 'no entry for msgid "' + _MsgId + '"');
  CheckEquals(_MsgStr, Entry.MsgStr, 'msgstr of "' + _MsgId + '"');
end;

function TTestPoFileReading.SaveAndRead: string;
var
  Bytes: TBytes;
  fs: TFileStream;
begin
  FPo.SaveToFile(FDir + 'test.out.po');
  fs := TFileStream.Create(FDir + 'test.out.po', fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Bytes, fs.Size);
    if Length(Bytes) > 0 then
      fs.ReadBuffer(Bytes[0], Length(Bytes));
  finally
    fs.Free;
  end;
  Result := TEncoding.UTF8.GetString(Bytes);
end;

procedure TTestPoFileReading.TestWithoutBom;
begin
  Load('# German translation'#13#10 + Header + Entries, False);
  CheckEquals(3, FPo.Count);
  CheckTranslation('Hello', 'Hallo');
end;

procedure TTestPoFileReading.TestBomBeforeComment;
var
  Entry: TPoEntry;
begin
  // e.g. saved by Notepad; the comment must be read as it is, without the byte order mark
  Load('# German translation'#13#10 + Header + Entries, True);
  CheckEquals(3, FPo.Count);
  CheckTranslation('Hello', 'Hallo');
  CheckTranslation('Leaves', 'Bl' + Char($E4) + 'tter');
  Entry := FPo.Find('');
  CheckNotNull(Entry, 'no header entry');
  CheckEquals('# German translation'#13#10, Entry.UserCommentList.Text);
end;

procedure TTestPoFileReading.TestBomBeforeMsgid;
begin
  Load(Header + Entries, True);
  CheckEquals(3, FPo.Count);
  CheckNotNull(FPo.Find(''), 'no header entry');
  CheckTranslation('Hello', 'Hallo');
end;

procedure TTestPoFileReading.TestBomBeforeEmptyLine;
begin
  Load(#13#10 + Header + Entries, True);
  CheckEquals(3, FPo.Count);
  CheckTranslation('Hello', 'Hallo');
end;

procedure TTestPoFileReading.TestObsoleteEntriesRead;
begin
  Load(Header
    + 'msgid "Hello"'#13#10 + 'msgstr "Hallo"'#13#10 + #13#10
    + Obsolete1 + #13#10 + #13#10
    + Obsolete2 + #13#10, False);
  // they are not entries of the list
  CheckEquals(2, FPo.Count);
  CheckNull(FPo.Find('Leaves'), 'obsolete entry found as an entry');
  CheckTranslation('Hello', 'Hallo');
  CheckEquals(2, FPo.ObsoleteEntries.Count);
  CheckEquals(Obsolete1, FPo.ObsoleteEntries[0]);
  CheckEquals(Obsolete2, FPo.ObsoleteEntries[1]);
end;

procedure TTestPoFileReading.TestObsoleteEntriesWrittenAtEnd;
var
  Text: string;
  Tail: string;
begin
  // written unchanged after the other entries, also when they came before one of them
  Load(Header
    + Obsolete1 + #13#10 + #13#10
    + 'msgid "Hello"'#13#10 + 'msgstr "Hallo"'#13#10 + #13#10
    + Obsolete2 + #13#10, False);
  Text := SaveAndRead;
  Tail := 'msgid "Hello"'#13#10 + 'msgstr "Hallo"'#13#10 + #13#10
    + Obsolete1 + #13#10 + #13#10
    + Obsolete2 + #13#10 + #13#10;
  CheckEquals(Tail, Copy(Text, Length(Text) - Length(Tail) + 1, MaxInt));

  // and read again from there
  Load(Text, False);
  CheckEquals(2, FPo.Count);
  CheckEquals(2, FPo.ObsoleteEntries.Count);
  CheckEquals(Obsolete1, FPo.ObsoleteEntries[0]);
  CheckEquals(Obsolete2, FPo.ObsoleteEntries[1]);
end;

procedure TTestPoFileReading.TestObsoleteEntryAtEndOfFile;
begin
  // the last line of the file without a line break
  Load(Header + Obsolete2, False);
  CheckEquals(1, FPo.Count);
  CheckEquals(1, FPo.ObsoleteEntries.Count);
  CheckEquals(Obsolete2, FPo.ObsoleteEntries[0]);
end;

procedure TTestPoFileReading.TestCommentOnlyBlockIsNoObsoleteEntry;
begin
  Load(Header + '# only a comment'#13#10 + #13#10
    + 'msgid "Hello"'#13#10 + 'msgstr "Hallo"'#13#10, False);
  CheckEquals(2, FPo.Count);
  CheckEquals(0, FPo.ObsoleteEntries.Count);
end;

procedure TTestPoFileReading.TestClearRemovesObsoleteEntries;
begin
  Load(Header + Obsolete2 + #13#10, False);
  CheckEquals(1, FPo.ObsoleteEntries.Count);
  FPo.Clear;
  CheckEquals(0, FPo.ObsoleteEntries.Count);
  // loading again into the same list does not duplicate them
  FPo.LoadFromFile(FDir + 'test.po');
  CheckEquals(1, FPo.ObsoleteEntries.Count);
end;

procedure TTestPoFileReading.TestObsoleteEntryUsedAgainIsLeftOut;
var
  Entry: TPoEntry;
  Text: string;
begin
  // GNU msgfmt refuses a msgid that is both a live and an obsolete entry
  Load(Header
    + 'msgid "Hello"'#13#10 + 'msgstr "Hallo"'#13#10 + #13#10
    + '#~ msgid "Old"'#13#10 + '#~ msgstr "Alt"'#13#10, False);
  Entry := TPoEntry.Create;
  try
    Entry.MsgId := 'Old';
    Entry.MsgStr := 'Neu';
    FPo.Add(Entry);
  finally
    Entry.Free;
  end;
  Text := SaveAndRead;
  CheckEquals(1, CountOf('msgid "Old"', Text), Text);
  CheckEquals(0, CountOf('#~', Text), Text);
  CheckEquals(1, CountOf('msgstr "Neu"', Text), Text);
end;

procedure TTestPoFileReading.TestDuplicateObsoleteEntryWrittenOnce;
var
  Text: string;
begin
  // also when the same file is loaded twice into one list
  Load('#~ msgid "X"'#13#10 + '#~ msgstr "Y"'#13#10 + #13#10
    + '# a comment'#13#10 + '#~ msgid "X"'#13#10 + '#~ msgstr "Z"'#13#10, False);
  FPo.LoadFromFile(FDir + 'test.po');
  CheckEquals(4, FPo.ObsoleteEntries.Count);
  Text := SaveAndRead;
  CheckEquals('#~ msgid "X"'#13#10 + '#~ msgstr "Y"'#13#10 + #13#10, Text);
end;

procedure TTestPoFileReading.TestObsoleteEntryWithOtherContextKept;
var
  Text: string;
begin
  // the context is part of the msgid; also a multi-line msgid and the previous msgid (#~|)
  Load(Header
    + 'msgid "Hello"'#13#10 + 'msgstr "Hallo"'#13#10 + #13#10
    + '#~| msgid "Hello"'#13#10
    + '#~ msgctxt "menu"'#13#10 + '#~ msgid ""'#13#10 + '#~ "Hel"'#13#10 + '#~ "lo"'#13#10
    + '#~ msgstr "Hallo!"'#13#10, False);
  Text := SaveAndRead;
  CheckEquals(1, CountOf('#~ msgctxt "menu"', Text), Text);
end;

initialization
  RegisterTest(TTestPoFileReading.Suite);
end.
