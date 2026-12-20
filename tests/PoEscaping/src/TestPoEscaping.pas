unit TestPoEscaping;

{ Unit tests for the escaping of strings in .po files by poparser.pas.

  TPoEntry.WriteToStream writes control characters and DEL as three octal digits, as GNU gettext
  does, e.g. \010 for #8 and \177 for #127. Unlike \xHH, which takes all hex digits that follow,
  they cannot take the next character along. Before, it wrote \xHH and put a backslash before the
  next character, e.g. "\x08\ !", which GNU msgfmt rejects as an invalid control sequence, and it
  wrote DEL unescaped.

  TPoParser.AddLine reads octal escapes, the named escapes of GNU gettext (\a \b \n \r \t \v;
  not \f, since #12 is the PluralSplitter) and still the old form \xHH, including the backslash
  that the old writer put before the next character. }

interface

uses
  SysUtils,
  Classes,
  TestFramework,
  poparser;

type
  TTestPoEscaping = class(TTestCase)
  private
    function WriteMsgStr(const _MsgStr: string): string;
    function ReadMsgStr(const _PoString: string): string;
    procedure CheckWritten(const _MsgStr, _Expected: string);
    procedure CheckRead(const _PoString, _Expected: string);
    procedure CheckRoundTrip(const _MsgStr: string);
  published
    procedure TestWriteBackspace;
    procedure TestWriteDel;
    procedure TestWriteOtherControlCharacters;
    procedure TestWriteNoBackslashBeforeNextCharacter;
    procedure TestWriteUnchangedEscapes;
    procedure TestWriteNonAscii;
    procedure TestReadOctal;
    procedure TestReadNamedEscapes;
    procedure TestReadOldHexForm;
    procedure TestReadOldFormBeforeEscapeCharacters;
    procedure TestReadFormFeedIsNoPluralSplitter;
    procedure TestReadOctalAbove377;
    procedure TestRoundTripOctalDigitAfterControlCharacter;
    procedure TestRoundTripAllControlCharacters;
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

{ TTestPoEscaping }

function TTestPoEscaping.WriteMsgStr(const _MsgStr: string): string;
// Returns the msgstr as written, as one quoted string: a msgstr with \n is written as several
// strings on lines of their own, which are joined here.
var
  Entry: TPoEntry;
  Stream: TStringStream;
  Lines: TStringList;
  i: Integer;
  InMsgStr: Boolean;
  Part: string;
begin
  Result := '';
  Entry := TPoEntry.Create;
  try
    Entry.MsgId := 'x';
    Entry.MsgStr := _MsgStr;
    Stream := TStringStream.Create('', TEncoding.UTF8);
    try
      Entry.WriteToStream(Stream, 1000);
      Lines := TStringList.Create;
      try
        Lines.Text := Stream.DataString;
        InMsgStr := False;
        for i := 0 to Lines.Count - 1 do begin
          if Copy(Lines[i], 1, 7) = 'msgstr ' then begin
            InMsgStr := True;
            Part := Copy(Lines[i], 8, MaxInt);
          end else if InMsgStr and (Copy(Lines[i], 1, 1) = '"') then
            Part := Lines[i]
          else begin
            InMsgStr := False;
            Continue;
          end;
          // without the quotes
          Result := Result + Copy(Part, 2, Length(Part) - 2);
        end;
      finally
        Lines.Free;
      end;
      Result := '"' + Result + '"';
    finally
      Stream.Free;
    end;
  finally
    Entry.Free;
  end;
end;

function TTestPoEscaping.ReadMsgStr(const _PoString: string): string;
var
  Parser: TPoParser;
  Entry: TPoEntry;
begin
  Parser := TPoParser.Create;
  try
    Parser.AddLine('msgid "x"');
    Parser.AddLine('msgstr ' + _PoString);
    Entry := Parser.AddLine('');
    CheckNotNull(Entry, 'no entry read for ' + _PoString);
    Result := Entry.MsgStr;
  finally
    Parser.Free;
  end;
end;

procedure TTestPoEscaping.CheckWritten(const _MsgStr, _Expected: string);
begin
  CheckEquals(_Expected, WriteMsgStr(_MsgStr), 'written for ' + Visible(_MsgStr));
end;

procedure TTestPoEscaping.CheckRead(const _PoString, _Expected: string);
begin
  CheckEquals(Visible(_Expected), Visible(ReadMsgStr(_PoString)), 'read from ' + _PoString);
end;

procedure TTestPoEscaping.CheckRoundTrip(const _MsgStr: string);
begin
  CheckEquals(Visible(_MsgStr), Visible(ReadMsgStr(WriteMsgStr(_MsgStr))), 'round trip');
end;

procedure TTestPoEscaping.TestWriteBackspace;
begin
  CheckWritten(#8, '"\010"');
end;

procedure TTestPoEscaping.TestWriteDel;
begin
  CheckWritten('a'#127'b', '"a\177b"');
end;

procedure TTestPoEscaping.TestWriteOtherControlCharacters;
begin
  CheckWritten(#1, '"\001"');
  CheckWritten(#27, '"\033"');
  CheckWritten(#31, '"\037"');
end;

procedure TTestPoEscaping.TestWriteNoBackslashBeforeNextCharacter;
begin
  // the case of the bug report: before, "\x08\ !"
  CheckWritten(#8' !', '"\010 !"');
  CheckWritten(#8'A', '"\010A"');
end;

procedure TTestPoEscaping.TestWriteUnchangedEscapes;
begin
  CheckWritten('a'#10'b', '"a\nb"');
  CheckWritten('a'#9'b', '"a\tb"');
  CheckWritten('a"b', '"a\"b"');
  CheckWritten('a\b', '"a\\b"');
end;

procedure TTestPoEscaping.TestWriteNonAscii;
var
  s: string;
begin
  // as they are, from U+0080 on (Char() rather than literals: with $HIGHCHARUNICODE OFF, the
  // compiler reads #128 to #255 as characters of the ANSI code page)
  s := Char($80) + Char($E4) + Char($FF) + Char($100) + Char($416) + Char($20AB) + Char($20AC)
    + Char($FFFD);
  CheckWritten(s, '"' + s + '"');
end;

procedure TTestPoEscaping.TestReadOctal;
begin
  CheckRead('"\010 !"', #8' !');
  CheckRead('"a\177b"', 'a'#127'b');
  // at most three digits: \0011 is #1 followed by '1'
  CheckRead('"\0011"', #1'1');
  // fewer than three digits
  CheckRead('"\7x"', #7'x');
  CheckRead('"\7"', #7);
end;

procedure TTestPoEscaping.TestReadNamedEscapes;
begin
  CheckRead('"\a\b\n\r\t\v"', #7#8#10#13#9#11);
  CheckRead('"\"\\"', '"\');
end;

procedure TTestPoEscaping.TestReadOldHexForm;
begin
  // as written before: a backslash before the character after a hex escape
  CheckRead('"\x08\ !"', #8' !');
  CheckRead('"\x41\x42"', 'AB');
end;

procedure TTestPoEscaping.TestReadOldFormBeforeEscapeCharacters;
begin
  // the old writer escaped any character after \xHH, also letters and digits that are escapes
  // themselves now
  CheckRead('"\x08\1"', #8'1');
  CheckRead('"\x07\a"', #7'a');
  CheckRead('"\x08\0123"', #8'0123');
  // but these it wrote as escapes
  CheckRead('"\x08\n"', #8#10);
  CheckRead('"\x08\\"', #8'\');
  CheckRead('"\x08\x09"', #8#9);
  // only the character right after it
  CheckRead('"\x08a\a"', #8'a'#7);
end;

procedure TTestPoEscaping.TestReadFormFeedIsNoPluralSplitter;
begin
  CheckEquals(0, Pos(PluralSplitter, ReadMsgStr('"a\fb"')), 'a\fb');
end;

procedure TTestPoEscaping.TestReadOctalAbove377;
begin
  // one byte, as with GNU gettext
  CheckRead('"\777"', #255);
end;

procedure TTestPoEscaping.TestRoundTripOctalDigitAfterControlCharacter;
begin
  CheckRoundTrip(#1'7');
  CheckRoundTrip(#8'0123');
end;

procedure TTestPoEscaping.TestRoundTripAllControlCharacters;
var
  s: string;
  i: Integer;
begin
  // #12 is the PluralSplitter, which separates the plural forms of a msgstr; #13 is dropped when
  // writing, by design
  s := 'a';
  for i := 1 to 31 do
    if (i <> 12) and (i <> 13) then
      s := s + Chr(i) + 'A';
  s := s + #127 + '1';
  CheckRoundTrip(s);
end;

initialization
  RegisterTest(TTestPoEscaping.Suite);
end.
