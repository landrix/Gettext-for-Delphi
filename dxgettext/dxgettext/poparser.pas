unit poparser;
(****************************************************************)
(*                                                              *)
(*  (C) Copyright by Lars B. Dybdahl                            *)
(*  E-mail: Lars@dybdahl.dk, phone +45 70201241                 *)
(*  You received this file under the Mozilla Public License 1.1 *)
(*                                                              *)
(*  See http://dxgettext.po.dk/ for more information            *)
(*                                                              *)
(****************************************************************)

interface

uses
  Classes;

const
  PluralSplitter=#12;

const // use these for Get/SetPoHeaderEntry calls
  PO_HEADER_PROJECT_ID_VERSION = 'Project-Id-Version:';
  PO_HEADER_LANGUAGE_TEAM = 'Language-Team:';
  PO_HEADER_LAST_TRANSLATOR = 'Last-Translator:';
  PO_HEADER_CONTENT_TYPE = 'Content-Type:';
  PO_HEADER_POEDIT_LANGUAGE = 'X-Poedit-Language:';
  PO_HEADER_LANGUAGE_new = 'Language:';
  PO_HEADER_Poedit_BasePath = 'X-Poedit-Basepath:';

type
  TObjectPascalFormat = (opfTrue, opfFalse, opfUndefined);

const
  // values for the ArgIndex, Width and Precision fields of TFormatSpecifier
  FMT_NOT_GIVEN = -1;      // the specifier does not have this part
  FMT_FROM_ARGUMENT = -2;  // the specifier used '*', the value is taken from the arguments

type
  ///<summary>
  /// One Object Pascal format specifier as understood by SysUtils.Format:
  ///   %[index:][-][width][.precision]type
  /// An escaped percent sign ('%%') is stored with TypeLetter = '%'. </summary>
  TFormatSpecifier = record
    ArgIndex: Integer;     // FMT_NOT_GIVEN if the specifier has no argument index
    LeftJustified: Boolean;
    Width: Integer;        // FMT_NOT_GIVEN if the specifier has no width
    Precision: Integer;    // FMT_NOT_GIVEN if the specifier has no precision
    TypeLetter: Char;      // always lower case, '%' for an escaped percent sign
  end;
  TFormatSpecifiers = array of TFormatSpecifier;

  TPoEntry=
    class
    private
      FIndex: integer; // remember the entry's index in the original file so we can
                       // store them in the same order as we read them
    public
      UserCommentList:TStringList;   // Entire lines
      AutoCommentList:TStringList;   // Entire lines
      MsgId:string;              // singular and plural are separated by PluraSPlitter, if plural form is present, context is in front, separated by the glue
      MsgStr:string;             // plural forms are separated by PluraSPlitter, if present
      Fuzzy:boolean;                 // If true, msgstr is not the translation, but just a proposal for a translation
      IsObjectPascalFormat: TObjectPascalFormat;
      constructor Create;
      destructor Destroy; override;
      procedure Assign (po:TPoEntry);
      procedure Clear;
      procedure WriteToStream (str:TStream; AWidth: integer = 70);  // Adds an empty line afterwards.
      function IsPluralForm:boolean;   // Returns true if MsgId is a plural form
    end;
  TPoEntryList=
    class
    private
      list:TStringList; // Strings are searchkeys, objects are TList of TPoEntries
      FObsoleteEntries:TStringList;
      function GetSearchKey (MsgId:string):string;
      function GetHeaderEntry(const _Label: string): string;
    public
      constructor Create;
      destructor Destroy; override;
      procedure LoadFromFile (filename:string);
      ///<summary>
      /// Writes the entries to a file, the header first, then the others in the order in which
      /// they were read, and the obsolete entries at the end.
      /// @param xFileName is the name of the file
      /// @param xUseGetTextDefaultFormatting is True to format the file with GNU msgcat
      /// @param xWidth is the width at which the msgids and msgstrs are wrapped </summary>
      procedure SaveToFile ( const xFileName: string;
                             const xUseGetTextDefaultFormatting: Boolean = False;
                             const xWidth: integer = 70);
      procedure Clear; // also clears ObsoleteEntries
      function Find (MsgId:string):TPoEntry;
      function Delete (MsgId:string):boolean;  // True if found and deleted, false if not found
      procedure Add (entry:TPoEntry); // Will fail if MsgId exists. Entry is copied.
      function Count:integer;
      //function Poedit_Language: string; // returns the X-Poedit-Language entry in the '' translation
      function Language_New: string;
      function ProjectAndVersion: string; // returns the Project-Id-Version entry in the '' translation
      function BasePath: String;

      // Iterate through all items. When nil is returned, no more elements are there.
      function FindFirst:TPoEntry;
      function FindNext (po:TPoEntry):TPoEntry;
      ///<summary>
      /// The obsolete entries (#~ lines) read by LoadFromFile, each as its text with all its
      /// lines (comments included). SaveToFile writes them unchanged at the end of the file, but
      /// leaves out one whose msgid is also an entry of the list or that of an obsolete entry
      /// written before (GNU msgfmt refuses such duplicates). They are not entries of the list,
      /// so Find does not find them. </summary>
      property ObsoleteEntries:TStringList read FObsoleteEntries;
    end;
  // Easy to use parser for .po files. Just put all the lines into AddLine(),
  // and each time a translation has been found, it turns true once.
  // Always end your parsing by putting an empty line into Addline.
  TPoParser=
    class
    private
      LineNumber:Integer;
      IsMsgId:boolean;
      IsMsgCtxt:boolean;
      entry:TPoEntry;  // This is the return value if last AddLine returned True
      entryhasdata:boolean;
      FEntryLines:TStringList;  // the lines of the current entry as they were passed to AddLine
      FObsoleteEntries:TStringList;
    public
      constructor Create;
      destructor Destroy; override;

      // Put all your lines into AddLine(). It will return nil most
      // of the times, but it will return an entry each time the whitespace
      // after an entry has been reached. The entry is only valid until the next
      // call to AddLine().
      function AddLine (line:string):TPoEntry;

      // Read a couple of lines from file and return next TPoEntry. Returns nil if no more entries.
      function ReadNextEntry (var tf:TextFile):TPoEntry;
      property CurrentLineNumber:integer read LineNumber;
      ///<summary>
      /// The obsolete entries found so far: each entry that has #~ lines but neither a msgid nor
      /// a msgstr, as its text with all its lines (comments included), in the order of the file.
      /// AddLine does not return these entries. </summary>
      property ObsoleteEntries:TStringList read FObsoleteEntries;
    end;

function GetPoHeaderEntry(const _Header: string; const _Label: string): string;
procedure SetPoHeaderEntry(var _Header: string; const _Label: string; const _Value: string);

///<summary>
/// Splits the given text into the Object Pascal format specifiers it contains.
/// Anything that is not a valid specifier - a lone percent sign in particular - is
/// ignored. An escaped percent sign ('%%') is returned as a specifier with the
/// TypeLetter '%'.
/// @param Text is the text to scan
/// @returns the specifiers in the order in which they appear in the text </summary>
function ParseFormatSpecifiers(const _Text: string): TFormatSpecifiers;

///<summary>
/// Converts a format specifier back into its normalized text, e.g. '%.1f'. Two
/// specifiers can be substituted for each other exactly if their normalized texts
/// are equal, so this is what a translation check has to compare.
/// @param Specifier is the specifier to convert
/// @returns the normalized text of the specifier </summary>
function FormatSpecifierToStr(const _Specifier: TFormatSpecifier): string;

///<summary>
/// Checks whether the given text is an Object Pascal format string, that is:
/// whether it has to be passed through SysUtils.Format before being displayed.
/// @param Text is the text to check
/// @returns opfTrue if it contains at least one format specifier,
///          opfFalse if it contains a percent sign but no specifier,
///          opfUndefined if it contains no percent sign at all </summary>
function IsObjectPascalFormatString(const _Text: string): TObjectPascalFormat;

// These use utf-8 when writing!
procedure StreamWrite (s:TStream;const line:string);
procedure StreamWriteln (s:TStream;const line:string='');
procedure StreamWriteMinimumPoHeader (s:TStream;const appname:string);
procedure StreamWriteDefaultPoTemplateHeader (s:TStream;const appname:string);

implementation

uses
  Math, SysUtils, gnugettext, u_dzQuicksort, StrUtils, xgettexttools;

const
  FORMAT_TYPE_LETTERS = ['d', 'D', 'u', 'U', 'e', 'E', 'f', 'F', 'g', 'G',
                         'n', 'N', 'm', 'M', 'p', 'P', 's', 'S', 'x', 'X'];

///<summary>
/// Reads the decimal number (or the '*') that starts at _Pos and advances _Pos past it.
/// @param Text is the text to read from
/// @param Pos is the position to start at, will be advanced past the number
/// @param Value is the number that was read, FMT_FROM_ARGUMENT for '*'
/// @returns true if a number or a '*' was found, false if not (Pos is unchanged then) </summary>
function TryReadFormatNumber(const _Text: string; var _Pos: Integer; out _Value: Integer): Boolean;
var
  Start: Integer;
begin
  Result := False;
  _Value := FMT_NOT_GIVEN;
  if _Pos > Length(_Text) then
    Exit;
  if _Text[_Pos] = '*' then begin
    _Value := FMT_FROM_ARGUMENT;
    Inc(_Pos);
    Result := True;
    Exit;
  end;
  Start := _Pos;
  while (_Pos <= Length(_Text)) and CharInSet(_Text[_Pos], ['0'..'9']) do
    Inc(_Pos);
  if _Pos = Start then
    Exit;
  // a number too large for Integer cannot be a sensible width, treat it like '*'
  _Value := StrToIntDef(Copy(_Text, Start, _Pos - Start), FMT_FROM_ARGUMENT);
  Result := True;
end;

///<summary>
/// Parses the format specifier starting at _Pos, which must point to a percent sign.
/// @param Text is the text to parse
/// @param Pos is the position of the percent sign, will be advanced past the specifier
/// @param Specifier is the specifier that was parsed
/// @returns true if a valid specifier was found, false if not (Pos is unchanged then) </summary>
function TryParseFormatSpecifier(const _Text: string; var _Pos: Integer;
  out _Specifier: TFormatSpecifier): Boolean;
var
  p: Integer;
  Len: Integer;
  Num: Integer;
  BeforeNumber: Integer;
  c: Char;
begin
  Result := False;
  Len := Length(_Text);
  p := _Pos + 1; // _Text[_Pos] is the percent sign
  if p > Len then
    Exit;

  _Specifier.ArgIndex := FMT_NOT_GIVEN;
  _Specifier.LeftJustified := False;
  _Specifier.Width := FMT_NOT_GIVEN;
  _Specifier.Precision := FMT_NOT_GIVEN;

  if _Text[p] = '%' then begin
    // an escaped percent sign
    _Specifier.TypeLetter := '%';
    _Pos := p + 1;
    Result := True;
    Exit;
  end;

  // a number is the argument index only if a colon follows, otherwise it is the width
  BeforeNumber := p;
  if TryReadFormatNumber(_Text, p, Num) then begin
    if (p <= Len) and (_Text[p] = ':') then begin
      _Specifier.ArgIndex := Num;
      Inc(p);
    end else
      p := BeforeNumber;
  end;

  if (p <= Len) and (_Text[p] = '-') then begin
    _Specifier.LeftJustified := True;
    Inc(p);
  end;

  TryReadFormatNumber(_Text, p, _Specifier.Width);

  if (p <= Len) and (_Text[p] = '.') then begin
    Inc(p);
    if not TryReadFormatNumber(_Text, p, _Specifier.Precision) then
      Exit; // a dot must be followed by the precision
  end;

  if p > Len then
    Exit;
  c := _Text[p];
  if not CharInSet(c, FORMAT_TYPE_LETTERS) then
    Exit;
  if CharInSet(c, ['A'..'Z']) then
    c := Char(Ord(c) + Ord('a') - Ord('A'));
  _Specifier.TypeLetter := c;
  _Pos := p + 1;
  Result := True;
end;

function ParseFormatSpecifiers(const _Text: string): TFormatSpecifiers;
var
  p: Integer;
  Cnt: Integer;
  Specifier: TFormatSpecifier;
begin
  SetLength(Result, 0);
  Cnt := 0;
  p := 1;
  while p <= Length(_Text) do begin
    if _Text[p] <> '%' then
      Inc(p)
    else if TryParseFormatSpecifier(_Text, p, Specifier) then begin
      // p has been advanced past the specifier
      if Cnt = Length(Result) then
        SetLength(Result, Cnt + 8);
      Result[Cnt] := Specifier;
      Inc(Cnt);
    end else
      Inc(p); // a lone percent sign, not a specifier
  end;
  SetLength(Result, Cnt);
end;

function FormatSpecifierToStr(const _Specifier: TFormatSpecifier): string;

  function NumToStr(_Value: Integer): string;
  begin
    if _Value = FMT_FROM_ARGUMENT then
      Result := '*'
    else
      Result := IntToStr(_Value);
  end;

begin
  if _Specifier.TypeLetter = '%' then begin
    Result := '%%';
    Exit;
  end;
  Result := '%';
  if _Specifier.ArgIndex <> FMT_NOT_GIVEN then
    Result := Result + NumToStr(_Specifier.ArgIndex) + ':';
  if _Specifier.LeftJustified then
    Result := Result + '-';
  if _Specifier.Width <> FMT_NOT_GIVEN then
    Result := Result + NumToStr(_Specifier.Width);
  if _Specifier.Precision <> FMT_NOT_GIVEN then
    Result := Result + '.' + NumToStr(_Specifier.Precision);
  Result := Result + _Specifier.TypeLetter;
end;

function IsObjectPascalFormatString(const _Text: string): TObjectPascalFormat;
begin
  if Pos('%', _Text) = 0 then
    Result := opfUndefined
  else if Length(ParseFormatSpecifiers(_Text)) > 0 then
    Result := opfTrue
  else
    Result := opfFalse;
end;

function GetPoHeaderEntry(const _Header: string; const _Label: string): string;
var
  sl: TStringList;
  s: string;
begin
  Result := '';
  sl := TStringList.Create;
  try
    sl.Text := _Header;
    for s in sl do begin
      if StartsText(_Label, s) then begin
        Result := Trim(Copy(s, Length(_Label) + 1));
        exit;
      end;
    end;
  finally
    FreeAndNil(sl);
  end;
end;

procedure SetPoHeaderEntry(var _Header: string; const _Label: string; const _Value: string);
var
  i: Integer;
  s: string;
  sl: TStringList;
  Found: boolean;
begin
  sl := TStringList.Create;
  try
    sl.Text := _Header;
    Found := false;
    for i := 0 to sl.Count - 1 do begin
      s := sl[i];
      if StartsText(_Label, s) then begin
        Found := true;
        sl[i] := _Label + ' ' + _Value;
        break;
      end;
    end;
    if not Found then
      sl.Add(_Label + ' ' + _Value);
    _Header := sl.Text;
  finally
    FreeAndNil(sl);
  end;
end;

procedure StreamWriteMinimumPoHeader (s:TStream;const appname:string);
begin
  StreamWriteln(s, '#, fuzzy');
  StreamWriteln(s, 'msgid ""');
  StreamWriteln(s, 'msgstr ""');
  StreamWriteln(s, '"POT-Creation-Date: ' + FormatDateTime('yyyy-mm-dd hh:nn', now) + '\n"');
  StreamWriteln(s, '"PO-Revision-Date: ' + FormatDateTime('yyyy-mm-dd hh:nn', now) + '\n"');
  StreamWriteln(s, '"Last-Translator: Somebody <your.email@address.com>\n"');
  StreamWriteln(s, '"MIME-Version: 1.0\n"');
  StreamWriteln(s, '"Content-Type: text/plain; charset=UTF-8\n"');
  StreamWriteln(s, '"Content-Transfer-Encoding: 8bit\n"');
  StreamWriteln(s, '"X-Generator: ' + appname + '\n"');
  Streamwriteln(s, '');
end;

procedure StreamWriteDefaultPoTemplateHeader (s:TStream;const appname:string);
begin
  StreamWriteln(s, '# SOME DESCRIPTIVE TITLE.');
  StreamWriteln(s, '# Copyright (C) YEAR THE PACKAGE''S COPYRIGHT HOLDER');
  StreamWriteln(s, '# This file is distributed under the same license as the PACKAGE package.');
  StreamWriteln(s, '# FIRST AUTHOR <EMAIL@ADDRESS>, YEAR.');
  StreamWriteln(s, '# ');
  StreamWriteln(s, '#, fuzzy');
  StreamWriteln(s, 'msgid ""');
  StreamWriteln(s, 'msgstr ""');
  StreamWriteln(s, '"Project-Id-Version: PACKAGE VERSION\n"');
  StreamWriteln(s, '"POT-Creation-Date: ' + FormatDateTime('yyyy-mm-dd hh:nn', now) + '\n"');
  StreamWriteln(s, '"PO-Revision-Date: ' + FormatDateTime('yyyy-mm-dd hh:nn', now) + '\n"');
  StreamWriteln(s, '"Last-Translator: Somebody <your.email@address.com>\n"');
  StreamWriteln(s, '"MIME-Version: 1.0\n"');
  StreamWriteln(s, '"Content-Type: text/plain; charset=UTF-8\n"');
  StreamWriteln(s, '"Content-Transfer-Encoding: 8bit\n"');
  StreamWriteln(s, '"X-Generator: ' + appname + '\n"');
  Streamwriteln(s, '');
end;

procedure StreamWriteln (s:TStream;const line:string='');
begin
  StreamWrite (s, line);
  StreamWrite (s, sLineBreak);
end;

procedure StreamWrite (s:TStream;const line:string);
var
  len:integer;
  utf8line:utf8string;
begin
  {$ifdef UNICODE} // >=D2009
  utf8line:=utf8string(line);
  {$else}
  utf8line := UTF8Encode(line);
  {$endif}
  len:=length(utf8line);
  if len>0 then
    if s.Write(utf8line[1],len)<>len then
      raise Exception.Create (_('Error when writing to stream.'));
end;

function String2PO (const s:string):string;
// Converts a string to the syntax that is used in .po files
var
  i: integer;
  c: char;
begin
  Result := '';
  for i := 1 to length(s) do begin
    c := s[i];
    // No character literals above #127 here: with $HIGHCHARUNICODE OFF, the default, the compiler
    // reads them as characters of the ANSI code page, e.g. #128 as U+20AC with code page 1252.
    case c of
      '\':Result:=Result+'\\';
      #13:; // Do nothing
      #10:Result := Result + '\n';
      #34:Result := Result + '\"';
      #9:Result:=Result+'\t';
      #0..#8, #11..#12, #14..#31, #127:
        // Other control characters and DEL as three octal digits, as GNU gettext writes them:
        // unlike \x, which takes all hex digits that follow, they cannot take the next character
        // along.
        Result := Result + '\' + char(ord('0') + ord(c) div 64) + char(ord('0') + ord(c) div 8 mod 8)
          + char(ord('0') + ord(c) mod 8);
    else
      // This will also support 20-bit unicode points
      Result := Result + c;
    end;
  end;
  Result := '"' + Result + '"';
end;

{ TPoParser }

function TPoParser.AddLine(line: string):TPoEntry;
var
  i,j,k:integer;
  value:string;
  oldnext,wasold:boolean;
  rawline:string;
  IsObsolete:boolean;
begin
  try
    Inc (LineNumber);
    rawline:=line;
    line:=trim(line);
    if line<>'' then begin
      if not entryhasdata then begin
        entry.Clear;
        FEntryLines.Clear;
        entryhasdata:=False;
      end;
      FEntryLines.Add(rawline);
      if copy(line,1,2)='#,' then
      begin
        if (pos(', fuzzy', line) > 0) then
        begin
          entry.Fuzzy:=True;
        end;

        if (pos(', no-object-pascal-format', line) > 0) then
        begin
          entry.IsObjectPascalFormat := opfFalse;
        end
        else
        if (pos(', object-pascal-format', line) > 0) then
        begin
          entry.IsObjectPascalFormat := opfTrue;
        end
        else
        begin
          entry.IsObjectPascalFormat := opfUndefined;
        end;
      end
      else
      if copy(line,1,2)='#~' then
        entry.AutoCommentList.Add(line)
      else
      if copy(line,1,2)='# ' then
        entry.UserCommentList.Add(line)
      else
      if copy(line,1,1)='#' then
        entry.AutoCommentList.Add(line)
      else begin
        if uppercase(copy(line,1,7))='MSGCTXT' then begin
          IsMsgId:=False;
          IsMsgCtxt:=True;
          delete (line,1,7);
          line:=trim(line);
        end;
        if uppercase(copy(line,1,12))='MSGID_PLURAL' then begin
          IsMsgId:=True;
          IsMsgCtxt:=False;
          delete (line,1,12);
          line:=trim(line);
          entry.MsgId:=entry.MsgId+PluralSplitter;
        end;
        if uppercase(copy(line,1,5))='MSGID' then begin
          IsMsgId:=True;
          IsMsgCtxt:=False;
          delete (line,1,5);
          line:=trim(line);
        end;
        if uppercase(copy(line,1,6))='MSGSTR' then begin
          IsMsgId:=False;
          IsMsgCtxt:=False;
          delete (line,1,6);
          if copy(line,1,1)='[' then begin
            if copy(line,2,1)<>'0' then
              entry.MsgStr:=entry.MsgStr+PluralSplitter;
            delete (line,1,3);
          end;
          line:=trim(line);
        end;
        if (copy(line,1,1)<>'"') or (copy(line,length(line),1)<>'"') then
          raise Exception.Create (Format(_('Illegal line: %s'),[line]));
        value:=copy(line,2,length(line)-2);
        i:=1;
        oldnext:=false;
        while i<length(value) do begin
          // The old String2PO put a backslash before the character that followed a \xHH or \0
          // escape, so that it would not be read as a further digit, e.g. "\x08\1" for #8'1'.
          // Such a character is taken as it is, unless it is one of the escapes the old
          // String2PO wrote itself.
          wasold:=oldnext;
          oldnext:=false;
          if value[i]='\' then begin
            delete (value,i,1);
            if wasold and not CharInSet(value[i], ['\', '"', 'n', 't', 'x']) then
              // Do nothing - the character was just escaped.
            else
            case value[i] of
              'n':value[i]:=#10;
              't':value[i]:=#9;
              'a':value[i]:=#7;
              'b':value[i]:=#8;
              // \f, a form feed, is not read as #12, since that is the PluralSplitter
              'r':value[i]:=#13;
              'v':value[i]:=#11;
              'x':begin
                    value[i]:=char(StrToInt('$'+copy(value,i+1,2)));
                    delete (value,i+1,2);
                    oldnext:=true;
                  end;
              '0'..'7':begin
                    // up to three octal digits, giving one byte as with GNU gettext
                    j:=ord(value[i])-ord('0');
                    k:=1;
                    while (k<3) and (i+k<=length(value)) and (value[i+k]>='0') and (value[i+k]<='7') do begin
                      j:=j*8+ord(value[i+k])-ord('0');
                      inc(k);
                    end;
                    value[i]:=char(j and $FF);
                    delete (value,i+1,k-1);
                    // the old String2PO wrote #0 as \0
                    oldnext:=k<3;
                  end;
            else
              // Do nothing - the character was just escaped.
            end;
          end;
          inc (i);
        end;
        if IsMsgId then
          entry.MsgId:=entry.MsgId+value
        else if IsMsgCtxt then
          entry.MsgId:=value+GETTEXT_CONTEXT_GLUE+entry.MsgId
        else
          entry.MsgStr:=entry.MsgStr+value;
      end;
    end;
    if (line='') and entryhasdata then begin
      if (entry.MsgId='') and (entry.MsgStr='') then begin
        // This entry contains nothing. If it is an obsolete entry (using #~), keep its text.
        IsObsolete:=False;
        for i:=0 to FEntryLines.Count-1 do
          if copy(trim(FEntryLines[i]),1,2)='#~' then
            IsObsolete:=True;
        if IsObsolete then
          FObsoleteEntries.Add(TrimRight(FEntryLines.Text));
        Result:=nil;
      end else
        Result:=entry;
    end else begin
      Result:=nil;
    end;
    entryhasdata:=line<>'';
  except
    on e:Exception do
      raise Exception.Create (format(_('Exception %s in line %d:'+SLineBreak+'%s'),[e.ClassName,LineNumber,e.Message]));
  end;
end;

constructor TPoParser.Create;
begin
  LineNumber:=0;
  entry:=TPoEntry.Create;
  FEntryLines:=TStringList.Create;
  FObsoleteEntries:=TStringList.Create;
end;

destructor TPoParser.Destroy;
begin
  FreeAndNil (FObsoleteEntries);
  FreeAndNil (FEntryLines);
  FreeAndNil (entry);
  inherited;
end;

{$ifndef UNICODE} // <D2009
function UTF8ToUnicodeString(aText: RawByteString): string;
begin
  result := Utf8ToAnsi(aText);
end;
{$endif}

function TPoParser.ReadNextEntry(var tf: TextFile): TPoEntry;
var
  rline:RawByteString;
  line:string;
begin
  while not eof(tf) do begin
    Readln (tf, rline);
    // skip a UTF-8 byte order mark at the start of the file (e.g. written by Notepad)
    if (LineNumber=0) and (Length(rline)>=3) and (Ord(rline[1])=$EF) and (Ord(rline[2])=$BB)
      and (Ord(rline[3])=$BF) then
      Delete (rline,1,3);
    line:= UTF8ToUnicodeString(rline);
    Result:=AddLine(line);
    if Result<>nil then
      exit;
  end;
  Result:=AddLine ('');
end;


{ TPoEntry }

procedure TPoEntry.Assign(po: TPoEntry);
begin
  UserCommentList.Assign(po.UserCommentList);
  AutoCommentList.Assign(po.AutoCommentList);

  FIndex := po.FIndex;
  MsgId     := po.MsgId;
  MsgStr    := po.MsgStr;
  Fuzzy     := po.Fuzzy;
  IsObjectPascalFormat := po.IsObjectPascalFormat;
end;

procedure TPoEntry.Clear;
begin
  UserCommentList.Clear;
  AutoCommentList.Clear;

  FIndex := -1;
  MsgId     := '';
  MsgStr    := '';
  Fuzzy     := False;
  IsObjectPascalFormat := opfUndefined;
end;

constructor TPoEntry.Create;
begin
  inherited Create;
  FIndex := -1; // invalid
  UserCommentList:=TStringList.Create;
  AutoCommentList:=TStringList.Create;
end;

destructor TPoEntry.Destroy;
begin
  FreeAndNil (UserCommentList);
  FreeAndNil (AutoCommentList);
  inherited;
end;

function TPoEntry.IsPluralForm: boolean;
begin
  Result:=pos(PluralSplitter,MsgId)>=1;
end;

function FindBestBreak ( s: string;
                         xLineWidth: integer):integer;
// Returns number of characters to include in the line
var
  lSpacePos: integer;
  i, p: integer;
  lMaxLength: integer;
begin
  if xLineWidth = 0 then
  begin
    // no line wrapping unless there is a linefeed in the string
    xLineWidth := MaxInt;
  end;

  p := pos(#10, s);
  lSpacePos := 0;
  lMaxLength := Min(length(s), xLineWidth);

  if (p > 0) and (p < lMaxLength) then
  begin
    Result := p;
    exit;
  end;

  i := lMaxLength;

  while i >= 1 do
  begin
    case s[i] of
      #10:begin
            Result:=i;
            exit;
          end;
      ' ':
        if lSpacePos=0 then
          lSpacePos:=i;
    end;

    dec (i);
  end;

  if (lMaxLength >= xLineWidth) and
     (lSpacePos > xLineWidth div 2) then
  begin
    Result := lSpacePos;
  end
  else
  begin
    Result := lMaxLength;
  end;

  if (Result>=2) and
     (ord(s[Result])<32) and
     (ord(s[Result])<>10) then
  begin
    for i:=Result-1 downto 1 do
    begin
      if (ord(s[i])>=32) or
         (ord(s[i])=10) then
      begin
        Result:=i;
        exit;
      end;
    end;
  end;
end;

procedure TPoEntry.WriteToStream (str:TStream; AWidth: integer = 70);
  procedure WritePart (token:string;msg:string);
  var
    IsFirst: boolean;
    p:integer;
    part:string;
  begin
    IsFirst := true;
    StreamWrite (str, token+' ');
    while true do begin
      p:=FindBestBreak (msg,AWidth);
      part:=copy(msg,1,p);
      delete (msg,1,length(part));
      if IsFirst and (msg <> '') then begin
        // prefix any multiline strings with an empty string as the gnu tools do
        IsFirst := false;
        StreamWriteln(str, String2po(''));
      end;
      StreamWriteln (str, String2PO(part));
      if msg='' then
        break;
    end;
  end;
  procedure WriteMsgId(MsgId:string);
  var
    p: Integer;
  begin
    p := Pos(GETTEXT_CONTEXT_GLUE, MsgId);
    if p > 0 then
    begin
      WritePart('msgctxt',Copy(MsgId,1,p-1));
      MsgId:=Copy(MsgId,p+1);
    end;
    WritePart('msgid',MsgId);
  end;
var
  s:string;
  p:integer;
  idx:integer;
  isplural:boolean;
  MsgStrCopy:string;
begin
  // Write comments
  s := trim(UserCommentList.Text);
  if s <> '' then
    s := s + sLineBreak;
  StreamWrite(str, s);

  s := trim(AutoCommentList.Text);
  if s <> '' then
    s := s + sLineBreak;
  StreamWrite(str, s);

  //*** when fussy or object-pascal-format is set, add a special comment line
  //    with the key-words
  if Fuzzy or
     (IsObjectPascalFormat <> opfUndefined) then
  begin
    s := '#';

    // Fuzzy?
    if Fuzzy then
      s := s + ', fuzzy';

    //*** object-pascal-Format?
    case IsObjectPascalFormat of
      opfTrue : s := s + ', object-pascal-format';
      opfFalse: s := s + ', no-object-pascal-format';
      opfUndefined:; //*** do nothing
    else
      raise Exception.Create(_('unknown State of IsObjectPascalFormat'));
    end;

    StreamWriteln(str, s);
  end;

  // Write msgctxt, msgid and msgstr
  p:=pos(PluralSplitter,MsgId);
  isplural:=p<>0;
  if not isplural then
    WriteMsgId (MsgId)
  else begin
    WriteMsgId (copy(MsgId,1,p-1));
    WritePart ('msgid_plural',copy(MsgId,p+1,maxint));
  end;
  p:=pos(PluralSplitter,MsgStr);
  if (p=0) and (not isplural) then
    WritePart ('msgstr',MsgStr)
  else begin
    idx:=0;
    MsgStrCopy := MsgStr;
    while true do begin
      if p<>0 then begin
        WritePart ('msgstr['+IntToStr(idx)+']',copy(MsgStr,1,p-1));
        delete (MsgStr,1,p);
      end else begin
        WritePart ('msgstr['+IntToStr(idx)+']',MsgStr);
        Msgstr := MsgStrCopy;
        break;
      end;
      inc (idx);
      p:=pos(PluralSplitter,MsgStr);
    end;
  end;

  // Write empty line
  StreamWrite (str, sLineBreak);
end;

{ TPoEntryList }

procedure TPoEntryList.Add(entry: TPoEntry);
var
  p:Integer;
  l:TList;
  idx:integer;
  po:TPoEntry;
  searchkey:string;
begin
  searchkey:=GetSearchKey(entry.MsgId);
  if list.Find(searchkey,idx) then begin
    l:=list.Objects[idx] as TList;
    for p:=0 to l.count-1 do begin
      po:=TObject(l.Items[p]) as TPoEntry;
      if po.MsgId=entry.MsgId then
        raise Exception.Create (Format(_('This list of translations cannot handle MsgId duplicates. Please remove the duplicate of "%s".'),[po.MsgId]));
    end;
  end else begin
    l:=TList.Create;
    list.AddObject(searchkey,l);
  end;
  po:=TPoEntry.Create;
  po.Assign (entry);
  l.Add(po);
end;

function TPoEntryList.BasePath: String;
begin
  Result := GetHeaderEntry( PO_HEADER_Poedit_BasePath);
end;

procedure TPoEntryList.Clear;
var
  i,j:integer;
  l:TList;
begin
  for i:=0 to list.count-1 do begin
    l:=list.Objects[i] as TList;
    for j:=0 to l.count-1 do 
      TObject(l.Items[j]).Free;
    l.Free;
  end;
  list.Clear;
  FObsoleteEntries.Clear;
end;

function TPoEntryList.Count: integer;
begin
  Result:=list.Count;
end;

constructor TPoEntryList.Create;
begin
  list:=TStringList.Create;
  list.Duplicates:=dupError;
  list.CaseSensitive:=True;
  list.Sorted:=True;
  FObsoleteEntries:=TStringList.Create;
end;

function TPoEntryList.Delete(MsgId: string): boolean;
var
  p:Integer;
  l:TList;
  idx:integer;
  po:TPoEntry;
begin
  Result:=False;
  if list.Find(GetSearchKey(MsgId),idx) then begin
    l:=list.Objects[idx] as TList;
    for p:=0 to l.count-1 do begin
      po:=TObject(l.Items[p]) as TPoEntry;
      if po.MsgId=MsgId then begin
        po.Free;
        l.Delete (p);
        Result:=True;
        if l.Count=0 then begin
          l.Free;
          list.Delete (idx);
        end;
        exit;
      end;
    end;
  end;
end;

destructor TPoEntryList.Destroy;
begin
  Clear;
  FreeAndNil (FObsoleteEntries);
  FreeAndNil (list);
  inherited;
end;

function TPoEntryList.Find(MsgId: string):TPoEntry;
var
  p:Integer;
  l:TList;
  idx:integer;
begin
  if list.Find(GetSearchKey(MsgId),idx) then begin
    l:=list.Objects[idx] as TList;
    for p:=0 to l.count-1 do begin
      Result:=TObject(l.Items[p]) as TPoEntry;
      if Result.MsgId=MsgId then
        exit;
    end;
  end;
  Result:=nil;
end;

function TPoEntryList.FindFirst: TPoEntry;
var
  l:TList;
begin
  if list.Count=0 then begin
    Result:=nil;
    exit;
  end;
  l:=list.Objects[0] as TList;
  if l.Count=0 then
    raise Exception.Create (_('Internal error in TPoEntryList data structure. Sublist for searchkey was empty.'));
  Result:=TObject(l.Items[0]) as TPoEntry;
end;

function TPoEntryList.FindNext(po: TPoEntry): TPoEntry;
var
  p:Integer;
  l:TList;
  idx:integer;
begin
  Result:=Nil;
  if list.Find(GetSearchKey(po.MsgId),idx) then begin
    l:=list.Objects[idx] as TList;
    p:=l.IndexOf(po);
    if p=-1 then
      raise Exception.Create (_('Error: Specified TPoEntry was not found in list.'));
    if p=l.Count-1 then begin
      if idx=list.Count-1 then begin
        Result:=nil;
      end else begin
        l:=list.Objects[idx+1] as TList;
        if l.Count=0 then
          raise Exception.Create (_('Internal error in TPoEntryList data structure. Sublist for searchkey was empty.'));
        Result:=TObject(l.Items[0]) as TPoEntry;
      end;
    end else
      Result:=TObject(l.Items[p+1]) as TPoEntry;
  end;
end;

function TPoEntryList.GetSearchKey(MsgId: string): string;
var
  p:integer;
begin
  p:=pos(#10,MsgId);
  if p<>0 then begin
    Result:=copy(MsgId,1,p-1);
  end else begin
    Result:=MsgId;
  end;
end;

function TPoEntryList.GetHeaderEntry(const _Label: string): string;
var
  Entry: TPoEntry;
begin
  Result := '';
  Entry :=  Find('');
  if not Assigned(Entry) then
    exit;

  Result := GetPoHeaderEntry(Entry.MsgStr, _Label);
end;

function TPoEntryList.ProjectAndVersion: string;
begin
  Result := GetHeaderEntry(PO_HEADER_PROJECT_ID_VERSION);
end;

(*
function TPoEntryList.Poedit_Language: string;
begin
  Result := GetHeaderEntry( PO_HEADER_POEDIT_LANGUAGE);
end;
*)
function TPoEntryList.Language_New: string;
begin
  Result := GetHeaderEntry( PO_HEADER_LANGUAGE_new);
end;

procedure TPoEntryList.LoadFromFile(filename: string);
var
  tf:TextFile;
  pop:TPoParser;
  pe:TPoEntry;
  Idx: integer;
begin
  FileMode:=fmOpenRead;
  AssignFile (tf,filename);
  Reset (tf);
  try
    Idx := 0;
    pop:=TPoParser.Create;
    try
      while true do begin
        pe:=pop.ReadNextEntry(tf);
        if pe=nil then
          break;
        pe.FIndex := Idx;
        Inc(Idx);
        Add (pe);
      end;
      FObsoleteEntries.AddStrings(pop.ObsoleteEntries);
    finally
      FreeAndNil (pop);
    end;
  finally
    CloseFile (tf);
  end;
end;

type
  TPoEntrySorter = class
  private
    FMaxIdx: integer;
    FLst: TList;
    function doCompare(AIdx1, AIdx2: integer): integer;
    procedure doSwap(AIdx1, AIdx2: integer);
    function GetItems(AIdx: integer): TPoEntry;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Add(Ape: TPoEntry);
    procedure Sort;
    function Count: integer;
    property Items[AIdx: integer]: TPoEntry read GetItems; default;
  end;

function TPoEntrySorter.Count: integer;
begin
  Result := FLst.Count;
end;

constructor TPoEntrySorter.Create;
begin
  inherited Create;
  FLst := TList.Create;
end;

destructor TPoEntrySorter.Destroy;
begin
  FreeAndNil(FLst);
  inherited;
end;

procedure TPoEntrySorter.Add(Ape: TPoEntry);
begin
  if Ape.FIndex > FMaxIdx then
    FMaxIdx := Ape.FIndex;
  Flst.Add(Ape);
end;

procedure TPoEntrySorter.Sort;
var
  i: integer;
  pe: TPoEntry;
begin
  for i := 0 to Flst.Count - 1 do begin
    pe := Flst[i];
    if pe.FIndex = -1 then begin
      Inc(FMaxIdx);
      pe.FIndex := FMaxIdx;
    end;
  end;
  u_dzQuicksort.QuickSort(0, Flst.Count - 1, doCompare, doSwap);
end;

function TPoEntrySorter.doCompare(AIdx1, AIdx2: integer): integer;
var
  pe1: TPoEntry;
  pe2: TPoEntry;
begin
  pe1 := FLst[AIdx1];
  pe2 := FLst[AIdx2];
  Result := CompareValue(pe1.FIndex, pe2.FIndex);
end;

procedure TPoEntrySorter.doSwap(AIdx1, AIdx2: integer);
begin
  FLst.Exchange(AIdx1, AIdx2);
end;

function TPoEntrySorter.GetItems(AIdx: integer): TPoEntry;
begin
  Result := FLst[AIdx];
end;

///<summary>
/// Reads the msgid of an obsolete entry, as TPoParser.AddLine stores it for a live one (with
/// the context, plural forms separated by PluralSplitter).
/// @param Block is the text of the obsolete entry, as in TPoParser.ObsoleteEntries
/// @param MsgId returns the msgid, '' if there is none
/// @returns True if the msgid could be read, False if the #~ lines are no valid entry </summary>
function TryGetObsoleteMsgId(const Block: string; out MsgId: string): Boolean;
var
  Lines: TStringList;
  pop: TPoParser;
  pe: TPoEntry;
  line: string;
  i: Integer;
begin
  Result := False;
  MsgId := '';
  Lines := TStringList.Create;
  pop := TPoParser.Create;
  try
    Lines.Text := Block;
    try
      pe := nil;
      for i := 0 to Lines.Count - 1 do begin
        line := Trim(Lines[i]);
        // '#~|' lines are the previous msgid of the obsolete entry, not the entry itself
        if (Copy(line, 1, 2) = '#~') and (Copy(line, 1, 3) <> '#~|') then begin
          line := Trim(Copy(line, 3, MaxInt));
          if line <> '' then
            pe := pop.AddLine(line);
        end;
      end;
      if pe = nil then
        pe := pop.AddLine('');
      if pe <> nil then begin
        MsgId := pe.MsgId;
        Result := True;
      end;
    except
      on Exception do
        Result := False;
    end;
  finally
    FreeAndNil(pop);
    FreeAndNil(Lines);
  end;
end;

procedure TPoEntryList.SaveToFile ( const xFileName: string;
                                    const xUseGetTextDefaultFormatting: Boolean = False;
                                    const xWidth: integer = 70);
var
  lOutFileStream: TFileStream;
  lPoEntry: TPoEntry;
  i: Integer;
  lSorter: TPoEntrySorter;
  lMsgId: string;
  lWrittenMsgIds: TStringList;
begin
  if (xFileName = '') then
  begin
    raise Exception.Create( _('missing file name'));
  end
  else
  begin
    lOutFileStream := nil;
    lSorter := TPoEntrySorter.Create;
    lWrittenMsgIds := TStringList.Create;
    try
      lWrittenMsgIds.CaseSensitive := True;
      lWrittenMsgIds.Sorted := True;
      lOutFileStream := TFileStream.Create ( xFileName,
                                             fmCreate);
      // Write header
      lPoEntry := Find('');
      if lPoEntry <> nil then
      begin
        lSorter.Add( lPoEntry);
      end;

      // Write the rest
      lPoEntry := FindFirst;
      while lPoEntry <> nil do
      begin
        if lPoEntry.MsgId <> '' then
        begin
          lSorter.Add( lPoEntry);
        end;
        lPoEntry := FindNext( lPoEntry);
      end;

      lSorter.Sort;

      for i := 0 to lSorter.Count - 1 do
      begin
        lPoEntry := lSorter[i];
        if (lPoEntry.MsgId = '') then
        begin
          // always wrap the header
          lPoEntry.WriteToStream( lOutFileStream, 70);
        end
        else
        begin
          lPoEntry.WriteToStream( lOutFileStream,
                                  xWidth);
        end;
      end;

      // The obsolete entries at the end, as GNU gettext writes them. GNU msgfmt and msgcat
      // refuse a msgid that is also a live entry or an earlier obsolete one, so those are left
      // out (as GNU msgmerge drops the obsolete entry when its msgid is used again).
      for i := 0 to FObsoleteEntries.Count - 1 do
      begin
        if TryGetObsoleteMsgId( FObsoleteEntries[i], lMsgId) then
        begin
          if (Find( lMsgId) <> nil) or (lWrittenMsgIds.IndexOf( lMsgId) >= 0) then
            Continue;
          lWrittenMsgIds.Add( lMsgId);
        end;
        StreamWriteln( lOutFileStream, FObsoleteEntries[i]);
        StreamWriteln( lOutFileStream);
      end;

      if xUseGetTextDefaultFormatting then
      begin
        FormatOutputWithMsgCat( lOutFileStream);
      end;

    finally
      FreeAndNil (lOutFileStream);
      FreeAndNil(lWrittenMsgIds);
      FreeAndNil(lSorter);
    end;
  end;
end;

end.
