unit xgettexttools;
(**************************************************************)
(*                                                            *)
(*  (C) Copyright by Lars B. Dybdahl and Jens Berke           *)
(*  E-mail: Lars@dybdahl.dk, phone +45 70201241               *)
(*  You may distribute and modify this file as you wish       *)
(*  for free                                                  *)
(*                                                            *)
(*  See http://dybdahl.dk/dxgettext/ for more information     *)
(*                                                            *)
(**************************************************************)

interface

uses
  {$ifdef MSWINDOWS}
  Windows,
  {$endif}
  Classes;

{$ifdef MSWINDOWS}
var
  DefCP:integer=CP_ACP;
{$endif}

  function ConvertWhitespaceToSpaces(const s:string):string;
  function is_identifier(const ws:string):boolean;
  function poscode (const substr,line:string):integer;
  function StreamReadln (s:TStream; var line:string; utf8:boolean):boolean; // Returns false if end of line
  function measureindent(const s: string): word;
  function scope2comment(sl: TStrings; const name: string): string;
  function RemoveFilenameSpaces (const s:string):string;
  function WindowsPathDelim2LinuxPathDelim (const path:string):string;
  function IsDirective(const directive, line: string): boolean;
  function FormatOutputWithMsgCat( xFileStream: TFileStream): Boolean;
  ///<summary>
  /// @returns True if MsgCatExe, which FormatOutputWithMsgCat runs, can be found (see
  ///          TryFindMsgCat) </summary>
  function IsMsgCatAvailable: Boolean;
  ///<summary>
  /// Looks for a msgcat.exe: a path must name an existing file, a name alone is searched in
  /// the program's directory and then in the directories of the PATH. Not in the current
  /// directory, which may be that of a .po file from someone else, nor in the system
  /// directories. '.exe' is added to a name without an extension.
  /// @param Exe is a name or a full path
  /// @param FullPath returns the full path of the file found
  /// @returns True if it was found </summary>
  function TryFindMsgCat(const _Exe: string; out _FullPath: string): Boolean;
  ///<summary>
  /// Checks that a program works as GNU msgcat for FormatFileWithMsgCat: it formats a small
  /// test file in the temp directory and must write a .po file. (--version is no use: the
  /// msgcat.exe of buildtools crashes with it when its output is redirected.)
  /// @param Exe is the program, a name or a full path
  /// @param Error returns why it does not work, '' if it does
  /// @returns True if it works </summary>
  function CheckMsgCatWorks(const _Exe: string; out _Error: string): Boolean;
  ///<summary>
  /// Formats a .po file as the GNU gettext tools write it, with MsgCatExe. Unlike
  /// FormatOutputWithMsgCat it raises no exception: if msgcat cannot be run, fails, or writes
  /// something with other entries or translations than the file (e.g. because MsgCatExe is
  /// another program), the file is left as it is. msgcat works on a copy in the temp
  /// directory (the old Windows builds get their arguments in ANSI), and the file is replaced
  /// atomically.
  /// @param Filename is the file
  /// @param Error returns why it failed, '' on success
  /// @returns True if the file was formatted </summary>
  function FormatFileWithMsgCat(const _Filename: string; out _Error: string): Boolean;

var
  ///<summary> The GNU msgcat that FormatOutputWithMsgCat runs: a name or a full path </summary>
  MsgCatExe: string = 'msgcat.exe';

implementation

uses
  SysUtils, gnugettext, IOUtils, ConsoleAppHandler, poparser;

function TryFindMsgCat(const _Exe: string; out _FullPath: string): Boolean;
var
  Buffer: array[0..MAX_PATH] of Char;
  FilePart: PChar;
  Len: DWORD;
  SearchDirs: string;
begin
  _FullPath := '';
  if ExtractFilePath(_Exe) = '' then
    // not SearchPath's own order, which has the current directory
    SearchDirs := ExtractFileDir(ParamStr(0)) + ';' + GetEnvironmentVariable('PATH')
  else
    SearchDirs := '';
  if SearchDirs <> '' then
    Len := SearchPath(PChar(SearchDirs), PChar(_Exe), '.exe', Length(Buffer), Buffer, FilePart)
  else
    Len := SearchPath(nil, PChar(_Exe), '.exe', Length(Buffer), Buffer, FilePart);
  // 0: not found; Length(Buffer) or more: the path does not fit into the buffer, which is not
  // filled then (ExecConsoleApp's has the same size, so it would not find it either)
  Result := (Len > 0) and (Len < DWORD(Length(Buffer)));
  if Result then begin
    // SearchPath also finds directories
    Result := FileExists(Buffer) and not DirectoryExists(Buffer);
    if Result then
      _FullPath := Buffer;
  end;
end;

// Runs msgcat to format the .po file _Source into _Dest. Raises no exception.
function RunMsgCat(const _Exe, _Source, _Dest: string; out _Error: string): Boolean;
var
  Output: TStringList;
  Res: Integer;
begin
  Result := False;
  _Error := '';
  Output := TStringList.Create;
  try
    try
      Res := ExecConsoleApp(_Exe, Format('--force-po -o "%s" "%s"', [_Dest, _Source]), Output, nil);
      if Res = 0 then
        Result := True
      else
        // msgcat writes its messages to stderr, which ExecConsoleApp does not capture
        _Error := Format(_('%s ended with exit code %d.'), [_Exe, Res]);
    except
      on e: Exception do
        _Error := e.Message;
    end;
  finally
    FreeAndNil(Output);
  end;
end;

// True if the .po files _Original and _Formatted have the same entries with the same
// translations, fuzzy flags and number of obsolete entries, i.e. _Formatted is only formatted
// differently. Raises no exception.
function SamePoContent(const _Original, _Formatted, _Exe: string; out _Error: string): Boolean;
var
  Orig, Formatted: TPoEntryList;
  pe, pf: TPoEntry;
begin
  Result := False;
  _Error := '';
  Orig := TPoEntryList.Create;
  Formatted := TPoEntryList.Create;
  try
    try
      Orig.LoadFromFile(_Original);
      Formatted.LoadFromFile(_Formatted);
      if (Formatted.Count <> Orig.Count)
        or (Formatted.ObsoleteEntries.Count <> Orig.ObsoleteEntries.Count) then begin
        _Error := Format(_('%s wrote %d entries instead of %d.'),
          [_Exe, Formatted.Count, Orig.Count]);
        Exit;
      end;
      pe := Orig.FindFirst;
      while pe <> nil do begin
        pf := Formatted.Find(pe.MsgId);
        if (pf = nil) or (pf.MsgStr <> pe.MsgStr) or (pf.Fuzzy <> pe.Fuzzy) then begin
          _Error := Format(_('%s changed the entry "%s".'), [_Exe, pe.MsgId]);
          Exit;
        end;
        pe := Orig.FindNext(pe);
      end;
      Result := True;
    except
      on e: Exception do
        _Error := Format(_('The output of %s cannot be read: %s'), [_Exe, e.Message]);
    end;
  finally
    FreeAndNil(Formatted);
    FreeAndNil(Orig);
  end;
end;

function CheckMsgCatWorks(const _Exe: string; out _Error: string): Boolean;
const
  // long enough to be wrapped, so the output differs from the input
  TestText = 'This text is longer than the line width of seventy-nine characters, so msgcat wraps it.';
var
  Source, Dest, Text: string;
  sl: TStringList;
begin
  Result := False;
  Source := TPath.GetTempFileName;
  Dest := TPath.GetTempFileName;
  sl := TStringList.Create;
  try
    sl.Add('msgid ""');
    sl.Add('msgstr "Content-Type: text/plain; charset=UTF-8\n"');
    sl.Add('');
    sl.Add('msgid "' + TestText + '"');
    sl.Add('msgstr "Translation"');
    sl.SaveToFile(Source);
    sl.Clear;
    if not RunMsgCat(_Exe, Source, Dest, _Error) then
      Exit;
    // the translation must still be there
    if not SamePoContent(Source, Dest, _Exe, _Error) then
      Exit;
    sl.LoadFromFile(Dest);
    Text := sl.Text;
    // wrapped: msgid "" with the text in the following lines
    Result := (Pos('msgid ""' + sLineBreak + '"This text is longer', Text) > 0)
      or (Pos('msgid ""'#10'"This text is longer', Text) > 0);
    if not Result then
      _Error := Format(_('%s did not write the expected .po file.'), [_Exe]);
  finally
    FreeAndNil(sl);
    DeleteFile(Source);
    DeleteFile(Dest);
  end;
end;

function FormatFileWithMsgCat(const _Filename: string; out _Error: string): Boolean;
var
  Source, Dest, Replacement, Exe: string;
begin
  Result := False;
  _Error := '';
  Source := TPath.GetTempFileName;
  Dest := TPath.GetTempFileName;
  Replacement := '';
  try
    // msgcat works on a copy, since it may not be able to open the file under its own name
    if not CopyFile(PChar(_Filename), PChar(Source), False) then begin
      _Error := SysErrorMessage(GetLastError);
      Exit;
    end;
    // with the full path, so that ExecConsoleApp does not search the current directory
    if not TryFindMsgCat(MsgCatExe, Exe) then begin
      _Error := Format(_('%s was not found.'), [MsgCatExe]);
      Exit;
    end;
    if not RunMsgCat(Exe, Source, Dest, _Error) then
      Exit;
    if not SamePoContent(Source, Dest, Exe, _Error) then
      Exit;
    // Next to the file first, then replaced in one step: if anything fails, the file is
    // unchanged.
    Replacement := _Filename + '.msgcat.tmp';
    if not CopyFile(PChar(Dest), PChar(Replacement), False)
      or not MoveFileEx(PChar(Replacement), PChar(_Filename), MOVEFILE_REPLACE_EXISTING) then begin
      _Error := SysErrorMessage(GetLastError);
      Exit;
    end;
    Replacement := '';
    Result := True;
  finally
    DeleteFile(Source);
    DeleteFile(Dest);
    if Replacement <> '' then
      DeleteFile(Replacement);
  end;
end;

function IsMsgCatAvailable: Boolean;
var
  FullPath: string;
begin
  Result := TryFindMsgCat(MsgCatExe, FullPath);
end;

function measureindent(const s: string): word;
// Returns number of spaces this line used to indent this line
begin
  Result := 0;
  while (copy(s, Result + 1, 1) = ' ') do
    inc(Result);
end;

function WindowsPathDelim2LinuxPathDelim (const path:string):string;
var
  i:integer;
begin
  Result:=path;
  for i:=1 to length(Result) do
    if Result[i]='\' then
      Result[i]:='/';
end;

function ConvertWhitespaceToSpaces (const s:string):string;
var
  i:integer;
begin
  Result:=s;
  for i:=1 to length(Result) do
    if Result[i]<=#32 then
      Result[i]:=' ';
end;

function is_identifier(const ws:string):boolean;
var
  i:integer;
  s:ansistring;
begin
  if ws='' then begin
    Result:=False;
    exit;
  end;

  s:=UTF8Encode(ws);
  Result:=s[1] in ['a'..'z','A'..'Z','_'];
  if Result then begin
    for i:=2 to length(s) do begin
      Result:=Result and (s[i] in ['a'..'z','A'..'Z','_','0'..'9']);
      if not Result then
        break;
    end;
  end;
end;

function poscode (const substr,line:string):integer;
// Same as pos(), but ignores everything inside strings
var
  i:integer;
  ssl:integer;
  quotemode:boolean;
begin
  Result:=0;
  if pos(substr, line) = 0 then Exit;  //if not found at all, do not do the expensive "copy" check!

  ssl:=length(substr);
  quotemode:=False;
  for i:=1 to length(line)-ssl+1 do begin
    if line[i]='''' then
      quotemode:=not quotemode;
    if (not quotemode) and (copy(line,i,ssl)=substr) then begin
      Result:=i;
      exit;
    end;
  end;
end;

function RemoveFilenameSpaces (const s:string):string;
var
  i:integer;
begin
  Result:=s;
  for i:=1 to length(Result) do begin
    if Result[i]=' ' then Result[i]:='_';
  end;
end;

function StreamReadln (s:TStream; var line:string; utf8:boolean):boolean; // Returns false if end of line. reads single-bytes and converts these.
var
  c:ansichar;
  aline:rawbytestring;
begin
  Assert (s<>nil,_('StreamReadln requires the stream to be not nil.'));
  Assert (utf8,'This parameter must be set to true in order to use this function');
  Result:=True;
  aline:='';
  while true do begin
    if s.Read(c,1)=0 then begin
      Result:=False;
      break;
    end;
    if c=#10 then begin
      break;
    end;
    if c<>#13 then
      aline:=aline+c;
  end;
  line:=string(utf8string(aline));
end;

function scope2comment(sl: TStrings; const name: string): string;
// Converts a list of strings to a single-line comment, the names separated by two dots, e.g.
// 'Form1..Panel1..Caption'. Empty strings (indentation levels without a name, e.g. the lines of
// a value that starts on a line of its own) are skipped.
var
  i: integer;
begin
  Result := '';
  for i := 0 to sl.Count - 1 do begin
    if sl.Strings[i] = '' then
      continue;
    if Result <> '' then Result := Result + '..';
    Result := Result + sl.Strings[i];
  end;
  if Result <> '' then Result := Result + '..';
  Result := Result + name;
end;

function IsDirective(const directive, line: String): boolean;
begin
  Result := pos (directive, lowerCase (copy (line, 1, length(directive)))) = 1;
end;

function FormatOutputWithMsgCat( xFileStream: TFileStream): Boolean;
var
  lCommand: String;
  lRes: Integer;
  lAppOutput: TStringList;
  lTempFileSource, lTempFileDest: String;
  lTempFileStream: TFileStream;
  lExe: string;
begin
  Result := False;

  if Assigned( xFileStream) then
  begin
    lTempFileSource := TPath.GetTempFileName;
    lTempFileDest   := TPath.GetTempFileName;
    try
      lTempFileStream := nil;
      try
        lTempFileStream := TFileStream.Create( lTempFileSource,
                                               fmCreate);
        lTempFileStream.CopyFrom( xFileStream, 0);
      finally
        FreeAndNil( lTempFileStream);
      end;

      //*** use msgcat to format the po file according to the gettext tools
      lCommand := Format( '--force-po -o "%s" "%s"',
                          [ lTempFileDest,
                            lTempFileSource]);

      lAppOutput := nil;
      try
        lAppOutput := TStringList.Create;

        // with the full path, so that ExecConsoleApp does not search the current directory
        if not TryFindMsgCat(MsgCatExe, lExe) then
          raise EInOutError.CreateFmt('Could not find file %s', [MsgCatExe]);
        lRes := ExecConsoleApp( lExe,
                                lCommand,
                                lAppOutput,
                                nil);
        if (lRes = 0) then
        begin
          lTempFileStream := nil;
          try
            lTempFileStream := TFileStream.Create( lTempFileDest,
                                                   fmOpenRead);

            xFileStream.Size := 0;

            xFileStream.CopyFrom( lTempFileStream, 0);
          finally
            FreeAndNil( lTempFileStream);
          end;

          Result := True;
        end;
      finally
        FreeAndNil( lAppOutput);
      end;
    finally
      DeleteFile( lTempFileSource);
      DeleteFile( lTempFileDest);
    end;
  end;
end;

end.
