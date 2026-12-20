unit consoleoutput;
(**************************************************************)
(*                                                            *)
(*  (C) Copyright by Lars B. Dybdahl                          *)
(*  E-mail: Lars@dybdahl.dk, phone +45 70201241               *)
(*  You may distribute and modify this file as you wish       *)
(*  for free                                                  *)
(*                                                            *)
(*  See http://dxgettext.po.dk/ for more information          *)
(*                                                            *)
(**************************************************************)

interface

///<summary>
/// Writes a text to the standard output. If that is a console, the text is written with
/// WriteConsoleW, so that translated messages show all their characters (only with Delphi 2009
/// and later, whose strings are Unicode). If it is redirected to a file or a pipe, System.Write
/// writes it in the ANSI code page.
/// @param ws is the text to write </summary>
procedure Write (const ws:string);

///<summary>
/// Writes a text and a line break to the standard output, see Write.
/// @param ws is the text to write, '' for only the line break </summary>
procedure Writeln (const ws:string='');



implementation

{$ifdef MSWINDOWS}
uses
  windows;

var
  // the standard output handle, determined at the first call
  StdOut: THandle = 0;
  StdOutChecked: Boolean = False;
  // whether the standard output may be a console: GetConsoleMode succeeds, or it is a character
  // device (GetConsoleMode needs read access, which a console handle opened for writing only
  // lacks). NUL is a character device too, but WriteConsoleW fails on it.
  StdOutMayBeConsole: Boolean = False;

{$ifdef UNICODE}
function WriteToConsole(const ws:string):Integer;
// Writes ws with WriteConsoleW, also if that takes several calls, and returns the number of
// characters written, which is less than Length(ws) if it failed.
var
  p: PWideChar;
  Rest, Written: DWORD;
begin
  Result := 0;
  p := PWideChar(ws);
  Rest := Length(ws);
  while Rest > 0 do begin
    if not WriteConsoleW(StdOut, p, Rest, Written, nil) or (Written = 0) then
      Exit;
    Inc(p, Written);
    Dec(Rest, Written);
    Inc(Result, Written);
  end;
end;
{$endif}

procedure Write(const ws:string);
var
  Mode: DWORD;
{$ifdef UNICODE}
  Done: Integer;
{$endif}
begin
  if not StdOutChecked then begin
    StdOut := GetStdHandle(STD_OUTPUT_HANDLE);
    // Before, any language but English was written to CONOUT$, the console window itself, so
    // "dxgettext ... > log.txt" left the file empty. Now only a standard output that is a console
    // gets WriteConsoleW.
    StdOutMayBeConsole := (StdOut <> 0) and (StdOut <> INVALID_HANDLE_VALUE)
      and (GetConsoleMode(StdOut, Mode) or (GetFileType(StdOut) = FILE_TYPE_CHAR));
    StdOutChecked := True;
  end;
{$ifdef UNICODE}
  if StdOutMayBeConsole then begin
    Done := WriteToConsole(ws);
    if Done = Length(ws) then
      Exit;
    if Done = 0 then
      // not a console, e.g. NUL: do not try again
      StdOutMayBeConsole := False;
    // the rest as for a redirected standard output
    System.Write(Copy(ws, Done + 1, MaxInt));
    Exit;
  end;
{$endif}
  // redirected to a file or a pipe
  System.Write(ws);
end;
{$else}
procedure Write(const ws:string);
begin
  System.Write(ws);
end;
{$endif}

procedure Writeln (const ws:string='');
begin
  Write(ws+sLinebreak);
end;

end.
