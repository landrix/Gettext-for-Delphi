; To compile this script, get My Inno Setup Extensions at http://www.wintax.nl/isx/

#include "ModifyPath.iss"

[Setup]
AppName=GNU Gettext for Delphi and C++ Builder
AppVerName=GNU Gettext for Delphi and C++ Builder 1.3.0
AppPublisherURL=http://dybdahl.dk/dxgettext/
AppSupportURL=http://dybdahl.dk/dxgettext/
AppUpdatesURL=http://dybdahl.dk/dxgettext/
DefaultDirName={pf}\dxgettext
DefaultGroupName=GNU Gettext for Delphi and C++ Builder
AllowNoIcons=true
AppCopyright=This software is given under several licenses, please see license.txt
OutputBaseFilename=dxgettext
Compression=bzip
; at the end of the installation, tells running programs (Explorer) that the PATH has changed, so
; that no restart is needed
ChangesEnvironment=yes

[Files]
Source: dxgettext\*; DestDir: {app}; Flags: ignoreversion
Source: dxgettext\delphi5\*; DestDir: {app}\delphi5; Flags: ignoreversion
; docs\wiki is built from the SourceForge wiki by make-docs.ps1, which compile.cmd calls
Source: dxgettext\docs\wiki\*; DestDir: {app}\docs\wiki; Excludes: ".make-docs"; Flags: ignoreversion
Source: dxgettext\docs\wiki\images\*; DestDir: {app}\docs\wiki\images; Flags: ignoreversion skipifsourcedoesntexist
Source: dxgettext\example\*; DestDir: {app}\example; Flags: ignoreversion
Source: dxgettext\example\cppbuilder\*; DestDir: {app}\example\cppbuilder; Flags: ignoreversion
Source: dxgettext\example\ngettext\*; DestDir: {app}\example\ngettext; Flags: ignoreversion
Source: dxgettext\example\ngettext\locale\de\LC_MESSAGES\*; DestDir: {app}\example\ngettext\locale\de\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\ngettext\locale\fr\LC_MESSAGES\*; DestDir: {app}\example\ngettext\locale\fr\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\ngettext\locale\pl\LC_MESSAGES\*; DestDir: {app}\example\ngettext\locale\pl\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\locale\da_DK\LC_MESSAGES\*; DestDir: {app}\example\locale\da_DK\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\locale\de\LC_MESSAGES\*; DestDir: {app}\example\locale\de\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\locale\et\LC_MESSAGES\*; DestDir: {app}\example\locale\et\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\locale\fi\LC_MESSAGES\*; DestDir: {app}\example\locale\fi\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\locale\fr\LC_MESSAGES\*; DestDir: {app}\example\locale\fr\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\locale\hr\LC_MESSAGES\*; DestDir: {app}\example\locale\hr\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\locale\nl\LC_MESSAGES\*; DestDir: {app}\example\locale\nl\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\locale\no\LC_MESSAGES\*; DestDir: {app}\example\locale\no\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\locale\sv\LC_MESSAGES\*; DestDir: {app}\example\locale\sv\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\locale\ja\LC_MESSAGES\*; DestDir: {app}\example\locale\ja\LC_MESSAGES; Flags: ignoreversion
Source: dxgettext\example\TNTSample\*; DestDir: {app}\example\TNTSample; Flags: ignoreversion
Source: dxgettext\freepascal\*; DestDir: {app}\freepascal; Flags: ignoreversion
Source: dxgettext\locale\de\LC_MESSAGES\*; DestDir: {app}\locale\de\LC_MESSAGES; Components: german; Flags: ignoreversion
Source: dxgettext\media\earth.ico; DestDir: {app}\media; Flags: ignoreversion
; NOTE: Don't use "Flags: ignoreversion" on any shared system files

[INI]
Filename: {app}\Homepage of GNU Gettext for Delphi and C++ Builder.url; Section: InternetShortcut; Key: URL; String: http://dybdahl.dk/dxgettext/
Filename: {app}\Documentation.url; Section: InternetShortcut; Key: URL; String: https://sourceforge.net/p/dxgettext/wiki/
Filename: {userdesktop}\GNU Gettext for Delphi and C++ Builder documentation.url; Section: InternetShortcut; Key: URL; String: https://sourceforge.net/p/dxgettext/wiki/; Tasks: DesktopIcons

[Icons]
Name: {group}\Documentation\C++ Builder notes; Filename: {app}\CPPBUILDER.txt
Name: {group}\Documentation\Changelog; Filename: {app}\CHANGELOG.txt
Name: {group}\Documentation\Homepage of GNU gettext for Delphi and C++ Builder; Filename: {app}\Homepage of GNU Gettext for Delphi and C++ Builder.url
Name: {group}\Documentation\License; Filename: {app}\LICENSE.txt
Name: {group}\Documentation\Manual (html); Filename: {app}\docs\wiki\index.html
Name: {group}\Documentation\Release notes; Filename: {app}\RELEASENOTES.txt
Name: {group}\GnuGettext.pas; Filename: {app}\gnugettext.pas
Name: {group}\Gorm; Filename: {app}\gorm.exe
Name: {group}\Ports\Delphi 5 files; Filename: {app}\delphi5\
Name: {group}\Ports\FreePascal files; Filename: {app}\freepascal\
Name: {group}\LanguageCodes\LanguageCodes.txt; Filename: {app}\LanguageCodes.txt
Name: {group}\LanguageCodes\LanguageCodes.pas; Filename: {app}\LanguageCodes.pas
Name: {group}\LanguageCodes\LanguageCodes.po; Filename: {app}\LanguageCodes.po
Name: {group}\Repair user interface integration system-wide; Filename: {app}\dxgreg.exe; IconFilename: {app}\media\earth.ico; IconIndex: 0
Name: {group}\Repair user interface integration for current user; Filename: {app}\dxgreg.exe; IconFilename: {app}\media\earth.ico; IconIndex: 0; Parameters: --reset-user
Name: {group}\Uninstall GNU Gettext for Delphi and C++ Builder; Filename: {uninstallexe}

[InstallDelete]
; the manual of older versions (html, pdf, doc, sxw, docbook), replaced by docs\wiki
Type: filesandordirs; Name: {app}\docs\html
Type: files; Name: {app}\docs\manual.*
Type: files; Name: {group}\Documentation\Manual (pdf).lnk
; the Danish user interface of older versions, no longer maintained
Type: filesandordirs; Name: {app}\locale\da
; the German user interface, if it is no longer wanted
Type: filesandordirs; Name: {app}\locale\de; Components: not german

[UninstallDelete]
Type: files; Name: {app}\ggassemble.url

[Run]
Filename: {app}\dxgreg.exe; WorkingDir: {app}; Description: Registering shell extensions; Tasks: DesktopIntegrate

[Components]
Name: main; Description: Programs, runtime units and documentation; Types: full compact custom; Flags: fixed
Name: german; Description: German user interface of the tools; Types: full

[Tasks]
Name: DesktopIntegrate; Description: Integrate into desktop environment
Name: SetPath; Description: Modify path (required to make it work! Programs that are already running must be restarted to see it)
Name: DesktopIcons; Description: Create icon on desktop

[Code]
procedure CurStepChanged(CurStep: TSetupStep);
var
  group:string;
begin
  case CurStep of
    ssPostInstall:
      begin
        group:=ExpandConstant('{group}\');
        DeleteFile (group+'Languagecodes.txt');
        DeleteFile (group+'Reset user shell extensions to system default.lnk');
        DeleteFile (group+'LanguageCodes.txt.lnk');
        DeleteFile (group+'LanguageCodes.po.lnk');
        DeleteFile (group+'LanguageCodes.pas.lnk');
        DeleteFile (group+'Homepage of GNU gettext for Delphi and C++ Builder.lnk');
        DeleteFile (group+'License.lnk');
        DeleteFile (group+'Delphi 5 files.lnk');
        DeleteFile (group+'Release notes.lnk');
        DeleteFile (group+'Documentation (PDF).lnk');
        DeleteFile (group+'Documentation.lnk');
        DeleteFile (group+'C++ Builder notes.lnk');
        DeleteFile (group+'Changelog.lnk');
        DeleteFile (group+'Register shell extensions.lnk');
        if IsTaskSelected('SetPath') then begin
          case ModifyPath('{app}', pmAddToBeginning + pmAddOnlyIfDirExists, psAllUsers) of
            mpMissingRights:      MsgBox('User has insufficent rights to modify path environment variable in registry.' + #13#10 + #13#10 +
                                  'Please log on as adminstrator and re-run this installation wizard', mbError, MB_OK);
            mpAutoexecNoWriteacc: MsgBox('Autoexec.bat can not be rewritten - possibly because it is write protected.', mbError, MB_OK);
          end;
        end;
      end;
  end;
end; // procedure CurStepChanged

const
  SystemEnvironmentKey = 'SYSTEM\CurrentControlSet\Control\Session Manager\Environment';

// Returns Path without the entries that are Dir (also with a trailing backslash or in quotes, and
// in any case), and leaves the other entries exactly as they are, also empty ones. Unlike
// ModifyPath, which splits and joins the whole value and so drops quotes and empty entries.
// Changed returns whether an entry was removed.
function RemoveDirFromPath(Path, Dir: string; var Changed: Boolean): string;
var
  Rest, Entry: string;
  p: Integer;
  IsLast, IsFirst: Boolean;
begin
  Dir := Uppercase(RemoveBackslashUnlessRoot(Dir));
  Result := '';
  Rest := Path;
  IsFirst := True;
  Changed := False;
  repeat
    p := Pos(';', Rest);
    IsLast := p = 0;
    if IsLast then
      Entry := Rest
    else begin
      Entry := Copy(Rest, 1, p - 1);
      Delete(Rest, 1, p);
    end;
    if Uppercase(RemoveBackslashUnlessRoot(Trim(RemoveQuotes(Trim(Entry))))) = Dir then
      Changed := True
    else begin
      if IsFirst then
        Result := Entry
      else
        Result := Result + ';' + Entry;
      IsFirst := False;
    end;
  until IsLast;
end; // function RemoveDirFromPath

// Removes Dir from the system PATH. Writes nothing if Dir is not in it.
procedure RemoveFromSystemPath(Dir: string);
var
  Path: string;
  Changed: Boolean;
begin
  if not RegQueryStringValue(HKEY_LOCAL_MACHINE, SystemEnvironmentKey, 'Path', Path) then
    Exit;
  Path := RemoveDirFromPath(Path, Dir, Changed);
  // RegWriteStringValue keeps the type REG_EXPAND_SZ of the existing value
  if Changed then
    RegWriteStringValue(HKEY_LOCAL_MACHINE, SystemEnvironmentKey, 'Path', Path);
end; // procedure RemoveFromSystemPath

procedure CurUninstallStepChanged(CurUninstallStep: TUninstallStep);
begin
  // Remove the installation folder from the PATH again, whether the task SetPath added it or not:
  // the installed programs are gone, even if the folder remains because it holds other files.
  if CurUninstallStep = usPostUninstall then
    RemoveFromSystemPath(ExpandConstant('{app}'));
end; // procedure CurUninstallStepChanged

[UninstallRun]
Filename: {app}\dxgreg.exe; Parameters: --uninstall; WorkingDir: {app}
