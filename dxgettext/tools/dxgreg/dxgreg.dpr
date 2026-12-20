program dxgreg;

uses
  gnugettext in '..\..\sample\gnugettext.pas',
  Windows,
  ShellAPI,
  Registry,
  SysUtils,
  Classes,
  appconsts in '..\..\dxgettext\appconsts.pas';

{$R dxgreg.res}
{$R icons.res}
// the manifest (asInvoker), see dxgreg_manifest.rc
{$R dxgreg_manifest.res}

var
  apppath:string;
  // the parameters
  ResetUserOnly:boolean = False;
  UninstallOnly:boolean = False;
  Elevated:boolean = False;
  TestRegistry:string = '';

function RegOpenC (reg:TRegistry;subkey:string):boolean;
begin
  if reg.CurrentPath<>'' then
    reg.CloseKey;
  Result:=reg.OpenKey(subkey,false);
end;

procedure ResetUser;
var
  reg:TRegistry;
  s:string;
begin
  reg:=TRegistry.Create;
  try
    reg.RootKey:=HKEY_CURRENT_USER;
    s:='Software\Microsoft\Windows\CurrentVersion\Explorer\FileExts\.po';
    if reg.KeyExists(s) then
      reg.DeleteKey(s);
    s:='Software\Microsoft\Windows\CurrentVersion\Explorer\FileExts\.mo';
    if reg.KeyExists(s) then
      reg.DeleteKey(s);
  finally
    FreeAndNil (reg);
  end;
end;

procedure UnInstallFileType (typename:string);
var
  reg:TRegistry;
  keynames:TStringList;
  i:integer;
  s:string;
begin
  reg:=TRegistry.Create;
  try
    reg.RootKey:=HKEY_CLASSES_ROOT;
    if RegOpenC (reg,typename+'\Shell') then begin
      keynames:=TStringList.Create;
      try
        reg.GetKeyNames(keynames);
        for i:=0 to keynames.Count-1 do begin
          s:=typename+'\Shell\'+keynames.Strings[i]+'\Command';
          if RegOpenC(reg,s) then begin
            s:=reg.ReadString('');
            s:=uppercase(copy(s,2,length(apppath)));
            if s=uppercase(apppath) then begin
              reg.CloseKey;
              s:=typename+'\Shell\'+keynames.Strings[i];
              reg.DeleteKey(s);
            end;
          end;
        end;
      finally
        FreeAndNil (keynames);
      end;
    end;
    if reg.CurrentPath<>'' then
      reg.CloseKey;
  finally
    FreeAndNil (reg);
  end;
end;

procedure UnInstallExt (ext:string);
var
  reg:TRegistry;
  typename:string;
begin
  reg:=TRegistry.Create;
  try
    reg.RootKey:=HKEY_CLASSES_ROOT;
    if RegOpenC (reg,ext) then begin
      typename:=reg.ReadString('');
      if typename<>'' then
        UnInstallFileType (typename);
    end;
    if reg.CurrentPath<>'' then
      reg.CloseKey;
  finally
    FreeAndNil (reg);
  end;
end;

procedure UnInstall;
var
  reg:TRegistry;
begin
  reg:=TRegistry.Create;
  try
    reg.RootKey:=HKEY_CLASSES_ROOT;

    UnInstallExt ('.po');
    UnInstallExt ('.mo');
    UnInstallExt ('.exe');
    UnInstallExt ('.dll');
    UnInstallExt ('.ocx');
    UnInstallExt ('.bpl');
    UnInstallFileType ('Folder');
  finally
    FreeAndNil (reg);
  end;
end;

procedure RegOpen (reg:TRegistry;subkey:string);
begin
  if reg.CurrentPath<>'' then
    reg.CloseKey;
  if not reg.OpenKey(subkey,true) then
    raise Exception.Create(Format(_('Could not open or create subkey %s.'),['HKEY_CLASSES_ROOT\'+subkey]));
end;

procedure Install;
var
  typename:string;
  reg:TRegistry;
begin
  reg:=TRegistry.Create;
  try
    reg.RootKey:=HKEY_CLASSES_ROOT;

    // PO files
    RegOpen (reg,'.po');
    typename:=reg.ReadString('');
    if typename='' then begin
      typename:='PO file';
      reg.WriteString('',typename);
    end;
    RegOpen (reg,typename);
    reg.WriteString('','PO file');
    RegOpen (reg,typename+'\DefaultIcon');
    reg.WriteString('',paramstr(0)+',2');
    RegOpen (reg,typename+'\Shell\Merge template\Command');
    reg.WriteString('','"'+apppath+'ggmerge.exe" "%1"');
    RegOpen (reg,typename+'\Shell\Compile to mo file\Command');
    reg.WriteString('','"'+apppath+'ggfmt.exe" msgfmt.exe "%1" .mo');

    // Compiled translations
    RegOpen (reg,'.mo');
    typename:=reg.ReadString('');
    if typename='' then begin
      typename:='MO file';
      reg.WriteString('',typename);
    end;
    RegOpen (reg,typename);
    reg.WriteString('','MO file');
    RegOpen (reg,typename+'\DefaultIcon');
    reg.WriteString('',paramstr(0)+',1');
    RegOpen (reg,typename+'\Shell\Decompile to po file\Command');
    reg.WriteString('','"'+apppath+'ggfmt.exe" msgunfmt.exe "%1" .po');

    // Program files
    RegOpen (reg,'.exe');
    typename:=reg.ReadString('');
    if typename='' then
      raise Exception.Create (_('This Windows installation is corrupt - .exe extension is not associated with anything.'));
    RegOpen (reg,typename+'\Shell\Embed translations\Command');
    reg.WriteString('','"'+apppath+'ggassemble.exe" "%1"');
    RegOpen (reg,typename+'\Shell\Extract strings\Command');
    reg.WriteString('','"'+apppath+'ggdxgettext.exe" "%1"');

    // Dynamic Link Libraries
    RegOpen (reg,'.dll');
    typename:=reg.ReadString('');
    if typename='' then begin
      typename:='dllfile';
      reg.WriteString('',typename);
    end;
    RegOpen (reg,typename);
    reg.WriteString('',_('Dynamic Link Library'));
    RegOpen (reg,typename+'\Shell\Embed translations\Command');
    reg.WriteString('','"'+apppath+'ggassemble.exe" "%1"');
    RegOpen (reg,typename+'\Shell\Extract strings\Command');
    reg.WriteString('','"'+apppath+'ggdxgettext.exe" "%1"');

    // OCX files
    RegOpen (reg,'.ocx');
    typename:=reg.ReadString('');
    if typename='' then begin
      typename:='ocxfile';
      reg.WriteString('',typename);
    end;
    RegOpen (reg,typename);
    reg.WriteString('',_('OCX Dynamic Link Library'));
    RegOpen (reg,typename+'\Shell\Embed translations\Command');
    reg.WriteString('','"'+apppath+'ggassemble.exe" "%1"');
    RegOpen (reg,typename+'\Shell\Extract strings\Command');
    reg.WriteString('','"'+apppath+'ggdxgettext.exe" "%1"');

    // Borland Package Libraries
    RegOpen (reg,'.bpl');
    typename:=reg.ReadString('');
    if typename='' then begin
      typename:='bplfile';
      reg.WriteString('',typename);
    end;
    RegOpen (reg,typename);
    reg.WriteString('',_('Borland Package Library'));
    RegOpen (reg,typename+'\Shell\Embed translations\Command');
    reg.WriteString('','"'+apppath+'ggassemble.exe" "%1"');
    RegOpen (reg,typename+'\Shell\Extract strings\Command');
    reg.WriteString('','"'+apppath+'ggdxgettext.exe" "%1"');

    // File folder
    RegOpen (reg,'Folder\shell\Extract translations to template\Command');
    reg.WriteString('','"'+apppath+'ggdxgettext.exe" "%1"');
    reg.CloseKey;
  finally
    FreeAndNil (reg);
  end;
end;

procedure ParseParams;
// --reset-user: only removes the current user's own choices for .po and .mo files
// --uninstall: only removes the integration
// --elevated: this is the elevated instance that RunElevated started
// --test-registry=<key>: for tests only, uses HKEY_CURRENT_USER\<key>\Classes as
//   HKEY_CLASSES_ROOT and HKEY_CURRENT_USER\<key>\User as HKEY_CURRENT_USER, does not elevate and
//   shows no message boxes (the exit code is 1 after an error)
var
  i:integer;
  s:string;
begin
  for i:=1 to ParamCount do begin
    s:=ParamStr(i);
    if s='--reset-user' then
      ResetUserOnly:=True
    else if s='--uninstall' then
      UninstallOnly:=True
    else if s='--elevated' then
      Elevated:=True
    else if copy(s,1,16)='--test-registry=' then begin
      // an empty key would mean the real registry
      if copy(s,17,maxint)='' then
        raise Exception.Create(_('--test-registry= needs a registry key.'));
      TestRegistry:=copy(s,17,maxint);
    end else
      raise Exception.Create(Format(_('Unknown parameter %s.'),[s]));
  end;
  if ResetUserOnly and UninstallOnly then
    raise Exception.Create(_('--reset-user and --uninstall cannot be combined.'));
end;

function IsElevated:boolean;
// True if the process runs elevated, or on a Windows without UAC (before Vista), where
// GetTokenInformation does not know TokenElevation
var
  Token:THandle;
  Elevation:DWORD;
  Len:DWORD;
begin
  Result:=True;
  if not OpenProcessToken(GetCurrentProcess,TOKEN_QUERY,Token) then
    exit;
  try
    if GetTokenInformation(Token,TokenElevation,@Elevation,SizeOf(Elevation),Len) then
      Result:=Elevation<>0;
  finally
    CloseHandle(Token);
  end;
end;

function RunElevated:integer;
// Starts this program again elevated, with the same parameters and --elevated, waits for it and
// returns its exit code. Writing to HKEY_CLASSES_ROOT needs administrator rights, since most of
// the keys there are in HKEY_LOCAL_MACHINE\Software\Classes.
var
  sei:TShellExecuteInfoW;
  Params:string;
  i:integer;
  Code, Error:DWORD;
begin
  Params:='';
  for i:=1 to ParamCount do
    Params:=Params+'"'+ParamStr(i)+'" ';
  Params:=Params+'--elevated';
  FillChar(sei,SizeOf(sei),0);
  sei.cbSize:=SizeOf(sei);
  sei.fMask:=SEE_MASK_NOCLOSEPROCESS;
  sei.lpVerb:='runas';
  sei.lpFile:=PWideChar(ParamStr(0));
  sei.lpParameters:=PWideChar(Params);
  sei.nShow:=SW_SHOWNORMAL;
  if not ShellExecuteExW(@sei) then begin
    // e.g. the user refused the elevation (ERROR_CANCELLED); read the error before _(), whose
    // first call loads the translation and can change it
    Error:=GetLastError;
    raise Exception.Create(Format(
      _('Changing the desktop integration needs administrator rights: %s'),
      [SysErrorMessage(Error)]));
  end;
  try
    WaitForSingleObject(sei.hProcess,INFINITE);
    if not GetExitCodeProcess(sei.hProcess,Code) then
      Code:=1;
  finally
    CloseHandle(sei.hProcess);
  end;
  Result:=Code;
end;

procedure UseTestRegistry(const Key:string);
// Maps HKEY_CLASSES_ROOT and HKEY_CURRENT_USER of this process to subkeys of
// HKEY_CURRENT_USER\<Key>, see --test-registry.
var
  ClassesKey, UserKey:HKEY;

  procedure Check(Res:Longint;const What:string);
  begin
    // for tests only, so not translated
    if Res<>ERROR_SUCCESS then
      raise Exception.Create(What+': '+SysErrorMessage(Res));
  end;

begin
  Check(RegCreateKeyEx(HKEY_CURRENT_USER,PChar(Key+'\Classes'),0,nil,0,KEY_ALL_ACCESS,nil,
    ClassesKey,nil),'HKEY_CURRENT_USER\'+Key+'\Classes');
  try
    Check(RegCreateKeyEx(HKEY_CURRENT_USER,PChar(Key+'\User'),0,nil,0,KEY_ALL_ACCESS,nil,UserKey,
      nil),'HKEY_CURRENT_USER\'+Key+'\User');
    try
      // the system keeps its own handles, so these can be closed afterwards
      Check(RegOverridePredefKey(HKEY_CLASSES_ROOT,ClassesKey),
        'RegOverridePredefKey(HKEY_CLASSES_ROOT)');
      Check(RegOverridePredefKey(HKEY_CURRENT_USER,UserKey),
        'RegOverridePredefKey(HKEY_CURRENT_USER)');
    finally
      RegCloseKey(UserKey);
    end;
  finally
    RegCloseKey(ClassesKey);
  end;
end;

procedure ShowMessageBox(const Text:string;Flags:UINT);
begin
  if TestRegistry='' then
    MessageBoxW(0,PWideChar(Text),PWideChar(Format(_('GNU gettext %s'),[version])),Flags);
end;

begin
  TextDomain ('dxgettext');
  AddDomainForResourceString('delphi');
  apppath:=extractfilepath(paramstr(0));

  try
    ParseParams;
    if TestRegistry<>'' then
      UseTestRegistry(TestRegistry)
    else if not ResetUserOnly and not Elevated and not IsElevated then begin
      // Before, it raised an exception at the first key in HKEY_LOCAL_MACHINE\Software\Classes,
      // e.g. when started from the start menu as a normal user.
      ExitCode:=RunElevated;
      exit;
    end;

    if ResetUserOnly then begin
      ResetUser;
    end else begin
      UnInstall;
      if not UninstallOnly then begin
        Install;
        ShowMessageBox(_('The applications have now been integrated into your desktop.'),MB_OK);
      end;
    end;
  except
    on e:Exception do begin
      ExitCode:=1;
      ShowMessageBox(e.Message,MB_OK or MB_ICONERROR);
    end;
  end;
end.
