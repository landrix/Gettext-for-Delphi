@echo off
setlocal

Rem    Usage: compile.cmd [--no-pause]
Rem    --no-pause: do not wait for a key press after the copies, at the end and after an error, e.g.
Rem    for a run from another script. Without it, the window stays open to show the messages.
set NoPause=
:ParseArgs
if "%~1"=="" goto ArgsDone
if /i "%~1"=="--no-pause" (
  set NoPause=1
  shift /1
  goto ParseArgs
)
echo *** Error: Unknown option %1. Usage: compile.cmd [--no-pause] ***
pause
exit /b 1
:ArgsDone

Rem    Source path, do not change
set SourceDir=%~dp0..\..\dxgettext

Rem    additional Path, do not change
set TargetDir=%SourceDir%\..\dxgettext-packages\dxgettext\dxgettext

Rem    Find Inno Setup through its uninstall entry in the registry. Inno Setup 5 is preferred: it is
Rem    the last version whose installers still run on Windows XP. After it the newest version is
Rem    taken; Inno Setup 7 comes as a 64-bit and a 32-bit edition.
set InnoDir=
set InnoName=
for %%N in ("Inno Setup 5" "Inno Setup 7" "Inno Setup 7 (32-bit)" "Inno Setup 6") do if not defined InnoDir call :FindInno %%N
if defined InnoDir goto HaveInno
echo *** Error: Building the installer needs Inno Setup 5, 6 or 7, but none is installed: ***
echo *** no uninstall entry "Inno Setup 5_is1", "Inno Setup 6_is1", "Inno Setup 7_is1" ***
echo *** or "Inno Setup 7 (32-bit)_is1" has an InstallLocation with iscc.exe. ***
if not defined NoPause pause
exit /b 1
:HaveInno
echo Using %InnoName% in %InnoDir%
if not "%InnoName%"=="Inno Setup 5" echo Note: Installers built with this version do not run on Windows XP.

Rem    Find the oldest Delphi from XE (BDS 8.0) on, the version the projects are meant for: the lowest
Rem    BDS version in the registry whose RootDir contains bin\rsvars.bat (see also GExperts'
Rem    buildtools\doGetDelphiPath.cmd). The executables of newer versions may not run on Windows XP
Rem    (those of Delphi 13 do not), and older versions cannot compile the tools.
set BdsVer=0
set DelphiDir=
for %%K in ("HKLM\SOFTWARE\Embarcadero\BDS" "HKLM\SOFTWARE\WOW6432Node\Embarcadero\BDS") do (
  for /f "delims=" %%S in ('reg query %%K 2^>nul') do call :CheckBdsKey "%%S"
)
if defined DelphiDir goto HaveDelphi
echo *** Error: Building the tools needs Delphi XE or later, but none is installed: ***
echo *** no key HKLM\SOFTWARE\[WOW6432Node\]Embarcadero\BDS\* from 8.0 on has a RootDir with bin\rsvars.bat. ***
if not defined NoPause pause
exit /b 1
:HaveDelphi
echo Using Delphi in %DelphiDir% (BDS %BdsVer%.0)

Rem    The project files are for Delphi 11. What older versions need in addition:
Rem    * XE to XE4: their DCC task wants a Boolean for DebugInformation, not the projects' 0.
Rem    * Unit aliases for the units they do not have yet, mapped to the ones that hold what is used
Rem      from them there: System.UITypes (new in XE2), System.Actions (XE3), System.JSON (XE6) and
Rem      System.ImageList (XE8). What is used from System.UITypes is in Controls and Dialogs in XE,
Rem      so it only needs some harmless unit.
Rem    Each alias ends with a semicolon, because XE2 to XE7 append their own aliases without one. The
Rem    semicolons are escaped as hex 3B for MSBuild, which would split the value at them otherwise.
Rem    !Which_Delphi_Version_to_use.txt says how to do the same in the IDE.
set MsBuildExtra=
set Aliases=
if %BdsVer% LEQ 11 set MsBuildExtra=/p:DCC_DebugInformation=false
if %BdsVer% LEQ 8 set Aliases=%Aliases%System.UITypes=Types%%3B
if %BdsVer% LEQ 9 set Aliases=%Aliases%System.Actions=ActnList%%3B
if %BdsVer% LEQ 12 set Aliases=%Aliases%System.JSON=DBXJSON%%3B
if %BdsVer% LEQ 15 set Aliases=%Aliases%System.ImageList=ImgList%%3B
if defined Aliases set MsBuildExtra=%MsBuildExtra% /p:DCC_UnitAlias=%Aliases%

pushd "%SourceDir%"

Rem    Call Batch "rsvars" to set variables (Delphi)
call "%DelphiDir%\bin\rsvars.bat"

Rem    Compile the "dxGetText"-project
Rem    No "call" here: it would expand the percent signs of the escaped semicolons a second time.
Rem    BuildFailed is cleared before, because in a .cmd file "set" resets the error level.
set BuildFailed=
"msbuild.exe" "%SourceDir%\_dxGetText.groupproj" /target:Build /p:config=Release %MsBuildExtra%
if errorlevel 1 set BuildFailed=1

popd

if not defined BuildFailed goto BuildOk
echo *** Error: Building the tools failed, see the messages above. ***
if not defined NoPause pause
exit /b 1
:BuildOk

Rem    Copy the new Files into the release folder. A copy that fails (e.g. a locked target file)
Rem    sets CopyFailed, so that the installer is not built with an old file.
set CopyFailed=
copy "%SourceDir%\output\release\dxgettext.exe"                         "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\ggdxgettext.exe"                       "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\assemble.exe"                    "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\dxgreg.exe"                      "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\ggassemble.exe"                  "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\ggfmt.exe"                       "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\ggmerge.exe"                     "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\extractChangedTranslations.exe"  "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\msgimport.exe"                   "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\msgmergedx.exe"                  "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\msgmergePOT.exe"                 "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\msgmkignore.exe"                 "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\msgremove.exe"                   "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\msgshowheader.exe"               "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\msgsplitTStrings.exe"            "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\msgstripCR.exe"                  "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\ResStringsToPo.exe"              "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\stripifdef.exe"                  "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\tools\translation.exe"                 "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\output\release\gorm\Gorm.exe"                         "%TargetDir%\" || set CopyFailed=1

if not defined NoPause pause

Rem    Copy additional files
copy "%SourceDir%\sample\gnugettext.pas" "%TargetDir%\gnugettext.pas" || set CopyFailed=1
copy "%TargetDir%\gnugettext.pas" "%TargetDir%\example\gnugettext.pas" || set CopyFailed=1

copy "%SourceDir%\languages\languagecodes.pas" "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\languages\languagecodes.po" "%TargetDir%\" || set CopyFailed=1
copy "%SourceDir%\languages\languagecodes.txt" "%TargetDir%\" || set CopyFailed=1

if not defined CopyFailed goto CopyOk
echo *** Error: Copying files into the package failed, see the messages above. ***
if not defined NoPause pause
exit /b 1
:CopyOk

Rem    Build the offline documentation from the SourceForge wiki into docs\wiki (needs Internet
Rem    access). A failed download leaves the previous documentation there, but stops the build.
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0make-docs.ps1" -OutDir "%TargetDir%\docs\wiki"
if not errorlevel 1 goto DocsOk
echo *** Error: Building the documentation from the wiki failed, see the messages above. ***
if not defined NoPause pause
exit /b 1
:DocsOk

"%InnoDir%\iscc.exe" "%~dp0setup.iss"
if not errorlevel 1 goto InstallerOk
echo *** Error: Building the installer failed, see the messages above. ***
if not defined NoPause pause
exit /b 1
:InstallerOk

if not defined NoPause pause

goto :eof

:CheckBdsKey
Rem    %1 is a registry key like HKEY_LOCAL_MACHINE\SOFTWARE\Embarcadero\BDS\37.0
set BdsMajor=
for /f "delims=." %%M in ("%~nx1") do set /a BdsMajor=%%M
if not defined BdsMajor goto :eof
if %BdsMajor% LSS 8 goto :eof
if defined DelphiDir if %BdsMajor% GEQ %BdsVer% goto :eof
call :ReadRegDir "%~1" RootDir bin\rsvars.bat
if not defined RegDir goto :eof
set BdsVer=%BdsMajor%
set "DelphiDir=%RegDir%"
goto :eof

:FindInno
Rem    %1 is the name of an Inno Setup edition such as "Inno Setup 5". Looks for its uninstall entry
Rem    in both registry views and for the current user only.
for %%K in ("HKLM\SOFTWARE" "HKLM\SOFTWARE\WOW6432Node" "HKCU\SOFTWARE") do call :CheckInnoKey "%%~K\Microsoft\Windows\CurrentVersion\Uninstall\%~1_is1"
if defined InnoDir set "InnoName=%~1"
goto :eof

:CheckInnoKey
Rem    %1 is the uninstall key of an Inno Setup version
if defined InnoDir goto :eof
call :ReadRegDir "%~1" InstallLocation iscc.exe
if defined RegDir set "InnoDir=%RegDir%"
goto :eof

:ReadRegDir
Rem    sets RegDir to the directory in value %2 of registry key %1 (without a trailing backslash),
Rem    or clears it if there is no such value or the directory does not contain the file %3
set RegDir=
for /f "skip=2 tokens=2,*" %%A in ('reg query "%~1" /v %2 2^>nul') do set "RegDir=%%B"
if not defined RegDir goto :eof
if "%RegDir:~-1%"=="\" set "RegDir=%RegDir:~0,-1%"
if not exist "%RegDir%\%~3" set RegDir=
goto :eof
