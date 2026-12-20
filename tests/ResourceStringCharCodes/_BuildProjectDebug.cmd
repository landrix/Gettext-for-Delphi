@echo off
Rem Builds the DUnit test project with Delphi 10.2 Tokyo.
Rem The version is pinned on purpose: rsvars.bat on the PATH may well belong to a
Rem different Delphi installation. Set RSVARS to override the location.
setlocal
if not "%RSVARS%"=="" goto :haversvars
set RSVARS=C:\Delphi\10.2\bin\rsvars.bat
if exist "%RSVARS%" goto :haversvars
set RSVARS=%ProgramFiles(x86)%\Embarcadero\Studio\19.0\bin\rsvars.bat
if exist "%RSVARS%" goto :haversvars
goto :nodelphi

:haversvars
if not exist "%RSVARS%" goto :nodelphi
call "%RSVARS%"
if "%1"=="" (set MSBuildConfig=Debug) else (set MSBuildConfig=%1)
msbuild "%~dp0src\ResourceStringCharCodesTest.dproj" /target:Build /p:config=%MSBuildConfig% /p:Platform=Win32
if errorlevel 1 exit /b 1
exit /b 0

:nodelphi
echo ERROR: rsvars.bat of Delphi 10.2 Tokyo not found at
echo        %RSVARS%
echo        Set the RSVARS environment variable to its full path.
exit /b 1
