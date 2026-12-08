@echo off
setlocal
cd /d "%~dp0"
set CSC=%WINDIR%\Microsoft.NET\Framework64\v4.0.30319\csc.exe
if not exist "%CSC%" set CSC=%WINDIR%\Microsoft.NET\Framework\v4.0.30319\csc.exe
if not exist "%CSC%" (
  echo .NET Framework 4 compiler not found.
  pause
  exit /b 1
)
if not exist "out" mkdir out
"%CSC%" /nologo /target:winexe /optimize+ /codepage:65001 /out:out\DWG2PDF.exe /r:System.dll /r:System.Core.dll /r:System.Drawing.dll /r:System.Windows.Forms.dll /win32icon:app.ico /resource:logo.png,logo.png /resource:Plugin.cs,Plugin.cs /resource:DWG2PDF_BATCH_NonDestructive_v10.lsp,v10.lsp /resource:p2p_launcher_support.lsp,support.lsp Program.cs Fast.cs Cover.cs
if errorlevel 1 (
  echo BUILD FAILED
  pause
  exit /b 1
)
echo OK: %CD%\out\DWG2PDF.exe
pause
