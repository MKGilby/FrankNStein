@echo off
setlocal
set PAKFILE=%~dp0FrankNStein.pak
set DATADIR=%~dp0..\data

if exist "%PAKFILE%" del "%PAKFILE%"
powershell -NoProfile -Command "Add-Type -AssemblyName System.IO.Compression.FileSystem; [System.IO.Compression.ZipFile]::CreateFromDirectory('%DATADIR%', '%PAKFILE%', [System.IO.Compression.CompressionLevel]::Optimal, $false)"

if %errorlevel% equ 0 (
  echo Created %PAKFILE% successfully.
) else (
  echo Failed to create %PAKFILE%.
)
endlocal
