@echo off
call ..\work\setenv.bat
if not exist ..\release\ (mkdir ..\release)
if not exist ..\release\x86 (mkdir ..\release\x86)
copy ..\copyright.txt ..\release\x86
copy ..\license.txt ..\release\x86
copy ..\README-SDL.txt ..\release\x86
copy *.pak ..\release\x86
rem The target dir can be set in Lazarus Project Settings.
%LAZDIR%\lazbuild --build-mode=Release_x86 FrankNStein.lpi
