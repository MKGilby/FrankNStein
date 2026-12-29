@echo off
call ..\work\setenv.bat
if not exist ..\release\ (mkdir ..\release)
if not exist ..\release\x64 (mkdir ..\release\x64)
copy ..\copyright.txt ..\release\x64
copy ..\license.txt ..\release\x64
copy ..\README-SDL.txt ..\release\x64
copy *.dll ..\release\x64
copy *.pak ..\release\x64
rem The target dir can be set in Lazarus Project Settings.
%LAZDIR%\lazbuild --build-mode=Release FrankNStein.lpi
