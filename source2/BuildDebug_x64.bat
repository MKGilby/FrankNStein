@echo off
call ..\work\setenv.bat
%LAZDIR%\lazbuild.exe --build-mode=Debug FrankNStein.lpi
