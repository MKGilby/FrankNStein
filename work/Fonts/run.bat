@echo off
echo This script creates font file from font image.
call ..\setenv.bat
%WORKTOOLSDIR%\fontbuild2 data\cs_font.png cs_font.png -charset "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-@.#2f',:!?#80#81#82#83)(_" -colorkey -json
%WORKTOOLSDIR%\fontbuild2 data\meterfont.png meterfont.png -charset "0123456789:" -colorkey -json
for %%i in (*.png) do %WORKTOOLSDIR%\pngout %%i %WORKDATADIR%\%%i /y /f0
del *.png
copy *.json %WORKDATADIR% /Y
del *.json
