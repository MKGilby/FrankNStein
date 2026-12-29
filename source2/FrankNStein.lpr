{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

program FrankNStein;

{$mode delphi}{$H+}
{$ifndef DEBUG}{$apptype GUI}{$endif}

uses
  SysUtils,
  FileInfo,
  {$IFDEF WINDOWS}winpeimagereader,{$ENDIF}
  {$IFDEF LINUX}elfreader,{$ENDIF}
  FNSMain;

const
  BDATE = {$i %DATE%};
  BETA = true;

function GetVersionString: string;
var
  PV: TProgramVersion;s:string;
begin
  if GetProgramVersion(PV) then
  begin
    if BETA then s:='beta ' else s:='';
    if PV.Revision = 0 then
      Result := Format('%d.%d %sbuild %d', [PV.Major, PV.Minor, s, PV.Build])
    else
      Result := Format('%d.%d.%d %sbuild %d', [PV.Major, PV.Minor, PV.Revision, s, PV.Build]);
  end
  else
    Result := '2.0 dev';
end;

{$R *.res}

begin
  with TMain.Create(GetVersionString, BDATE) do
    try
      Run
    finally
      Free;
    end;
end.
