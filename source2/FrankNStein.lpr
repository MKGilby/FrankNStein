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

function GetVersionString: string;
var
  PV: TProgramVersion;
begin
  if GetProgramVersion(PV) then
  begin
    if PV.Revision = 0 then
      Result := Format('%d.%d build %d', [PV.Major, PV.Minor, PV.Build])
    else
      Result := Format('%d.%d.%d build %d', [PV.Major, PV.Minor, PV.Revision, PV.Build]);
  end
  else
    Result := '2.0 dev';
end;

{$R *.res}

var
  App: TMain;
begin
  App := TMain.Create(GetVersionString, BDATE);
  try
    App.Run;
  finally
    App.Free;
  end;
end.
