{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSMain;

{$mode delphi}{$H+}

interface

uses
  SysUtils;

type
  { TMain }

  TMain = class
  public
    constructor Create(const AVersion, ABuildDate: string);
    destructor Destroy; override;
    procedure Run;
  end;

implementation

uses
  FNSLog, FNSAssetPaths, FNSEngine, FNSShared, FNSStartScreen;

{ TMain }

constructor TMain.Create(const AVersion, ABuildDate: string);
var
  Title: string;
begin
  inherited Create;
  Randomize;

  {$IFDEF DEBUG}
  Log.MinLevel := llAll;
  Assets.AddDirectory('..' + PathDelim + 'data');
  Assets.AddDirectory('data');
  {$ELSE}
  Log.MinLevel := llStatus;
  Assets.AddDirectory('data');
  Assets.AddDirectory('..' + PathDelim + 'data');
  Assets.AddDirectory('.');
  {$ENDIF}

  Title := Format('Frank N Stein Refurbished V%s (%s)',
    [AVersion, StringReplace(ABuildDate, '/', '.', [rfReplaceAll])]);

  Engine := TGameEngine.Create(
    WINDOW_WIDTH,
    WINDOW_HEIGHT,
    LOGICAL_WINDOW_WIDTH,
    LOGICAL_WINDOW_HEIGHT,
    Title,
    60
  );

  LoadAssets;
end;

destructor TMain.Destroy;
begin
  FreeAssets;
  FreeAndNil(Engine);
  inherited Destroy;
end;

procedure TMain.Run;
var
  Res: Integer;
  StartScreen: TStartScreen;
begin
  StartScreen := TStartScreen.Create;
  try
    Res := StartScreen.Run;
  finally
    StartScreen.Free;
  end;

  if Res = RES_SUCCESS then
    Log.LogStatus('StartScreen confirmed (next step: SlotSelector)', 'FNSMain');
end;

end.
