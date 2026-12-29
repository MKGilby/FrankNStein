{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSPlay1Map;

{$mode delphi}{$H+}

interface

uses
  SysUtils,
  FNSDevice, FNSProf, FNSSpring, FNSMonster, FNSJsonMap, FNSMeter, FNSLever;

type
  { TPlay1Map }

  TPlay1Map = class
  private
    fMap: TJSONMap;
    fDevice: TDevice;
    fSprings: TSprings;
    fProf: TProf;
    fMonsters: TMonsters;
    fMeter: TMeter;
    fLever: TLever;
    procedure MoveEx(ADeltaTime: Double);
  public
    constructor Create(AMapNo: Integer);
    destructor Destroy; override;

    procedure Draw;
    procedure Move(ADeltaTime: Double);
    function Run: Integer;
  end;

implementation

uses
  raylib, FNSShared, FNSEngine, FNSFont;

{ TPlay1Map }

constructor TPlay1Map.Create(AMapNo: Integer);
var
  I: Integer;
begin
  inherited Create;
  fSprings := TSprings.Create;
  fMap := TJSONMap.Create(AMapNo, fSprings, False);
  fDevice := TDevice.Create(fMap);

  case fMap.GameVersion of
    gvOriginal: fMeter := TOriginalMeter.Create;
    gvRebooted: fMeter := TRebootedMeter.Create;
  end;

  fProf := TProf.Create(fMap.TileMap, fDevice, fMeter, fSprings);
  fMonsters := TMonsters.Create;
  for I := 0 to fMap.MonsterCount - 1 do
    fMonsters.AddMonster(fMap.MonsterData[I]);

  fLever := TLever.Create(fMap, 25 * 8, 2 * 8);
end;

destructor TPlay1Map.Destroy;
begin
  FreeAndNil(fLever);
  FreeAndNil(fMeter);
  FreeAndNil(fMonsters);
  FreeAndNil(fProf);
  FreeAndNil(fDevice);
  FreeAndNil(fMap);
  FreeAndNil(fSprings);
  inherited Destroy;
end;

procedure TPlay1Map.Draw;
begin
  fMap.Draw;
  fDevice.Draw;
  fMeter.Draw;
  fLever.Draw;
  fSprings.Draw;
  fMonsters.Draw;
  fProf.Draw;
end;

procedure TPlay1Map.Move(ADeltaTime: Double);
begin
  if ADeltaTime <= MIN_LAG then
  begin
    while ADeltaTime > MAX_TIME_SLICE do
    begin
      MoveEx(MAX_TIME_SLICE);
      ADeltaTime := ADeltaTime - MAX_TIME_SLICE;
    end;
    if ADeltaTime > 0.0 then
      MoveEx(ADeltaTime);
  end;
end;

procedure TPlay1Map.MoveEx(ADeltaTime: Double);
begin
  fSprings.Move(ADeltaTime);
  case fProf.Move(ADeltaTime) of
    pmrNone: ;
    pmrPickedUpLastPiece: fLever.Arm;
    pmrBesideLever: fLever.Push;
  end;
  fDevice.Move(ADeltaTime);
  fMonsters.Move(ADeltaTime);
  fMeter.Move(ADeltaTime);
  if fLever.Move(ADeltaTime) = lmrFinished then
    fDevice.StartAnimateMonster;
end;

function TPlay1Map.Run: Integer;
var
  Paused: Boolean;
  Dt: Double;
  {$IFDEF DEBUG}
  I, J: Integer;
  {$ENDIF}
begin
  Result := RES_NONE;
  Paused := False;

  repeat
    Dt := Engine.DeltaTime;
    if not Paused then
      Move(Dt);

    Engine.BeginLogicalFrame(MakeColor(0, 0, 0, 255));

      Draw;
      MM.Fonts['Lime'].OutText(Format('%.3d', [Engine.CurrentFPS]), 0, 0, mjLeft);

      if Paused then
      begin
        Engine.DrawBar(76, 84, 104, 20, MakeColor(0, 0, 0, 180));
        MM.Fonts['Yellow'].OutText('PAUSED', LOGICAL_WINDOW_WIDTH div 2, 90, mjCenter);
      end;

      {$IFDEF DEBUG}
      if IsKeyDown(KEY_A) then
      begin
        Engine.DrawBar(0, 0, LOGICAL_WINDOW_WIDTH, LOGICAL_WINDOW_HEIGHT - 24, MakeColor(0, 0, 0, 160));
        for I := 0 to MAP_WIDTH_IN_BLOCKS - 1 do
          for J := 0 to MAP_HEIGHT_IN_BLOCKS - 1 do
            MM.Fonts['MeterShadow'].OutText(IntToHex(fMap.TileMap[I, J], 2), I * 8, J * 8, mjLeft);
      end;
      {$ENDIF}

    Engine.EndLogicalFrame;

    if Engine.IsPausePressed then
      Paused := not Paused;

    if Engine.IsBackPressed then
      Result := RES_BACK
    else if Engine.ShouldTerminate then
      Result := RES_TERMINATE;
  until Result <> RES_NONE;
end;

end.
