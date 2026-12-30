{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSMeter;

{$mode delphi}{$H+}

interface

uses
  SysUtils, FNSAnimation, FNSFont;

type
  { TMeter }

  TMeter = class
  protected
    fCurrentValue: Double;
  public
    constructor Create;
    procedure Move(AElapsedTime: Double);
    procedure Refill(ATime: Double);
    procedure Draw; virtual; abstract;

    property CurrentValue: Double read fCurrentValue;
  end;

  { TOriginalMeter }

  TOriginalMeter = class(TMeter)
  private
    fFront: TAnimation;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Draw; override;
  end;

  { TRebootedMeter }

  TRebootedMeter = class(TMeter)
  private
    fFont: TBitmapFont;
    fShadowFont: TBitmapFont;
  public
    constructor Create;
    procedure Draw; override;
  end;

implementation

uses
  FNSShared, FNSEngine;

const
  METER_LEFT = 21 * 8;
  METER_TOP = 0;
  MAX_TIME = 180.0;

{ TMeter }

constructor TMeter.Create;
begin
  inherited Create;
  fCurrentValue := MAX_TIME / 2.0;
end;

procedure TMeter.Move(AElapsedTime: Double);
begin
  if fCurrentValue > 0.0 then
  begin
    fCurrentValue := fCurrentValue - AElapsedTime;
    if fCurrentValue < 0.0 then
      fCurrentValue := 0.0;
  end;
end;

procedure TMeter.Refill(ATime: Double);
begin
  fCurrentValue := fCurrentValue + ATime;
  if fCurrentValue > MAX_TIME then
    fCurrentValue := MAX_TIME;
end;

{ TOriginalMeter }

constructor TOriginalMeter.Create;
begin
  inherited Create;
  fFront := MM.SpawnAnimation('Meter');
end;

destructor TOriginalMeter.Destroy;
begin
  FreeAndNil(fFront);
  inherited Destroy;
end;

procedure TOriginalMeter.Draw;
const
  PI_RAD = Pi / 180.0;
  C1 = 32;
  C2 = 64;
var
  X, Y: Integer;
  AngleDeg: Double;
begin
  AngleDeg := fCurrentValue * 88.0 / 180.0 + 136.0;
  X := Round(Sin(AngleDeg * PI_RAD) * 12.0);
  Y := Round(Cos(AngleDeg * PI_RAD) * 10.0);

  Engine.DrawLineColor(METER_LEFT + 12, METER_TOP + 14, METER_LEFT + 12 + X, METER_TOP + 14 + Y, MakeColor(C2, C2, C2));
  Engine.DrawLineColor(METER_LEFT + 11, METER_TOP + 14, METER_LEFT + 11 + X, METER_TOP + 14 + Y, MakeColor(C1, C1, C1));
  Engine.DrawLineColor(METER_LEFT + 12, METER_TOP + 13, METER_LEFT + 12 + X, METER_TOP + 13 + Y, MakeColor(C2, C2, C2));
  Engine.DrawLineColor(METER_LEFT + 11, METER_TOP + 13, METER_LEFT + 11 + X, METER_TOP + 13 + Y, MakeColor(C1, C1, C1));

  fFront.Draw(METER_LEFT, METER_TOP);
end;

{ TRebootedMeter }

constructor TRebootedMeter.Create;
begin
  inherited Create;
  fFont := MM.Fonts['Meter'];
  fShadowFont := MM.Fonts['MeterShadow'];
end;

procedure TRebootedMeter.Draw;
var
  Secs: Integer;
  Txt: string;
begin
  Secs := Trunc(fCurrentValue);
  Txt := Format('%d:%.2d', [Secs div 60, Secs mod 60]);
  fShadowFont.OutText(Txt, METER_LEFT + 12, METER_TOP + 5, mjCenter);
  fFont.OutText(Txt, METER_LEFT + 11, METER_TOP + 4, mjCenter);
end;

end.
