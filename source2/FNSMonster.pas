{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSMonster;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Generics.Collections, FNSJsonMap, FNSAnimation;

type
  { TMonster }

  TMonster = class
  private
    fX: Double;
    fY: Integer;
    fMin: Integer;
    fMax: Integer;
    fDir: Integer;   // -1 / 0 / +1
    fSpeed: Double;  // pixels / sec
    fAnimLeft: TAnimation;
    fAnimRight: TAnimation;
  public
    constructor Create(const AMonsterData: TMonsterData);
    destructor Destroy; override;

    procedure Move(ADeltaTime: Double);
    procedure Draw;
    procedure RestartAtRight;
  end;

  { TMonsters }

  TMonsters = class(TObjectList<TMonster>)
  public
    constructor Create;
    procedure AddMonster(const AMonsterData: TMonsterData);
    procedure Move(ADeltaTime: Double); reintroduce;
    procedure Draw;
  end;

implementation

uses
  FNSShared;

{ TMonster }

constructor TMonster.Create(const AMonsterData: TMonsterData);
begin
  inherited Create;
  fX := AMonsterData.StartX;
  fY := AMonsterData.Row * 8;
  fMin := AMonsterData.Left;
  fMax := AMonsterData.Right;
  if AMonsterData.Speed > 0 then
    fDir := 1
  else if AMonsterData.Speed < 0 then
    fDir := -1
  else
    fDir := 0;
  fSpeed := Abs(AMonsterData.Speed);

  fAnimLeft := MM.SpawnAnimation(Format('Mons%.2dLeft', [AMonsterData.AnimationIndex]));
  fAnimRight := MM.SpawnAnimation(Format('Mons%.2dRight', [AMonsterData.AnimationIndex]));
end;

destructor TMonster.Destroy;
begin
  FreeAndNil(fAnimRight);
  FreeAndNil(fAnimLeft);
  inherited Destroy;
end;

procedure TMonster.Move(ADeltaTime: Double);
var
  Dist: Double;
begin
  fAnimLeft.Animate(ADeltaTime);
  fAnimRight.Animate(ADeltaTime);

  if (fDir <> 0) and (fMax > fMin) then
  begin
    Dist := ADeltaTime * fSpeed;
    while Dist > 0.0 do
    begin
      if fDir > 0 then
      begin
        if fX + Dist >= fMax then
        begin
          Dist := Dist - (fMax - fX);
          fX := fMax;
          fDir := -1;
        end
        else
        begin
          fX := fX + Dist;
          Dist := 0.0;
        end;
      end
      else
      begin
        if fX - Dist < fMin then
        begin
          Dist := Dist - (fX - fMin);
          fX := fMin;
          fDir := 1;
        end
        else
        begin
          fX := fX - Dist;
          Dist := 0.0;
        end;
      end;
    end;
  end;
end;

procedure TMonster.Draw;
begin
  if fDir >= 0 then
    fAnimRight.Draw(Trunc(fX), fY)
  else
    fAnimLeft.Draw(Trunc(fX), fY);
end;

procedure TMonster.RestartAtRight;
begin
  fX := fMax;
  fDir := -1;
end;

{ TMonsters }

constructor TMonsters.Create;
begin
  inherited Create(True);
end;

procedure TMonsters.AddMonster(const AMonsterData: TMonsterData);
begin
  Add(TMonster.Create(AMonsterData));
end;

procedure TMonsters.Move(ADeltaTime: Double);
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    Items[I].Move(ADeltaTime);
end;

procedure TMonsters.Draw;
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    Items[I].Draw;
end;

end.
