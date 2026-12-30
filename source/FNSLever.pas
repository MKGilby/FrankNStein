{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSLever;

{$mode delphi}{$H+}

interface

uses
  SysUtils, FNSAnimation, FNSJsonMap;

type
  TLeverMoveRes = (lmrNone, lmrFinished);
  TLeverState = (lsIdle, lsArmed, lsPushing, lsFinished);

  { TLever }

  TLever = class
  private
    fState: TLeverState;
    fPhase: Double;
    fX: Integer;
    fY: Integer;
    fAnimation: TAnimation;
  public
    constructor Create(AMap: TJSONMap; AX, AY: Integer);
    destructor Destroy; override;

    procedure Draw;
    function Move(ADeltaTime: Double): TLeverMoveRes;
    procedure Arm;
    procedure Push;

    property X: Integer read fX;
    property Y: Integer read fY;
  end;

implementation

uses
  FNSShared;

{ TLever }

constructor TLever.Create(AMap: TJSONMap; AX, AY: Integer);
begin
  inherited Create;
  fX := AX;
  fY := AY;
  AMap.TileMap[fX div 8, fY div 8 + 1] := TILE_LEVER;
  fState := lsIdle;
  fPhase := 0.0;
  fAnimation := MM.SpawnAnimation('Lever');
end;

destructor TLever.Destroy;
begin
  FreeAndNil(fAnimation);
  inherited Destroy;
end;

procedure TLever.Draw;
var
  FrameIdx: Integer;
begin
  case fState of
    lsIdle:
      fAnimation.Draw(fX, fY, 0);
    lsArmed:
      if (Trunc(fPhase * 4.0) mod 2) = 0 then
        fAnimation.Draw(fX, fY, 1)
      else
        fAnimation.Draw(fX, fY, 0);
    lsPushing:
      begin
        FrameIdx := 1 + Trunc(fPhase * 5.0);
        if FrameIdx > 6 then FrameIdx := 6;
        fAnimation.Draw(fX, fY, FrameIdx);
      end;
    lsFinished:
      fAnimation.Draw(fX, fY, 6);
  end;
end;

function TLever.Move(ADeltaTime: Double): TLeverMoveRes;
begin
  Result := lmrNone;
  case fState of
    lsIdle: ;
    lsArmed:
      fPhase := fPhase + ADeltaTime;
    lsPushing:
      begin
        fPhase := fPhase + ADeltaTime;
        if fPhase >= 1.0 then
        begin
          fState := lsFinished;
          Result := lmrFinished;
        end;
      end;
    lsFinished: ;
  end;
end;

procedure TLever.Arm;
begin
  if fState = lsIdle then
  begin
    fState := lsArmed;
    fPhase := 0.0;
  end;
end;

procedure TLever.Push;
begin
  if fState = lsArmed then
  begin
    fState := lsPushing;
    fPhase := 0.0;
  end;
end;

end.
