{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSProf;

{$mode delphi}{$H+}

interface

uses
  SysUtils, FNSAnimation, FNSJsonMap, FNSDevice, FNSSpring, FNSMeter;

type
  TPlayerMoveRes = (pmrNone, pmrPickedUpLastPiece, pmrBesideLever);
  TProfState = (
    psIdle,
    psFalling,
    psJumping,
    psSliding,
    psSlidingDown,
    psShockingOriginal,
    psShockingRebooted,
    psShockedRegenerating
  );

  { TProf }

  TProf = class
  private
    fX: Double;
    fY: Double;
    fDirX: Integer;
    fRemainingDistance: Double;
    fRemainingTime: Double;
    fAnimLeft: TAnimation;
    fAnimRight: TAnimation;
    fSlideLeft: TAnimation;
    fSlideRight: TAnimation;
    fSlideDown: TAnimation;
    fShockingLeft: TAnimation;
    fShockingRight: TAnimation;
    fMap: TTileMap;      // non-owning
    fState: TProfState;
    fDevice: TDevice;    // non-owning
    fMeter: TMeter;      // non-owning
    fSprings: TSprings;  // non-owning
    fTempSpring: TSpring;
  public
    constructor Create(AMap: TTileMap; ADevice: TDevice; AMeter: TMeter; ASprings: TSprings);
    destructor Destroy; override;

    procedure Draw;
    function Move(AElapsedTime: Double): TPlayerMoveRes;
  end;

implementation

uses
  FNSShared;

const
  SPEED_X = 32.0;          // pixels / sec
  SPEED_Y = 64.0;          // pixels / sec
  MUD_SPEED_FACTOR = 0.5;
  JUMP_HEIGHT = 32.0;      // pixels
  ICE_SLIDE_DISTANCE = 8.0;  // pixels
  POLE_SLIDE_DISTANCE = 8.0; // pixels
  SHOCKING_TIME = 2.0;       // secs
  SHOCK_RECOVER_TIME = 2.0;  // secs
  SHOCK_TIME_REFILL = 60.0;  // secs

{ TProf }

constructor TProf.Create(AMap: TTileMap; ADevice: TDevice; AMeter: TMeter; ASprings: TSprings);
begin
  inherited Create;
  fAnimLeft := MM.SpawnAnimation('ProfLeft');
  fAnimRight := MM.SpawnAnimation('ProfRight');
  fSlideLeft := MM.SpawnAnimation('ProfSlideLeft');
  fSlideRight := MM.SpawnAnimation('ProfSlideRight');
  fSlideDown := MM.SpawnAnimation('ProfSlideDown');
  fShockingLeft := MM.SpawnAnimation('ShockingLeft');
  fShockingRight := MM.SpawnAnimation('ShockingRight');

  fX := 3 * 8;
  fY := 2 * 8;
  fDirX := 1;
  fRemainingDistance := 0.0;
  fRemainingTime := 0.0;
  fState := psIdle;
  fMap := AMap;
  fDevice := ADevice;
  fMeter := AMeter;
  fSprings := ASprings;
  fTempSpring := nil;
end;

destructor TProf.Destroy;
begin
  FreeAndNil(fShockingRight);
  FreeAndNil(fShockingLeft);
  FreeAndNil(fSlideDown);
  FreeAndNil(fSlideRight);
  FreeAndNil(fSlideLeft);
  FreeAndNil(fAnimRight);
  FreeAndNil(fAnimLeft);
  inherited Destroy;
end;

procedure TProf.Draw;
var
  X, Y, FrameIdx: Integer;
begin
  X := Trunc(fX);
  Y := Trunc(fY);
  if Assigned(fTempSpring) then
    Inc(Y);

  case fState of
    psSliding:
      begin
        FrameIdx := (X div 2) and 7;
        if fDirX = 1 then
          fSlideRight.Draw(X - 1, Y, FrameIdx)
        else
          fSlideLeft.Draw(X - 1, Y, FrameIdx);
      end;
    psSlidingDown:
      begin
        fSlideDown.Draw(X - 1, Y, 0);
      end;
    psShockingOriginal:
      begin
        if fDirX = 1 then
          fShockingRight.Draw(X - 2, Y)
        else
          fShockingLeft.Draw(X - 2, Y);
      end;
    psShockedRegenerating:
      begin
        if fDirX = 1 then
        begin
          fAnimRight.Draw(X - 1, Y, 2);
          fShockingRight.Draw(X - 2, Y);
        end
        else
        begin
          fAnimLeft.Draw(X - 1, Y, 2);
          fShockingLeft.Draw(X - 2, Y);
        end;
      end;
  else
    begin
      FrameIdx := ((X div 2) + 2) and 7;
      if fDirX = 1 then
        fAnimRight.Draw(X - 1, Y, FrameIdx)
      else
        fAnimLeft.Draw(X - 1, Y, FrameIdx);
    end;
  end;
end;

function TProf.Move(AElapsedTime: Double): TPlayerMoveRes;
var
  X, Y, PX, PY, I: Integer;
  AlphaVal: Integer;
begin
  Result := pmrNone;
  X := Trunc(fX);
  Y := Trunc(fY);
  PX := X div 8;
  PY := Y div 8;

  case fState of
    psIdle:
      begin
        if Engine.IsRightDown and
           ((X mod 8 > 0) or
            (((X mod 8) = 0) and (fMap[PX + 1, PY] = TILE_EMPTY) and (fMap[PX + 1, PY + 1] = TILE_EMPTY))) then
        begin
          if ((X mod 8 >= 4) and (fMap[PX + 1, PY + 2] = TILE_MUD)) or
             ((X mod 8 < 4) and (fMap[PX, PY + 2] = TILE_MUD)) then
            fX := fX + SPEED_X * AElapsedTime * MUD_SPEED_FACTOR
          else
            fX := fX + SPEED_X * AElapsedTime;
          fDirX := 1;
        end;

        if Engine.IsLeftDown and
           ((X mod 8 > 0) or
            (((X mod 8) = 0) and (fMap[PX - 1, PY] = TILE_EMPTY) and (fMap[PX - 1, PY + 1] = TILE_EMPTY))) then
        begin
          if ((X mod 8 >= 4) and (fMap[PX + 1, PY + 2] = TILE_MUD)) or
             ((X mod 8 < 4) and (fMap[PX, PY + 2] = TILE_MUD)) then
            fX := fX - SPEED_X * AElapsedTime * MUD_SPEED_FACTOR
          else
            fX := fX - SPEED_X * AElapsedTime;
          fDirX := -1;
        end;

        if (X mod 8) = 0 then
        begin
          if fMap[PX, PY + 2] = TILE_EMPTY then
            fState := psFalling
          else if fMap[PX, PY + 2] = TILE_PIECE + fDevice.NextPiece then
          begin
            fMap[PX, PY + 2] := TILE_WALL;
            if fDevice.PickupPiece then
              Result := pmrPickedUpLastPiece;
          end
          else if fMap[PX, PY + 2] = TILE_SPRING then
          begin
            fTempSpring := fSprings.SpringAt(PX, PY + 2);
            fTempSpring.PushedDown := True;
            if Engine.IsActionDown then
            begin
              fState := psJumping;
              fRemainingDistance := JUMP_HEIGHT;
              fTempSpring.Kick;
              fTempSpring := nil;
            end;
          end
          else if fMap[PX, PY + 2] = TILE_ICE then
          begin
            fState := psSliding;
            fRemainingDistance := ICE_SLIDE_DISTANCE;
          end
          else if fMap[PX, PY + 2] = TILE_ZAPPER then
          begin
            fState := psShockingOriginal;
            fRemainingTime := SHOCKING_TIME;
          end
          else if (fMap[PX, PY + 2] = TILE_POLE) and Engine.IsActionDown then
          begin
            fState := psSlidingDown;
            I := 1;
            while fMap[PX, PY + 2 + I] = TILE_POLE do
              Inc(I);
            fRemainingDistance := POLE_SLIDE_DISTANCE * I;
          end
          else if fMap[PX + 1, PY + 1] = TILE_LEVER then
          begin
            Result := pmrBesideLever;
          end;
        end
        else
        begin
          if Assigned(fTempSpring) then
          begin
            fTempSpring.PushedDown := False;
            fTempSpring := nil;
          end;
        end;
      end;

    psFalling:
      begin
        if (Y mod 8) <> 0 then
          fY := fY + SPEED_Y * AElapsedTime
        else
        begin
          if fMap[PX, PY + 2] <> TILE_EMPTY then
            fState := psIdle
          else
            fY := fY + SPEED_Y * AElapsedTime;
        end;
      end;

    psJumping:
      begin
        if (SPEED_Y * AElapsedTime) <= fRemainingDistance then
        begin
          fY := fY - SPEED_Y * AElapsedTime;
          fRemainingDistance := fRemainingDistance - SPEED_Y * AElapsedTime;
        end
        else
        begin
          fY := fY - fRemainingDistance;
          fState := psIdle;
        end;
      end;

    psSliding:
      begin
        if (SPEED_X * AElapsedTime) <= fRemainingDistance then
        begin
          fX := fX + SPEED_X * AElapsedTime * fDirX;
          fRemainingDistance := fRemainingDistance - SPEED_X * AElapsedTime;
        end
        else
        begin
          fX := fX + fRemainingDistance * fDirX;
          X := Trunc(fX);
          PX := X div 8;
          if ((X mod 8) = 0) and (fMap[PX, PY + 2] = TILE_ICE) then
          begin
            fState := psSliding;
            fRemainingDistance := ICE_SLIDE_DISTANCE;
          end
          else
            fState := psIdle;
        end;
      end;

    psSlidingDown:
      begin
        if (SPEED_Y * AElapsedTime) <= fRemainingDistance then
        begin
          fY := fY + SPEED_Y * AElapsedTime;
          fRemainingDistance := fRemainingDistance - SPEED_Y * AElapsedTime;
        end
        else
        begin
          fY := Round(fY + fRemainingDistance);
          if fMap[PX, PY + 2] <> TILE_EMPTY then
            fState := psIdle
          else
            fState := psFalling;
        end;
      end;

    psShockingOriginal:
      begin
        fShockingLeft.Animate(AElapsedTime);
        fShockingRight.Animate(AElapsedTime);
        if AElapsedTime < fRemainingTime then
        begin
          fMeter.Refill(SHOCK_TIME_REFILL / SHOCKING_TIME * AElapsedTime);
          fRemainingTime := fRemainingTime - AElapsedTime;
        end
        else
        begin
          fMeter.Refill(SHOCK_TIME_REFILL / SHOCKING_TIME * fRemainingTime);
          fRemainingTime := SHOCK_RECOVER_TIME;
          fState := psShockedRegenerating;
          fMap[PX, PY + 2] := TILE_WALL;
          fShockingLeft.CurrentFrameIndex := 0;
          fShockingLeft.Alpha := 255;
          fShockingRight.CurrentFrameIndex := 0;
          fShockingRight.Alpha := 255;
        end;
      end;

    psShockedRegenerating:
      begin
        AlphaVal := Trunc(255.0 * fRemainingTime / SHOCK_RECOVER_TIME);
        if AlphaVal < 0 then AlphaVal := 0;
        if AlphaVal > 255 then AlphaVal := 255;
        fShockingLeft.Alpha := Byte(AlphaVal);
        fShockingRight.Alpha := Byte(AlphaVal);

        if AElapsedTime < fRemainingTime then
          fRemainingTime := fRemainingTime - AElapsedTime
        else
        begin
          fRemainingTime := 0.0;
          fState := psIdle;
          fShockingLeft.Alpha := 255;
          fShockingRight.Alpha := 255;
        end;
      end;
  end;
end;

end.
