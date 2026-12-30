{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSDevice;

{$mode delphi}{$H+}

interface

uses
  SysUtils, FNSAnimation, FNSJsonMap;

type
  TSkeletonPieceState = (spOnMap, spFloating, spFinished);
  TDeviceState = (dsIdle, dsAnimating, dsLightFading, dsFinished);

  { TSkeletonPiece }

  TSkeletonPiece = class
  private
    fX: Integer;
    fY: Integer;
    fStartX: Integer;
    fStartY: Integer;
    fEndX: Integer;
    fEndY: Integer;
    fState: TSkeletonPieceState;
    fPhase: Double;
    fAnim: TAnimation;
  public
    constructor Create(ATargetX, ATargetY: Integer; AAnim: TAnimation);
    destructor Destroy; override;

    procedure SetStartPosition(AX, AY: Integer);
    procedure PickedUp;
    procedure Move(ADeltaTime: Double);
    procedure Draw;
  end;

  { TMapPieceSprite }

  TMapPieceSprite = class
  private
    fX: Integer;
    fY: Integer;
    fAnim: TAnimation;
  public
    constructor Create(AX, AY: Integer; AAnim: TAnimation);
    destructor Destroy; override;

    procedure Draw;

    property Anim: TAnimation read fAnim;
  end;

  { TDevice }

  TDevice = class
  private
    fPieces: array[0..6] of TMapPieceSprite;
    fSkeleton: array[0..6] of TSkeletonPiece;
    fOverlay: TAnimation;
    fMonster: TAnimation;
    fNextPiece: Integer;
    fState: TDeviceState;
    fPhase: Double;
  public
    constructor Create(AMap: TJSONMap);
    destructor Destroy; override;

    procedure Draw;
    procedure Move(ADeltaTime: Double);
    function PickupPiece: Boolean; // Returns True when the last piece is picked up
    procedure StartAnimateMonster;

    property NextPiece: Integer read fNextPiece;
    property State: TDeviceState read fState;
  end;

implementation

uses
  FNSShared, FNSEngine;

const
  DEVICE_INNER_LEFT = 28 * 8;
  DEVICE_INNER_TOP = 2 * 8;
  FLOATING_TIME = 3.0; // seconds

{ TSkeletonPiece }

constructor TSkeletonPiece.Create(ATargetX, ATargetY: Integer; AAnim: TAnimation);
begin
  inherited Create;
  fX := ATargetX;
  fY := ATargetY;
  fStartX := ATargetX;
  fStartY := ATargetY;
  fEndX := ATargetX;
  fEndY := ATargetY;
  fState := spOnMap;
  fPhase := 0.0;
  fAnim := AAnim;
end;

destructor TSkeletonPiece.Destroy;
begin
  FreeAndNil(fAnim);
  inherited Destroy;
end;

procedure TSkeletonPiece.SetStartPosition(AX, AY: Integer);
begin
  fEndX := fX;
  fEndY := fY;
  fStartX := AX;
  fStartY := AY;
  fX := AX;
  fY := AY;
  fState := spOnMap;
end;

procedure TSkeletonPiece.PickedUp;
begin
  fState := spFloating;
  fPhase := 0.0;
end;

procedure TSkeletonPiece.Move(ADeltaTime: Double);
begin
  if fState = spFloating then
  begin
    fPhase := fPhase + ADeltaTime / FLOATING_TIME;
    if fPhase < 1.0 then
    begin
      fX := Trunc(fStartX + (fEndX - fStartX) * fPhase);
      fY := Trunc(fStartY + (fEndY - fStartY) * fPhase);
    end
    else
    begin
      fX := fEndX;
      fY := fEndY;
      fState := spFinished;
    end;
  end;
end;

procedure TSkeletonPiece.Draw;
begin
  if Assigned(fAnim) then
    fAnim.Draw(fX, fY);
end;

{ TMapPieceSprite }

constructor TMapPieceSprite.Create(AX, AY: Integer; AAnim: TAnimation);
begin
  inherited Create;
  fX := AX;
  fY := AY;
  fAnim := AAnim;
end;

destructor TMapPieceSprite.Destroy;
begin
  FreeAndNil(fAnim);
  inherited Destroy;
end;

procedure TMapPieceSprite.Draw;
begin
  if Assigned(fAnim) then
    fAnim.Draw(fX, fY);
end;

{ TDevice }

constructor TDevice.Create(AMap: TJSONMap);
var
  I, J, Pc: Integer;
begin
  inherited Create;
  fNextPiece := 0;
  fState := dsIdle;
  fPhase := 0.0;

  for Pc := 0 to 6 do
    fPieces[Pc] := nil;

  fSkeleton[0] := TSkeletonPiece.Create(DEVICE_INNER_LEFT + 4, DEVICE_INNER_TOP,      MM.SpawnAnimation('Skeleton1'));
  fSkeleton[1] := TSkeletonPiece.Create(DEVICE_INNER_LEFT,     DEVICE_INNER_TOP + 8,  MM.SpawnAnimation('Skeleton2'));
  fSkeleton[2] := TSkeletonPiece.Create(DEVICE_INNER_LEFT + 8, DEVICE_INNER_TOP + 8,  MM.SpawnAnimation('Skeleton3'));
  fSkeleton[3] := TSkeletonPiece.Create(DEVICE_INNER_LEFT,     DEVICE_INNER_TOP + 16, MM.SpawnAnimation('Skeleton4'));
  fSkeleton[4] := TSkeletonPiece.Create(DEVICE_INNER_LEFT + 8, DEVICE_INNER_TOP + 16, MM.SpawnAnimation('Skeleton5'));
  fSkeleton[5] := TSkeletonPiece.Create(DEVICE_INNER_LEFT,     DEVICE_INNER_TOP + 24, MM.SpawnAnimation('Skeleton6'));
  fSkeleton[6] := TSkeletonPiece.Create(DEVICE_INNER_LEFT + 8, DEVICE_INNER_TOP + 24, MM.SpawnAnimation('Skeleton7'));

  for Pc := 0 to 6 do
    for J := 0 to MAP_HEIGHT_IN_BLOCKS - 1 do
      for I := 0 to MAP_WIDTH_IN_BLOCKS - 1 do
        if AMap.TileMap[I, J] = TILE_PIECE + Pc then
        begin
          FreeAndNil(fPieces[Pc]);
          fPieces[Pc] := TMapPieceSprite.Create(I * 8 - 1, J * 8,
            MM.SpawnAnimation(Format('Piece%d', [Pc + 1])));
          fSkeleton[Pc].SetStartPosition(I * 8, J * 8);
        end;

  if Assigned(fPieces[0]) then
    fPieces[0].Anim.Paused := False;

  fOverlay := MM.SpawnAnimation('DeviceOverlay');
  fMonster := MM.SpawnAnimation('BuiltMons01');
end;

destructor TDevice.Destroy;
var
  I: Integer;
begin
  FreeAndNil(fMonster);
  FreeAndNil(fOverlay);
  for I := 0 to 6 do
  begin
    FreeAndNil(fSkeleton[I]);
    FreeAndNil(fPieces[I]);
  end;
  inherited Destroy;
end;

procedure TDevice.Draw;
var
  I, RevealH: Integer;
begin
  case fState of
    dsIdle:
      begin
        for I := 0 to fNextPiece - 1 do
          if Assigned(fSkeleton[I]) then
            fSkeleton[I].Draw;
        for I := fNextPiece to 6 do
          if Assigned(fPieces[I]) then
            fPieces[I].Draw;
        for I := 0 to 3 do
          fOverlay.Draw(DEVICE_INNER_LEFT, DEVICE_INNER_TOP + I * 8);
      end;
    dsAnimating:
      begin
        for I := 0 to fNextPiece - 1 do
          if Assigned(fSkeleton[I]) then
            fSkeleton[I].Draw;
        RevealH := Trunc(32.0 * fPhase * 0.5);
        Engine.DrawBar(DEVICE_INNER_LEFT, DEVICE_INNER_TOP, 16, RevealH, MakeColor($19, $1A, $1C, 255));
        fMonster.DrawPart(DEVICE_INNER_LEFT, DEVICE_INNER_TOP, 0, 0, 16, RevealH);
        for I := 0 to 3 do
          fOverlay.Draw(DEVICE_INNER_LEFT, DEVICE_INNER_TOP + I * 8);
      end;
    dsLightFading:
      begin
        fMonster.Draw(DEVICE_INNER_LEFT, DEVICE_INNER_TOP);
        for I := 0 to 3 do
          fOverlay.Draw(DEVICE_INNER_LEFT, DEVICE_INNER_TOP + I * 8);
        RevealH := Trunc(32.0 * fPhase * 0.5);
        Engine.DrawBar(DEVICE_INNER_LEFT, DEVICE_INNER_TOP, 16, RevealH, MakeColor($19, $1A, $1C, 255));
        fMonster.DrawPart(DEVICE_INNER_LEFT, DEVICE_INNER_TOP, 0, 0, 16, RevealH);
      end;
    dsFinished:
      begin
        fMonster.Draw(DEVICE_INNER_LEFT, DEVICE_INNER_TOP);
      end;
  end;
end;

procedure TDevice.Move(ADeltaTime: Double);
var
  I: Integer;
begin
  for I := fNextPiece to 6 do
    if Assigned(fPieces[I]) then
      fPieces[I].Anim.Animate(ADeltaTime);

  for I := 0 to 6 do
    if Assigned(fSkeleton[I]) then
      fSkeleton[I].Move(ADeltaTime);

  if fState = dsAnimating then
  begin
    fPhase := fPhase + ADeltaTime;
    if fPhase > 2.0 then
    begin
      fState := dsLightFading;
      fPhase := 0.0;
    end;
  end
  else if fState = dsLightFading then
  begin
    fPhase := fPhase + ADeltaTime;
    if fPhase > 2.0 then
    begin
      fState := dsFinished;
      fPhase := 2.0;
    end;
  end;
end;

function TDevice.PickupPiece: Boolean;
begin
  if fNextPiece < 7 then
  begin
    if Assigned(fSkeleton[fNextPiece]) then
      fSkeleton[fNextPiece].PickedUp;
    if Assigned(fPieces[fNextPiece]) then
    begin
      fPieces[fNextPiece].Anim.CurrentFrameIndex := 0;
      fPieces[fNextPiece].Anim.Paused := True;
    end;
    Inc(fNextPiece);
    if (fNextPiece < 7) and Assigned(fPieces[fNextPiece]) then
      fPieces[fNextPiece].Anim.Paused := False;
  end;
  Result := (fNextPiece = 7);
end;

procedure TDevice.StartAnimateMonster;
begin
  fState := dsAnimating;
  fPhase := 0.0;
end;

end.
