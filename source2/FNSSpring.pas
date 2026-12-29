{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSSpring;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Generics.Collections, FNSAnimation;

type
  TSpringState = (ssIdle, ssKicking);

  { TSpring }

  TSpring = class
  private
    fState: TSpringState;
    fPhase: Double;
    fX: Integer;
    fY: Integer;
    fAnimation: TAnimation;
  public
    PushedDown: Boolean;

    constructor Create(AX, AY: Integer);
    destructor Destroy; override;

    procedure Draw;
    procedure Move(ADeltaTime: Double);
    procedure Kick;

    property X: Integer read fX;
    property Y: Integer read fY;
  end;

  { TSprings }

  TSprings = class(TObjectList<TSpring>)
  public
    constructor Create;
    procedure AddSpringAt(AX, AY: Integer);
    procedure Draw;
    procedure Move(ADeltaTime: Double); reintroduce;
    function SpringAt(AX, AY: Integer): TSpring;
  end;

implementation

uses
  FNSShared;

const
  KICK_ANIM_SPEED = 3.0; // cycles / sec
  ANIM_FRAMES: array[0..21] of Integer = (
    0, 1, 2, 3, 4, 5, 6, 7, 6, 5, 4, 3, 2, 1, 0, 1, 2, 3, 4, 3, 2, 1
  );

{ TSpring }

constructor TSpring.Create(AX, AY: Integer);
begin
  inherited Create;
  fX := AX;
  fY := AY;
  fAnimation := MM.SpawnAnimation('Spring');
  PushedDown := False;
  fState := ssIdle;
  fPhase := 0.0;
end;

destructor TSpring.Destroy;
begin
  FreeAndNil(fAnimation);
  inherited Destroy;
end;

procedure TSpring.Draw;
var
  FrameIdx: Integer;
begin
  case fState of
    ssIdle:
      begin
        if not PushedDown then
          fAnimation.Draw(fX * 8, fY * 8 - 8, 1)
        else
          fAnimation.Draw(fX * 8, fY * 8 - 8, 0);
      end;
    ssKicking:
      begin
        FrameIdx := Trunc(fPhase * High(ANIM_FRAMES));
        if FrameIdx < 0 then FrameIdx := 0;
        if FrameIdx > High(ANIM_FRAMES) then FrameIdx := High(ANIM_FRAMES);
        fAnimation.Draw(fX * 8, fY * 8 - 8, ANIM_FRAMES[FrameIdx]);
      end;
  end;
end;

procedure TSpring.Move(ADeltaTime: Double);
begin
  if fState = ssKicking then
  begin
    fPhase := fPhase + ADeltaTime * KICK_ANIM_SPEED;
    if fPhase > 1.0 then
    begin
      fState := ssIdle;
      fPhase := 0.0;
    end;
  end;
end;

procedure TSpring.Kick;
begin
  if fState = ssIdle then
  begin
    fState := ssKicking;
    PushedDown := False;
    fPhase := 0.0;
  end;
end;

{ TSprings }

constructor TSprings.Create;
begin
  inherited Create(True);
end;

procedure TSprings.AddSpringAt(AX, AY: Integer);
begin
  Add(TSpring.Create(AX, AY));
end;

procedure TSprings.Draw;
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    Items[I].Draw;
end;

procedure TSprings.Move(ADeltaTime: Double);
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    Items[I].Move(ADeltaTime);
end;

function TSprings.SpringAt(AX, AY: Integer): TSpring;
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    if (Items[I].X = AX) and (Items[I].Y = AY) then
      Exit(Items[I]);
  raise Exception.CreateFmt('Internal Error: No spring found at %d,%d!', [AX, AY]);
end;

end.
