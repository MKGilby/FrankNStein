{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSEngine;

{$mode delphi}{$H+}

interface

uses
  SysUtils, raylib;

function MakeColor(R, G, B: Byte; A: Byte = 255): TColorB; inline;
function MakeRect(X, Y, W, H: Single): TRectangle; inline;
function MakeVec2(X, Y: Single): TVector2; inline;

type
  TFrameUpdateCallback = procedure of object;

  { TGameEngine }

  TGameEngine = class
  private
    fLogicalWidth: Integer;
    fLogicalHeight: Integer;
    fRenderTarget: TRenderTexture2D;
    fInitialized: Boolean;
    fTerminate: Boolean;
    fActiveGamepad: Integer;
    fOnFrameUpdate: TFrameUpdateCallback;
    fOnDrawOverlay: TFrameUpdateCallback;
    procedure UpdateActiveGamepad;
  public
    constructor Create(AWindowWidth, AWindowHeight, ALogicalWidth, ALogicalHeight: Integer;
      const ATitle: string; ATargetFPS: Integer = 0);
    destructor Destroy; override;

    procedure SetFPSLimit(AFPS: Integer);

    procedure BeginLogicalFrame(const AClearColor: TColorB);
    procedure EndLogicalFrame;

    // Drawing helpers (in logical 256x192 coordinates)
    procedure DrawTextureAt(const ATex: TTexture2D; AX, AY: Integer); overload;
    procedure DrawTextureAt(const ATex: TTexture2D; AX, AY: Integer; const ATint: TColorB); overload;
    procedure DrawTexturePart(const ATex: TTexture2D; AX, AY, ASrcX, ASrcY, AW, AH: Integer); overload;
    procedure DrawTexturePart(const ATex: TTexture2D; AX, AY, ASrcX, ASrcY, AW, AH: Integer;
      const ATint: TColorB); overload;
    procedure DrawBar(AX, AY, AW, AH: Integer; const AColor: TColorB);
    procedure DrawRectOutline(AX, AY, AW, AH: Integer; const AColor: TColorB);
    procedure DrawLineColor(AX1, AY1, AX2, AY2: Integer; const AColor: TColorB);

    // Input helpers (keyboard + gamepad unified)
    function HasGamepad: Boolean;
    function IsLeftDown: Boolean;
    function IsRightDown: Boolean;
    function IsLeftPressed: Boolean;
    function IsRightPressed: Boolean;
    function IsActionDown: Boolean;
    function IsConfirmPressed: Boolean;
    function IsBackPressed: Boolean;
    function IsPausePressed: Boolean;

    // Timing & lifecycle
    function DeltaTime: Double;
    function ElapsedSeconds: Double;
    function CurrentFPS: Integer;
    function ShouldTerminate: Boolean;
    procedure RequestTerminate;

    property LogicalWidth: Integer read fLogicalWidth;
    property LogicalHeight: Integer read fLogicalHeight;
    property ActiveGamepad: Integer read fActiveGamepad;
    property OnFrameUpdate: TFrameUpdateCallback read fOnFrameUpdate write fOnFrameUpdate;
    property OnDrawOverlay: TFrameUpdateCallback read fOnDrawOverlay write fOnDrawOverlay;
  end;

implementation

uses
  Math, FNSLog;

function MakeColor(R, G, B: Byte; A: Byte): TColorB;
begin
  Result.r := R;
  Result.g := G;
  Result.b := B;
  Result.a := A;
end;

function MakeRect(X, Y, W, H: Single): TRectangle;
begin
  Result.x := X;
  Result.y := Y;
  Result.width := W;
  Result.height := H;
end;

function MakeVec2(X, Y: Single): TVector2;
begin
  Result.x := X;
  Result.y := Y;
end;

{ TGameEngine }

constructor TGameEngine.Create(AWindowWidth, AWindowHeight, ALogicalWidth, ALogicalHeight: Integer;
  const ATitle: string; ATargetFPS: Integer);
begin
  inherited Create;
  fLogicalWidth := ALogicalWidth;
  fLogicalHeight := ALogicalHeight;
  fTerminate := False;
  fActiveGamepad := -1;
  fInitialized := False;
  fOnFrameUpdate := nil;
  fOnDrawOverlay := nil;

  {$IFDEF DEBUG}
  SetTraceLogLevel(LOG_WARNING);
  {$ELSE}
  SetTraceLogLevel(LOG_ERROR);
  {$ENDIF}

  SetConfigFlags(FLAG_VSYNC_HINT or FLAG_WINDOW_RESIZABLE);
  InitWindow(AWindowWidth, AWindowHeight, PAnsiChar(AnsiString(ATitle)));
  if not IsWindowReady then
    raise Exception.Create('Raylib: Could not initialize window!');

  // Disable automatic ESC-to-close so ESC can navigate back between screens.
  SetExitKey(KEY_NULL);
  SetTargetFPS(ATargetFPS); // 0 = follow monitor VSync refresh rate

  fRenderTarget := LoadRenderTexture(fLogicalWidth, fLogicalHeight);
  SetTextureFilter(fRenderTarget.texture, TEXTURE_FILTER_POINT);
  fInitialized := True;

  UpdateActiveGamepad;
  if ATargetFPS > 0 then
    Log.LogStatus(Format('Raylib window initialized (%dx%d, logical %dx%d, target %d FPS)',
      [AWindowWidth, AWindowHeight, fLogicalWidth, fLogicalHeight, ATargetFPS]), 'FNSEngine')
  else
    Log.LogStatus(Format('Raylib window initialized (%dx%d, logical %dx%d, VSync)',
      [AWindowWidth, AWindowHeight, fLogicalWidth, fLogicalHeight]), 'FNSEngine');
end;

procedure TGameEngine.SetFPSLimit(AFPS: Integer);
begin
  if AFPS < 0 then
    AFPS := 0;
  SetTargetFPS(AFPS);
end;

destructor TGameEngine.Destroy;
begin
  if fInitialized then
  begin
    UnloadRenderTexture(fRenderTarget);
    CloseWindow;
    fInitialized := False;
    Log.LogStatus('Raylib window closed', 'FNSEngine');
  end;
  inherited Destroy;
end;

procedure TGameEngine.UpdateActiveGamepad;
var
  I: Integer;
begin
  if (fActiveGamepad >= 0) and IsGamepadAvailable(fActiveGamepad) then
    Exit;

  fActiveGamepad := -1;
  for I := 0 to 3 do
  begin
    if IsGamepadAvailable(I) then
    begin
      fActiveGamepad := I;
      Log.LogStatus(Format('Gamepad detected at slot %d: %s',
        [I, string(GetGamepadName(I))]), 'FNSEngine');
      Exit;
    end;
  end;
end;

procedure TGameEngine.BeginLogicalFrame(const AClearColor: TColorB);
begin
  UpdateActiveGamepad;
  BeginTextureMode(fRenderTarget);
  ClearBackground(AClearColor);
end;

procedure TGameEngine.EndLogicalFrame;
var
  WinW, WinH: Integer;
  Scale, DstW, DstH, DstX, DstY: Single;
  SrcRect, DstRect: TRectangle;
begin
  if Assigned(fOnDrawOverlay) then
    fOnDrawOverlay;

  EndTextureMode;

  WinW := GetScreenWidth;
  WinH := GetScreenHeight;
  Scale := Min(WinW / fLogicalWidth, WinH / fLogicalHeight);
  DstW := fLogicalWidth * Scale;
  DstH := fLogicalHeight * Scale;
  DstX := (WinW - DstW) * 0.5;
  DstY := (WinH - DstH) * 0.5;

  // RenderTexture is vertically flipped in OpenGL, so source height is negative.
  SrcRect := MakeRect(0, 0, fLogicalWidth, -fLogicalHeight);
  DstRect := MakeRect(DstX, DstY, DstW, DstH);

  BeginDrawing;
    ClearBackground(BLACK);
    DrawTexturePro(fRenderTarget.texture, SrcRect, DstRect, MakeVec2(0, 0), 0.0, WHITE);
  EndDrawing;

  if Assigned(fOnFrameUpdate) then
    fOnFrameUpdate;

  if WindowShouldClose then
    fTerminate := True;
end;

procedure TGameEngine.DrawTextureAt(const ATex: TTexture2D; AX, AY: Integer);
begin
  DrawTexture(ATex, AX, AY, WHITE);
end;

procedure TGameEngine.DrawTextureAt(const ATex: TTexture2D; AX, AY: Integer; const ATint: TColorB);
begin
  DrawTexture(ATex, AX, AY, ATint);
end;

procedure TGameEngine.DrawTexturePart(const ATex: TTexture2D; AX, AY, ASrcX, ASrcY, AW, AH: Integer);
begin
  DrawTexturePart(ATex, AX, AY, ASrcX, ASrcY, AW, AH, WHITE);
end;

procedure TGameEngine.DrawTexturePart(const ATex: TTexture2D; AX, AY, ASrcX, ASrcY, AW, AH: Integer;
  const ATint: TColorB);
var
  SrcRect: TRectangle;
begin
  SrcRect := MakeRect(ASrcX, ASrcY, AW, AH);
  DrawTextureRec(ATex, SrcRect, MakeVec2(AX, AY), ATint);
end;

procedure TGameEngine.DrawBar(AX, AY, AW, AH: Integer; const AColor: TColorB);
begin
  DrawRectangle(AX, AY, AW, AH, AColor);
end;

procedure TGameEngine.DrawRectOutline(AX, AY, AW, AH: Integer; const AColor: TColorB);
begin
  DrawRectangleLines(AX, AY, AW, AH, AColor);
end;

procedure TGameEngine.DrawLineColor(AX1, AY1, AX2, AY2: Integer; const AColor: TColorB);
begin
  DrawLine(AX1, AY1, AX2, AY2, AColor);
end;

function TGameEngine.HasGamepad: Boolean;
begin
  Result := fActiveGamepad >= 0;
end;

function TGameEngine.IsLeftDown: Boolean;
begin
  Result := IsKeyDown(KEY_LEFT) or IsKeyDown(KEY_Z);
  if (not Result) and (fActiveGamepad >= 0) then
    Result := IsGamepadButtonDown(fActiveGamepad, GAMEPAD_BUTTON_LEFT_FACE_LEFT)
           or (GetGamepadAxisMovement(fActiveGamepad, GAMEPAD_AXIS_LEFT_X) < -0.5);
end;

function TGameEngine.IsRightDown: Boolean;
begin
  Result := IsKeyDown(KEY_RIGHT) or IsKeyDown(KEY_X);
  if (not Result) and (fActiveGamepad >= 0) then
    Result := IsGamepadButtonDown(fActiveGamepad, GAMEPAD_BUTTON_LEFT_FACE_RIGHT)
           or (GetGamepadAxisMovement(fActiveGamepad, GAMEPAD_AXIS_LEFT_X) > 0.5);
end;

function TGameEngine.IsLeftPressed: Boolean;
begin
  Result := IsKeyPressed(KEY_LEFT) or IsKeyPressed(KEY_Z);
  if (not Result) and (fActiveGamepad >= 0) then
    Result := IsGamepadButtonPressed(fActiveGamepad, GAMEPAD_BUTTON_LEFT_FACE_LEFT);
end;

function TGameEngine.IsRightPressed: Boolean;
begin
  Result := IsKeyPressed(KEY_RIGHT) or IsKeyPressed(KEY_X);
  if (not Result) and (fActiveGamepad >= 0) then
    Result := IsGamepadButtonPressed(fActiveGamepad, GAMEPAD_BUTTON_LEFT_FACE_RIGHT);
end;

function TGameEngine.IsActionDown: Boolean;
begin
  Result := IsKeyDown(KEY_SPACE);
  if (not Result) and (fActiveGamepad >= 0) then
    Result := IsGamepadButtonDown(fActiveGamepad, GAMEPAD_BUTTON_RIGHT_FACE_DOWN);
end;

function TGameEngine.IsConfirmPressed: Boolean;
begin
  Result := IsKeyPressed(KEY_SPACE) or IsKeyPressed(KEY_ENTER) or IsKeyPressed(KEY_KP_ENTER);
  if (not Result) and (fActiveGamepad >= 0) then
    Result := IsGamepadButtonPressed(fActiveGamepad, GAMEPAD_BUTTON_RIGHT_FACE_DOWN);
end;

function TGameEngine.IsBackPressed: Boolean;
begin
  Result := IsKeyPressed(KEY_ESCAPE);
  if (not Result) and (fActiveGamepad >= 0) then
    Result := IsGamepadButtonPressed(fActiveGamepad, GAMEPAD_BUTTON_RIGHT_FACE_RIGHT);
end;

function TGameEngine.IsPausePressed: Boolean;
begin
  Result := IsKeyPressed(KEY_PAUSE) or IsKeyPressed(KEY_P);
  if (not Result) and (fActiveGamepad >= 0) then
    Result := IsGamepadButtonPressed(fActiveGamepad, GAMEPAD_BUTTON_MIDDLE_RIGHT);
end;

function TGameEngine.DeltaTime: Double;
begin
  Result := GetFrameTime;
end;

function TGameEngine.ElapsedSeconds: Double;
begin
  Result := GetTime;
end;

function TGameEngine.CurrentFPS: Integer;
begin
  Result := GetFPS;
end;

function TGameEngine.ShouldTerminate: Boolean;
begin
  Result := fTerminate or WindowShouldClose;
end;

procedure TGameEngine.RequestTerminate;
begin
  fTerminate := True;
end;

end.
