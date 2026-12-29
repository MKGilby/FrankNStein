{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSAnimation;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Types, Generics.Collections, raylib;

type
  TAnimationKind = (akFrameBased, akTimeBased);

  { TAnimationData }

  TAnimationData = class
  private
    fTexture: TTexture2D; // non-owning copy of sheet texture handle
    fFrames: array of TPoint;
    function GetFrameCount: Integer;
    function GetFrame(AIndex: Integer): TPoint;
  public
    Name: string;
    Kind: TAnimationKind;
    Width: Integer;
    Height: Integer;
    HotPointX: Integer;
    HotPointY: Integer;
    StartFrame: Integer;
    FPS: Double;
    PPS: Double;
    FrameDelay: Integer;
    LoopDelay: Double;
    Looped: Boolean;
    Paused: Boolean;
    RandomStart: Boolean;
    PingPong: Boolean;
    ReverseAnim: Boolean;

    constructor Create(const ATexture: TTexture2D);
    procedure AddFrame(AX, AY: Integer);

    property Texture: TTexture2D read fTexture;
    property FrameCount: Integer read GetFrameCount;
    property Frames[AIndex: Integer]: TPoint read GetFrame;
  end;

  { TAnimation }

  TAnimation = class
  private
    fData: TAnimationData; // non-owning reference
    fCurrentFrameIndex: Integer;
    fDirection: Integer;
    fFinished: Boolean;
    fPaused: Boolean;
    fLooped: Boolean;
    fPingPong: Boolean;
    fReverseAnim: Boolean;
    fAlpha: Byte;
    fFrameDelayAccum: Double;
    fTimeAccum: Double;
    fInLoopDelay: Boolean;
    procedure StepFrame;
    procedure SetCurrentFrameIndex(AValue: Integer);
  public
    constructor Create(AData: TAnimationData);

    procedure ResetFrameIndex;
    procedure Animate(ADeltaTime: Double = 1.0);
    procedure Draw(AX, AY: Integer; AFrameIndex: Integer = -1);
    procedure DrawPart(ADstX, ADstY, ASrcX, ASrcY, ASrcW, ASrcH: Integer; AFrameIndex: Integer = -1);

    property Data: TAnimationData read fData;
    property CurrentFrameIndex: Integer read fCurrentFrameIndex write SetCurrentFrameIndex;
    property Paused: Boolean read fPaused write fPaused;
    property Looped: Boolean read fLooped write fLooped;
    property PingPong: Boolean read fPingPong write fPingPong;
    property ReverseAnim: Boolean read fReverseAnim write fReverseAnim;
    property Finished: Boolean read fFinished;
    property Alpha: Byte read fAlpha write fAlpha;
  end;

procedure LoadAnimationsFromJSON(const AJsonRelPath: string; const ATexture: TTexture2D;
  ATarget: TObjectDictionary<string, TAnimationData>);

implementation

uses
  fpjson, jsonparser, FNSAssetPaths, FNSEngine, FNSLog;

function ReadJSONBool(AObj: TJSONObject; const AKey: string; ADefault: Boolean): Boolean;
var
  Node: TJSONData;
  S: string;
begin
  Node := AObj.Find(AKey);
  if Node = nil then
    Exit(ADefault);
  case Node.JSONType of
    jtBoolean: Result := Node.AsBoolean;
    jtNumber:  Result := Node.AsInteger <> 0;
    jtString:
      begin
        S := LowerCase(Trim(Node.AsString));
        Result := (S = 'true') or (S = '1') or (S = 'yes');
      end;
  else
    Result := ADefault;
  end;
end;

function ReadJSONFloat(AObj: TJSONObject; const AKey: string; ADefault: Double): Double;
var
  Node: TJSONData;
begin
  Node := AObj.Find(AKey);
  if (Node <> nil) and (Node.JSONType = jtNumber) then
    Result := Node.AsFloat
  else
    Result := ADefault;
end;

procedure LoadAnimationsFromJSON(const AJsonRelPath: string; const ATexture: TTexture2D;
  ATarget: TObjectDictionary<string, TAnimationData>);
var
  Stream: TStream;
  Root, AnimsNode, FramesNode, HotNode, FrameEntry: TJSONData;
  AnimsArr, FramesArr: TJSONArray;
  Obj, HotObj, FrameObj: TJSONObject;
  I, J: Integer;
  AnimData: TAnimationData;
  TypeStr: string;
begin
  Stream := Assets.OpenStream(AJsonRelPath);
  try
    Root := GetJSON(Stream);
  finally
    Stream.Free;
  end;

  try
    AnimsNode := Root.FindPath('Animations');
    if not (AnimsNode is TJSONArray) then
      raise Exception.CreateFmt('Invalid animation JSON (missing Animations array): %s', [AJsonRelPath]);

    AnimsArr := TJSONArray(AnimsNode);
    for I := 0 to AnimsArr.Count - 1 do
    begin
      if not (AnimsArr.Items[I] is TJSONObject) then
        Continue;
      Obj := TJSONObject(AnimsArr.Items[I]);

      AnimData := TAnimationData.Create(ATexture);
      AnimData.Name := Obj.Get('Name', '');
      TypeStr := LowerCase(Obj.Get('Type', 'framebased'));
      if TypeStr = 'timebased' then
        AnimData.Kind := akTimeBased
      else
        AnimData.Kind := akFrameBased;

      AnimData.Width := Obj.Get('Width', 0);
      AnimData.Height := Obj.Get('Height', 0);
      AnimData.StartFrame := Obj.Get('StartFrame', 0);
      AnimData.FPS := ReadJSONFloat(Obj, 'FPS', 0.0);
      AnimData.PPS := ReadJSONFloat(Obj, 'PPS', 0.0);
      AnimData.FrameDelay := Obj.Get('FrameDelay', 0);
      AnimData.LoopDelay := ReadJSONFloat(Obj, 'LoopDelay', 0.0);

      AnimData.Looped := ReadJSONBool(Obj, 'Looped', True);
      AnimData.Paused := ReadJSONBool(Obj, 'Paused', False);
      AnimData.RandomStart := ReadJSONBool(Obj, 'RandomStart', False);
      AnimData.PingPong := ReadJSONBool(Obj, 'Pingpong', ReadJSONBool(Obj, 'PingPong', False));
      AnimData.ReverseAnim := ReadJSONBool(Obj, 'ReverseAnim', False);

      HotNode := Obj.Find('Hotpoint');
      if HotNode = nil then
        HotNode := Obj.Find('HotPoint');
      if HotNode is TJSONObject then
      begin
        HotObj := TJSONObject(HotNode);
        AnimData.HotPointX := HotObj.Get('X', 0);
        AnimData.HotPointY := HotObj.Get('Y', 0);
      end;

      FramesNode := Obj.Find('Frames');
      if FramesNode is TJSONArray then
      begin
        FramesArr := TJSONArray(FramesNode);
        for J := 0 to FramesArr.Count - 1 do
        begin
          FrameEntry := FramesArr.Items[J];
          if FrameEntry is TJSONObject then
          begin
            FrameObj := TJSONObject(FrameEntry);
            AnimData.AddFrame(FrameObj.Get('X', 0), FrameObj.Get('Y', 0));
          end;
        end;
      end;

      if AnimData.Name <> '' then
        ATarget.AddOrSetValue(AnimData.Name, AnimData)
      else
        AnimData.Free;
    end;
    Log.LogDebug(Format('Loaded %d animations from %s', [AnimsArr.Count, AJsonRelPath]), 'FNSAnimation');
  finally
    Root.Free;
  end;
end;

{ TAnimationData }

constructor TAnimationData.Create(const ATexture: TTexture2D);
begin
  inherited Create;
  fTexture := ATexture;
  SetLength(fFrames, 0);
end;

procedure TAnimationData.AddFrame(AX, AY: Integer);
var
  Idx: Integer;
begin
  Idx := Length(fFrames);
  SetLength(fFrames, Idx + 1);
  fFrames[Idx].X := AX;
  fFrames[Idx].Y := AY;
end;

function TAnimationData.GetFrameCount: Integer;
begin
  Result := Length(fFrames);
end;

function TAnimationData.GetFrame(AIndex: Integer): TPoint;
begin
  Result := fFrames[AIndex];
end;

{ TAnimation }

constructor TAnimation.Create(AData: TAnimationData);
begin
  inherited Create;
  fData := AData;
  fPaused := AData.Paused;
  fLooped := AData.Looped;
  fPingPong := AData.PingPong;
  fReverseAnim := AData.ReverseAnim;
  fAlpha := 255;
  ResetFrameIndex;
end;

procedure TAnimation.ResetFrameIndex;
begin
  fFinished := False;
  fInLoopDelay := False;
  fTimeAccum := 0.0;
  fFrameDelayAccum := 0.0;

  if fReverseAnim then
    fDirection := -1
  else
    fDirection := 1;

  if fData.FrameCount <= 0 then
    fCurrentFrameIndex := 0
  else if fData.RandomStart then
    fCurrentFrameIndex := Random(fData.FrameCount)
  else if (fData.StartFrame >= 0) and (fData.StartFrame < fData.FrameCount) then
    fCurrentFrameIndex := fData.StartFrame
  else
    fCurrentFrameIndex := 0;
end;

procedure TAnimation.SetCurrentFrameIndex(AValue: Integer);
begin
  if (AValue >= 0) and (AValue < fData.FrameCount) then
    fCurrentFrameIndex := AValue;
end;

procedure TAnimation.StepFrame;
var
  NextIdx: Integer;
begin
  if fData.FrameCount <= 1 then
  begin
    if not fLooped then
      fFinished := True;
    Exit;
  end;

  NextIdx := fCurrentFrameIndex + fDirection;
  if fPingPong then
  begin
    if NextIdx >= fData.FrameCount then
    begin
      fDirection := -1;
      fCurrentFrameIndex := fData.FrameCount - 2;
    end
    else if NextIdx < 0 then
    begin
      if fLooped then
      begin
        fDirection := 1;
        fCurrentFrameIndex := 1;
        if fData.LoopDelay > 0 then
          fInLoopDelay := True;
      end
      else
      begin
        fCurrentFrameIndex := 0;
        fFinished := True;
      end;
    end
    else
      fCurrentFrameIndex := NextIdx;
  end
  else
  begin
    if NextIdx >= fData.FrameCount then
    begin
      if fLooped then
      begin
        fCurrentFrameIndex := 0;
        if fData.LoopDelay > 0 then
          fInLoopDelay := True;
      end
      else
      begin
        fCurrentFrameIndex := fData.FrameCount - 1;
        fFinished := True;
      end;
    end
    else if NextIdx < 0 then
    begin
      if fLooped then
      begin
        fCurrentFrameIndex := fData.FrameCount - 1;
        if fData.LoopDelay > 0 then
          fInLoopDelay := True;
      end
      else
      begin
        fCurrentFrameIndex := 0;
        fFinished := True;
      end;
    end
    else
      fCurrentFrameIndex := NextIdx;
  end;
end;

procedure TAnimation.Animate(ADeltaTime: Double);
var
  FrameDuration: Double;
begin
  if fPaused or fFinished or (fData.FrameCount <= 1) then
    Exit;

  if fData.Kind = akTimeBased then
  begin
    if fData.FPS <= 0 then
      Exit;
    FrameDuration := 1.0 / fData.FPS;
    fTimeAccum := fTimeAccum + ADeltaTime;
    while (not fFinished) and (fTimeAccum > 0) do
    begin
      if fInLoopDelay then
      begin
        if fTimeAccum >= fData.LoopDelay then
        begin
          fTimeAccum := fTimeAccum - fData.LoopDelay;
          fInLoopDelay := False;
        end
        else
          Break;
      end
      else
      begin
        if fTimeAccum >= FrameDuration then
        begin
          fTimeAccum := fTimeAccum - FrameDuration;
          StepFrame;
        end
        else
          Break;
      end;
    end;
  end
  else
  begin
    // Frame-based animation normalized to 60 Hz reference so refresh rate does not change speed
    if fData.FrameDelay <= 0 then
    begin
      fFrameDelayAccum := fFrameDelayAccum + ADeltaTime * 60.0;
      while (not fFinished) and (fFrameDelayAccum >= 1.0) do
      begin
        fFrameDelayAccum := fFrameDelayAccum - 1.0;
        StepFrame;
      end;
    end
    else
    begin
      fFrameDelayAccum := fFrameDelayAccum + ADeltaTime * 60.0;
      while (not fFinished) and (fFrameDelayAccum >= fData.FrameDelay) do
      begin
        fFrameDelayAccum := fFrameDelayAccum - fData.FrameDelay;
        StepFrame;
      end;
    end;
  end;
end;

procedure TAnimation.Draw(AX, AY: Integer; AFrameIndex: Integer);
var
  Idx: Integer;
  Pt: TPoint;
begin
  if fData.FrameCount <= 0 then
    Exit;

  if (AFrameIndex >= 0) and (AFrameIndex < fData.FrameCount) then
    Idx := AFrameIndex
  else
    Idx := fCurrentFrameIndex;

  Pt := fData.Frames[Idx];
  DrawTextureRec(
    fData.Texture,
    MakeRect(Pt.X, Pt.Y, fData.Width, fData.Height),
    MakeVec2(AX - fData.HotPointX, AY - fData.HotPointY),
    MakeColor(255, 255, 255, fAlpha)
  );
end;

procedure TAnimation.DrawPart(ADstX, ADstY, ASrcX, ASrcY, ASrcW, ASrcH: Integer;
  AFrameIndex: Integer);
var
  Idx: Integer;
  Pt: TPoint;
begin
  if fData.FrameCount <= 0 then
    Exit;

  if (AFrameIndex >= 0) and (AFrameIndex < fData.FrameCount) then
    Idx := AFrameIndex
  else
    Idx := fCurrentFrameIndex;

  if (ASrcW <= 0) or (ASrcH <= 0) or
     (ASrcX >= fData.Width) or (ASrcX + ASrcW <= 0) or
     (ASrcY >= fData.Height) or (ASrcY + ASrcH <= 0) then
    Exit;

  if ASrcX < 0 then
  begin
    Inc(ASrcW, ASrcX);
    ASrcX := 0;
  end;
  if ASrcX + ASrcW > fData.Width then
    ASrcW := fData.Width - ASrcX;
  if ASrcY < 0 then
  begin
    Inc(ASrcH, ASrcY);
    ASrcY := 0;
  end;
  if ASrcY + ASrcH > fData.Height then
    ASrcH := fData.Height - ASrcY;

  Pt := fData.Frames[Idx];
  DrawTextureRec(
    fData.Texture,
    MakeRect(Pt.X + ASrcX, Pt.Y + ASrcY, ASrcW, ASrcH),
    MakeVec2(ADstX, ADstY),
    MakeColor(255, 255, 255, fAlpha)
  );
end;

end.
