{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSMapSelect;

{$mode delphi}{$H+}

interface

uses
  SysUtils, FNSPlay1Map;

type
  { TMapSelect }

  TMapSelect = class
  private
    fCurrentMapNo: Integer;
    fPlay1Map: TPlay1Map;
    procedure LoadPreview(AMapNo: Integer);
  public
    constructor Create(AStartMapNo: Integer);
    destructor Destroy; override;

    function Run: Integer;
  end;

implementation

uses
  FNSShared, FNSEngine, FNSFont;

{ TMapSelect }

constructor TMapSelect.Create(AStartMapNo: Integer);
begin
  inherited Create;
  if (AStartMapNo >= 0) and (AStartMapNo < MapList.Count) then
    fCurrentMapNo := AStartMapNo
  else
    fCurrentMapNo := 0;

  fPlay1Map := nil;
  LoadPreview(fCurrentMapNo);
end;

destructor TMapSelect.Destroy;
begin
  FreeAndNil(fPlay1Map);
  inherited Destroy;
end;

procedure TMapSelect.LoadPreview(AMapNo: Integer);
begin
  FreeAndNil(fPlay1Map);
  if MapList.Count > 0 then
    fPlay1Map := TPlay1Map.Create(AMapNo);
end;

function TMapSelect.Run: Integer;
begin
  Result := RES_NONE;

  repeat
    Engine.BeginLogicalFrame(MakeColor(0, 0, 0, 255));

      if Assigned(fPlay1Map) then
        fPlay1Map.Draw;

      // Semi-transparent dark layer over map preview
      Engine.DrawBar(0, 0, LOGICAL_WINDOW_WIDTH, LOGICAL_WINDOW_HEIGHT - 24, MakeColor(0, 0, 0, 128));
      // Solid black bottom help bar
      Engine.DrawBar(0, LOGICAL_WINDOW_HEIGHT - 24, LOGICAL_WINDOW_WIDTH, 24, MakeColor(0, 0, 0, 255));
      // Darker center banner for map name & author
      Engine.DrawBar(32, 80, LOGICAL_WINDOW_WIDTH - 64, 32, MakeColor(0, 0, 0, 128));

      MM.Fonts['White'].OutText(MapList.MapNames[fCurrentMapNo], LOGICAL_WINDOW_WIDTH div 2, 88, mjCenter);
      MM.Fonts.OutText(#1'BY '#3 + MapList.Authors[fCurrentMapNo], LOGICAL_WINDOW_WIDTH div 2, 96, mjCenter);

      if fCurrentMapNo > 0 then
      begin
        Engine.DrawBar(4, 88, 16, 16, MakeColor(0, 0, 0, 128));
        MM.Fonts.OutText(#130, 8, 92, mjLeft);
      end;
      if fCurrentMapNo < MapList.Count - 1 then
      begin
        Engine.DrawBar(236, 88, 16, 16, MakeColor(0, 0, 0, 128));
        MM.Fonts.OutText(#131, 240, 92, mjLeft);
      end;

      if Engine.HasGamepad then
      begin
        MM.Fonts['Purple'].OutText(#128' PLAY', 0, 184, mjLeft);
        MM.Fonts['Purple'].OutText(#129' BACK', LOGICAL_WINDOW_WIDTH, 184, mjRight);
      end
      else
      begin
        MM.Fonts.OutText(#5'USE '#6'ARROWS'#5' TO SELECT MAP', LOGICAL_WINDOW_WIDTH div 2, LOGICAL_WINDOW_HEIGHT - 24, mjCenter);
        MM.Fonts.OutText(#5'PRESS '#6'SPACE'#5' TO CONTINUE', LOGICAL_WINDOW_WIDTH div 2, LOGICAL_WINDOW_HEIGHT - 16, mjCenter);
        MM.Fonts.OutText(#6'ESCAPE'#5' TO GO BACK', LOGICAL_WINDOW_WIDTH div 2, LOGICAL_WINDOW_HEIGHT - 8, mjCenter);
      end;

    Engine.EndLogicalFrame;

    if Engine.IsLeftPressed and (fCurrentMapNo > 0) then
    begin
      Dec(fCurrentMapNo);
      LoadPreview(fCurrentMapNo);
    end
    else if Engine.IsRightPressed and (fCurrentMapNo < MapList.Count - 1) then
    begin
      Inc(fCurrentMapNo);
      LoadPreview(fCurrentMapNo);
    end;

    if Engine.IsConfirmPressed then
      Result := fCurrentMapNo + 1
    else if Engine.IsBackPressed then
      Result := RES_BACK
    else if Engine.ShouldTerminate then
      Result := RES_TERMINATE;
  until Result <> RES_NONE;
end;

end.
