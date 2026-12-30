{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSMain;

{$mode delphi}{$H+}

interface

uses
  SysUtils;

type
  { TMain }

  TMain = class
  public
    constructor Create(const AVersion, ABuildDate: string);
    destructor Destroy; override;
    procedure Run;
  private
    fBuildYear:string;
    procedure DrawOverlay;
  end;

implementation

uses
  FNSLog, FNSAssetPaths, FNSEngine, FNSShared, FNSFont, FNSStartScreen, FNSSlotSelector,
  FNSMapSelect, FNSPlay1Map;

{ TMain }

constructor TMain.Create(const AVersion, ABuildDate: string);
var
  Title: string;
begin
  inherited Create;
  Randomize;

  {$IFDEF DEBUG}
  Log.MinLevel := llAll;
  Assets.AddDirectory('..' + PathDelim + 'data');
  Assets.AddDirectory('data');
  Assets.AddArchive('FrankNStein.pak');
  {$ELSE}
  Log.MinLevel := llStatus;
  Assets.AddArchive('FrankNStein.pak');
  Assets.AddDirectory('data');
  Assets.AddDirectory('..' + PathDelim + 'data');
  Assets.AddDirectory('.');
  {$ENDIF}

  Title := Format('Frank N Stein Refurbished V%s (%s)',
    [AVersion, StringReplace(ABuildDate, '/', '.', [rfReplaceAll])]);

  Engine := TGameEngine.Create(
    WINDOW_WIDTH,
    WINDOW_HEIGHT,
    LOGICAL_WINDOW_WIDTH,
    LOGICAL_WINDOW_HEIGHT,
    Title
  );

  LoadAssets;
  if Assigned(Audio) then
    Engine.OnFrameUpdate := Audio.Update;
  Engine.OnDrawOverlay := DrawOverlay;

  fBuildYear:=copy(ABuildDate,1,4);
end;

procedure TMain.DrawOverlay;
begin
  if Assigned(MM) then
    MM.Fonts['Lime'].OutText(Format('%.3d', [Engine.CurrentFPS]), 0, 0, mjLeft);
end;

destructor TMain.Destroy;
begin
  FreeAssets;
  FreeAndNil(Engine);
  inherited Destroy;
end;

procedure TMain.Run;
var
  Res, SelectedMap: Integer;
  StartScreen: TStartScreen;
  SlotSelector: TSlotSelector;
  MapSelect: TMapSelect;
  Play1Map: TPlay1Map;
begin
  if Assigned(Audio) then
    Audio.PlayMusic('Main');

  StartScreen := TStartScreen.Create;
  try
    Res := StartScreen.Run(fBuildYear);
  finally
    StartScreen.Free;
  end;

  if Res = RES_SUCCESS then
  begin
    repeat
      SlotSelector := TSlotSelector.Create;
      try
        Res := SlotSelector.Run;
      finally
        SlotSelector.Free;
      end;

      if Res = RES_SUCCESS then
      begin
        VMU.Slots[VMU.Config.LastUsedSlot].IsUsed := True;
        VMU.Slots[VMU.Config.LastUsedSlot].UpdateLastUsed;
        VMU.Save;

        repeat
          MapSelect := TMapSelect.Create(VMU.Slots[VMU.Config.LastUsedSlot].LastPlayedMap);
          try
            Res := MapSelect.Run;
          finally
            MapSelect.Free;
          end;

          if Res > RES_NONE then
          begin
            SelectedMap := Res - 1;
            VMU.Slots[VMU.Config.LastUsedSlot].LastPlayedMap := SelectedMap;
            VMU.Save;

            Play1Map := TPlay1Map.Create(SelectedMap);
            try
              Res := Play1Map.Run;
            finally
              Play1Map.Free;
            end;

            if Res = RES_BACK then
              Res := RES_NONE;
          end;
        until (Res = RES_TERMINATE) or (Res = RES_BACK);
      end;
    until Res = RES_TERMINATE;
  end;
end;

end.
