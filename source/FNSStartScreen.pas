{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSStartScreen;

{$mode delphi}{$H+}

interface

uses
  SysUtils;

type
  { TStartScreen }

  TStartScreen = class
  public
    function Run(const ABuildYear: string): Integer;
  end;

implementation

uses
  FNSShared, FNSFont;

{ TStartScreen }

function TStartScreen.Run(const ABuildYear: string): Integer;
const
  TEXT_TOP = 110;
  FLASH_DELAY_MS = 450;
var
  StartTime: Double;
  ElapsedMs: Int64;
begin
  Result := RES_NONE;
  StartTime := Engine.ElapsedSeconds;

  repeat
    Engine.BeginLogicalFrame(DefaultColor(0));

      Engine.DrawTextureAt(MM.GetTexture('Logo'), 57, 8);
      Engine.DrawTextureAt(MM.GetTexture('Speccy'), LOGICAL_WINDOW_WIDTH - 24, LOGICAL_WINDOW_HEIGHT - 48);

      ElapsedMs := Trunc((Engine.ElapsedSeconds - StartTime) * 1000.0);
      if (ElapsedMs mod (FLASH_DELAY_MS * 2)) < FLASH_DELAY_MS then
      begin
        if Engine.HasGamepad then
          MM.Fonts['White'].OutText('PRESS '#128' TO START', LOGICAL_WINDOW_WIDTH div 2, 64, mjCenter)
        else
          MM.Fonts['White'].OutText('PRESS SPACE TO START', LOGICAL_WINDOW_WIDTH div 2, 64, mjCenter);
      end;

      MM.Fonts['Blue'].OutText('FRANK N. STEIN RE-BOOTED', LOGICAL_WINDOW_WIDTH div 2, TEXT_TOP, mjCenter);
      MM.Fonts['Blue'].OutText('@1984-2011 COLIN STEWART', LOGICAL_WINDOW_WIDTH div 2, TEXT_TOP + 10, mjCenter);
      MM.Fonts['Pink'].OutText('THIS REFURBICATION @'+ABuildYear+' MKSZTSZ', LOGICAL_WINDOW_WIDTH div 2, TEXT_TOP + 22, mjCenter);
      MM.Fonts['Yellow'].OutText('MUSIC AND SOUND - MIKE FRALEY', LOGICAL_WINDOW_WIDTH div 2, TEXT_TOP + 34, mjCenter);
      MM.Fonts['Yellow'].OutText('GFX AND CODE - GILBY', LOGICAL_WINDOW_WIDTH div 2, TEXT_TOP + 44, mjCenter);
      MM.Fonts['Purple'].OutText('DEVELOPED USING RAYLIB (RAY4LAZ)', LOGICAL_WINDOW_WIDTH div 2, TEXT_TOP + 56, mjCenter);
      MM.Fonts['Purple'].OutText('AND LAZARUS (FPC ' + {$I %FPCVERSION%} + ')', LOGICAL_WINDOW_WIDTH div 2, TEXT_TOP + 66, mjCenter);

    Engine.EndLogicalFrame;

    if Engine.IsBackPressed or Engine.ShouldTerminate then
      Result := RES_TERMINATE
    else if Engine.IsConfirmPressed then
      Result := RES_SUCCESS;
  until Result <> RES_NONE;
end;

end.
