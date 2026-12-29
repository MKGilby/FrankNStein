{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSOpenMPT;

{$mode delphi}{$H+}

interface

uses
  SysUtils, dynlibs;

type
  POpenMPTModule = Pointer;
  PPAnsiChar = ^PAnsiChar;

  TOpenMPTGetLibraryVersion = function: UInt32; cdecl;
  TOpenMPTModuleCreateFromMemory2 = function(
    filedata: Pointer;
    filesize: PtrUInt;
    logfunc: Pointer;
    loguser: Pointer;
    errfunc: Pointer;
    erruser: Pointer;
    error: PInteger;
    error_message: PPAnsiChar;
    ctls: Pointer
  ): POpenMPTModule; cdecl;
  TOpenMPTModuleDestroy = procedure(mod_: POpenMPTModule); cdecl;
  TOpenMPTModuleSetRepeatCount = function(mod_: POpenMPTModule; repeat_count: Int32): Int32; cdecl;
  TOpenMPTModuleSetPositionSeconds = function(mod_: POpenMPTModule; seconds: Double): Double; cdecl;
  TOpenMPTModuleReadInterleavedStereo = function(
    mod_: POpenMPTModule;
    samplerate: Int32;
    count: PtrUInt;
    interleaved_stereo: PSmallInt
  ): PtrUInt; cdecl;

var
  openmpt_get_library_version: TOpenMPTGetLibraryVersion = nil;
  openmpt_module_create_from_memory2: TOpenMPTModuleCreateFromMemory2 = nil;
  openmpt_module_destroy: TOpenMPTModuleDestroy = nil;
  openmpt_module_set_repeat_count: TOpenMPTModuleSetRepeatCount = nil;
  openmpt_module_set_position_seconds: TOpenMPTModuleSetPositionSeconds = nil;
  openmpt_module_read_interleaved_stereo: TOpenMPTModuleReadInterleavedStereo = nil;

function LoadOpenMPTLibrary: Boolean;
procedure UnloadOpenMPTLibrary;
function IsOpenMPTLoaded: Boolean;
function GetOpenMPTVersionString: string;

implementation

uses
  FNSLog;

var
  LibHandle: TLibHandle = NilHandle;

function TryLoadFromPath(const AName: string): TLibHandle;
begin
  Result := LoadLibrary(AName);
end;

function LoadOpenMPTLibrary: Boolean;
var
  ExeDir: string;
begin
  if LibHandle <> NilHandle then
    Exit(True);

  ExeDir := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));

  {$IFDEF WINDOWS}
  LibHandle := TryLoadFromPath(ExeDir + 'libopenmpt.dll');
  if LibHandle = NilHandle then
    LibHandle := TryLoadFromPath('libopenmpt.dll');
  if LibHandle = NilHandle then
    LibHandle := TryLoadFromPath(ExeDir + 'libopenmpt-0.dll');
  if LibHandle = NilHandle then
    LibHandle := TryLoadFromPath('libopenmpt-0.dll');
  {$ELSE}
  LibHandle := TryLoadFromPath(ExeDir + 'libopenmpt.so.0');
  if LibHandle = NilHandle then
    LibHandle := TryLoadFromPath('libopenmpt.so.0');
  if LibHandle = NilHandle then
    LibHandle := TryLoadFromPath('libopenmpt.so');
  {$ENDIF}

  if LibHandle = NilHandle then
  begin
    Log.LogWarning('libopenmpt dynamic library not found; tracker music playback disabled.', 'FNSOpenMPT');
    Exit(False);
  end;

  openmpt_get_library_version := TOpenMPTGetLibraryVersion(GetProcedureAddress(LibHandle, 'openmpt_get_library_version'));
  openmpt_module_create_from_memory2 := TOpenMPTModuleCreateFromMemory2(GetProcedureAddress(LibHandle, 'openmpt_module_create_from_memory2'));
  openmpt_module_destroy := TOpenMPTModuleDestroy(GetProcedureAddress(LibHandle, 'openmpt_module_destroy'));
  openmpt_module_set_repeat_count := TOpenMPTModuleSetRepeatCount(GetProcedureAddress(LibHandle, 'openmpt_module_set_repeat_count'));
  openmpt_module_set_position_seconds := TOpenMPTModuleSetPositionSeconds(GetProcedureAddress(LibHandle, 'openmpt_module_set_position_seconds'));
  openmpt_module_read_interleaved_stereo := TOpenMPTModuleReadInterleavedStereo(GetProcedureAddress(LibHandle, 'openmpt_module_read_interleaved_stereo'));

  if (not Assigned(openmpt_module_create_from_memory2)) or
     (not Assigned(openmpt_module_destroy)) or
     (not Assigned(openmpt_module_read_interleaved_stereo)) then
  begin
    Log.LogError('Loaded libopenmpt library is missing required C API exports.', 'FNSOpenMPT');
    UnloadOpenMPTLibrary;
    Exit(False);
  end;

  Log.LogStatus('Loaded libopenmpt ' + GetOpenMPTVersionString, 'FNSOpenMPT');
  Result := True;
end;

procedure UnloadOpenMPTLibrary;
begin
  openmpt_get_library_version := nil;
  openmpt_module_create_from_memory2 := nil;
  openmpt_module_destroy := nil;
  openmpt_module_set_repeat_count := nil;
  openmpt_module_set_position_seconds := nil;
  openmpt_module_read_interleaved_stereo := nil;

  if LibHandle <> NilHandle then
  begin
    UnloadLibrary(LibHandle);
    LibHandle := NilHandle;
  end;
end;

function IsOpenMPTLoaded: Boolean;
begin
  Result := (LibHandle <> NilHandle) and Assigned(openmpt_module_read_interleaved_stereo);
end;

function GetOpenMPTVersionString: string;
var
  V: UInt32;
begin
  if Assigned(openmpt_get_library_version) then
  begin
    V := openmpt_get_library_version();
    Result := Format('%d.%d.%d', [(V shr 24) and $FF, (V shr 16) and $FF, V and $FFFF]);
  end
  else
    Result := 'unknown';
end;

finalization
  UnloadOpenMPTLibrary;

end.
