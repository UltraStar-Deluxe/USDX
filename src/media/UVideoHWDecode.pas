{* UltraStar Deluxe - Karaoke Game
 *
 * UltraStar Deluxe is the legal property of its developers, whose names
 * are too numerous to list here. Please refer to the COPYRIGHT
 * file distributed with this source distribution.
 *
 * This program is free software; you can redistribute it and/or
 * modify it under the terms of the GNU General Public License
 * as published by the Free Software Foundation; either version 2
 * of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program; see the file COPYING. If not, write to
 * the Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
 * Boston, MA 02110-1301, USA.
 *}

unit UVideoHWDecode;

// Decides if and how a video is decoded with hardware, using FFmpeg's own
// hardware decoding API (no extra libraries). The decoded frames are copied
// back to RAM by UVideo, so this works the same on all platforms.
// The choices follow mpv's "auto-copy-safe" defaults.

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  avcodec,
  avutil;

// True if the HardwareVideoDecoding setting allows it and hardware decoders
// for this codec are known to work well.
function HWDecodingWanted(CodecID: TAVCodecID): boolean;

// The default decoder can be a software-only one (e.g. libdav1d for AV1).
// Returns FFmpeg's own decoder for the codec if it supports hardware decoding
// and DefaultCodec does not, otherwise nil. Such a decoder may only work with
// hardware (e.g. av1), so the caller must switch to DefaultCodec if that fails.
function FindHWDecoder(CodecID: TAVCodecID; DefaultCodec: PAVCodec): PAVCodec;

// Gives CodecCtx the best available hardware device for Codec. Call before
// avcodec_open2(). Returns the pixel format of hardware decoded frames, or -1
// if no device could be used.
function AttachHWDevice(CodecCtx: PAVCodecContext; Codec: PAVCodec): integer;

// Copies the hardware decoded frame Src to RAM into Dst, which must not hold
// data. Asks for PreferredFormat (e.g. one that is fast to display) if it is
// >= 0. If the driver can't deliver it, PreferredFormat is set to -1 and Src's
// own format is used, also for later frames. Returns the FFmpeg result.
function DownloadHWFrame(Dst, Src: PAVFrame; var PreferredFormat: integer): integer;

// Releases the shared hardware devices.
procedure FreeHWDevices();

implementation

uses
  SysUtils,
  UIni,
  ULog,
  UMediaCore_FFmpeg;

const
  // hardware device types in order of preference, same as mpv's "auto-copy-safe".
  // Others (e.g. vulkan, d3d12va) are not used. drm is only offered by
  // patched FFmpeg builds, e.g. Raspberry Pi OS (HEVC on Pi 4/5).
  HW_DEVICE_ORDER: array[0..6] of AnsiString =
    ('d3d11va', 'dxva2', 'cuda', 'vaapi', 'vdpau', 'drm', 'videotoolbox');

  // codecs to decode with hardware, same as mpv's default "hwdec-codecs".
  // Hardware decoders for other codecs (e.g. mpeg4, wmv3) are often buggy.
  HW_CODECS: array[0..10] of AnsiString =
    ('h264', 'vc1', 'hevc', 'vp8', 'vp9', 'av1', 'prores', 'prores_raw', 'ffv1', 'dpx', 'apv');

var
  // hardware devices, created on first use and shared by all videos
  HWDevices: array of record
    DeviceType: TAVHWDeviceType;
    Context: PAVBufferRef; // nil if the device could not be created
  end;

function HWDecodingWanted(CodecID: TAVCodecID): boolean;
var
  Desc: PAVCodecDescriptor;
  I: integer;
begin
  Result := false;
  if Ini.HardwareVideoDecoding = 0 then
    Exit;
  Desc := avcodec_descriptor_get(CodecID);
  if Desc <> nil then
    for I := 0 to High(HW_CODECS) do
      if AnsiString(Desc^.name) = HW_CODECS[I] then
        Exit(true);
end;

// Returns the HW_DEVICE_ORDER index of a hardware config or -1 if we don't use it.
function HWConfigRank(Config: PAVCodecHWConfig): integer;
begin
  if (Config^.methods and AV_CODEC_HW_CONFIG_METHOD_HW_DEVICE_CTX) <> 0 then
    for Result := 0 to High(HW_DEVICE_ORDER) do
      if AnsiString(av_hwdevice_get_type_name(Config^.device_type)) = HW_DEVICE_ORDER[Result] then
        Exit;
  Result := -1;
end;

function HasUsableHWConfig(Codec: PAVCodec): boolean;
var
  I: integer;
  Config: PAVCodecHWConfig;
begin
  Result := false;
  if Codec = nil then
    Exit;
  I := 0;
  Config := avcodec_get_hw_config(Codec, I);
  while (Config <> nil) and not Result do
  begin
    Result := HWConfigRank(Config) >= 0;
    Inc(I);
    Config := avcodec_get_hw_config(Codec, I);
  end;
end;

function FindHWDecoder(CodecID: TAVCodecID; DefaultCodec: PAVCodec): PAVCodec;
var
  Desc: PAVCodecDescriptor;
begin
  Result := nil;
  Desc := avcodec_descriptor_get(CodecID);
  if (Desc = nil) or HasUsableHWConfig(DefaultCodec) then
    Exit;
  Result := avcodec_find_decoder_by_name(Desc^.name);
  if (Result = DefaultCodec) or not HasUsableHWConfig(Result) then
    Result := nil;
end;

// Returns the shared device of the given type or nil if it can't be created.
function GetHWDevice(DeviceType: TAVHWDeviceType): PAVBufferRef;
var
  FFmpegCore: TMediaCore_FFmpeg;
  I: integer;
  errnum: integer;
begin
  FFmpegCore := TMediaCore_FFmpeg.GetInstance();
  FFmpegCore.LockAVCodec();
  try
    for I := 0 to High(HWDevices) do
      if HWDevices[I].DeviceType = DeviceType then
        Exit(HWDevices[I].Context);

    Result := nil;
    errnum := av_hwdevice_ctx_create(@Result, DeviceType, nil, nil, 0);
    if errnum < 0 then
    begin
      Result := nil;
      Log.LogInfo('Hardware video decoding with ' + av_hwdevice_get_type_name(DeviceType) +
                  ' not available (' + FFmpegCore.GetErrorString(errnum) + ')', 'UVideoHWDecode');
    end
    else
      Log.LogInfo('Hardware video decoding with ' + av_hwdevice_get_type_name(DeviceType) +
                  ' available', 'UVideoHWDecode');

    // also remember failures, so we don't try again for every video
    SetLength(HWDevices, Length(HWDevices) + 1);
    HWDevices[High(HWDevices)].DeviceType := DeviceType;
    HWDevices[High(HWDevices)].Context := Result;
  finally
    FFmpegCore.UnlockAVCodec();
  end;
end;

function AttachHWDevice(CodecCtx: PAVCodecContext; Codec: PAVCodec): integer;
var
  P, I: integer;
  Config: PAVCodecHWConfig;
  Device: PAVBufferRef;
begin
  Result := -1;
  // with FFmpeg 4 the codec context is reused if a codec fails to open
  av_buffer_unref(@CodecCtx^.hw_device_ctx);

  for P := 0 to High(HW_DEVICE_ORDER) do
  begin
    I := 0;
    Config := avcodec_get_hw_config(Codec, I);
    while Config <> nil do
    begin
      if HWConfigRank(Config) = P then
      begin
        Device := GetHWDevice(Config^.device_type);
        if Device <> nil then
        begin
          CodecCtx^.hw_device_ctx := av_buffer_ref(Device);
          if CodecCtx^.hw_device_ctx <> nil then
          begin
            Log.LogInfo('Trying hardware decoding with ' + HW_DEVICE_ORDER[P], 'UVideoHWDecode');
            Exit(ord(Config^.pix_fmt));
          end;
        end;
        Break; // this device type is not available, try the next one
      end;
      Inc(I);
      Config := avcodec_get_hw_config(Codec, I);
    end;
  end;
end;

function DownloadHWFrame(Dst, Src: PAVFrame; var PreferredFormat: integer): integer;
begin
  Result := -1;
  if (PreferredFormat >= 0) then
  begin
    Dst^.format := PreferredFormat;
    Result := av_hwframe_transfer_data(Dst, Src, 0);
    if (Result < 0) then
    begin
      PreferredFormat := -1;
      av_frame_unref(Dst);
    end;
  end;
  if (Result < 0) then
    Result := av_hwframe_transfer_data(Dst, Src, 0);
end;

procedure FreeHWDevices();
var
  I: integer;
begin
  for I := 0 to High(HWDevices) do
    av_buffer_unref(@HWDevices[I].Context);
  SetLength(HWDevices, 0);
end;

end.
