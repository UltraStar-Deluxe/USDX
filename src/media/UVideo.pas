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
 *
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/media/UVideo.pas $
 * $Id: UVideo.pas 3150 2015-10-20 00:07:57Z basisbit $
 *}

unit UVideo;

{*
 * based on 'An ffmpeg and SDL Tutorial' (http://www.dranger.com/ffmpeg/)
 *}

// uncomment if you want to see the debug stuff
{.$define DebugDisplay}
{.$define DebugFrames}
{.$define VideoBenchmark}
{.$define Info}

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

implementation

uses
  SysUtils,
  Math,
  ctypes,
  sdl2,
  avcodec,
  avformat,
  avutil,
  avio,
  rational,
  swscale,
  StrUtils,
  UMediaCore_FFmpeg,
  UVideoHWDecode,
  UCommon,
  UConfig,
  UIni,
  ULog,
  UMusic,
  UGraphicClasses,
  UGraphic,
  URenderer,
  UPath;

{$IF DEFINED(cpuarm)}
    // RGBA asm was added with b32a42295ad7b254f9662082d799c0aae2071c2e
    // There are no RGB/BGR asm routines yet
    {$DEFINE PIXEL_FMT_32BITS}
{$ELSEIF DEFINED(cpuaarch64)}
    // RGBA asm was added with f1148390d7ed0444f3204d10277d09cc8d034e65
    // There are no RGB/BGR asm routines yet
    {$DEFINE PIXEL_FMT_32BITS}
{$ENDIF}

const
{$IFDEF PIXEL_FMT_32BITS}
  PIXEL_FMT_SIZE   = 4;
  PIXEL_FMT_FFMPEG = AV_PIX_FMT_RGBA;
  VIDEO_TEXTURE_TYP = TEXTURE_TYPE_TRANSPARENT;
{$ELSE}
  PIXEL_FMT_SIZE   = 3;
  PIXEL_FMT_FFMPEG = AV_PIX_FMT_RGB24;
  VIDEO_TEXTURE_TYP = TEXTURE_TYPE_PLAIN;
{$ENDIF}

  BUFFER_ALIGN = 32;

  // AVPixelFormat values (stable in all FFmpeg versions)
  PIX_FMT_YUV420P  = 0;
  PIX_FMT_YUVJ420P = 12; // full range
  PIX_FMT_YUVJ422P = 13; // full range
  PIX_FMT_YUVJ444P = 14; // full range
  PIX_FMT_NV12     = 23;

  // AVColorSpace and AVColorRange values (stable in all FFmpeg versions)
  AVCOL_SPC_BT709     = 1;
  AVCOL_SPC_FCC       = 4;
  AVCOL_SPC_BT470BG   = 5;
  AVCOL_SPC_SMPTE170M = 6;
  AVCOL_RANGE_JPEG    = 2; // full range

type
  // A video frame on its way to the texture: PrepareFrame fills it (FFmpeg work
  // only), ShowFrame uploads it to the texture (OpenGL work only).
  TVideoFrame = record
    Frame:     PAVFrame; // the decoded frame (copied to RAM if hardware decoded)
    Converted: PAVFrame; // own buffer (av_image_alloc) for frames converted by swscale
    UseConverted: boolean; // upload Converted instead of Frame
    NV12, BT709, FullRange: boolean; // YUV output only
  end;

  IVideo_FFmpeg = interface (IVideo)
  ['{E640E130-C8C0-4399-AF02-67A3569313AB}']
    function Open(const FileName: IPath): boolean;
  end;

  TVideo_FFmpeg = class( TInterfacedObject, IVideo_FFmpeg )
  private
    fOpened: boolean;     //**< stream successfully opened
    fPaused: boolean;     //**< stream paused
    fEOF: boolean;        //**< end-of-file state

    fLoop: boolean;       //**< looping enabled

    fStream:        PAVStream;
    fStreamIndex :  integer;
    fFormatContext: PAVFormatContext;
    fCodecContext:  PAVCodecContext;
    fCodec:         PAVCodec;

    fAVFrame:     PAVFrame; // frame from the decoder
    fFrame:       TVideoFrame; // frame for the texture
    fHWPixFmt:    integer;  // pixel format of hardware decoded frames, -1 if not used
    fSwsSrcFormat: integer; // source pixel format of fSwScaleContext
    fYUVOutput:   boolean;  // fFrameTex takes YUV frames, the GPU converts them to RGB
    fTransferFmt: integer;  // format to ask for when copying hardware frames, -1 for their own format
    fHWLogged:    boolean;  // "Hardware decoding active" was logged
    fSoftwareCodec: PAVCodec; // decoder to switch to if hardware decoding fails after opening
    fHWFailed:    boolean;  // set by SelectFormat when FFmpeg could not use the hardware decoder
    fSeekTime:    real;     // decoding restarts there after a decoder switch (last seek or failed frame)

    fFrameTex:    TTexture;
    fFrameTexValid: boolean; //**< if true, fFrameTex contains the current frame
    fTexWidth, fTexHeight: cardinal;
    fScaledWidth, fScaledHeight: cardinal;
    fSwScaleContext: PSwsContext;
    fScreen:          integer; //actual screen to draw on

    fPosX:    double;
    fPosY:    double;
    fPosZ:    double;
    fWidth:   double;
    fHeight:  double;

    fFrameRange:        TRectCoords;

    fAlpha:             double;

    fAspect: real;        //**< width/height ratio
    fAspectCorrection: TAspectCorrection;

    fFrameDuration: extended; //**< duration of a video frame in seconds (= 1/fps)
    fFrameTime: extended; //**< video time position (absolute)
    fNextFrameTime: extended; //**< video time position (absolute)
    fLoopTime: extended;  //**< start time of the current loop
    fPreferDTS: boolean;

    procedure Reset();
    function OpenCodec(Codec: PAVCodec; UseHW: boolean): integer;
    function SwitchToSoftwareDecoder(): boolean;
    function DecodeFrame(): boolean;
    function PrepareFrame(): boolean;
    function ConvertFrame(Src: PAVFrame): boolean;
    procedure ShowFrame();
    procedure SynchronizeTime(Frame: PAVFrame; pts: double);

    procedure GetVideoRect(var ScreenRect, TexRect: TRectCoords);
    procedure DrawBorders(ScreenRect: TRectCoords);

    procedure ShowDebugInfo();

  public
    constructor Create;
    destructor Destroy; override;

    function Open(const FileName: IPath): boolean;
    procedure Close;

    procedure Play;
    procedure Pause;
    procedure Stop;

    procedure SetLoop(Enable: boolean);
    function GetLoop(): boolean;

    procedure SetPosition(Time: real);
    function GetPosition: real;

    procedure SetScreen(Screen: integer);
    function GetScreen(): integer;

    procedure SetScreenPosition(X, Y, Z: double);
    procedure GetScreenPosition(var X, Y, Z: double);

    procedure SetWidth(Width: double);
    function GetWidth(): double;

    procedure SetHeight(Height: double);
    function GetHeight(): double;

    {**
     * Sub-image of the video frame to draw.
     * This can be used for zooming or similar purposes.
     *}
     procedure SetFrameRange(Range: TRectCoords);
     function GetFrameRange(): TRectCoords;

     function GetFrameAspect(): real;

     procedure SetAspectCorrection(AspectCorrection: TAspectCorrection);
     function GetAspectCorrection(): TAspectCorrection;

     procedure SetAlpha(Alpha: double);
     function GetAlpha(): double;

     procedure SetReflection(Enabled: boolean);
     function GetReflection: boolean;
     procedure SetReflectionSpacing(Spacing: double);
     function GetReflectionSpacing(): double;

     procedure GetFrame(Time: Extended);
     procedure Draw();
  end;

  TVideoPlayback_FFmpeg = class( TInterfacedObject, IVideoPlayback )
  private
    fInitialized: boolean;

  public
    function GetName: String;

    function Init(): boolean;
    function Finalize: boolean;

    function Open(const FileName : IPath): IVideo;
  end;

var
  FFmpegCore: TMediaCore_FFmpeg;
  PreferredCodecs: array of PAVCodec;
  PreferredCodecsParsed: boolean = false;

// Call after sws_scale
procedure ClearMMXState();
begin
  {$IF LIBSWSCALE_VERSION < 8003000}
  {$IF DEFINED(CPUX86_64) or DEFINED(CPUX86)}
  // Unscaled conversion with libswscale lacked the emms instruction.
  // With FFmpeg 7.1 these mmx(ext) implementations have been removed.
  // I assume you won't run this game on an x86 system that does not yet support mmx.
  asm
    emms
  end ['st(0)','st(1)','st(2)','st(3)','st(4)','st(5)','st(6)','st(7)',
       'mm0','mm1','mm2','mm3','mm4','mm5','mm6','mm7'];
  {$ENDIF}
  {$ENDIF}
end;

function IsSupportedScalingInput(Fmt: TAVPixelFormat): boolean;
begin
  Result := false;
  if sws_isSupportedInput(Fmt) > 0 then
    Result := true;
end;

function SelectFormat(CodecCtx: PAVCodecContext; Formats: PAVPixelFormat): TAVPixelFormat; cdecl;
var
  Fmt: PAVPixelFormat;
begin
  // prefer the hardware format. If FFmpeg fails to initialize the hardware
  // decoder, it calls this again without that format (software fallback).
  if TVideo_FFmpeg(CodecCtx^.opaque).fHWPixFmt >= 0 then
  begin
    Fmt := Formats;
    while ord(Fmt^) <> -1 do
    begin
      if ord(Fmt^) = TVideo_FFmpeg(CodecCtx^.opaque).fHWPixFmt then
        Exit(Fmt^);
      Inc(Fmt);
    end;
    // FFmpeg could not initialize the hardware decoder
    TVideo_FFmpeg(CodecCtx^.opaque).fHWFailed := true;
  end;

  while ord(Formats^) <> -1 do
  begin
    if IsSupportedScalingInput(Formats^) then
      break;
    Inc(Formats);
  end;
  Result := Formats^;
end;

function IsCodecUsable(Codec: PAVCodec): boolean;
var
  Fmt: PAVPixelFormat;
begin
  Result := true;
  if Codec^.type_ <> AVMEDIA_TYPE_VIDEO then
    Result := false;

  if Result and (
     av_codec_is_decoder(Codec) = 0
     ) then
    Result := false;

  if Result then
  begin
    {$IF LIBAVCODEC_VERSION_MAJOR >= 62}
    if (avcodec_get_supported_config(nil, codec, AV_CODEC_CONFIG_PIX_FORMAT, 0, @Fmt, nil) = 0) and (Fmt <> nil) then
    {$ELSE}
    Fmt := Codec^.pix_fmts;
    if (Fmt <> nil) then
    {$ENDIF}
    begin
      Result := false;
      // -1 is the value of AV_PIX_FMT_NONE, which terminates the pixel format list
      while ord(Fmt^) <> -1 do
      begin
        if IsSupportedScalingInput(Fmt^) then
        begin
          Result := true;
          break;
        end;
        Inc(Fmt);
      end;
    end;
  end;
end;

procedure ParsePreferredCodecs();
var
  I: integer;
  J: integer;
  NumCodecs: integer;
  ListCodecs: boolean;
  CodecName: ansistring;
  FormatDesc: PAVCodecDescriptor;
  FormatName: PAnsiChar;
  Codec: PAVCodec;
  Codec2: PAVCodec;
  CodecIterator: pointer;

const
  CodecDelims = [' ', ','];
begin
  ListCodecs := false;
  NumCodecs := WordCount(Ini.PreferredCodecNames, CodecDelims);
  SetLength(PreferredCodecs, NumCodecs);
  J := 0;
  for I := 1 to NumCodecs do
  begin
    CodecName := ExtractWord(I, Ini.PreferredCodecNames, CodecDelims);
    Codec := avcodec_find_decoder_by_name(PAnsiChar(CodecName));
    if Codec = nil then
    begin
      Log.LogError('Unknown preferred codec ' + CodecName, 'TVideo_FFmpeg');
      ListCodecs := true;
    end
    else if not IsCodecUsable(Codec) then
    begin
      Log.LogError('Can''t use ' + CodecName, 'TVideo_FFmpeg');
    end
    else
    begin
      PreferredCodecs[J] := Codec;
      Inc(J);
    end
  end;
  SetLength(PreferredCodecs, J);

  if ListCodecs then
  begin
    Log.LogInfo('Valid non-default codecs are:', 'TVideo_FFmpeg');
    CodecIterator := nil;
    Codec := av_codec_iterate(@CodecIterator);

    while Codec <> nil do
    begin
      if IsCodecUsable(Codec) then
      begin
        Codec2 := avcodec_find_decoder(Codec^.id);
        if strcomp(Codec2^.name, Codec^.name) <> 0 then
        begin
            FormatName := nil;
            FormatDesc := avcodec_descriptor_get(Codec^.id);
            if FormatDesc <> nil then
            begin
              FormatName := FormatDesc^.long_name;
              if FormatName = nil then
                FormatName := FormatDesc^.name;
            end;
            if FormatName <> nil then
              Log.LogInfo('    ' + Codec^.name, FormatName)
            else
              Log.LogInfo('    ' + Codec^.name, 'ID ' + inttostr(ord(Codec^.id)));
        end;
      end;
      Codec := av_codec_iterate(@CodecIterator);
    end;
  end;
  PreferredCodecsParsed := true;
end;


{*------------------------------------------------------------------------------
 * TVideoPlayback_ffmpeg
 *------------------------------------------------------------------------------}

function  TVideoPlayback_FFmpeg.GetName: String;
begin
  result := 'FFmpeg_Video';
end;

function TVideoPlayback_FFmpeg.Init(): boolean;
begin
  Result := true;

  if (fInitialized) then
    Exit;
  fInitialized := true;

  FFmpegCore := TMediaCore_FFmpeg.GetInstance();

end;

function TVideoPlayback_FFmpeg.Finalize(): boolean;
begin
  FreeHWDevices();
  Result := true;
end;

function TVideoPlayback_FFmpeg.Open(const FileName : IPath): IVideo;
var
  Video: IVideo_FFmpeg;
begin
  Video := TVideo_FFmpeg.Create;
  if Video.Open(FileName) then
    Result := Video
  else
    Result := nil;
end;


{* TVideo_FFmpeg *}

constructor TVideo_FFmpeg.Create;
begin
  Reset();
end;

destructor TVideo_FFmpeg.Destroy;
begin
  Close();
end;

function TVideo_FFmpeg.Open(const FileName : IPath): boolean;
var
  errnum: Integer;
  AudioStreamIndex: integer;
  r_frame_rate: cdouble;
  PossibleCodecs: array of PAVCodec;
  Codec, DefaultCodec, NativeCodec: PAVCodec;
  UseHW: boolean;
  CodecID: TAVCodecID;

  function ReduceSize: boolean;
  var
    tex, scale: ^cardinal;
  begin
    Result := false;
    if fTexWidth >= fAspect * fTexHeight then
    begin
      tex := @fTexWidth;
      scale := @fScaledWidth;
    end
    else
    begin
      tex := @fTexHeight;
      scale := @fScaledHeight;
    end;
    if tex^ > 64 then
    begin
      tex^ := 1 shl BsrDWord(tex^ - 1);
      scale^ := tex^;
      Result := true;
    end;
  end;

begin
  Result := false;
  Reset();

  FFmpegCore.LockAVCodec();
  if not PreferredCodecsParsed then
    ParsePreferredCodecs;
  FFmpegCore.UnlockAVCodec();

  // use custom 'ufile' protocol for UTF-8 support
  errnum := FFmpegCore.AVFormatOpenInput(@fFormatContext, PAnsiChar(UTF8ToAnsi(FileName.ToUTF8)));//'ufile:'+FileName.ToUTF8));
  if (errnum <> 0) then
  begin
    Log.LogError('Failed to open file "'+ FileName.ToNative +'" ('+FFmpegCore.GetErrorString(errnum)+'::'+IntToStr(errnum)+')');
    Exit;
  end;

  // update video info
  errnum := avformat_find_stream_info(fFormatContext, nil);
  if (errnum < 0) then
  begin
    Log.LogError('No stream info found', 'TVideoPlayback_ffmpeg.Open');
    Close();
    Exit;
  end;

  // find video stream
  FFmpegCore.FindStreamIDs(fFormatContext, fStreamIndex, AudioStreamIndex);
  if (fStreamIndex < 0) then
  begin
    Log.LogError('No video stream found', 'TVideoPlayback_ffmpeg.Open');
    Close();
    Exit;
  end;
  Log.LogInfo('VideoStreamIndex : ' + inttostr(fStreamIndex), 'TVideoPlayback_ffmpeg.Open');

  fStream := PPAVStream(PtrUInt(fFormatContext^.streams) + fStreamIndex * Sizeof(pointer))^;
{$IF LIBAVFORMAT_VERSION < 59000000}
  CodecID := fStream^.codec^.codec_id;
{$ELSE}
  CodecID := fStream^.codecpar^.codec_id;
{$ENDIF}

  fPreferDTS := false;
  // workaround for FFmpeg bug #6560
  if (LeftStr(fFormatContext^.iformat^.name, 4) = 'mov,') or (fFormatContext^.iformat^.name = 'mov') then
    fPreferDTS := true;

  SetLength(PossibleCodecs, 0);
  for Codec in PreferredCodecs do
    if Codec^.id = CodecID then
    begin
      SetLength(PossibleCodecs, Length(PossibleCodecs) + 1);
      PossibleCodecs[High(PossibleCodecs)] := Codec;
    end;
  DefaultCodec := avcodec_find_decoder(CodecID);
  // the default decoder can be a software-only one (e.g. libdav1d for AV1),
  // then try FFmpeg's own decoder, which may support hardware decoding
  UseHW := HWDecodingWanted(CodecID);
  NativeCodec := nil;
  if UseHW then
    NativeCodec := FindHWDecoder(CodecID, DefaultCodec);
  SetLength(PossibleCodecs, Length(PossibleCodecs) + 2);
  PossibleCodecs[High(PossibleCodecs) - 1] := NativeCodec;
  PossibleCodecs[High(PossibleCodecs)] := DefaultCodec;

  errnum := -1;
  for Codec in PossibleCodecs do
  begin
    if Codec = nil then
      continue;
    errnum := OpenCodec(Codec, UseHW);
    if errnum >= 0 then
      Break;
  end;
  if (errnum >= 0) and (fCodec = NativeCodec) then
    fSoftwareCodec := DefaultCodec;
  if (errnum < 0) then
  begin
    Log.LogError('No matching codec found', 'TVideoPlayback_ffmpeg.Open');
    Close();
    Exit;
  end
  else
    Log.LogInfo('Using ' + fCodec^.name + ' codec', 'TVideoPlayback_ffmpeg.Open');

  {$ifdef DebugDisplay}
  DebugWriteln('Found a matching Codec: '+ fCodecContext^.Codec.Name + sLineBreak +
    sLineBreak +
    '  Width = '+inttostr(fCodecContext^.width) +
    ', Height='+inttostr(fCodecContext^.height) + sLineBreak +
    '  Aspect    : '+inttostr(fCodecContext^.sample_aspect_ratio.num) + '/' +
                     inttostr(fCodecContext^.sample_aspect_ratio.den) + sLineBreak +
    '  Framerate : '+inttostr(fCodecContext^.framerate.num) + '/' +
                     inttostr(fCodecContext^.framerate.den));
  {$endif}

  // calculate some information for video display
  fAspect := av_q2d(fCodecContext^.sample_aspect_ratio);
  if (fAspect = 0) then
    fAspect := fCodecContext^.width /
               fCodecContext^.height
  else
    fAspect := fAspect * fCodecContext^.width /
                         fCodecContext^.height;

  r_frame_rate := av_q2d(fStream^.r_frame_rate);

  fFrameDuration := 1/r_frame_rate;

  // hack to get reasonable framerate (for divx and others)
  if (fFrameDuration < 0.02) then // 0.02 <-> 50 fps
  begin
    fFrameDuration := r_frame_rate;
    while (fFrameDuration > 50) do
      fFrameDuration := fFrameDuration/10;
    fFrameDuration := 1/fFrameDuration;
  end;

  Log.LogInfo('Framerate: '+inttostr(floor(1/fFrameDuration))+'fps', 'TVideoPlayback_ffmpeg.Open');

  fTexWidth   := fCodecContext^.width;
  fTexHeight  := fCodecContext^.height;
  fScaledWidth := fCodecContext^.width;
  fScaledHeight := fCodecContext^.height;
  while (Max(fTexWidth, fTexHeight) > Renderer.MaxTextureSize) do
  begin
    if not ReduceSize() then
    begin
      Log.LogError('Failed to create video texture', 'TVideoPlayback_ffmpeg.Open');
      Close();
      Exit;
    end;
  end;
  FreeAndNil(fFrameTex);
  // let the GPU convert YUV to RGB if possible (not if the video had to be scaled down)
  if (fScaledWidth = cardinal(fCodecContext^.width)) and (fScaledHeight = cardinal(fCodecContext^.height)) then
    fFrameTex := Renderer.CreateYUVTexture(fCodecContext^.width, fCodecContext^.height);
  fYUVOutput := (fFrameTex <> nil);
  if fYUVOutput then
    fTransferFmt := PIX_FMT_NV12
  else
  begin
    fFrameTex := Renderer.CreateTexture(nil, PATH_NONE, fTexWidth, fTexHeight, VIDEO_TEXTURE_TYP, false);
    // much faster to convert to RGB than NV12
    fTransferFmt := PIX_FMT_YUV420P;
  end;

  // allocate the decoder's frame and the frames for the texture
  fAVFrame := av_frame_alloc();
  fFrame.Frame := av_frame_alloc();
  fFrame.Converted := av_frame_alloc();
  if ((fAVFrame = nil) or (fFrame.Frame = nil) or (fFrame.Converted = nil)) then
  begin
    Log.LogError('Failed to allocate buffers', 'TVideoPlayback_ffmpeg.Open');
    Close();
    Exit;
  end;

  // the YUV output creates its buffer and scaler only when needed (ConvertFrame)
  if fYUVOutput then
  begin
    fOpened := true;
    Result := true;
    Exit;
  end;

  errnum := av_image_alloc(@fFrame.Converted^.data[0], @fFrame.Converted^.linesize[0],
                           (fScaledWidth + BUFFER_ALIGN - 1) and -BUFFER_ALIGN, fScaledHeight,
                           PIXEL_FMT_FFMPEG, BUFFER_ALIGN);
  if (errnum < 0) then
  begin
    Log.LogError('av_image_alloc failed: ' + FFmpegCore.GetErrorString(errnum), 'TVideoPlayback_ffmpeg.Open');
    Close();
    Exit;
  end;

  // if available get a SWScale-context -> faster than the deprecated img_convert().
  // SWScale has accelerated support for PIX_FMT_RGB32/PIX_FMT_BGR24/PIX_FMT_BGR565/PIX_FMT_BGR555.
  // Note: PIX_FMT_RGB32 is a BGR- and not an RGB-format (maybe a bug)!!!
  // The BGR565-formats (GL_UNSIGNED_SHORT_5_6_5) is way too slow because of its
  // bad OpenGL support. The BGR formats have MMX(2) implementations but no speed-up
  // could be observed in comparison to the RGB versions.
  fSwScaleContext := sws_getContext(
      fCodecContext^.width, fCodecContext^.height,
      fCodecContext^.pix_fmt,
      fScaledWidth, fScaledHeight,
      PIXEL_FMT_FFMPEG,
      SWS_FAST_BILINEAR, nil, nil, nil);
  if (fSwScaleContext = nil) then
  begin
    Log.LogError('Failed to get swscale context', 'TVideoPlayback_ffmpeg.Open');
    Close();
    Exit;
  end;
  fSwsSrcFormat := ord(fCodecContext^.pix_fmt);

  fOpened := true;
  Result := true;
end;

// Creates and opens fCodecContext for Codec. Returns the avcodec_open2 result.
function TVideo_FFmpeg.OpenCodec(Codec: PAVCodec; UseHW: boolean): integer;
begin
  Result := -1;
  fCodec := Codec;
  fCodecContext := FFmpegCore.GetCodecContext(fStream, fCodec);
  if fCodecContext = nil then
    Exit;

  fCodecContext^.opaque := Self;
  fCodecContext^.get_format := @SelectFormat;
  // hardware decoded frames are copied back to RAM in GetFrame()
  fHWFailed := false;
  fHWLogged := false;
  fHWPixFmt := -1;
  if UseHW then
    fHWPixFmt := AttachHWDevice(fCodecContext, fCodec)
  else
    av_buffer_unref(@fCodecContext^.hw_device_ctx); // FFmpeg 4 reuses the context

  // set debug options
  fCodecContext^.debug := 0;

  // detect bug-workarounds automatically
  fCodecContext^.workaround_bugs := FF_BUG_AUTODETECT;
  // error resilience strategy (careful/compliant/agressive/very_aggressive)
  //fCodecContext^.error_resilience := FF_ER_CAREFUL; //FF_ER_COMPLIANT;
  // allow non spec compliant speedup tricks.

  //fCodecContext^.flags2 := CODEC_FLAG2_FAST;

  // Note: avcodec_open() and avcodec_close() are not thread-safe and will
  // fail if called concurrently by different threads.
  FFmpegCore.LockAVCodec();
  try
      // by setting this explicitly to 0, it won't default to a single thread
      fCodecContext^.thread_count := 0;

      Result := avcodec_open2(fCodecContext, fCodec, nil);
  finally
    FFmpegCore.UnlockAVCodec();
  end;
  if Result < 0 then
  begin
    Log.LogError('Error ' + IntToStr(Result) + ' returned by ' + fCodec^.name, 'TVideoPlayback_ffmpeg.Open');
    {$IF LIBAVFORMAT_VERSION >= 59000000}
    avcodec_free_context(@fCodecContext);
    {$ENDIF}
  end;
end;

// Continues with fSoftwareCodec at fSeekTime after hardware decoding failed:
// some FFmpeg decoders only work with hardware (e.g. av1, while libdav1d is
// the default AV1 decoder), or frames could not be copied from the GPU.
function TVideo_FFmpeg.SwitchToSoftwareDecoder(): boolean;
var
  Codec: PAVCodec;
begin
  Codec := fSoftwareCodec;
  fSoftwareCodec := nil;
  Log.LogInfo('Hardware decoding not possible, switching to software decoding with ' + Codec^.name, 'TVideoPlayback_ffmpeg.DecodeFrame');

  FFmpegCore.LockAVCodec();
  try
    {$IF LIBAVFORMAT_VERSION < 59000000)}
    avcodec_close(fCodecContext);
    {$ELSE}
    avcodec_free_context(@fCodecContext);
    {$ENDIF}
  finally
    FFmpegCore.UnlockAVCodec();
  end;

  Result := OpenCodec(Codec, false) >= 0;
  if Result then
    SetPosition(fSeekTime)
  else
    fOpened := false;
end;

procedure TVideo_FFmpeg.Reset();
begin
  // close previously opened video
  Close();

  fOpened := False;
  fPaused := False;
  fFrameDuration := 0;
  fFrameTime := 0;
  fNextFrameTime := 0;
  fStream := nil;
  fStreamIndex := -1;
  fFrameTexValid := false;
  fHWPixFmt := -1;
  fSwsSrcFormat := -1;
  fSoftwareCodec := nil;
  fHWFailed := false;
  fSeekTime := 0;

  fEOF := false;

  fLoop := false;
  fLoopTime := 0;

  fScreen := 1;

  fPosX := 0;
  fPosY := 0;
  fPosZ := 0;
  fWidth := RenderW;
  fHeight := RenderH;

  fFrameRange.Left := 0;
  fFrameRange.Right := 1;
  fFrameRange.Upper := 0;
  fFrameRange.Lower := 1;

  fAlpha := 1;
end;

procedure TVideo_FFmpeg.Close;
begin
  av_frame_free(@fAVFrame);
  av_frame_free(@fFrame.Frame);
  if assigned(fFrame.Converted) then
    av_freep(@fFrame.Converted^.data[0]);
  av_frame_free(@fFrame.Converted);

  if (fCodecContext <> nil) then
  begin
    // avcodec_close() is not thread-safe
    FFmpegCore.LockAVCodec();
    try
      {$IF LIBAVFORMAT_VERSION < 59000000)}
      avcodec_close(fCodecContext);
      {$ELSE}
      avcodec_free_context(@fCodecContext);
      {$ENDIF}
    finally
      FFmpegCore.UnlockAVCodec();
    end;
  end;

  if (fFormatContext <> nil) then
    FFmpegCore.AVFormatCloseInput(@fFormatContext);

  {$IF LIBAVFORMAT_VERSION < 59000000)}
  fCodecContext  := nil;
  {$ENDIF}
  fFormatContext := nil;

  sws_freeContext(fSwScaleContext);
  fSwScaleContext := nil;

  FreeAndNil(fFrameTex);
  fOpened := False;
end;

procedure TVideo_FFmpeg.SynchronizeTime(Frame: PAVFrame; pts: double);
var
  FrameDelay: double;
begin
  fFrameTime := fNextFrameTime;
  if (pts <> 0) then
  begin
    // if we have pts, set video clock to it
    fFrameTime := pts;
  end;
  // update the video clock
  if fCodecContext^.framerate.num = 0 then
    FrameDelay := 0.04
  else
    FrameDelay := av_q2d(av_inv_q(fCodecContext^.framerate));
  // if we are repeating a frame, adjust clock accordingly
  FrameDelay := FrameDelay + Frame^.repeat_pict * (FrameDelay * 0.5);
  fNextFrameTime := fFrameTime + FrameDelay;
end;

{**
 * Decode a new frame from the video stream.
 * The decoded frame is stored in fAVFrame. fFrameTime is updated to the new frame's
 * time.
 * @param pts will be updated to the presentation time of the decoded frame.
 * returns true if a frame could be decoded. False if an error or EOF occured.
 *}
function TVideo_FFmpeg.DecodeFrame(): boolean;
var
  FrameFinished: Integer;
  pbIOCtx: PAVIOContext;
  errnum: integer;
  AVPacket: PAVPacket;
  pts: int64;
  dts: int64;
  fileSize: int64;
  urlError: integer;
begin
  Result := false;
  FrameFinished := 0;
  AVPacket := nil;

  if fEOF then
    Exit;

  // read packets until we have a finished frame (or there are no more packets)
  while (FrameFinished = 0) do
  begin
    if fHWFailed and (fSoftwareCodec <> nil) then
    begin
      av_packet_free(@AVPacket);
      if not SwitchToSoftwareDecoder() then
        Exit;
    end;

    errnum := avcodec_receive_frame(fCodecContext, fAVFrame);
    if errnum = 0 then
      Break;
    if errnum = AVERROR_EOF then
    begin
      fEOF := true;
      Exit;
    end;
    if errnum <> AVERROR(EAGAIN) then
      Continue;

    if (AVPacket = nil) then
      AVPacket := av_packet_alloc();
    errnum := av_read_frame(fFormatContext, AVPacket);
    if (errnum < 0) then
    begin
      // failed to read a frame, check reason

      pbIOCtx := fFormatContext^.pb;

      // check for end-of-file (EOF is not an error)
      if (avio_feof(pbIOCtx) <> 0) then
      begin
        avcodec_send_packet(fCodecContext, nil);
        Continue;
      end;

      // check for errors
      urlError := pbIOCtx^.error;
      if (urlError <> 0) then
      begin
        Log.LogError('Video decoding file error', 'TVideoPlayback_FFmpeg.DecodeFrame');
        av_packet_free(@AVPacket);
        Exit;
      end;

      // url_feof() does not detect an EOF for some mov-files (e.g. deluxe.mov)
      // so we have to do it this way.
      fileSize := avio_size(fFormatContext^.pb);
      if (((fileSize <> 0) and (pbIOCtx^.pos >= fileSize))
          or (errnum = AVERROR_EOF)) then // LIBAVFORMAT_VERSION >= 56000000 tells us if EOF reached.
      begin
        avcodec_send_packet(fCodecContext, nil);
        Continue;
      end;

      // error occured, log and exit
      Log.LogError('Video decoding error: ' + IntToStr(errnum), 'TVideoPlayback_FFmpeg.DecodeFrame');
      av_packet_free(@AVPacket);
      Exit;
    end;

    // if we got a packet from the video stream, then decode it
    if (AVPacket^.stream_index = fStreamIndex) then
    begin

      // decode packet
      avcodec_send_packet(fCodecContext, AVPacket);

    end;

    // free the packet from av_read_frame
    av_packet_free(@AVPacket);
  end;

  // reset opaque data and update pts
  pts := fAVFrame^.pts;
  dts := fAVFrame^.pkt_dts;

  if (pts = AV_NOPTS_VALUE) or (fPreferDTS and (dts <> AV_NOPTS_VALUE)) then
    pts := dts;

  if pts = AV_NOPTS_VALUE then
    pts := 0
  else if fStream^.start_time <> AV_NOPTS_VALUE then
    pts := pts - fStream^.start_time;

  // synchronize time on each complete frame
  SynchronizeTime(fAVFrame, pts * av_q2d(fStream^.time_base));

  Result := true;
end;

procedure TVideo_FFmpeg.GetFrame(Time: Extended);
var
  CurrentTime: Extended;
  TimeDiff: Extended;
  DropFrameCount: Integer;
  i: Integer;
  Success: boolean;
const
  SKIP_FRAME_DIFF = 0.010; // start skipping if we are >= 10ms too late
begin
  if not fOpened then
    Exit;

  if fPaused then
    Exit;

  {*
   * Synchronization - begin
   *}

  // requested stream position (relative to the last loop's start)
  if (fLoop) then
    CurrentTime := Time - fLoopTime
  else
    CurrentTime := Time;

  // check if current texture still contains the active frame
  if (fFrameTexValid) then
  begin
    // time since the last frame was returned
    TimeDiff := CurrentTime - fFrameTime;

    {$IFDEF DebugDisplay}
    DebugWriteln('Time:      '+inttostr(floor(Time*1000)) + sLineBreak +
                 'VideoTime: '+inttostr(floor(fFrameTime*1000)) + sLineBreak +
                 'TimeBase:  '+inttostr(floor(fFrameDuration*1000)) + sLineBreak +
                 'TimeDiff:  '+inttostr(floor(TimeDifference*1000)));
    {$endif}

    // check if time has reached the next frame
    if (TimeDiff < fFrameDuration) then
    begin
      {$ifdef DebugFrames}
      // frame delay debug display
      GoldenRec.Spawn(200,15,1,16,0,-1,ColoredStar,$00ff00);
      {$endif}

      {$IFDEF DebugDisplay}
      DebugWriteln('not getting new frame' + sLineBreak +
          'Time:      '+inttostr(floor(Time*1000)) + sLineBreak +
          'VideoTime: '+inttostr(floor(fFrameTime*1000)) + sLineBreak +
          'TimeBase:  '+inttostr(floor(fFrameDuration*1000)) + sLineBreak +
          'TimeDiff:  '+inttostr(floor(TimeDifference*1000)));
      {$endif}

      // we do not need a new frame now
      Exit;
    end;
  end;

  {$IFDEF VideoBenchmark}
  Log.BenchmarkStart(15);
  {$ENDIF}

  // fetch new frame (updates fFrameTime)
  Success := DecodeFrame();
  TimeDiff := CurrentTime - fFrameTime;

  // check if we have to skip frames
  // Either if we are one frame behind or if the skip threshold has been reached.
  // Do not skip if the difference is less than fFrameDuration as there is no next frame.
  // Note: We assume that fFrameDuration is the length of one frame.
  if (TimeDiff >= Max(fFrameDuration, SKIP_FRAME_DIFF)) then
  begin
    {$IFDEF DebugFrames}
    //frame drop debug display
    GoldenRec.Spawn(200,55,1,16,0,-1,ColoredStar,$ff0000);
    {$ENDIF}
    {$IFDEF DebugDisplay}
    DebugWriteln('skipping frames' + sLineBreak +
        'TimeBase:  '+inttostr(floor(fFrameDuration*1000)) + sLineBreak +
        'TimeDiff:  '+inttostr(floor(TimeDifference*1000)));
    {$endif}

    // update video-time
    DropFrameCount := Trunc(TimeDiff / fFrameDuration);
    fFrameTime := fFrameTime + DropFrameCount*fFrameDuration;

    // skip frames
    for i := 1 to DropFrameCount do
      Success := DecodeFrame();
  end;

  // check if we got an EOF or error
  if (not Success) then
  begin
    if fLoop then
    begin
      // we have to loop, so rewind
      SetPosition(0);
      // record the start-time of the current loop, so we can
      // determine the position in the stream (fFrameTime-fLoopTime) later.
      fLoopTime := Time;
    end;
    Exit;
  end;

  {*
   * Synchronization - end
   *}

  // TODO: support for pan&scan
  //if (fAVFrame.pan_scan <> nil) then
  //begin
  //  Writeln(Format('PanScan: %d/%d', [fAVFrame.pan_scan.width, fAVFrame.pan_scan.height]));
  //end;

  if not PrepareFrame() then
    Exit;

  {$IFDEF VideoBenchmark}
  Log.BenchmarkEnd(15);
  Log.BenchmarkStart(16);
  {$ENDIF}

  ShowFrame();

  {$ifdef DebugFrames}
  //frame decode debug display
  GoldenRec.Spawn(200, 35, 1, 16, 0, -1, ColoredStar, $ffff00);
  {$endif}

  {$IFDEF VideoBenchmark}
  Log.BenchmarkEnd(16);
  Log.LogBenchmark('FFmpeg', 15);
  Log.LogBenchmark('Texture', 16);
  {$ENDIF}
end;

// Makes fFrame ready for ShowFrame from the decoded frame in fAVFrame: copies
// hardware decoded frames to RAM and converts formats the texture can't take.
// FFmpeg work only, no OpenGL.
function TVideo_FFmpeg.PrepareFrame(): boolean;
var
  errnum: integer;
  Fmt: integer;
  Tmp: PAVFrame;
begin
  Result := false;
  av_frame_unref(fFrame.Frame);
  fFrame.UseConverted := false;

  if (fHWPixFmt >= 0) and (fAVFrame^.format <> fHWPixFmt) then
  begin
    // FFmpeg could not use the hardware decoder for this video
    Log.LogInfo('Hardware decoding not possible, using software decoding', 'TVideoPlayback_ffmpeg.PrepareFrame');
    fHWPixFmt := -1;
  end;
  if (fHWPixFmt >= 0) then
  begin
    // copy hardware decoded frames to RAM. Ask for a format that is fast to
    // display, the driver may not support it
    errnum := -1;
    if (fTransferFmt >= 0) then
    begin
      fFrame.Frame^.format := fTransferFmt;
      errnum := av_hwframe_transfer_data(fFrame.Frame, fAVFrame, 0);
      if (errnum < 0) then
      begin
        fTransferFmt := -1; // use the frame's own format from now on
        av_frame_unref(fFrame.Frame);
      end;
    end;
    if (errnum < 0) then
      errnum := av_hwframe_transfer_data(fFrame.Frame, fAVFrame, 0);
    if (errnum >= 0) and not fHWLogged then
    begin
      Log.LogInfo('Hardware decoding active', 'TVideoPlayback_ffmpeg.PrepareFrame');
      fHWLogged := true;
    end;
    if (errnum < 0) then
    begin
      // continue with software decoding from this frame on (see DecodeFrame)
      Log.LogError('Failed to copy hardware frame: ' + FFmpegCore.GetErrorString(errnum), 'TVideoPlayback_ffmpeg.PrepareFrame');
      if (fSoftwareCodec = nil) then
        fSoftwareCodec := fCodec;
      fHWFailed := true;
      fSeekTime := fFrameTime;
      Exit;
    end;
  end
  else
  begin
    // take the decoded frame, the decoder gets the empty one
    Tmp := fFrame.Frame;
    fFrame.Frame := fAVFrame;
    fAVFrame := Tmp;
  end;

  if not fYUVOutput then
    Exit(ConvertFrame(fFrame.Frame));

  // use the colour space of the video. Like mpv, guess from the size if it
  // has none (or one we have no matrix for, e.g. BT.2020).
  case fCodecContext^.colorspace of
    AVCOL_SPC_BT709:
      fFrame.BT709 := true;
    AVCOL_SPC_FCC, AVCOL_SPC_BT470BG, AVCOL_SPC_SMPTE170M:
      fFrame.BT709 := false;
    else
      fFrame.BT709 := (fCodecContext^.width >= 1280) or (fCodecContext^.height > 576);
  end;
  Fmt := fFrame.Frame^.format;
  // hardware decoded frames (NV12) don't have the yuvj formats
  fFrame.FullRange := (fCodecContext^.color_range = AVCOL_RANGE_JPEG) or (Fmt = PIX_FMT_YUVJ420P);
  fFrame.NV12 := (Fmt = PIX_FMT_NV12);

  // YUV420P and NV12 frames are uploaded as they are, other formats
  // (e.g. 10 bit, 4:2:2, 4:4:4) are converted to YUV420P
  if fFrame.NV12 or (Fmt = PIX_FMT_YUV420P) or (Fmt = PIX_FMT_YUVJ420P) then
    Exit(true);
  if not ConvertFrame(fFrame.Frame) then
    Exit;
  // the scaler converts the yuvj formats to limited range, others keep their range
  if (Fmt = PIX_FMT_YUVJ422P) or (Fmt = PIX_FMT_YUVJ444P) then
    fFrame.FullRange := false;
  Result := true;
end;

// Converts Src into fFrame.Converted: to YUV420P for the YUV texture,
// otherwise to RGB in the size of the texture.
function TVideo_FFmpeg.ConvertFrame(Src: PAVFrame): boolean;
var
  errnum: integer;
  DstFormat: TAVPixelFormat;
  DstWidth, DstHeight: integer;
begin
  Result := false;
  if fYUVOutput then
  begin
    DstFormat := AV_PIX_FMT_YUV420P;
    DstWidth := fCodecContext^.width;
    DstHeight := fCodecContext^.height;
  end
  else
  begin
    DstFormat := PIXEL_FMT_FFMPEG;
    DstWidth := integer(fScaledWidth);
    DstHeight := integer(fScaledHeight);
  end;

  // hardware decoded frames have a different format (e.g. NV12, P010) than
  // the one the scaler was created with in Open()
  if (Src^.format <> fSwsSrcFormat) then
  begin
    sws_freeContext(fSwScaleContext);
    fSwsSrcFormat := Src^.format;
    fSwScaleContext := sws_getContext(
        fCodecContext^.width, fCodecContext^.height, TAVPixelFormat(fSwsSrcFormat),
        DstWidth, DstHeight, DstFormat,
        SWS_FAST_BILINEAR, nil, nil, nil);
    if (fSwScaleContext = nil) then
      Log.LogError('Failed to get swscale context', 'TVideoPlayback_ffmpeg.ConvertFrame');
  end;
  // the buffer for RGB output is allocated in Open(), the one for YUV output when needed
  if (fFrame.Converted^.data[0] = nil) then
  begin
    errnum := av_image_alloc(@fFrame.Converted^.data[0], @fFrame.Converted^.linesize[0],
                             (DstWidth + BUFFER_ALIGN - 1) and -BUFFER_ALIGN, DstHeight,
                             DstFormat, BUFFER_ALIGN);
    if (errnum < 0) then
      Log.LogError('av_image_alloc failed: ' + FFmpegCore.GetErrorString(errnum), 'TVideoPlayback_ffmpeg.ConvertFrame');
  end;
  if (fSwScaleContext = nil) or (fFrame.Converted^.data[0] = nil) then
    Exit;

  errnum := -1;
  try
    errnum := sws_scale(fSwScaleContext, @Src^.data, @Src^.linesize, 0, fCodecContext^.height,
                        @fFrame.Converted^.data, @fFrame.Converted^.linesize);
  except
    ;
  end;
  ClearMMXState();
  if (errnum < 0) then
  begin
    Log.LogError('Image conversion failed', 'TVideoPlayback_ffmpeg.ConvertFrame');
    Exit;
  end;
  fFrame.UseConverted := true;
  Result := true;
end;

// Uploads fFrame to the texture. OpenGL work only.
procedure TVideo_FFmpeg.ShowFrame();
var
  F: PAVFrame;
begin
  if fFrame.UseConverted then
    F := fFrame.Converted
  else
    F := fFrame.Frame;

  if not fYUVOutput then
    fFrameTex.UpdateData(F^.data[0], fScaledWidth, fScaledHeight, F^.linesize[0] div PIXEL_FMT_SIZE, VIDEO_TEXTURE_TYP)
  else if fFrame.NV12 and not fFrame.UseConverted then
    Renderer.UpdateYUVTexture(fFrameTex, [F^.data[0], F^.data[1], nil],
                              [F^.linesize[0], F^.linesize[1], 0], true, fFrame.BT709, fFrame.FullRange)
  else
    Renderer.UpdateYUVTexture(fFrameTex, [F^.data[0], F^.data[1], F^.data[2]],
                              [F^.linesize[0], F^.linesize[1], F^.linesize[2]],
                              false, fFrame.BT709, fFrame.FullRange);

  // the texture has its own copy now
  av_frame_unref(fFrame.Frame);
  fFrameTexValid := true;
end;

procedure TVideo_FFmpeg.GetVideoRect(var ScreenRect, TexRect: TRectCoords);
var
  ScreenAspect: double;  // aspect of screen resolution
  ScaledVideoWidth, ScaledVideoHeight: double;

begin
  // Three aspects to take into account:
  //  1. Screen/display resolution (e.g. 1920x1080 -> 16:9)
  //  2. Render aspect (fWidth x fHeight -> variable)
  //  3. Movie aspect (video frame aspect stored in fAspect)
  ScreenAspect := (fWidth*VertexW)/(fHeight*VertexH);

  case fAspectCorrection of
    acoCrop: begin
      if (ScreenAspect >= fAspect) then
      begin
        ScaledVideoWidth  := fWidth;
        ScaledVideoHeight := fHeight * ScreenAspect/fAspect;
      end else
      begin
        ScaledVideoHeight := fHeight;
        ScaledVideoWidth  := fWidth * fAspect/ScreenAspect;
      end;
    end;

    acoHalfway: begin
      ScaledVideoWidth  := (fWidth + fWidth * fAspect/ScreenAspect)/2;
      ScaledVideoHeight := (fHeight + fHeight * ScreenAspect/fAspect)/2;
    end;

    acoLetterBox: begin
      if (ScreenAspect <= fAspect) then
      begin
        ScaledVideoWidth  := fWidth;
        ScaledVideoHeight := fHeight * ScreenAspect/fAspect;
      end else
      begin
        ScaledVideoHeight := fHeight;
        ScaledVideoWidth  := fWidth * fAspect/ScreenAspect;
      end;
    end else
      raise Exception.Create('Unhandled aspect correction!');
  end;

  //center video
  ScreenRect.Left  := (fWidth - ScaledVideoWidth) / 2 + fPosX;
  ScreenRect.Right := ScreenRect.Left + ScaledVideoWidth;
  ScreenRect.Upper := (fHeight - ScaledVideoHeight) / 2 + fPosY;
  ScreenRect.Lower := ScreenRect.Upper + ScaledVideoHeight;

  // texture contains right/lower (power-of-2) padding.
  // Determine the texture coords of the video frame.
  TexRect.Left  := (fScaledWidth / fTexWidth) * fFrameRange.Left;
  TexRect.Right := (fScaledWidth / fTexWidth) * fFrameRange.Right;
  TexRect.Upper := (fScaledHeight / fTexHeight) * fFrameRange.Upper;
  TexRect.Lower := (fScaledHeight / fTexHeight) * fFrameRange.Lower;
end;

procedure TVideo_FFmpeg.DrawBorders(ScreenRect: TRectCoords);
var
  QuadList: TQuadList;

  procedure DrawRect(left, right, upper, lower: single);
  begin
    SetLength(QuadList, Length(QuadList) + 1);
    with QuadList[High(QuadList)] do
    begin
      X := left;
      Y := upper;
      Z := fPosZ;
      W := right - left;
      H := lower - upper;
      Gradient := gdNone;
      ColR := 0;
      ColG := 0;
      ColB := 0;
      Alpha := fAlpha;
    end;
  end;
begin
  //upper border
  if(ScreenRect.Upper > fPosY) then
    DrawRect(fPosX, fPosX+fWidth, fPosY, ScreenRect.Upper);

  //lower border
  if(ScreenRect.Lower < fPosY+fHeight) then
    DrawRect(fPosX, fPosX+fWidth, ScreenRect.Lower, fPosY+fHeight);

  //left border
  if(ScreenRect.Left > fPosX) then
    DrawRect(fPosX, ScreenRect.Left, fPosY, fPosY+fHeight);

  //right border
  if(ScreenRect.Right < fPosX+fWidth) then
    DrawRect(ScreenRect.Right, fPosX+fWidth, fPosY, fPosY+fHeight);

  if (Length(QuadList) > 0 ) then
    Renderer.DrawQuads(QuadList);
end;

procedure TVideo_FFmpeg.Draw();
var
  ScreenRect:   TRectCoords;
  TexRect:      TRectCoords;
begin
  // exit if there's nothing to draw
  if (not fOpened) then
    Exit;

  {$IFDEF VideoBenchmark}
  Log.BenchmarkStart(15);
  {$ENDIF}

  // get texture and screen positions
  GetVideoRect(ScreenRect, TexRect);

  Renderer.SetScissorRect(
    round(fPosX*VertexW + (ScreenWPerScreen)*(fScreen-1)),
    round((RenderH-fPosY-fHeight)*VertexH),
    round(fWidth*VertexW),
    round(fHeight*VertexH)
    );

  Renderer.ScissorTest := true;
  with fFrameTex do
  begin
    X := ScreenRect.Left;
    Y := ScreenRect.Upper;
    Z := fPosZ;
    W := ScreenRect.Right - ScreenRect.Left;
    H := ScreenRect.Lower - ScreenRect.Upper;
    Alpha := fAlpha;
    TexX1 := TexRect.Left;
    TexY1 := TexRect.Upper;
    TexX2 := TexRect.Right;
    TexY2 := TexRect.Lower;
  end;
  Renderer.DrawTexture(fFrameTex);

  //draw black borders
  DrawBorders(ScreenRect);
  Renderer.ScissorTest := false;

  {$IFDEF VideoBenchmark}
  Log.BenchmarkEnd(15);
  Log.LogBenchmark('Draw', 15);
  {$ENDIF}

  {$IF Defined(Info) or Defined(DebugFrames)}
  ShowDebugInfo();
  {$IFEND}
end;

procedure TVideo_FFmpeg.ShowDebugInfo();
begin
  {$IFDEF Info}
  if (fFrameTime+fFrameDuration < 0) then
  begin
    SetFontFamily(0);
    SetFontStyle(1);
    SetFontItalic(False);
    SetFontSize(27);
    SetFontColor(0.7, 1, 0.3, 1);
    SetFontPos (300, 0);
    PrintText('Delay due to negative VideoGap');
  end;
  {$ENDIF}

  {$IFDEF DebugFrames}
    Renderer.DrawQuad(0, 0, 0, 250, 70, 0, 0, 0, 0.2);
    SetFontFamily(0);
    SetFontStyle(1);
    SetFontItalic(False);
    SetFontSize(27);
    SetFontColor(1, 1, 1, 1);
    SetFontPos (5, 0);
    PrintText('delaying frame');
    SetFontPos (5, 20);
    PrintText('fetching frame');
    SetFontPos (5, 40);
    PrintText('dropping frame');
  {$ENDIF}
end;

procedure TVideo_FFmpeg.Play;
begin
end;

procedure TVideo_FFmpeg.Pause;
begin
  fPaused := not fPaused;
end;

procedure TVideo_FFmpeg.Stop;
begin
end;

procedure TVideo_FFmpeg.SetLoop(Enable: boolean);
begin
  fLoop := Enable;
  fLoopTime := 0;
end;

function TVideo_FFmpeg.GetLoop(): boolean;
begin
  Result := fLoop;
end;

{**
 * Sets the stream's position.
 * The stream is set to the first keyframe with timestamp <= Time.
 * Note that fFrameTime is set to Time no matter if the actual position seeked to is
 * at Time or the time of a preceding keyframe. fFrameTime will be updated to the
 * actual frame time when GetFrame() is called the next time.
 * @param Time new position in seconds
 *}
procedure TVideo_FFmpeg.SetPosition(Time: real);
var
  SeekFlags: integer;
begin
  if not fOpened then
    Exit;

  if (Time < 0) then
    Time := 0;

  // TODO: handle fLoop-times
  //Time := Time mod VideoDuration;

  // Do not use the AVSEEK_FLAG_ANY here. It will seek to any frame, even
  // non keyframes (P-/B-frames). It will produce corrupted video frames as
  // FFmpeg does not use the information of the preceding I-frame.
  // The picture might be gray or green until the next keyframe occurs.
  // Instead seek the first keyframe smaller than the requested time
  // (AVSEEK_FLAG_BACKWARD). As this can be some seconds earlier than the
  // requested time, let the sync in GetFrame() do its job.
  SeekFlags := AVSEEK_FLAG_BACKWARD;

  fFrameTime := Time;
  fNextFrameTime := Time;
  fSeekTime := Time;
  fEOF := false;
  fFrameTexValid := false;

  if (av_seek_frame(fFormatContext,
     fStreamIndex,
     Round(Time / av_q2d(fStream^.time_base)),
     SeekFlags) < 0) then
  begin
      Log.LogError('av_seek_frame() failed', 'TVideoPlayback_ffmpeg.SetPosition');
      Exit;
  end;

  avcodec_flush_buffers(fCodecContext);
end;

function  TVideo_FFmpeg.GetPosition: real;
begin
  Result := fFrameTime;
end;

procedure TVideo_FFmpeg.SetScreen(Screen: integer);
begin
  fScreen := Screen;
end;

function TVideo_FFmpeg.GetScreen(): integer;
begin
  Result := fScreen;
end;


procedure TVideo_FFmpeg.SetScreenPosition(X, Y, Z: double);
begin
  fPosX := X;
  fPosY := Y;
  fPosZ := Z;
end;

procedure TVideo_FFmpeg.GetScreenPosition(var X, Y, Z: double);
begin
  X := fPosX;
  Y := fPosY;
  Z := fPosZ;
end;


procedure TVideo_FFmpeg.SetWidth(Width: double);
begin
  fWidth := Width;
end;

function TVideo_FFmpeg.GetWidth(): double;
begin
  Result := fWidth;
end;


procedure TVideo_FFmpeg.SetHeight(Height: double);
begin
  fHeight := Height;
end;

function TVideo_FFmpeg.GetHeight(): double;
begin
  Result := fHeight;
end;


procedure TVideo_FFmpeg.SetFrameRange(Range: TRectCoords);
begin
  fFrameRange := Range;
end;

function TVideo_FFmpeg.GetFrameRange(): TRectCoords;
begin
  Result := fFrameRange;
end;


function TVideo_FFmpeg.GetFrameAspect(): real;
begin
  Result := fAspect;
end;


procedure TVideo_FFmpeg.SetAspectCorrection(AspectCorrection: TAspectCorrection);
begin
  fAspectCorrection := AspectCorrection;
end;

function TVideo_FFmpeg.GetAspectCorrection(): TAspectCorrection;
begin
  Result := fAspectCorrection;
end;

procedure TVideo_FFmpeg.SetAlpha(Alpha: double);
begin
  fAlpha := Alpha;

  if (fAlpha>1) then
    fAlpha := 1;

  if (fAlpha<0) then
    fAlpha := 0;
end;

function TVideo_FFmpeg.GetAlpha(): double;
begin
  Result := fAlpha;
end;

procedure TVideo_FFmpeg.SetReflection(Enabled: boolean);
begin
  if (assigned(fFrameTex)) then
    fFrameTex.Reflection := Enabled
end;

function TVideo_FFmpeg.GetReflection: boolean;
begin
  if (assigned(fFrameTex)) then
    Result := fFrameTex.Reflection
  else
    Result := false;
end;

procedure TVideo_FFmpeg.SetReflectionSpacing(Spacing: double);
begin
  if (assigned(fFrameTex)) then
    fFrameTex.ReflectionSpacing:= Spacing;
end;

function TVideo_FFmpeg.GetReflectionSpacing(): double;
begin
  if (assigned(fFrameTex)) then
    Result := fFrameTex.ReflectionSpacing
  else
    Result := 0;
end;


initialization
  MediaManager.Add(TVideoPlayback_FFmpeg.Create);

end.
