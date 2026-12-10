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

unit UVideoDecoder;

// Decodes the video stream of a file with FFmpeg and prepares the frames for
// the video texture: copies hardware decoded frames to RAM and converts
// formats the texture can't take. This runs in a thread per video, a few
// frames ahead. No OpenGL here, UVideo uploads the frames.

// uncomment if you want to see the debug stuff
{.$define DebugDisplay}

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  sdl2,
  avcodec,
  avformat,
  avutil,
  swscale,
  UPath;

const
  VIDEO_QUEUE_SIZE = 4; // prepared frames waiting for the texture

type
  // A video frame on its way to the texture: PrepareFrame fills it (FFmpeg work
  // only), ShowFrame uploads it to the texture (OpenGL work only).
  TVideoFrame = record
    Frame:     PAVFrame; // the decoded frame (copied to RAM if hardware decoded)
    Converted: PAVFrame; // own buffer (av_image_alloc) for frames converted by swscale
    UseConverted: boolean; // upload Converted instead of Frame
    NV12, BT709, FullRange: boolean; // YUV output only
    Time: extended; // presentation time in seconds
  end;

  // Decodes a video in its own thread. All FFmpeg work happens in that thread,
  // the main thread only takes the prepared frames (TakeFrame) and uploads them.
  TVideoDecoder = class
  private
    // decode thread only (and Open, SetOutput and Close, while no thread runs)
    fOpened: boolean;     // a decoder is open
    fEOF: boolean;        // end-of-file state

    fStream:        PAVStream;
    fStreamIndex :  integer;
    fFormatContext: PAVFormatContext;
    fCodecContext:  PAVCodecContext;
    fCodec:         PAVCodec;

    fAVFrame:     PAVFrame; // frame from the decoder
    fFrame:       TVideoFrame; // frame being prepared
    fHWPixFmt:    integer;  // pixel format of hardware decoded frames, -1 if not used
    fSwsSrcFormat: integer; // source pixel format of fSwScaleContext
    fYUVOutput:   boolean;  // the texture takes YUV frames, the GPU converts them to RGB
    fTransferFmt: integer;  // format to ask for when copying hardware frames, -1 for their own format
    fHWLogged:    boolean;  // "Hardware decoding active" was logged
    fSoftwareCodec: PAVCodec; // decoder to switch to if hardware decoding fails after opening
    fHWFailed:    boolean;  // set by SelectFormat when FFmpeg could not use the hardware decoder
    fSeekTime:    real;     // decoding restarts there after a decoder switch (last seek or failed frame)

    fScaledWidth, fScaledHeight: cardinal; // size of the RGB output
    fRGBFormat: TAVPixelFormat; // pixel format of the RGB output
    fSwScaleContext: PSwsContext;

    fFrameTime: extended; // time of the last decoded frame
    fNextFrameTime: extended; // expected time of the next frame
    fPreferDTS: boolean;
    fCatchUpTime: extended; // frames before this time are dropped (after a seek)
    fLateDrops: integer;  // late frames dropped in a row
    fRejected: integer;   // packets the decoder rejected in a row
    fRejectLogged: boolean; // the rejected packets were logged (once per video)
    fFrameSinceSeek: boolean; // the decoder returned a frame since the last seek

    // set by Open, only read afterwards
    fWidth, fHeight: integer;
    fAspect: real;        // width/height ratio
    fFrameDuration: extended; // duration of a video frame in seconds (= 1/fps)

    // shared by both threads, only used with fLock held
    fLock: PSDL_Mutex;
    fWakeUp: PSDL_Cond;   // the decode thread waits on it for a free slot or a request
    fThread: PSDL_Thread;
    fQueue: array[0..VIDEO_QUEUE_SIZE - 1] of TVideoFrame; // prepared frames, oldest first
    fQueueStart, fQueueCount: integer;
    fStopRequest: boolean;
    fSeekRequest: boolean;
    fSeekRequestTime: real;
    fGeneration: integer; // changes with every seek request, frames of older ones are discarded
    fTargetTime: extended; // stream time the main thread shows, to drop late frames
    fStreamEnded: boolean; // no more frames until the next seek
    fFailed: boolean;     // decoding is not possible anymore

    // main thread only
    fShown: TVideoFrame;  // frame taken by TakeFrame, until ReleaseFrame

    procedure Reset();
    function OpenCodec(Codec: PAVCodec; UseHW: boolean): integer;
    procedure CloseCodec();
    function SwitchToSoftwareDecoder(): boolean;
    procedure SynchronizeTime(Frame: PAVFrame; pts: double);
    procedure SeekStream(Time: real);
    procedure PacketRejected(errnum: integer);
    function DecodeFrame(): boolean;
    function DropLateFrame(TargetTime: extended): boolean;
    function PrepareFrame(): boolean;
    function ConvertFrame(Src: PAVFrame): boolean;
    procedure Run();
    procedure StopThread();

  public
    constructor Create;
    destructor Destroy; override;

    // Opens the video stream of FileName and a decoder for it
    function Open(const FileName: IPath): boolean;
    // Sets what is prepared: YUV frames for the YUV texture, or RGB frames in
    // RGBFormat and the size Width x Height. Call after Open.
    function SetOutput(YUV: boolean; Width, Height: cardinal; RGBFormat: TAVPixelFormat): boolean;
    // Starts decoding in the background. Call after SetOutput.
    function Start(): boolean;
    procedure Close;

    // The rest is for the main thread.

    // Continues decoding at the first keyframe at or before Time (in seconds),
    // frames before Time are skipped
    procedure Seek(Time: real);
    // Takes the frame to show at stream time Time into Frame: the newest
    // prepared frame that is due, or with TakeEarly the next one even if it is
    // not due yet. Dropped is the number of due frames that were skipped.
    // Ended: no more frames until the next Seek. Failed: decoding stopped for good.
    function TakeFrame(Time: extended; TakeEarly: boolean; out Dropped: integer;
                       out Ended, Failed: boolean): boolean;
    // Releases the data of Frame after it was uploaded
    procedure ReleaseFrame();

    property Width: integer read fWidth;
    property Height: integer read fHeight;
    property Aspect: real read fAspect;
    property FrameDuration: extended read fFrameDuration;
    property Frame: TVideoFrame read fShown;
  end;

// Releases what all decoders share (hardware devices). Call when video
// playback ends.
procedure FinalizeVideoDecoding();

implementation

uses
  SysUtils,
  Math,
  ctypes,
  StrUtils,
  avio,
  rational,
  UConfig,
  UMediaCore_FFmpeg,
  UVideoHWDecode,
  UCommon,
  UIni,
  ULog;

const
  BUFFER_ALIGN = 32;

  MAX_LATE_DROPS = 5;     // late frames dropped in a row, then one is shown anyway
  MAX_DECODE_ERRORS = 100; // decoding errors in a row before giving up
  REJECTED_PACKETS_TO_LOG = 30; // packets rejected in a row before it is logged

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
  if TVideoDecoder(CodecCtx^.opaque).fHWPixFmt >= 0 then
  begin
    Fmt := Formats;
    while ord(Fmt^) <> -1 do
    begin
      if ord(Fmt^) = TVideoDecoder(CodecCtx^.opaque).fHWPixFmt then
        Exit(Fmt^);
      Inc(Fmt);
    end;
    // FFmpeg could not initialize the hardware decoder
    TVideoDecoder(CodecCtx^.opaque).fHWFailed := true;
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
      Log.LogError('Unknown preferred codec ' + CodecName, 'TVideoDecoder');
      ListCodecs := true;
    end
    else if not IsCodecUsable(Codec) then
    begin
      Log.LogError('Can''t use ' + CodecName, 'TVideoDecoder');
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
    Log.LogInfo('Valid non-default codecs are:', 'TVideoDecoder');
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


{* TVideoDecoder *}

function AllocVideoFrame(var F: TVideoFrame): boolean;
begin
  F.Frame := av_frame_alloc();
  F.Converted := av_frame_alloc();
  Result := (F.Frame <> nil) and (F.Converted <> nil);
end;

procedure FreeVideoFrame(var F: TVideoFrame);
begin
  av_frame_free(@F.Frame);
  // Converted owns its buffer (av_image_alloc)
  if assigned(F.Converted) then
    av_freep(@F.Converted^.data[0]);
  av_frame_free(@F.Converted);
end;

function VideoDecodeThread(Data: Pointer): integer; cdecl;
begin
  TVideoDecoder(Data).Run();
  Result := 0;
end;

constructor TVideoDecoder.Create;
begin
  inherited;
  FFmpegCore := TMediaCore_FFmpeg.GetInstance();
  fLock := SDL_CreateMutex();
  fWakeUp := SDL_CreateCond();
  Reset();
end;

destructor TVideoDecoder.Destroy;
begin
  Close();
  SDL_DestroyCond(fWakeUp);
  SDL_DestroyMutex(fLock);
  inherited;
end;

function TVideoDecoder.Open(const FileName: IPath): boolean;
var
  OK: boolean;
  I: integer;
  errnum: Integer;
  AudioStreamIndex: integer;
  r_frame_rate: cdouble;
  PossibleCodecs: array of PAVCodec;
  Codec, DefaultCodec, NativeCodec: PAVCodec;
  UseHW: boolean;
  CodecID: TAVCodecID;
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
    Log.LogError('No stream info found', 'TVideoDecoder.Open');
    Close();
    Exit;
  end;

  // find video stream
  FFmpegCore.FindStreamIDs(fFormatContext, fStreamIndex, AudioStreamIndex);
  if (fStreamIndex < 0) then
  begin
    Log.LogError('No video stream found', 'TVideoDecoder.Open');
    Close();
    Exit;
  end;
  Log.LogInfo('VideoStreamIndex : ' + inttostr(fStreamIndex), 'TVideoDecoder.Open');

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
    Log.LogError('No matching codec found', 'TVideoDecoder.Open');
    Close();
    Exit;
  end
  else
    Log.LogInfo('Using ' + fCodec^.name + ' codec', 'TVideoDecoder.Open');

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

  Log.LogInfo('Framerate: '+inttostr(floor(1/fFrameDuration))+'fps', 'TVideoDecoder.Open');

  fWidth := fCodecContext^.width;
  fHeight := fCodecContext^.height;

  // allocate the decoder's frame and the frames for the texture
  fAVFrame := av_frame_alloc();
  OK := (fAVFrame <> nil) and AllocVideoFrame(fFrame) and AllocVideoFrame(fShown);
  for I := 0 to High(fQueue) do
    OK := OK and AllocVideoFrame(fQueue[I]);
  if not OK then
  begin
    Log.LogError('Failed to allocate buffers', 'TVideoDecoder.Open');
    Close();
    Exit;
  end;

  fOpened := true;
  Result := true;
end;

function TVideoDecoder.SetOutput(YUV: boolean; Width, Height: cardinal; RGBFormat: TAVPixelFormat): boolean;
var
  errnum: integer;
begin
  Result := false;
  fYUVOutput := YUV;
  fScaledWidth := Width;
  fScaledHeight := Height;
  fRGBFormat := RGBFormat;

  // the YUV output creates its buffer and scaler only when needed (ConvertFrame)
  if fYUVOutput then
  begin
    fTransferFmt := PIX_FMT_NV12;
    Result := true;
    Exit;
  end;

  // much faster to convert to RGB than NV12
  fTransferFmt := PIX_FMT_YUV420P;
  errnum := av_image_alloc(@fFrame.Converted^.data[0], @fFrame.Converted^.linesize[0],
                           (fScaledWidth + BUFFER_ALIGN - 1) and -BUFFER_ALIGN, fScaledHeight,
                           fRGBFormat, BUFFER_ALIGN);
  if (errnum < 0) then
  begin
    Log.LogError('av_image_alloc failed: ' + FFmpegCore.GetErrorString(errnum), 'TVideoDecoder.SetOutput');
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
      fRGBFormat,
      SWS_FAST_BILINEAR, nil, nil, nil);
  if (fSwScaleContext = nil) then
  begin
    Log.LogError('Failed to get swscale context', 'TVideoDecoder.SetOutput');
    Exit;
  end;
  fSwsSrcFormat := ord(fCodecContext^.pix_fmt);

  Result := true;
end;

function TVideoDecoder.Start(): boolean;
begin
  fStopRequest := false;
  fSeekRequest := false;
  fStreamEnded := false;
  fFailed := false;
  fQueueStart := 0;
  fQueueCount := 0;
  fTargetTime := 0;
  fCatchUpTime := 0;
  fLateDrops := 0;
  fThread := SDL_CreateThread(@VideoDecodeThread, 'VideoDecoder', Self);
  Result := (fThread <> nil);
  if not Result then
    Log.LogError('Failed to start the video decoding thread: ' + SDL_GetError(), 'TVideoDecoder.Start');
end;

procedure TVideoDecoder.StopThread();
begin
  if (fThread = nil) then
    Exit;
  SDL_LockMutex(fLock);
  fStopRequest := true;
  SDL_CondSignal(fWakeUp);
  SDL_UnlockMutex(fLock);
  // if the thread is stuck in a slow read, this waits until the read returns
  SDL_WaitThread(fThread, nil);
  fThread := nil;
end;

// Creates and opens fCodecContext for Codec. Returns the avcodec_open2 result.
function TVideoDecoder.OpenCodec(Codec: PAVCodec; UseHW: boolean): integer;
begin
  Result := -1;
  fCodec := Codec;
  fCodecContext := FFmpegCore.GetCodecContext(fStream, fCodec);
  if fCodecContext = nil then
    Exit;

  fCodecContext^.opaque := Self;
  fCodecContext^.get_format := @SelectFormat;
  // hardware decoded frames are copied back to RAM in PrepareFrame()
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
    Log.LogError('Error ' + IntToStr(Result) + ' returned by ' + fCodec^.name, 'TVideoDecoder.Open');
    {$IF LIBAVFORMAT_VERSION >= 59000000}
    avcodec_free_context(@fCodecContext);
    {$ENDIF}
  end;
end;

// Continues with fSoftwareCodec at fSeekTime after hardware decoding failed:
// some FFmpeg decoders only work with hardware (e.g. av1, while libdav1d is
// the default AV1 decoder), or frames could not be copied from the GPU.
function TVideoDecoder.SwitchToSoftwareDecoder(): boolean;
var
  Codec: PAVCodec;
begin
  Codec := fSoftwareCodec;
  fSoftwareCodec := nil;
  Log.LogInfo('Hardware decoding not possible, switching to software decoding with ' + Codec^.name, 'TVideoDecoder.DecodeFrame');

  CloseCodec();
  Result := OpenCodec(Codec, false) >= 0;
  if Result then
    SeekStream(fSeekTime)
  else
    fOpened := false;
end;

// Closes the codec. With FFmpeg 4 the context belongs to the stream, so it is
// only closed and OpenCodec can use it again.
procedure TVideoDecoder.CloseCodec();
begin
  if (fCodecContext = nil) then
    Exit;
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

procedure TVideoDecoder.Reset();
begin
  // close previously opened video
  Close();

  fOpened := false;
  fEOF := false;
  fStream := nil;
  fStreamIndex := -1;
  fYUVOutput := false;
  fHWPixFmt := -1;
  fSwsSrcFormat := -1;
  fSoftwareCodec := nil;
  fHWFailed := false;
  fSeekTime := 0;
  fRejected := 0;
  fRejectLogged := false;
  fFrameSinceSeek := false;
  fAspect := 0;
  fFrameDuration := 0;
  fFrameTime := 0;
  fNextFrameTime := 0;
end;

procedure TVideoDecoder.Close;
var
  I: integer;
begin
  // the thread uses everything below
  StopThread();

  av_frame_free(@fAVFrame);
  FreeVideoFrame(fFrame);
  FreeVideoFrame(fShown);
  for I := 0 to High(fQueue) do
    FreeVideoFrame(fQueue[I]);
  fQueueCount := 0;

  CloseCodec();

  if (fFormatContext <> nil) then
    FFmpegCore.AVFormatCloseInput(@fFormatContext);

  {$IF LIBAVFORMAT_VERSION < 59000000)}
  fCodecContext  := nil;
  {$ENDIF}
  fFormatContext := nil;

  sws_freeContext(fSwScaleContext);
  fSwScaleContext := nil;

  fOpened := false;
end;

procedure TVideoDecoder.Seek(Time: real);
var
  I: integer;
begin
  SDL_LockMutex(fLock);
  Inc(fGeneration);
  fSeekRequest := true;
  fSeekRequestTime := Time;
  fTargetTime := Time;
  fStreamEnded := false;
  // the queued frames are from before the seek
  for I := 0 to fQueueCount - 1 do
    av_frame_unref(fQueue[(fQueueStart + I) mod VIDEO_QUEUE_SIZE].Frame);
  fQueueCount := 0;
  SDL_CondSignal(fWakeUp);
  SDL_UnlockMutex(fLock);
end;

{**
 * Seeks the stream to the first keyframe at or before Time. Frames before
 * Time are dropped (DropLateFrame).
 * FrameTime is set to Time, even if the keyframe is earlier. It is updated
 * by the next DecodeFrame.
 *}
procedure TVideoDecoder.SeekStream(Time: real);
var
  SeekFlags: integer;
begin
  if not fOpened then
    Exit;

  // Do not use the AVSEEK_FLAG_ANY here. It will seek to any frame, even
  // non keyframes (P-/B-frames). It will produce corrupted video frames as
  // FFmpeg does not use the information of the preceding I-frame.
  // The picture might be gray or green until the next keyframe occurs.
  // Instead seek the first keyframe smaller than the requested time
  // (AVSEEK_FLAG_BACKWARD). As this can be some seconds earlier than the
  // requested time, the frames before Time are dropped.
  SeekFlags := AVSEEK_FLAG_BACKWARD;

  fFrameTime := Time;
  fNextFrameTime := Time;
  fSeekTime := Time;
  fCatchUpTime := Time;
  fRejected := 0;
  fFrameSinceSeek := false;
  fLateDrops := 0;
  fEOF := false;

  if (av_seek_frame(fFormatContext,
     fStreamIndex,
     Round(Time / av_q2d(fStream^.time_base)),
     SeekFlags) < 0) then
  begin
      Log.LogError('av_seek_frame() failed', 'TVideoDecoder.SeekStream');
      Exit;
  end;

  avcodec_flush_buffers(fCodecContext);
end;

// Logs once per video when the decoder rejects many packets in a row. Decoding
// goes on: the decoder may continue at a later frame (e.g. the next IDR frame).
procedure TVideoDecoder.PacketRejected(errnum: integer);
begin
  Inc(fRejected);
  if fRejectLogged or (fRejected < REJECTED_PACKETS_TO_LOG) then
    Exit;
  fRejectLogged := true;
  if not fFrameSinceSeek and (fSeekTime > 0) then
    Log.LogError(Format('%s can''t decode the video after seeking to %.1f s, it rejected %d packets in a row (%s). ' +
                        'Some decoders, e.g. libopenh264, can''t continue in the middle of some videos',
                        [fCodec^.name, fSeekTime, fRejected, FFmpegCore.GetErrorString(errnum)]),
                 'TVideoDecoder.DecodeFrame')
  else
    Log.LogError(Format('%s rejected %d video packets in a row (%s)',
                        [fCodec^.name, fRejected, FFmpegCore.GetErrorString(errnum)]),
                 'TVideoDecoder.DecodeFrame');
end;

procedure TVideoDecoder.SynchronizeTime(Frame: PAVFrame; pts: double);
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
 * returns true if a frame could be decoded. False if an error or EOF occured.
 *}
function TVideoDecoder.DecodeFrame(): boolean;
var
  FrameFinished: Integer;
  pbIOCtx: PAVIOContext;
  errnum: integer;
  AVPacket: PAVPacket;
  pts: int64;
  dts: int64;
  fileSize: int64;
  urlError: integer;
  ErrorCount: integer;
begin
  Result := false;
  FrameFinished := 0;
  ErrorCount := 0;
  AVPacket := nil;

  if fEOF or not fOpened then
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
    begin
      fRejected := 0;
      fFrameSinceSeek := true;
      Break;
    end;
    if errnum = AVERROR_EOF then
    begin
      fEOF := true;
      av_packet_free(@AVPacket);
      Exit;
    end;
    if errnum <> AVERROR(EAGAIN) then
    begin
      // a broken stream can return errors forever
      Inc(ErrorCount);
      if (ErrorCount >= MAX_DECODE_ERRORS) then
      begin
        Log.LogError('Video decoding error: ' + FFmpegCore.GetErrorString(errnum), 'TVideoDecoder.DecodeFrame');
        fEOF := true;
        av_packet_free(@AVPacket);
        Exit;
      end;
      Continue;
    end;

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
        Log.LogError('Video decoding file error', 'TVideoDecoder.DecodeFrame');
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
      Log.LogError('Video decoding error: ' + IntToStr(errnum), 'TVideoDecoder.DecodeFrame');
      av_packet_free(@AVPacket);
      Exit;
    end;

    // if we got a packet from the video stream, then decode it
    if (AVPacket^.stream_index = fStreamIndex) then
    begin

      // decode packet
      errnum := avcodec_send_packet(fCodecContext, AVPacket);
      if (errnum < 0) and (errnum <> AVERROR(EAGAIN)) then
        PacketRejected(errnum);

    end;

    // free the packet from av_read_frame
    av_packet_free(@AVPacket);
  end;
  // the packet is still allocated if the loop ended after the end-of-file flush
  av_packet_free(@AVPacket);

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

// Makes fFrame ready for the texture from the decoded frame in fAVFrame:
// copies hardware decoded frames to RAM and converts formats the texture can't take.
function TVideoDecoder.PrepareFrame(): boolean;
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
    Log.LogInfo('Hardware decoding not possible, using software decoding', 'TVideoDecoder.PrepareFrame');
    fHWPixFmt := -1;
  end;
  if (fHWPixFmt >= 0) then
  begin
    // copy hardware decoded frames to RAM
    errnum := DownloadHWFrame(fFrame.Frame, fAVFrame, fTransferFmt);
    if (errnum >= 0) and not fHWLogged then
    begin
      Log.LogInfo('Hardware decoding active', 'TVideoDecoder.PrepareFrame');
      fHWLogged := true;
    end;
    if (errnum < 0) then
    begin
      // continue with software decoding from this frame on (see DecodeFrame)
      Log.LogError('Failed to copy hardware frame: ' + FFmpegCore.GetErrorString(errnum), 'TVideoDecoder.PrepareFrame');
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
function TVideoDecoder.ConvertFrame(Src: PAVFrame): boolean;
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
    DstFormat := fRGBFormat;
    DstWidth := integer(fScaledWidth);
    DstHeight := integer(fScaledHeight);
  end;

  // hardware decoded frames have a different format (e.g. NV12, P010) than
  // the one the scaler was created with in SetOutput()
  if (Src^.format <> fSwsSrcFormat) then
  begin
    sws_freeContext(fSwScaleContext);
    fSwsSrcFormat := Src^.format;
    fSwScaleContext := sws_getContext(
        fCodecContext^.width, fCodecContext^.height, TAVPixelFormat(fSwsSrcFormat),
        DstWidth, DstHeight, DstFormat,
        SWS_FAST_BILINEAR, nil, nil, nil);
    if (fSwScaleContext = nil) then
      Log.LogError('Failed to get swscale context', 'TVideoDecoder.ConvertFrame');
  end;
  // every frame record has its own buffer, allocated the first time it is
  // needed (for RGB output, SetOutput allocates the first one)
  if (fFrame.Converted^.data[0] = nil) then
  begin
    errnum := av_image_alloc(@fFrame.Converted^.data[0], @fFrame.Converted^.linesize[0],
                             (DstWidth + BUFFER_ALIGN - 1) and -BUFFER_ALIGN, DstHeight,
                             DstFormat, BUFFER_ALIGN);
    if (errnum < 0) then
      Log.LogError('av_image_alloc failed: ' + FFmpegCore.GetErrorString(errnum), 'TVideoDecoder.ConvertFrame');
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
    Log.LogError('Image conversion failed', 'TVideoDecoder.ConvertFrame');
    Exit;
  end;
  fFrame.UseConverted := true;
  Result := true;
end;

// True if the decoded frame is not worth preparing: it is before the time
// of the last seek, or its time is over already. Late frames are only dropped
// MAX_LATE_DROPS times in a row, so a too slow computer still shows a moving
// picture.
function TVideoDecoder.DropLateFrame(TargetTime: extended): boolean;
begin
  if (fFrameTime < fCatchUpTime - fFrameDuration / 2) then
    Exit(true);
  Result := (fFrameTime + fFrameDuration < TargetTime) and (fLateDrops < MAX_LATE_DROPS);
  if Result then
    Inc(fLateDrops)
  else
    fLateDrops := 0;
end;

// The decode thread: prepares frames until the queue is full, then waits for
// a free slot, a seek or the stop request. FFmpeg is only used without the
// lock, so an exception there can't leave the lock held.
procedure TVideoDecoder.Run();
var
  Seeking: boolean;
  SeekTime: real;
  TargetTime: extended;
  Generation: integer;
  Decoded, Keep: boolean;
  Slot: integer;
  Tmp: TVideoFrame;
begin
  SDL_LockMutex(fLock);
  while not fStopRequest do
  begin
    if not fSeekRequest and (fStreamEnded or (fQueueCount = VIDEO_QUEUE_SIZE)) then
    begin
      SDL_CondWait(fWakeUp, fLock);
      Continue;
    end;
    Seeking := fSeekRequest;
    SeekTime := fSeekRequestTime;
    fSeekRequest := false;
    Generation := fGeneration;
    TargetTime := fTargetTime;
    SDL_UnlockMutex(fLock);

    Decoded := false;
    Keep := false;
    try
      if Seeking then
        SeekStream(SeekTime);
      Decoded := DecodeFrame();
      Keep := Decoded and not DropLateFrame(TargetTime) and PrepareFrame();
      fFrame.Time := fFrameTime;
    except
      on E: Exception do
      begin
        Log.LogError('Video decoding stopped: ' + E.Message, 'TVideoDecoder.Run');
        fOpened := false;
        Decoded := false;
        Keep := false;
      end;
    end;

    SDL_LockMutex(fLock);
    // results of a seek that was overtaken by another one are discarded
    if (Generation = fGeneration) and not fSeekRequest then
    begin
      if Keep then
      begin
        Slot := (fQueueStart + fQueueCount) mod VIDEO_QUEUE_SIZE;
        Tmp := fQueue[Slot];
        fQueue[Slot] := fFrame;
        fFrame := Tmp;
        Inc(fQueueCount);
      end
      else if not Decoded then
      begin
        fStreamEnded := true;
        fFailed := not fOpened;
      end;
    end;
    av_frame_unref(fFrame.Frame);
  end;
  SDL_UnlockMutex(fLock);
end;

function TVideoDecoder.TakeFrame(Time: extended; TakeEarly: boolean; out Dropped: integer;
                                 out Ended, Failed: boolean): boolean;
var
  Tmp: TVideoFrame;
begin
  Dropped := 0;
  SDL_LockMutex(fLock);
  fTargetTime := Time;
  // skip due frames if the next one is due as well
  while (fQueueCount >= 2) and (fQueue[(fQueueStart + 1) mod VIDEO_QUEUE_SIZE].Time <= Time) do
  begin
    av_frame_unref(fQueue[fQueueStart].Frame);
    fQueueStart := (fQueueStart + 1) mod VIDEO_QUEUE_SIZE;
    Dec(fQueueCount);
    Inc(Dropped);
  end;
  Result := (fQueueCount > 0) and (TakeEarly or (fQueue[fQueueStart].Time <= Time));
  if Result then
  begin
    // the shown frame takes the slot, so every slot keeps its own buffers
    Tmp := fShown;
    fShown := fQueue[fQueueStart];
    fQueue[fQueueStart] := Tmp;
    fQueueStart := (fQueueStart + 1) mod VIDEO_QUEUE_SIZE;
    Dec(fQueueCount);
  end;
  if Result or (Dropped > 0) then
    SDL_CondSignal(fWakeUp);
  Ended := fStreamEnded and (fQueueCount = 0);
  Failed := fFailed;
  SDL_UnlockMutex(fLock);
end;

procedure TVideoDecoder.ReleaseFrame();
begin
  av_frame_unref(fShown.Frame);
end;

procedure FinalizeVideoDecoding();
begin
  FreeHWDevices();
end;

end.
