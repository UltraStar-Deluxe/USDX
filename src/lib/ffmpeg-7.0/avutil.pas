// UltraStar Deluxe - Karaoke Game
// SPDX-License-Identifier: GPL-2.0-or-later
// Contains material translated from the FFmpeg C headers,
// Copyright (c) the FFmpeg developers (LGPL-2.1-or-later).

unit avutil;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$MODESWITCH ADVANCEDRECORDS}
  {$PACKENUM 4}    (* use 4-byte enums *)
  {$PACKRECORDS C} (* C/C++-compatible record packing *)
{$ELSE}
  {$MINENUMSIZE 4} (* use 4-byte enums *)
{$ENDIF}

{$IFDEF DARWIN}
  {$linklib libavutil}
{$ENDIF}

interface

uses
  ctypes,
  rational,
  {$IFDEF UNIX}
  BaseUnix,
  {$ENDIF}
  SysUtils,
  UConfig;


type
  (*
   * We use this record as the last element of records that are not supposed
   * to be allocated by pascal code either because the declaration of the
   * record has never been completed or because FFmpeg does the allocation
   * internally.
   *
   * The exceed_stack array has been declared as 10MB array because the default
   * soft stack limit on Linux is less than that. So every time someone tries
   * to allocate this structure on the stack, it will crash unless the soft
   * limit has been raised.
   *
   * The existence of a constructor will cause Free Pascal to issue a warning
   * if an element of this type has been created without calling the
   * constructor.
   *)
  incomplete_record = record
    exceed_stack: array [0..10000000] of byte;
    constructor Never_Call(dummy: integer);
  end;

type
  (*
   * The C standard allows for function pointers to have a different size than
   * data pointers. In practice the size differs only on exotic architectures.
   *)
  cfunctionpointer = procedure;cdecl;
  (*
   * Here we assume that the size of an enum is the same regardless of the
   * values it needs to hold. This is not always the case. The AMD64 System V
   * ABI says:
   *
   *     C++ and some implementations of C permit enums larger than an int.
   *     The underlying type is bumped to an unsigned int, long int or
   *     unsigned long int, in that order.
   *
   * Apart from that there are systems where the default enum size is smaller
   * than an int. But these are unlikely to run FFmpeg.
   *
   * So don't use this type to replace enums that don't fit into 32 bits.
   *)
  cenum = cint;

const
  AVERROR_EOF = -(ord('E') or (ord('O') shl 8) or (ord('F') shl 16) or (ord(' ') shl 24));
  AV_LOG_FATAL = 8;
  AV_NOPTS_VALUE = -9223372036854775808;
  AV_NUM_DATA_POINTERS = 8;
  AV_TIME_BASE = 1000000;
  // TAVColorSpace and TAVColorRange values (AVCodecContext.colorspace and color_range)
  AVCOL_SPC_BT709 = 1;
  AVCOL_SPC_FCC = 4;
  AVCOL_SPC_BT470BG = 5;
  AVCOL_SPC_SMPTE170M = 6;
  AVCOL_RANGE_JPEG = 2;
{$IFDEF UNIX}
  EAGAIN = ESysEAGAIN;
{$ELSE}
  EAGAIN = 11;
{$ENDIF}

type
  TAVSampleFormat = (
    AV_SAMPLE_FMT_U8,
    AV_SAMPLE_FMT_S16,
    AV_SAMPLE_FMT_S32,
    AV_SAMPLE_FMT_FLT,
    AV_SAMPLE_FMT_DBL
  );
  PAVPixelFormat = ^TAVPixelFormat;
  TAVPixelFormat = (
    AV_PIX_FMT_YUV420P = 0,
    AV_PIX_FMT_RGB24 = 2,
    AV_PIX_FMT_BGR24,
    AV_PIX_FMT_YUVJ420P = 12,
    AV_PIX_FMT_YUVJ422P,
    AV_PIX_FMT_YUVJ444P,
    AV_PIX_FMT_NV12 = 23,
    AV_PIX_FMT_RGBA = 26,
    AV_PIX_FMT_BGRA = 28
  );
  TAVMediaType = (
    AVMEDIA_TYPE_VIDEO,
    AVMEDIA_TYPE_AUDIO
  );
  ppcuint8 = ^pcuint8;
  PAVFrame = ^TAVFrame;
  PPAVFrame = ^PAVFrame;
  TAVFrame = record
    data: array [0..AV_NUM_DATA_POINTERS-1] of ^cuint8;
    linesize: array [0..AV_NUM_DATA_POINTERS-1] of cint;
    extended_data: ^pcuint8;
    we_do_not_use_width: cint;
    we_do_not_use_height: cint;
    nb_samples: cint;
    format: cint;
    we_do_not_use_key_frame: cint;
    we_do_not_use_pict_type: cenum;
    we_do_not_use_sample_aspect_ratio: TAVRational;
    pts: cint64;
    pkt_dts: cint64;
    we_do_not_use_time_base: TAVRational;
    we_do_not_use_quality: cint;
    we_do_not_use_opaque: pointer;
    repeat_pict: cint;
    do_not_instantiate_this_record: incomplete_record;
  end;
  PAVChannelLayout = ^TAVChannelLayout;
  TAVChannelLayout = record
    we_do_not_use_order: cenum;
    nb_channels: cint;
    we_do_not_use_u: record
      case Byte of
        0: (we_do_not_use_mask: cuint64);
        1: (we_do_not_use_map: pointer);
    end;
    we_do_not_use_opaque: pointer;
  end;
  PAVBufferRef = ^TAVBufferRef;
  PPAVBufferRef = ^PAVBufferRef;
  TAVBufferRef = record
    do_not_instantiate_this_record: incomplete_record;
  end;
  TAVHWDeviceType = cenum;
  PAVDictionary = ^TAVDictionary;
  PPAVDictionary = ^PAVDictionary;
  TAVDictionary = record
    do_not_instantiate_this_record: incomplete_record;
  end;
  PAVDictionaryEntry = ^TAVDictionaryEntry;
  TAVDictionaryEntry = record
    key: PAnsiChar;
    value: PAnsiChar;
  end;
procedure av_channel_layout_default(ch_layout: PAVChannelLayout; nb_channels: cint); cdecl; external av__util;
function av_channel_layout_from_string(channel_layout: PAVChannelLayout; str: PAnsiChar): cint; cdecl; external av__util;
procedure av_free(ptr: pointer); cdecl; external av__util;
procedure av_freep(ptr: pointer); cdecl; external av__util;
function av_malloc(size: csize_t): pointer; cdecl; external av__util;
function avutil_version(): cuint; cdecl; external av__util;
function av_frame_alloc(): PAVFrame; cdecl; external av__util;
procedure av_frame_free(frame: PPAVFrame); cdecl; external av__util;
procedure av_frame_unref(frame: PAVFrame); cdecl; external av__util;
function av_buffer_ref(buf: PAVBufferRef): PAVBufferRef; cdecl; external av__util;
procedure av_buffer_unref(buf: PPAVBufferRef); cdecl; external av__util;
function av_hwdevice_ctx_create(device_ctx: PPAVBufferRef; type_: TAVHWDeviceType; device: PAnsiChar; opts: PAVDictionary; flags: cint): cint; cdecl; external av__util;
function av_hwdevice_get_type_name(type_: TAVHWDeviceType): PAnsiChar; cdecl; external av__util;
function av_hwframe_transfer_data(dst: PAVFrame; src: PAVFrame; flags: cint): cint; cdecl; external av__util;
function av_image_alloc(pointers: ppcuint8; linesizes: pcint; w: cint; h: cint; pix_fmt: TAVPixelFormat; align: cint): cint; cdecl; external av__util;
function AVERROR(e: cint): cint; {$IFDEF HasInline}inline;{$ENDIF}
function av_opt_set_int(obj: pointer; name: PAnsiChar; val: cint64; search_flags: cint): cint; cdecl; external av__util;
function av_opt_set_chlayout(obj: pointer; name: PAnsiChar; layout: PAVChannelLayout; search_flags: cint): cint; cdecl; external av__util;
function av_opt_set_sample_fmt(obj: pointer; name: PAnsiChar; fmt: TAVSampleFormat; search_flags: cint): cint; cdecl; external av__util;
function av_get_packed_sample_fmt(sample_fmt: TAVSampleFormat): TAVSampleFormat; cdecl; external av__util;
function av_get_bytes_per_sample(sample_fmt: TAVSampleFormat): cint; cdecl; external av__util;
procedure av_log_set_level(level: cint); cdecl; external av__util;
function av_strerror(errnum: cint; errbuf: pcchar; errbuf_size: csize_t): cint; cdecl; external av__util;
function av_dict_get(m: PAVDictionary; const key: PAnsiChar; prev: PAVDictionaryEntry; flags: cint): PAVDictionaryEntry; cdecl; external av__util;
implementation
function AVERROR(e: cint): cint; {$IFDEF HasInline}inline;{$ENDIF}
begin
  if EAGAIN < 0 then
    AVERROR := e
  else
    AVERROR := -e;
end;

constructor incomplete_record.Never_Call(dummy: integer);
begin
  abort;
end;

end.
