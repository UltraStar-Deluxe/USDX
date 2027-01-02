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
  sdl2,
  SysUtils,
  Math,
  avutil,
  UMediaCore_FFmpeg,
  UVideoDecoder,
  ULog,
  UMusic,
  UGraphicClasses,
  UGraphic,
  UMaterial,
  URenderer,
  UPath;

const
  // Video format "Automatic": the video fills the screen as long as at least this
  // share of the picture stays visible (4:3 and cinema formats just fit).
  // Square covers and portrait videos stay whole.
  MIN_VISIBLE = 0.72;
  // black bars that are part of the video
  BAR_LEVEL    = 30;    // up to this brightness a pixel counts as black
  BAR_SAMPLES  = 64;    // tested pixels per row and column
  BAR_INTERVAL = 250;   // ms between two tests
  BAR_FRAMES   = 8;     // this many bright frames in a row must show bars
  BAR_SAME     = 0.008; // difference that still counts as the same margin
  BAR_MIN      = 0.015; // narrower margins stay
  BAR_MAX      = 0.30;  // wider ones are rather a dark picture
  BAR_MOVE     = 900;   // ms for the transition

type
  IVideo_FFmpeg = interface (IVideo)
  ['{E640E130-C8C0-4399-AF02-67A3569313AB}']
    function Open(const FileName: IPath): boolean;
  end;

  // margins left/right and top/bottom as share of the picture
  TBars = record
    H, V: double;
  end;

  // search for bars in one direction
  TBarSearch = record
    Cut:   double;  // what is cut off
    Seen:  double;  // narrowest margin of the current run
    Last:  double;  // margin in the previous frame
    Count: integer; // length of the run
    Wider: integer; // frames in a row with a wider margin, for example after an intro without bars
    Need:  integer; // cut from this length on
    Hard:  boolean; // straight edge seen, so it is not just a dark picture
  end;

  TVideo_FFmpeg = class( TInterfacedObject, IVideo_FFmpeg )
  private
    fName:       string;
    fSearchH:    TBarSearch;
    fSearchV:    TBarSearch;
    fSearchTime: cardinal;
    fBars:       TBars;    // what is being cut off at the moment
    fBarsOld:    TBars;    // starting point of the transition
    fBarsTime:   cardinal; // start of the transition, 0: none
    fOpened: boolean;     //**< stream successfully opened
    fPaused: boolean;     //**< stream paused

    fLoop: boolean;       //**< looping enabled

    fDecoder: TVideoDecoder; // FFmpeg part: decoding and preparing the frames

    fFrameTex:    TTexture;
    fFrameTexValid: boolean; //**< if true, fFrameTex contains the current frame
    fHasFrame:    boolean;  // fFrameTex got a frame since Open or DiscardFrame
    fTexWidth, fTexHeight: cardinal;
    fScaledWidth, fScaledHeight: cardinal;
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
    fLoopTime: extended;  //**< start time of the current loop

    procedure Reset();
    procedure ShowFrame();

    procedure SearchBars(Luma: PByte; Stride: integer; FullRange: boolean);
    procedure FitVideo(const Bars: TBars; out Full, Part: TRectCoords);
    procedure GetVideoRect(var ScreenRect, TexRect: TRectCoords);
    procedure DrawBackdrop();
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
     function HasFrame(): boolean;
     procedure DiscardFrame();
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
  // bars per file: what the preview in the song selection found is used for singing at once
  KnownBars: array of record
    Name: string;
    H, V: TBarSearch;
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

  TMediaCore_FFmpeg.GetInstance();

end;

function TVideoPlayback_FFmpeg.Finalize(): boolean;
begin
  FinalizeVideoDecoding();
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
  fDecoder := TVideoDecoder.Create;
  Reset();
end;

destructor TVideo_FFmpeg.Destroy;
begin
  Close();
  FreeAndNil(fDecoder);
end;

function TVideo_FFmpeg.Open(const FileName : IPath): boolean;
var
  I: integer;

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

  if not fDecoder.Open(FileName) then
    Exit;
  fAspect := fDecoder.Aspect;
  fFrameDuration := fDecoder.FrameDuration;

  fTexWidth   := fDecoder.Width;
  fTexHeight  := fDecoder.Height;
  fScaledWidth := fDecoder.Width;
  fScaledHeight := fDecoder.Height;
  while (Max(fTexWidth, fTexHeight) > Renderer.MaxTextureSize) do
  begin
    if not ReduceSize() then
    begin
      Log.LogError('Failed to create video texture', 'TVideoPlayback_ffmpeg.Open');
      Close();
      Exit;
    end;
  end;
  // the GPU converts the YUV frames to RGB
  FreeAndNil(fFrameTex);
  fFrameTex := Renderer.CreateYUVTexture(fScaledWidth, fScaledHeight);

  fDecoder.SetOutput(fScaledWidth, fScaledHeight);
  if not fDecoder.Start() then
  begin
    Close();
    Exit;
  end;

  fName := FileName.ToNative;
  for I := 0 to High(KnownBars) do
    if KnownBars[I].Name = fName then
    begin
      fSearchH := KnownBars[I].H;
      fSearchV := KnownBars[I].V;
      fBars.H := fSearchH.Cut;
      fBars.V := fSearchV.Cut;
    end;

  fOpened := true;
  Result := true;
end;

procedure TVideo_FFmpeg.Reset();
begin
  // close previously opened video
  Close();

  fOpened := False;
  fPaused := False;
  fFrameDuration := 0;
  fFrameTime := 0;
  fFrameTexValid := false;
  fHasFrame := false;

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

  fName := '';
  FillChar(fSearchH, SizeOf(fSearchH), 0);
  FillChar(fSearchV, SizeOf(fSearchV), 0);
  FillChar(fBars, SizeOf(fBars), 0);
  fSearchTime := 0;
  fBarsTime := 0;
end;

procedure TVideo_FFmpeg.Close;
var
  I: integer;
begin
  if fOpened and (fSearchV.Need > 0) then
  begin
    I := 0;
    while (I < Length(KnownBars)) and (KnownBars[I].Name <> fName) do
      Inc(I);
    if I = Length(KnownBars) then
      SetLength(KnownBars, I + 1);
    KnownBars[I].Name := fName;
    KnownBars[I].H := fSearchH;
    KnownBars[I].V := fSearchV;
  end;

  fDecoder.Close();
  FreeAndNil(fFrameTex);
  fOpened := False;
end;

procedure TVideo_FFmpeg.GetFrame(Time: Extended);
var
  CurrentTime: Extended;
  Dropped: integer;
  Ended, Failed: boolean;
begin
  if not fOpened then
    Exit;

  if fPaused then
    Exit;

  // requested stream position (relative to the last loop's start)
  if (fLoop) then
    CurrentTime := Time - fLoopTime
  else
    CurrentTime := Time;

  // take the newest frame that is due, or any frame if the texture has none yet
  if not fDecoder.TakeFrame(CurrentTime, not fFrameTexValid, Dropped, Ended, Failed) then
  begin
    {$ifdef DebugFrames}
    // frame delay debug display
    GoldenRec.Spawn(200,15,1,16,0,-1,ColoredStar,$00ff00);
    {$endif}

    if Failed then
    begin
      fOpened := false;
      Exit;
    end;

    // at the end, a looping video starts again when its last frame's time is over
    if Ended and fLoop and (CurrentTime >= fFrameTime + fFrameDuration) then
    begin
      SetPosition(0);
      // record the start-time of the current loop, so we can
      // determine the position in the stream (fFrameTime-fLoopTime) later.
      fLoopTime := Time;
    end;
    Exit;
  end;

  {$IFDEF DebugFrames}
  //frame drop debug display
  if (Dropped > 0) then
    GoldenRec.Spawn(200,55,1,16,0,-1,ColoredStar,$ff0000);
  {$ENDIF}

  // TODO: support for pan&scan
  //if (fAVFrame.pan_scan <> nil) then
  //begin
  //  Writeln(Format('PanScan: %d/%d', [fAVFrame.pan_scan.width, fAVFrame.pan_scan.height]));
  //end;

  {$IFDEF VideoBenchmark}
  Log.BenchmarkStart(16);
  {$ENDIF}

  ShowFrame();

  {$ifdef DebugFrames}
  //frame decode debug display
  GoldenRec.Spawn(200, 35, 1, 16, 0, -1, ColoredStar, $ffff00);
  {$endif}

  {$IFDEF VideoBenchmark}
  Log.BenchmarkEnd(16);
  Log.LogBenchmark('Texture', 16);
  {$ENDIF}
end;

// Uploads the decoder's prepared frame to the texture. OpenGL work only.
procedure TVideo_FFmpeg.ShowFrame();
var
  Frame: TVideoFrame;
  F: PAVFrame;
begin
  Frame := fDecoder.Frame;
  fFrameTime := Frame.Time;
  if Frame.UseConverted then
    F := Frame.Converted
  else
    F := Frame.Frame;

  if Frame.NV12 and not Frame.UseConverted then
    Renderer.UpdateYUVTexture(fFrameTex, [F^.data[0], F^.data[1], nil],
                              [F^.linesize[0], F^.linesize[1], 0], true, Frame.BT709, Frame.FullRange)
  else
    Renderer.UpdateYUVTexture(fFrameTex, [F^.data[0], F^.data[1], F^.data[2]],
                              [F^.linesize[0], F^.linesize[1], F^.linesize[2]],
                              false, Frame.BT709, Frame.FullRange);

  SearchBars(F^.data[0], F^.linesize[0], Frame.FullRange);

  // the texture has its own copy now
  fDecoder.ReleaseFrame();
  fFrameTexValid := true;
  fHasFrame := true;
end;

{ Searches the current frame for black bars that are part of the video. Four times per
  second it tests a grid of a few pixels, the timing of the video is not affected. If
  there is content in a margin that was cut off, it is shown again at once and the next
  cut takes longer: videos that change all the time should not pump. }
procedure TVideo_FFmpeg.SearchBars(Luma: PByte; Stride: integer; FullRange: boolean);
const
  DEPTH = 0.36; // search this far from each side
var
  Now: cardinal;
  Old, New: TBars;
  Level: integer;

  function Lit(X, Y: integer): boolean;
  begin
    Result := Luma[Y * Stride + X] > Level;
  end;

  // share of bright pixels in a row or column
  function Share(Line: integer; Vertical: boolean): double;
  var
    I, N: integer;
  begin
    N := 0;
    for I := 0 to BAR_SAMPLES - 1 do
      if Vertical then
        Inc(N, Ord(Lit(Line, (2 * I + 1) * integer(fScaledHeight) div (2 * BAR_SAMPLES))))
      else
        Inc(N, Ord(Lit((2 * I + 1) * integer(fScaledWidth) div (2 * BAR_SAMPLES), Line)));
    Result := N / BAR_SAMPLES;
  end;

  // narrower one of the two opposite margins, Hard: it ends at a straight edge
  function Margin(Vertical: boolean; out Hard: boolean): double;
  var
    Size, I, Inside, Limit: integer;
  begin
    if Vertical then Size := fScaledWidth else Size := fScaledHeight;
    Limit := Round(Size * DEPTH);
    I := 0;
    while (I < Limit) and (Share(I, Vertical) < 0.03) and (Share(Size - 1 - I, Vertical) < 0.03) do
      Inc(I);
    Inside := I + Max(2, Size div 80);
    Hard := (Share(Inside, Vertical) > 0.4) or (Share(Size - 1 - Inside, Vertical) > 0.4);
    Result := I / Size;
  end;

  procedure Feed(var S: TBarSearch; Vertical: boolean);
  var
    Value, This: double;
    Hard: boolean;
  begin
    This := Margin(Vertical, Hard);
    if S.Need = 0 then
    begin
      S.Need := BAR_FRAMES;
      S.Last := This;
    end;
    Value := Max(This, S.Last); // a single flash does not count
    S.Last := This;

    if Value > S.Seen + BAR_SAME then
      Inc(S.Wider)
    else
      S.Wider := 0;
    if (S.Count = 0) or (Value < S.Seen - BAR_SAME) or (S.Wider >= 4) then
    begin
      S.Seen := Value;
      S.Count := 0;
      S.Wider := 0;
      S.Hard := false;
    end;
    S.Seen := Min(S.Seen, Value);
    S.Hard := S.Hard or (Hard and (This < S.Seen + BAR_SAME));
    Inc(S.Count);

    if Value < S.Cut - 2 * BAR_SAME then
    begin
      S.Cut := 0;
      S.Need := Min(S.Need * 3, 400);
    end
    else if (S.Count >= S.Need) and S.Hard and (S.Seen >= BAR_MIN) and (S.Seen <= BAR_MAX) then
      S.Cut := S.Seen + 0.003; // also cut off the soft edge
  end;

var
  I, Bright: integer;
begin
  Now := SDL_GetTicks();
  if (fScaledWidth < 160) or (fScaledHeight < 90) or (Now - fSearchTime < BAR_INTERVAL) then
    Exit;
  if (fBarsTime <> 0) and (Now - fBarsTime < BAR_MOVE) then
    Exit;
  fSearchTime := Now;
  Level := BAR_LEVEL;
  if not FullRange then
    Level := 16 + BAR_LEVEL * 219 div 255;

  // dark pictures tell nothing
  Bright := 0;
  for I := 1 to 7 do
    if Share(integer(fScaledHeight) * (I + 4) div 16, false) > 0.25 then
      Inc(Bright);
  if Bright < 4 then
    Exit;

  Feed(fSearchH, true);
  Feed(fSearchV, false);

  Old := fBars;
  New.H := fSearchH.Cut;
  New.V := fSearchV.Cut;
  if (Abs(New.H - Old.H) > 0.004) or (Abs(New.V - Old.V) > 0.004) then
  begin
    fBarsOld := Old;
    fBars := New;
    fBarsTime := Max(1, Now);
  end;
end;

{ Position on the screen for the whole picture including bars (Full) and for the part
  without bars (Part) }
procedure TVideo_FFmpeg.FitVideo(const Bars: TBars; out Full, Part: TRectCoords);
var
  ScreenAspect, Aspect, Ratio, W, H: double;
  Fill: boolean;
begin
  // Three aspects to take into account:
  //  1. Screen/display resolution (e.g. 1920x1080 -> 16:9)
  //  2. Render aspect (fWidth x fHeight -> variable)
  //  3. Movie aspect (video frame aspect stored in fAspect)
  ScreenAspect := (fWidth*VertexW)/(fHeight*VertexH);
  Aspect := fAspect * (1 - 2 * Bars.H) / (1 - 2 * Bars.V);
  Ratio := Aspect / ScreenAspect;

  if fAspectCorrection = acoHalfway then
  begin
    W := (fWidth + fWidth * Ratio) / 2;
    H := (fHeight + fHeight / Ratio) / 2;
  end
  else
  begin
    // the small preview in the song selection is always filled
    Fill := (fAspectCorrection = acoCrop) and
            ((Min(Ratio, 1 / Ratio) >= MIN_VISIBLE) or (fWidth < RenderW * 0.6));
    if Fill = (Ratio <= 1) then
    begin
      W := fWidth;
      H := fHeight / Ratio;
    end
    else
    begin
      H := fHeight;
      W := fWidth * Ratio;
    end;
  end;

  //center video
  Part.Left  := (fWidth - W) / 2 + fPosX;
  Part.Right := Part.Left + W;
  Part.Upper := (fHeight - H) / 2 + fPosY;
  Part.Lower := Part.Upper + H;

  W := W / (1 - 2 * Bars.H);
  H := H / (1 - 2 * Bars.V);
  Full.Left  := Part.Left - W * Bars.H;
  Full.Right := Full.Left + W;
  Full.Upper := Part.Upper - H * Bars.V;
  Full.Lower := Full.Upper + H;
end;

procedure TVideo_FFmpeg.GetVideoRect(var ScreenRect, TexRect: TRectCoords);
var
  Full, Full0, Part0: TRectCoords;
  None: TBars;
  T: double;

  procedure Blend(var R: TRectCoords; const From: TRectCoords);
  begin
    R.Left  := From.Left  + (R.Left  - From.Left)  * T;
    R.Right := From.Right + (R.Right - From.Right) * T;
    R.Upper := From.Upper + (R.Upper - From.Upper) * T;
    R.Lower := From.Lower + (R.Lower - From.Lower) * T;
  end;

begin
  if fAspectCorrection = acoLetterBox then // the video as it is
  begin
    None.H := 0;
    None.V := 0;
    FitVideo(None, Full, ScreenRect);
  end
  else
  begin
    FitVideo(fBars, Full, ScreenRect);
    if fBarsTime <> 0 then
    begin
      T := (SDL_GetTicks() - fBarsTime) / BAR_MOVE;
      if T >= 1 then
        fBarsTime := 0
      else
      begin
        T := T * T * (3 - 2 * T);
        FitVideo(fBarsOld, Full0, Part0);
        Blend(Full, Full0);
        Blend(ScreenRect, Part0);
      end;
    end;
  end;

  // texture contains right/lower (power-of-2) padding.
  // Determine the texture coords of the video frame.
  with fFrameRange do
  begin
    TexRect.Left  := Left  + (Right - Left)  * (ScreenRect.Left  - Full.Left)  / (Full.Right - Full.Left);
    TexRect.Right := Left  + (Right - Left)  * (ScreenRect.Right - Full.Left)  / (Full.Right - Full.Left);
    TexRect.Upper := Upper + (Lower - Upper) * (ScreenRect.Upper - Full.Upper) / (Full.Lower - Full.Upper);
    TexRect.Lower := Upper + (Lower - Upper) * (ScreenRect.Lower - Full.Upper) / (Full.Lower - Full.Upper);
  end;
  TexRect.Left  := TexRect.Left  * (fScaledWidth / fTexWidth);
  TexRect.Right := TexRect.Right * (fScaledWidth / fTexWidth);
  TexRect.Upper := TexRect.Upper * (fScaledHeight / fTexHeight);
  TexRect.Lower := TexRect.Lower * (fScaledHeight / fTexHeight);
end;

{ Space beside the video is filled with the same picture: large, blurred, dimmed }
procedure TVideo_FFmpeg.DrawBackdrop();
var
  Ratio, CutH, CutV: double;
  Bars: TBars;
begin
  FillChar(Bars, SizeOf(Bars), 0);
  if fAspectCorrection <> acoLetterBox then
    Bars := fBars;
  Ratio := fAspect * (1 - 2 * Bars.H) / (1 - 2 * Bars.V) / ((fWidth*VertexW)/(fHeight*VertexH));
  CutH := (1 - 2 * Bars.H) * 0.5;
  CutV := (1 - 2 * Bars.V) * 0.5;
  if Ratio > 1 then
    CutH := CutH / Ratio
  else
    CutV := CutV * Ratio;
  with fFrameTex do
  begin
    Mat := MAT_BACKDROP;
    X := fPosX - 2;
    Y := fPosY - 2;
    Z := fPosZ;
    W := fWidth + 4;
    H := fHeight + 4;
    Alpha := fAlpha;
    TexX1 := (0.5 - CutH) * fScaledWidth / fTexWidth;
    TexX2 := (0.5 + CutH) * fScaledWidth / fTexWidth;
    TexY1 := (0.5 - CutV) * fScaledHeight / fTexHeight;
    TexY2 := (0.5 + CutV) * fScaledHeight / fTexHeight;
  end;
  Renderer.DrawTexture(fFrameTex);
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
  CX, CY, CW, CH, U, V: single;
  ScreenRect:   TRectCoords;
  TexRect:      TRectCoords;
  Backdrop:     boolean;
begin
  // exit if there's nothing to draw. The decode thread needs a moment for the
  // first frame, until then the texture is empty.
  if not fOpened or not fHasFrame then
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
  Backdrop := MaterialsActive and (fWidth >= RenderW * 0.6) and
    ((ScreenRect.Left > fPosX + 0.5) or (ScreenRect.Upper > fPosY + 0.5));
  if Backdrop then
    DrawBackdrop();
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
  // small preview in the song selection: round corners like the covers
  if MaterialsActive and (fWidth < RenderW * 0.6) then
  begin
    fFrameTex.Mat := MAT_COVER;
    // cut the visible part here to get the round corners at its edges
    with fFrameTex do
    begin
      CX := Max(X, fPosX);
      CW := Min(X + W, fPosX + fWidth) - CX;
      CY := Max(Y, fPosY);
      CH := Min(Y + H, fPosY + fHeight) - CY;
      if (W > 0) and (H > 0) and (CW > 0) and (CH > 0) then
      begin
        U := (TexX2 - TexX1) / W;
        V := (TexY2 - TexY1) / H;
        TexX1 := TexX1 + (CX - X) * U;
        TexX2 := TexX1 + CW * U;
        TexY1 := TexY1 + (CY - Y) * V;
        TexY2 := TexY1 + CH * V;
        X := CX;
        Y := CY;
        W := CW;
        H := CH;
        // nothing left to cut, the shadow may leave the area (otherwise it fills the round corners)
        Renderer.ScissorTest := false;
      end;
    end;
  end
  else if Backdrop then
    fFrameTex.Mat := MAT_PICTURE
  else
    fFrameTex.Mat := NO_MATERIAL;
  Renderer.DrawTexture(fFrameTex);

  //draw black borders
  Renderer.ScissorTest := true;
  if not Backdrop then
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

function TVideo_FFmpeg.HasFrame(): boolean;
begin
  Result := fOpened and fHasFrame;
end;

procedure TVideo_FFmpeg.DiscardFrame();
begin
  // while paused there are no new frames, and the last one is still the current one
  if not fPaused then
    fHasFrame := false;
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
 * The decoder continues at the first keyframe at or before Time and skips the
 * frames before Time. GetPosition returns Time until the first frame after the
 * seek is shown.
 * @param Time new position in seconds
 *}
procedure TVideo_FFmpeg.SetPosition(Time: real);
begin
  if not fOpened then
    Exit;

  if (Time < 0) then
    Time := 0;

  // TODO: handle fLoop-times
  //Time := Time mod VideoDuration;

  fFrameTime := Time;
  fFrameTexValid := false;
  fDecoder.Seek(Time);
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
