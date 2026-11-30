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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/ultrastardx.dpr $
 * $Id: ultrastardx.dpr 3131 2015-09-07 00:11:32Z basisbit $
 *}

program usce;

{$IFDEF MSWINDOWS}
  {$R '..\res\link.res' '..\res\link.rc'}
{$ENDIF}

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

{$IFDEF MSWINDOWS}
  // Set global application-type (GUI/CONSOLE) switch for Windows.
  // CONSOLE is the default for FPC, GUI for Delphi, so we have
  // to specify one of the two in any case.
  {$IFDEF CONSOLE}
    {$APPTYPE CONSOLE}
  {$ELSE}
    {$APPTYPE GUI}
  {$ENDIF}
{$ENDIF}

uses
  //heaptrc,
  {$IFDEF Unix}
  cthreads,            // THIS MUST be the first used unit in FPC if Threads are used!!
                       // (see http://wiki.lazarus.freepascal.org/Multithreaded_Application_Tutorial)
  cwstring,            // Enable Unicode support
  {$ENDIF}

  //------------------------------
  //Includes - 3rd Party Libraries
  //------------------------------
  AnyAscii               in 'lib\anyascii\anyascii.pas',
  SQLiteTable3  in 'lib\SQLite\SQLiteTable3.pas',
  SQLite3       in 'lib\SQLite\SQLite3.pas',
  sdl2                   in 'lib\SDL2\sdl2.pas',
  SDL2_image             in 'lib\SDL2\SDL2_image.pas',
  //new work on current OpenGL implementation
  dglOpenGL              in 'lib\dglOpenGL\dglOpenGL.pas',
  UMediaCore_SDL         in 'media\UMediaCore_SDL.pas',

  freetype               in 'lib\freetype\freetype.pas',

  {$IFDEF UseBass}
  BASS                   in 'lib\bass\delphi\bass.pas',
  UAudioCore_Bass        in 'media\UAudioCore_Bass.pas',
  {$ENDIF}
  {$IFDEF UsePortaudio}
  portaudio              in 'lib\portaudio\portaudio.pas',
  UAudioCore_Portaudio   in 'media\UAudioCore_Portaudio.pas',
  {$ENDIF}
  {$IFDEF UsePortmixer}
  portmixer              in 'lib\portmixer\portmixer.pas',
  {$ENDIF}

  {$IFDEF UseFFmpeg}
    avcodec             in 'lib\' + FFMPEG_DIR + '\avcodec.pas',
    avformat            in 'lib\' + FFMPEG_DIR + '\avformat.pas',
    avutil              in 'lib\' + FFMPEG_DIR + '\avutil.pas',
    rational            in 'lib\' + FFMPEG_DIR + '\rational.pas',
    avio                in 'lib\' + FFMPEG_DIR + '\avio.pas',
    swresample          in 'lib\' + FFMPEG_DIR + '\swresample.pas',
    swscale             in 'lib\' + FFMPEG_DIR + '\swscale.pas',
    UMediaCore_FFmpeg   in 'media\UMediaCore_FFmpeg.pas',
  {$ENDIF}  // UseFFmpeg

  {$IFDEF UseProjectM}
  projectM      in 'lib\projectM\projectM.pas',
  {$ENDIF}

  UMidiInput            in 'media\UMidiInput.pas',
  MidiOut               in 'lib\midiemu\MidiOut.pas',
  MidiAudioSourceStream in 'lib\midiemu\MidiAudioSourceStream.pas',

  {$IFDEF MSWINDOWS}
  {$IFDEF FPC}
  Windows,
  {$ENDIF}
  {$ENDIF}

  {$IFDEF DARWIN}
  PseudoThread  in 'macos\PseudoThread.pas',
  {$ENDIF}

  //------------------------------
  //Includes - Lua Support
  //------------------------------
  ULua           in 'lib\Lua\ULua.pas',
  ULuaUtils      in 'lua\ULuaUtils.pas',
  ULuaRenderer   in 'lua\ULuaRenderer.pas',
  ULuaLog        in 'lua\ULuaLog.pas',
  ULuaText       in 'lua\ULuaText.pas',
  UHookableEvent in 'lua\UHookableEvent.pas',
  ULuaCore       in 'lua\ULuaCore.pas',
  ULuaUsdx       in 'lua\ULuaUsdx.pas',
  ULuaParty      in 'lua\ULuaParty.pas',
  ULuaScreenSing in 'lua\ULuaScreenSing.pas',

  //------------------------------
  //Includes - Menu System
  //------------------------------
  UDisplay               in 'menu\UDisplay.pas',
  UMenu                  in 'menu\UMenu.pas',
  UMenuStatic            in 'menu\UMenuStatic.pas',
  UMenuText              in 'menu\UMenuText.pas',
  UMenuList              in 'menu\UMenuList.pas',
  UMenuButton            in 'menu\UMenuButton.pas',
  UMenuInteract          in 'menu\UMenuInteract.pas',
  UMenuSelectSlide       in 'menu\UMenuSelectSlide.pas',
  UMenuWidget            in 'menu\UMenuWidget.pas',
  UMenuEqualizer         in 'menu\UMenuEqualizer.pas',
  UMenuButtonCollection  in 'menu\UMenuButtonCollection.pas',

  UMenuBackground        in 'menu\UMenuBackground.pas',
  UMenuBackgroundNone    in 'menu\UMenuBackgroundNone.pas',
  UMenuBackgroundColor   in 'menu\UMenuBackgroundColor.pas',
  UMenuBackgroundTexture in 'menu\UMenuBackgroundTexture.pas',
  UMenuBackgroundVideo   in 'menu\UMenuBackgroundVideo.pas',
  UMenuBackgroundFade    in 'menu\UMenuBackgroundFade.pas',

  //------------------------------
  //Includes - base
  //------------------------------
  UConfig           in 'base\UConfig.pas',
  
  UCommon           in 'base\UCommon.pas',
  URenderer         in 'base\URenderer.pas',
  URenderer_OpenGL  in 'base\URenderer_OpenGL.pas',
  UGraphic          in 'base\UGraphic.pas',
  UScale            in 'base\UScale.pas',
  ULanguage         in 'base\ULanguage.pas',
  UMain             in 'base\UMain.pas',
  UDraw             in 'base\UDraw.pas',
  URecord           in 'base\URecord.pas',
  UInputSource      in 'base\UInputSource.pas',
  UPhoneAudio       in 'base\UPhoneAudio.pas',
  UAudioCalibration in 'base\UAudioCalibration.pas',
  USlotDelayMeasurement in 'base\USlotDelayMeasurement.pas',
  UAudioCalibrationSessions in 'base\UAudioCalibrationSessions.pas',
  URemoteRelaySocket in 'base\URemoteRelaySocket.pas',
  URemoteRelaySession in 'base\URemoteRelaySession.pas',
  URemoteRelayProtocol in 'base\URemoteRelayProtocol.pas',
  URemoteSongLibrary in 'base\URemoteSongLibrary.pas',
  URemoteSongSnapshot in 'base\URemoteSongSnapshot.pas',
  URemoteMediaSources in 'base\URemoteMediaSources.pas',
  URemoteMediaStream in 'base\URemoteMediaStream.pas',
  URemoteMediaTransfer in 'base\URemoteMediaTransfer.pas',
  URemoteBridgeIPC  in 'base\URemoteBridgeIPC.pas',
  URemoteControl    in 'base\URemoteControl.pas',
  URemoteInput      in 'base\URemoteInput.pas',
  URemoteOverlay    in 'base\URemoteOverlay.pas',
  UTime             in 'base\UTime.pas',
  UFramePacer       in 'base\UFramePacer.pas',
  USong             in 'base\USong.pas',
  USongProblems     in 'base\USongProblems.pas',
  UFolderFilter     in 'base\UFolderFilter.pas',
  ULibraryWatch     in 'base\ULibraryWatch.pas',
  ULibraryRefresh   in 'base\ULibraryRefresh.pas',
  USongs            in 'base\USongs.pas',
  UAge              in 'base\UAge.pas',
  UFilterTerms      in 'base\UFilterTerms.pas',
  USongIdentity     in 'base\USongIdentity.pas',
  UDuplicateSongUI  in 'screens\UDuplicateSongUI.pas',
  ULockdownLaunch    in 'base\ULockdownLaunch.pas',
  ULibraryLockdown   in 'base\ULibraryLockdown.pas',
  ULockdownUI        in 'screens\ULockdownUI.pas',
  UIni              in 'base\UIni.pas',
  URecentNames      in 'base\URecentNames.pas',
  UCompanionViews   in 'base\UCompanionViews.pas',
  UImage            in 'base\UImage.pas',
  ULyrics           in 'base\ULyrics.pas',
  UEditorLyrics     in 'base\UEditorLyrics.pas',
  USkins            in 'base\USkins.pas',
  UThemes           in 'base\UThemes.pas',
  ULog              in 'base\ULog.pas',
  UJoystick         in 'base\UJoystick.pas',
  UDataBase         in 'base\UDataBase.pas',
  UStatistics       in 'base\UStatistics.pas',
  UCatCovers        in 'base\UCatCovers.pas',
  UFiles            in 'base\UFiles.pas',
  UGraphicClasses   in 'base\UGraphicClasses.pas',
  UPlaylist         in 'base\UPlaylist.pas',
  UCommandLine      in 'base\UCommandLine.pas',
  URingBuffer       in 'base\URingBuffer.pas',
  USingScores       in 'base\USingScores.pas',
  UPathUtils        in 'base\UPathUtils.pas',
  UVoiceParts       in 'base\UVoiceParts.pas',
  UVoiceAssignments in 'base\UVoiceAssignments.pas',
  UNote             in 'base\UNote.pas',
  UBeatTimer        in 'base\UBeatTimer.pas',
  UPlayerLayout     in 'base\UPlayerLayout.pas',

  UText             in 'base\UText.pas',
  UUnicodeUtils     in 'base\UUnicodeUtils.pas',
  UUnicodeStringHelper in 'base\uunicodestringhelper',
  UFont             in 'base\UFont.pas',
  UTextEncoding     in 'base\UTextEncoding.pas',

  UPath             in 'base\UPath.pas',
  UFilesystem       in 'base\UFilesystem.pas',

  UHelp             in 'base\UHelp.pas',

  //------------------------------
  //Includes - Plugin Support
  //------------------------------
  UParty            in 'base\UParty.pas',            // TODO: rewrite Party Manager as Module, reomplent ability to offer party Mody by Plugin

  //------------------------------
  //Includes - Platform
  //------------------------------

  UPlatform         in 'base\UPlatform.pas',
{$IF Defined(MSWINDOWS)}
  UPlatformWindows  in 'base\UPlatformWindows.pas',
{$ELSEIF Defined(DARWIN)}
  UPlatformMacOS   in 'base\UPlatformMacOS.pas',
{$ELSEIF Defined(UNIX)}
  UPlatformLinux    in 'base\UPlatformLinux.pas',
{$IFEND}

  //------------------------------
  //Includes - Media
  //------------------------------

  UGapCountdown             in 'base\UGapCountdown.pas',
  UMusic                    in 'base\UMusic.pas',
  UVideoPresenter           in 'media\UVideoPresenter.pas',
  UAudioPlaybackBase        in 'media\UAudioPlaybackBase.pas',
{$IF Defined(UsePortaudioPlayback) or Defined(UseSDLPlayback)}
  UFFT                      in 'lib\fft\UFFT.pas',
  UAudioPlayback_SoftMixer  in 'media\UAudioPlayback_SoftMixer.pas',
{$IFEND}
  UAudioConverter           in 'media\UAudioConverter.pas',

  //******************************
  //Pluggable media modules
  // The modules are prioritized as in the include list below.
  // This means the first entry has highest priority, the last lowest.
  //******************************

{$IFDEF UseMpvVideo}
  mpv                       in 'lib\mpv\mpv.pas',
  UVideoSync                in 'media\UVideoSync.pas',
  UVideo_MPV                in 'media\UVideo_MPV.pas',
{$ENDIF}
{$IFDEF UseFFmpegVideo}
  UVideo                    in 'media\UVideo.pas',
{$ENDIF}
{$IFDEF UseProjectM}
  // must be after UVideo, so it will not be the default video module
  UVisualizer               in 'media\UVisualizer.pas',
{$ENDIF}
{$IFDEF UseBASSInput}
  UAudioInput_Bass          in 'media\UAudioInput_Bass.pas',
{$ENDIF}
{$IFDEF UseBASSPlayback}
  UAudioPlayback_Bass       in 'media\UAudioPlayback_Bass.pas',
{$ENDIF}
{$IF Defined(LINUX) and (Defined(UseSDLInput) or Defined(UsePortaudioInput))}
  UUSBCaptureIdentity      in 'media\UUSBCaptureIdentity.pas',
{$ENDIF}
{$IFDEF UseSDLInput}
  UAudioInput_SDL           in 'media\UAudioInput_SDL.pas',
  UPulseCaptureIdentity    in 'media\UPulseCaptureIdentity.pas',
{$ENDIF}
{$IFDEF UsePortaudioPlayback}
  UAudioPlayback_Portaudio  in 'media\UAudioPlayback_Portaudio.pas',
{$ENDIF}
{$IFDEF UseSDLPlayback}
  UAudioPlayback_SDL        in 'media\UAudioPlayback_SDL.pas',
{$ENDIF}
{$IFDEF UsePortaudioInput}
  UAudioInput_Portaudio     in 'media\UAudioInput_Portaudio.pas',
{$ENDIF}
{$IFDEF UseFFmpegDecoder}
  UAudioDecoder_FFmpeg      in 'media\UAudioDecoder_FFmpeg.pas',
{$ENDIF}
  // fallback dummy, must be last
  UMedia_dummy              in 'media\UMedia_dummy.pas',


  //------------------------------
  //Includes - Screens
  //------------------------------
  UScreenLoading          in 'screens\UScreenLoading.pas',
  UScreenMain             in 'screens\UScreenMain.pas',
  UScreenName             in 'screens\UScreenName.pas',
  UScreenSong             in 'screens\UScreenSong.pas',
  UScreenSingController   in 'screens\controllers\UScreenSingController.pas',
  UScreenSingView         in 'screens\views\UScreenSingView.pas',
  UScreenScore            in 'screens\UScreenScore.pas',
  UScreenOptions          in 'screens\UScreenOptions.pas',
  UScreenOptionsGame      in 'screens\UScreenOptionsGame.pas',
  UScreenOptionsGraphics  in 'screens\UScreenOptionsGraphics.pas',
  UScreenOptionsSound     in 'screens\UScreenOptionsSound.pas',
  UScreenOptionsInput     in 'screens\UScreenOptionsInput.pas',
  UScreenOptionsLyrics    in 'screens\UScreenOptionsLyrics.pas',
  UScreenOptionsThemes    in 'screens\UScreenOptionsThemes.pas',
  UScreenOptionsRecord    in 'screens\UScreenOptionsRecord.pas',
  UScreenOptionsAdvanced  in 'screens\UScreenOptionsAdvanced.pas',
  UScreenOptionsNetwork   in 'screens\UScreenOptionsNetwork.pas',
  UScreenOptionsWebcam    in 'screens\UScreenOptionsWebcam.pas',
  UScreenEditSub          in 'screens\UScreenEditSub.pas',
  UScreenHighScores             in 'screens\UScreenHighScores.pas',
  UScreenSongMenu         in 'screens\UScreenSongMenu.pas',
  UFilterPresets in 'base/UFilterPresets.pas',
  UScreenSongJumpto       in 'screens\UScreenSongJumpto.pas',
  UScreenStatMain         in 'screens\UScreenStatMain.pas',
  UScreenStatDetail       in 'screens\UScreenStatDetail.pas',
  UScreenPopup            in 'screens\UScreenPopup.pas',

  //Includes - Screens PartyMode
  UScreenPartyNewRound    in 'screens\UScreenPartyNewRound.pas',
  UScreenPartyScore       in 'screens\UScreenPartyScore.pas',
  UScreenPartyPlayer      in 'screens\UScreenPartyPlayer.pas',
  UScreenPartyOptions     in 'screens\UScreenPartyOptions.pas',
  UScreenPartyRounds      in 'screens\UScreenPartyRounds.pas',
  UScreenPartyWin         in 'screens\UScreenPartyWin.pas',

  UWebSDK                 in 'webSDK\UWebSDK.pas',
  //curlobj                 in 'webSDK\cURL\src\curlobj.pas',

  {$IFDEF UseOpenCVWrapper}
  opencv_highgui          in 'lib\openCV3\opencv_highgui.pas',
  opencv_core             in 'lib\openCV3\opencv_core.pas',
  opencv_imgproc          in 'lib\openCV3\opencv_imgproc.pas',
  opencv_types            in 'lib\openCV3\opencv_types.pas',
  {$ENDIF}

  UWebcam                 in 'base\UWebcam.pas',

  UDLLManager             in 'base\udllmanager.pas',

  UPartyTournament              in 'base\UPartyTournament.pas',
  UScreenPartyTournamentRounds  in 'screens\UScreenPartyTournamentRounds.pas',
  UScreenPartyTournamentPlayer  in 'screens\UScreenPartyTournamentPlayer.pas',
  UScreenPartyTournamentOptions in 'screens\UScreenPartyTournamentOptions.pas',
  UScreenPartyTournamentWin     in 'screens\UScreenPartyTournamentWin.pas',

  UContinuousPlayback     in 'base\UContinuousPlayback.pas',
  UScreenContinuousPlayback in 'screens\UScreenContinuousPlayback.pas',

  UAvatars                in 'base\UAvatars.pas',
  UScreenAbout            in 'screens\UScreenAbout.pas',

  SysUtils;

const
  sLineBreakWin = AnsiString(#13#10);//Windows-Style Linebreak. Older USDX versions don't support other formats.
var
  I: Integer;
  Report: string;
  BackTraceFunction: TBacktraceStrFunc;

begin
  try
  {$IFDEF MSWINDOWS}
  {$IFDEF CONSOLE}
  //FreeConsole(); //hacky workaround to get a working GUI-only experience on windows 10 when using fpc 3.0.0 on windows
  {$ENDIF}
  {$ENDIF}
  Main;
  except
    on E : Exception do
    begin
      Report := 'Sorry, an error ocurred! Please report this error to the game-developers. Also check the Error.log file in the game folder.' + LineEnding +
        'Stacktrace:' + LineEnding;
      if E <> nil then begin
        Report := Report + 'Exception class: ' + E.ClassName + LineEnding +
        'Message: ' + E.Message + LineEnding;
      end;
      BackTraceFunction := Platform.GetBackTraceFunction();
      Report := Report + BackTraceFunction(ExceptAddr);
      for I := 0 to ExceptFrameCount - 1 do
        Report := Report + LineEnding + BackTraceFunction(ExceptFrames[I]);
      if Assigned(Log) then
        Log.LogExceptionReport(Report);
      ShowMessage(Report);

      Halt;
    end;
  end;
end.
