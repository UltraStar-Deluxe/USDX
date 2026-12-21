; ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~
; UltraStar Deluxe Uninstaller: Main components
; ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~ ~+~

; Remove dirs

 RMDir /r "$INSTDIR\plugins"
 RMDir /r "$INSTDIR\themes"
 RMDir /r "$INSTDIR\fonts"
 RMDir /r "$INSTDIR\languages"
 RMDir /r "$INSTDIR\visuals"
 RMDir /r "$INSTDIR\resources"
 RMDir /r "$INSTDIR\sounds"
 RMDir /r "$INSTDIR\webs"
 RMDir /r "$INSTDIR\soundfonts"

; Delete remaining files
 Delete "$INSTDIR\${exe}.exe"
 Delete "$INSTDIR\${exeupdate}.exe"
 Delete "$INSTDIR\ScoreConverter.exe"
 Delete "$INSTDIR\ChangeLog.GERMAN.txt"
 Delete "$INSTDIR\ChangeLog.txt"
 Delete "$INSTDIR\LuaCommands.odt"
 Delete "$INSTDIR\documentation.pdf"
 Delete "$INSTDIR\license.txt"
 Delete "$INSTDIR\README.md"
 Delete "$INSTDIR\screenshots.lnk"
 Delete "$INSTDIR\playlists.lnk"
 Delete "$INSTDIR\config.ini.lnk"
 
 ; delete third party licenses
 Delete "$INSTDIR\LICENSE*"
 Delete "$INSTDIR\README.ijg"

 Delete "$INSTDIR\Error.log"
 Delete "$INSTDIR\Benchmark.log"
 Delete "$INSTDIR\cover.db"
 Delete "$INSTDIR\avatar.db"

 Delete "$INSTDIR\avcodec-56.dll"
 Delete "$INSTDIR\avdevice-56.dll"
 Delete "$INSTDIR\avfilter-5.dll"
 Delete "$INSTDIR\avformat-56.dll"
 Delete "$INSTDIR\avutil-54.dll"
 Delete "$INSTDIR\bass.dll"
 Delete "$INSTDIR\bassmidi.dll"
 Delete "$INSTDIR\bass_fx.dll"
 Delete "$INSTDIR\cv210.dll"
 Delete "$INSTDIR\cxcore210.dll"
 Delete "$INSTDIR\freetype6.dll"
 Delete "$INSTDIR\glew32.dll"
 Delete "$INSTDIR\highgui210.dll"
 Delete "$INSTDIR\libcurl-3.dll"
 Delete "$INSTDIR\libeay32.dll"
 Delete "$INSTDIR\libfreetype6.dll"
 Delete "$INSTDIR\libidn-11.dll"
 Delete "$INSTDIR\libjpeg-9.dll"
 Delete "$INSTDIR\libpng16-16.dll"
 Delete "$INSTDIR\libprojectM.dll"
 Delete "$INSTDIR\libprojectM-0.dll"
 Delete "$INSTDIR\libprojectM2.dll"
 Delete "$INSTDIR\libssl32.dll"
 Delete "$INSTDIR\libtiff-5.dll"
 Delete "$INSTDIR\libwebp-4.dll"
 Delete "$INSTDIR\lua5.1.dll"
 Delete "$INSTDIR\opengl32_.dll"
 Delete "$INSTDIR\pcre3.dll"
 Delete "$INSTDIR\portaudio_x86.dll"
 Delete "$INSTDIR\portaudio_x64.dll"
 Delete "$INSTDIR\portmixer.dll"
 Delete "$INSTDIR\postproc-53.dll"
 Delete "$INSTDIR\projectM-cwrapper.dll"
 Delete "$INSTDIR\SDL2.dll"
 Delete "$INSTDIR\SDL2_image.dll"
 Delete "$INSTDIR\sqlite3.dll"
 Delete "$INSTDIR\swresample-1.dll"
 Delete "$INSTDIR\swscale-3.dll"
 Delete "$INSTDIR\xinput1_3.dll"
 Delete "$INSTDIR\zlib1.dll"
 Delete "$INSTDIR\avcodec-58.dll"
 Delete "$INSTDIR\avdevice-58.dll"
 Delete "$INSTDIR\avfilter-7.dll"
 Delete "$INSTDIR\avformat-58.dll"
 Delete "$INSTDIR\avutil-56.dll"
 Delete "$INSTDIR\postproc-55.dll"
 Delete "$INSTDIR\swresample-3.dll"
 Delete "$INSTDIR\swscale-5.dll"
 Delete "$INSTDIR\avcodec-60.dll"
 Delete "$INSTDIR\avformat-60.dll"
 Delete "$INSTDIR\avutil-58.dll"
 Delete "$INSTDIR\swresample-4.dll"
 Delete "$INSTDIR\swscale-7.dll"
 Delete "$INSTDIR\lua5.4.dll"
 Delete "$INSTDIR\libjpeg-8.dll"
 Delete "$INSTDIR\libtiff-6.dll"
 Delete "$INSTDIR\libwebp-7.dll"
 Delete "$INSTDIR\libdav1d.dll"
 Delete "$INSTDIR\avcodec-61.dll"
 Delete "$INSTDIR\avformat-61.dll"
 Delete "$INSTDIR\avutil-59.dll"
 Delete "$INSTDIR\swresample-5.dll"
 Delete "$INSTDIR\swscale-8.dll"
 Delete "$INSTDIR\libdl.dll"
 Delete "$INSTDIR\libfreetype-6.dll"
 Delete "$INSTDIR\libgcc_s_seh-1.dll"
 Delete "$INSTDIR\libstdc++-6.dll"
 Delete "$INSTDIR\libwinpthread-1.dll"
 Delete "$INSTDIR\lua.dll"
 Delete "$INSTDIR\libopencv_core460.dll"
 Delete "$INSTDIR\libopencv_imgcodecs460.dll"
 Delete "$INSTDIR\libopencv_imgproc460.dll"
 Delete "$INSTDIR\libopencv_videoio460.dll"
 Delete "$INSTDIR\opencvwrapper.dll"
 Delete "$INSTDIR\avcodec-62.dll"
 Delete "$INSTDIR\avformat-62.dll"
 Delete "$INSTDIR\avutil-60.dll"
 Delete "$INSTDIR\swresample-6.dll"
 Delete "$INSTDIR\swscale-9.dll"
 Delete "$INSTDIR\lua54.dll"
 Delete "$INSTDIR\libopencv_core4130.dll"
 Delete "$INSTDIR\libopencv_imgcodecs4130.dll"
 Delete "$INSTDIR\libopencv_imgproc4130.dll"
 Delete "$INSTDIR\libopencv_videoio4130.dll"
 Delete "$INSTDIR\libsharpyuv-0.dll"
 Delete "$INSTDIR\libwebp.dll"
 Delete "$INSTDIR\libtiff.dll"
 Delete "$INSTDIR\libjpeg-62.dll"
 Delete "$INSTDIR\libfreetype.dll"
 Delete "$INSTDIR\libsharpyuv.dll"
 Delete "$INSTDIR\projectM-4.dll"
 Delete "$INSTDIR\avcodec-63.dll"
 Delete "$INSTDIR\avformat-63.dll"
 Delete "$INSTDIR\avutil-61.dll"
 Delete "$INSTDIR\swresample-7.dll"
 Delete "$INSTDIR\swscale-10.dll"
 Delete "$INSTDIR\lua55.dll"
 Delete "$INSTDIR\libportaudio.dll"

 StrCpy $0 "$INSTDIR\songs"
 Call un.DeleteIfEmpty 

 StrCpy $0 "$INSTDIR\covers"
 Call un.DeleteIfEmpty

 StrCpy $0 "$INSTDIR\screenshots"
 Call un.DeleteIfEmpty

 StrCpy $0 "$INSTDIR\playlists"
 Call un.DeleteIfEmpty

 ; Clean up AppData

 SetShellVarContext current

 Delete "$APPDATA\ultrastardx\Error.log"
 Delete "$APPDATA\ultrastardx\Benchmark.log"
 Delete "$APPDATA\ultrastardx\cover.db"
 
 StrCpy $0 "$APPDATA\ultrastardx\covers"
 Call un.DeleteIfEmpty

 StrCpy $0 "$APPDATA\ultrastardx\songs"
 Call un.DeleteIfEmpty

 StrCpy $0 "$APPDATA\ultrastardx\screenshots"
 Call un.DeleteIfEmpty

 StrCpy $0 "$APPDATA\ultrastardx\playlists"
 Call un.DeleteIfEmpty

 StrCpy $0 "$APPDATA\ultrastardx"
 Call un.DeleteIfEmpty

 SetShellVarContext all

; Self delete:

 Delete "$INSTDIR\${exeuninstall}.exe"

 StrCpy $0 "$INSTDIR"
 Call un.DeleteIfEmpty
