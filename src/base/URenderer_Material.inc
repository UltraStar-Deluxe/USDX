{ Draws glass, pictures with round corners, notes and the stage.
  Included by URenderer_OpenGL, the shaders are in src/shaders. }

{$I shaders/shaders.inc}

  MAT_UNIFORMS: array[0..27] of string = ('transform', 'rect', 'depth', 'px', 'tilt', 'grow', 'tex', 'back', 'view',
    'size', 'uvr', 'tint', 'fade', 'radius', 'bevel', 'blurring', 'gloss', 'glow', 'time', 'beat', 'kind', 'mirrored', 'amount',
    'yuv', 'yuv_matrix', 'yuv_offset', 'tex_u', 'tex_v');
  STAGE_UNIFORMS: array[0..7] of string = ('mood', 'time', 'beat', 'level', 'bands', 'aspect', 'calm', 'kind');
  MOOD_UNIFORMS: array[0..2] of string = ('house', 'mixing', 'cover');

procedure TRenderer_OpenGLBase.InitMaterials(const Header: string);

  function Link(const Vert, Frag: string): GLuint;
  var
    Shader: array[0..1] of GLuint;
    I: integer;
    Ok: GLint;
    Source: string;
    Buf: array[0..1023] of AnsiChar;
  begin
    Result := glCreateProgram();
    for I := 0 to 1 do
    begin
      if I = 0 then
      begin
        Shader[I] := glCreateShader(GL_VERTEX_SHADER);
        Source := Header + Vert;
      end
      else
      begin
        Shader[I] := glCreateShader(GL_FRAGMENT_SHADER);
        Source := Header + Frag;
      end;
      glShaderSource(Shader[I], 1, PPGLcharARB(@Source), nil);
      glCompileShader(Shader[I]);
      glGetShaderiv(Shader[I], GL_COMPILE_STATUS, @Ok);
      if Ok = 0 then
      begin
        glGetShaderInfoLog(Shader[I], SizeOf(Buf), nil, @Buf[0]);
        raise Exception.Create('Shader: ' + string(PAnsiChar(@Buf[0])));
      end;
      glAttachShader(Result, Shader[I]);
    end;
    glBindAttribLocation(Result, 0, 'pos');
    glBindAttribLocation(Result, 1, 'color');
    glBindAttribLocation(Result, 2, 'tex_coords');
    glLinkProgram(Result);
    glGetProgramiv(Result, GL_LINK_STATUS, @Ok);
    if Ok = 0 then
      raise Exception.Create('Shader: linking failed');
    glDeleteShader(Shader[0]);
    glDeleteShader(Shader[1]);
  end;

  function NewTexture(W, H: integer; Format, Typ: GLenum): GLuint;
  begin
    glGenTextures(1, @Result);
    glBindTexture(GL_TEXTURE_2D, Result);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
    glTexImage2D(GL_TEXTURE_2D, 0, Format, W, H, 0, GL_RGBA, Typ, nil);
  end;

var
  I: integer;
begin
  try
    // the second channel of the NV12 chroma plane is in alpha if the texture is luminance-alpha
    if (UVTextureFormat = GL_LUMINANCE_ALPHA) then
      MatProgram := Link(SHADER_MATERIAL_VERT, StringReplace(SHADER_MATERIAL_FRAG, 'UV_SWIZZLE', 'ra', [rfReplaceAll]))
    else
      MatProgram := Link(SHADER_MATERIAL_VERT, StringReplace(SHADER_MATERIAL_FRAG, 'UV_SWIZZLE', 'rg', [rfReplaceAll]));
    StageProgram := Link(SHADER_STAGE_VERT, SHADER_STAGE_FRAG);
    MoodProgram := Link(SHADER_STAGE_VERT, SHADER_MOOD_FRAG);
    CopyProgram := Link(SHADER_STAGE_VERT, SHADER_COPY_FRAG);
    for I := 0 to High(MatU) do
      MatU[I] := glGetUniformLocation(MatProgram, PAnsiChar(AnsiString(MAT_UNIFORMS[I])));
    for I := 0 to High(StageU) do
      StageU[I] := glGetUniformLocation(StageProgram, PAnsiChar(AnsiString(STAGE_UNIFORMS[I])));
    for I := 0 to High(MoodU) do
      MoodU[I] := glGetUniformLocation(MoodProgram, PAnsiChar(AnsiString(MOOD_UNIFORMS[I])));

    BackTexture := NewTexture(1, 1, GL_RGB, GL_UNSIGNED_BYTE);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR_MIPMAP_LINEAR);
    StageTexture := NewTexture(1, 1, GL_RGB, GL_UNSIGNED_BYTE);
    MoodTexture := NewTexture(4, 1, GL_RGBA16F, GL_FLOAT);
    glGenFramebuffers(1, @MoodFBO);
    glBindFramebuffer(GL_FRAMEBUFFER, MoodFBO);
    glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, MoodTexture, 0);
    glClearColor(0.2, 0.2, 0.2, 1);
    glClear(GL_COLOR_BUFFER_BIT);
    glGenFramebuffers(1, @StageFBO);
    glBindFramebuffer(GL_FRAMEBUFFER, 0);
    glUseProgram(MainProgram);
    fSupportsMaterials := glGetError() = GL_NO_ERROR;
  except
    on E: Exception do
      Log.LogError('Modern interface not available: ' + E.Message, 'TRenderer_OpenGL.InitMaterials');
  end;
  if fSupportsMaterials then
    Log.LogInfo('Modern interface ready', 'TRenderer_OpenGL.InitMaterials');
end;

procedure TRenderer_OpenGLBase.FreeMaterials();
begin
  if MatProgram = 0 then
    Exit;
  glDeleteProgram(MatProgram);
  glDeleteProgram(StageProgram);
  glDeleteProgram(MoodProgram);
  glDeleteProgram(CopyProgram);
  glDeleteTextures(1, @BackTexture);
  glDeleteTextures(1, @MoodTexture);
  glDeleteTextures(1, @StageTexture);
  if MoodFBO <> 0 then
    glDeleteFramebuffers(1, @MoodFBO);
  if StageFBO <> 0 then
    glDeleteFramebuffers(1, @StageFBO);
end;

{ Sends a rectangle with coordinates from 0 to 1 through the active program }
procedure TRenderer_OpenGLBase.DrawFullQuad();
const
  CX: array[0..3] of single = (1, 1, 0, 0); // top right, bottom right, bottom left, top left
  CY: array[0..3] of single = (0, 1, 1, 0);
var
  Buffer: PGLfloat;
  Bytes: GLuint;
  I, J: integer;
begin
  if (SupportsVAO) then
    glBindVertexArray(MainVAO)
  else
    BindMainVertexAttrib;
  Bytes := QUAD_STRIDE_BYTES;
  Buffer := GetArrayBuffer(Bytes);
  if (Buffer = nil) then
    Exit;
  for I := 0 to 3 do
  begin
    for J := 0 to 6 do
      Buffer[I * VERTEX_STRIDE + J] := 0;
    Buffer[I * VERTEX_STRIDE + TEXX_OFFSET] := CX[I];
    Buffer[I * VERTEX_STRIDE + TEXY_OFFSET] := CY[I];
  end;
  UploadArray(Bytes);
  glDrawElements(GL_TRIANGLES, 6, GL_UNSIGNED_INT, PGLvoid(EBOCursor * SizeOf(GLuint)));
  VBOCursor := VBOCursor + QUAD_STRIDE;
  EBOCursor := EBOCursor + 6;
end;

procedure TRenderer_OpenGLBase.DrawMaterial(Texture: TTexture);
var
  Tex: TTexture_OpenGL;
  M: TMaterial;
  R, G, B, A, Hi, FL, FR, FT, FB, Unit_: single;
  YUV: TTextureYUV_OpenGL;
  YUVMatrix: Tmatrix3_single;
  YUVOffset: TYUVOffset;

  procedure Put(DY, Grow, CR, CG, CB, CA: single; Kind: integer; Mirrored: boolean);
  var
    KW, KH: single;
  begin
    KW := VertexW;
    KH := VertexH;
    glUniform4f(MatU[1], Tex.X, Tex.Y + DY, Tex.W, Tex.H);
    glUniform1f(MatU[5], Grow);
    glUniform2f(MatU[9], Max(0.5, Tex.W * 0.5 * KW), Max(0.5, Tex.H * 0.5 * KH));
    glUniform4f(MatU[11], CR, CG, CB, CA);
    glUniform1i(MatU[20], Kind);
    glUniform1i(MatU[21], Ord(Mirrored));
    DrawFullQuad;
  end;

const
  KINDS: array[TMaterialKind] of integer = (0, 0, 1, 2, 4, 3, 6, 0);
begin
  Tex := TTexture_OpenGL(Texture);
  M := Tex.Mat;
  if (M.Kind = mkHidden) or (Tex.TexID = 0) or (Tex.W <= 0) or (Tex.H <= 0) then
    Exit;

  Unit_ := VertexH / 1.2; // the sizes in the table are for 1280 x 720
  A := M.Alpha;
  FL := 1; FR := 1; FT := 1; FB := 1;
  case Tex.AlphaGradient of
    gdVertical: begin FT := Tex.Alpha; FB := Tex.Alpha2; end;
    gdHorizontal: begin FL := Tex.Alpha; FR := Tex.Alpha2; end;
  else
    A := A * Tex.Alpha;
  end;
  if (A <= 0.004) then
    Exit;
  R := Tex.BaseR * Tex.ColR * Tex.Int;
  G := Tex.BaseG * Tex.ColG * Tex.Int;
  B := Tex.BaseB * Tex.ColB * Tex.Int;
  if M.Kind = mkSung then
    Hi := M.Glow
  else
    Hi := EnsureRange(M.Glow + Tex.Lit, 0, 1);

  glUseProgram(MatProgram);
  UploadMatrix(MatU[0], ProjectionMatrix);
  glUniform1f(MatU[2], Tex.Z);
  glUniform2f(MatU[3], VertexW, VertexH);
  glUniform2f(MatU[4], Tex.TiltX, Tex.TiltY);
  glUniform1i(MatU[6], 0);
  glUniform1i(MatU[7], 1);
  glUniform4f(MatU[8], ViewPortArray[0], ViewPortArray[1], ViewPortArray[2], ViewPortArray[3]);
  glUniform4f(MatU[10], Tex.TexX1, Tex.TexY1, Tex.TexX2, Tex.TexY2);
  glUniform4f(MatU[12], FL, FR, FT, FB);
  if M.Radius < 0 then
    glUniform1f(MatU[13], -1)
  else
    glUniform1f(MatU[13], M.Radius * Unit_ * 1.2);
  glUniform1f(MatU[14], M.Bevel * Unit_);
  glUniform1f(MatU[15], M.Blur);
  glUniform1f(MatU[16], M.Gloss);
  glUniform1f(MatU[17], Hi);
  glUniform1f(MatU[18], StageTime);
  glUniform1f(MatU[19], StageBeat);
  glUniform1f(MatU[22], Tex.Lit);
  // video frames come as YUV planes
  glUniform1i(MatU[26], 2);
  glUniform1i(MatU[27], 3);
  if (Texture is TTextureYUV_OpenGL) then
  begin
    YUV := TTextureYUV_OpenGL(Texture);
    GetYUVConversion(YUV, YUVMatrix, YUVOffset);
    glUniform1i(MatU[23], 1 + Ord(YUV.NV12));
    UploadMatrix(MatU[24], YUVMatrix);
    glUniform3fv(MatU[25], 1, @YUVOffset[0]);
    glActiveTexture(GL_TEXTURE2);
    glBindTexture(GL_TEXTURE_2D, YUV.TexU);
    glActiveTexture(GL_TEXTURE3);
    glBindTexture(GL_TEXTURE_2D, YUV.TexV);
  end
  else
    glUniform1i(MatU[23], 0);
  glActiveTexture(GL_TEXTURE1);
  glBindTexture(GL_TEXTURE_2D, BackTexture);
  glActiveTexture(GL_TEXTURE0);
  glBindTexture(GL_TEXTURE_2D, Tex.TexID);

  if M.Kind = mkGlow then
  begin
    glDepthMask(GL_FALSE);
    glBlendFunc(GL_SRC_ALPHA, GL_ONE);
    Put(0, M.Shadow * Unit_, R, G, B, A, 3, false);
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
    glDepthMask(GL_TRUE);
    Exit;
  end;

  if (M.Shadow > 0) then
  begin
    glDepthMask(GL_FALSE);
    Put(5 * Min(1, M.Shadow / 16), M.Shadow * Unit_, 0, 0, 0, 0.55 * A, 3, false);
    if (Tex.Lit > 0.02) then // highlighted elements glow in their color
    begin
      glBlendFunc(GL_SRC_ALPHA, GL_ONE);
      Put(0, (M.Shadow * 1.5 + 6 * StageBeat) * Unit_, R, G, B, 0.55 * Tex.Lit * A, 3, false);
      glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
    end;
    glDepthMask(GL_TRUE);
  end;

  Put(0, 0, R, G, B, A, KINDS[M.Kind], false);

  if (Tex.Reflection) and (Tex.ReflectionHeight > 0) then
  begin
    // mirrored and fading downwards
    glUniform4f(MatU[12], 1, 1, -(1 - Tex.ReflectionHeight) / Tex.ReflectionHeight, 1);
    glDepthMask(GL_FALSE);
    Put(Tex.H + Tex.ReflectionSpacing, 0, R, G, B, Max(0, A - Tex.ReflectionAlphaDiff) * 0.6, KINDS[M.Kind], true);
    glDepthMask(GL_TRUE);
  end;
end;

procedure TRenderer_OpenGLBase.CaptureBackdrop();
begin
  if not fSupportsMaterials then
    Exit;
  glBindTexture(GL_TEXTURE_2D, BackTexture);
  if (BackW <> ViewPortArray[2]) or (BackH <> ViewPortArray[3]) then
  begin
    BackW := ViewPortArray[2];
    BackH := ViewPortArray[3];
    glCopyTexImage2D(GL_TEXTURE_2D, 0, GL_RGB, ViewPortArray[0], ViewPortArray[1], BackW, BackH, 0);
  end
  else
    glCopyTexSubImage2D(GL_TEXTURE_2D, 0, 0, 0, ViewPortArray[0], ViewPortArray[1], BackW, BackH);
  glGenerateMipmap(GL_TEXTURE_2D);
end;

procedure TRenderer_OpenGLBase.DrawStage(const State: TStageState);
var
  W, H: integer;
begin
  if not fSupportsMaterials then
  begin
    inherited;
    Exit;
  end;
  StageTime := State.Time;
  StageBeat := State.Beat;
  W := Max(64, Round(ViewPortArray[2] * State.Scale));
  H := Max(36, Round(ViewPortArray[3] * State.Scale));
  glBindFramebuffer(GL_FRAMEBUFFER, StageFBO);
  if (W <> StageW) or (H <> StageH) then
  begin
    StageW := W;
    StageH := H;
    glBindTexture(GL_TEXTURE_2D, StageTexture);
    glTexImage2D(GL_TEXTURE_2D, 0, GL_RGB, W, H, 0, GL_RGB, GL_UNSIGNED_BYTE, nil);
    glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, StageTexture, 0);
  end;
  glViewport(0, 0, W, H);
  glDisable(GL_BLEND);
  glDisable(GL_DEPTH_TEST);
  glUseProgram(StageProgram);
  glBindTexture(GL_TEXTURE_2D, MoodTexture);
  glUniform1i(StageU[0], 0);
  glUniform1f(StageU[1], State.Time);
  glUniform1f(StageU[2], State.Beat);
  glUniform1f(StageU[3], State.Level);
  glUniform1fv(StageU[4], 16, @State.Bands[0]);
  glUniform1f(StageU[5], ViewPortArray[2] / Max(1, ViewPortArray[3]));
  glUniform1f(StageU[6], State.Calm);
  glUniform1i(StageU[7], 0);
  DrawFullQuad;

  glBindFramebuffer(GL_FRAMEBUFFER, 0);
  glViewport(ViewPortArray[0], ViewPortArray[1], ViewPortArray[2], ViewPortArray[3]);
  glUseProgram(CopyProgram);
  glBindTexture(GL_TEXTURE_2D, StageTexture);
  DrawFullQuad;
  glEnable(GL_BLEND);
  glEnable(GL_DEPTH_TEST);
end;

{ Light at the screen edges, for example above a music video }
procedure TRenderer_OpenGLBase.DrawStageLight(const State: TStageState);
begin
  if not fSupportsMaterials then
    Exit;
  StageTime := State.Time;
  StageBeat := State.Beat;
  glDisable(GL_DEPTH_TEST);
  glBlendFunc(GL_ONE, GL_ONE);
  glUseProgram(StageProgram);
  glBindTexture(GL_TEXTURE_2D, MoodTexture);
  glUniform1i(StageU[0], 0);
  glUniform1f(StageU[1], State.Time);
  glUniform1f(StageU[2], State.Beat);
  glUniform1f(StageU[3], State.Level);
  glUniform1i(StageU[7], 1);
  DrawFullQuad;
  glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
  glEnable(GL_DEPTH_TEST);
end;

{ Moves the light colors smoothly to those of the cover or to the default colors }
procedure TRenderer_OpenGLBase.UpdateMood(Cover: TTexture; const House: TMoodColors; Mixing: single);
var
  Use: boolean;
begin
  if not fSupportsMaterials then
    Exit;
  Use := Assigned(Cover) and (not Cover.IsEmpty) and (TTexture_OpenGL(Cover).TexID <> 0);
  glBindFramebuffer(GL_FRAMEBUFFER, MoodFBO);
  glViewport(0, 0, 4, 1);
  glDisable(GL_DEPTH_TEST);
  glEnable(GL_BLEND);
  glUseProgram(MoodProgram);
  if Use then
    glBindTexture(GL_TEXTURE_2D, TTexture_OpenGL(Cover).TexID)
  else
    glBindTexture(GL_TEXTURE_2D, WhiteTexture);
  glUniform3fv(MoodU[0], 4, @House[0, 0]);
  glUniform1f(MoodU[1], EnsureRange(Mixing, 0, 1));
  glUniform1i(MoodU[2], Ord(Use));
  DrawFullQuad;
  glEnable(GL_DEPTH_TEST);
  glBindFramebuffer(GL_FRAMEBUFFER, 0);
  glViewport(ViewPortArray[0], ViewPortArray[1], ViewPortArray[2], ViewPortArray[3]);
end;

procedure TRenderer_OpenGLBase.SetAdditive(Enabled: boolean);
begin
  if Enabled then
    glBlendFunc(GL_SRC_ALPHA, GL_ONE)
  else
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
end;
