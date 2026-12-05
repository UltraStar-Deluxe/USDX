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

unit URenderer_OpenGL;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  dglOpenGL,
  matrix,
  sdl2,
  UPath,
  URenderer,
  UScale;

type
  TViewPortArray = array[0..3] of integer;

  // Abstract TRenderer base for OpenGL
  TRenderer_OpenGLBase = class(TRenderer)
    protected
      glcontext: TSDL_GLContext;
      MajorVersion, MinorVersion: integer;

      // Shader programs
      MainProgram: GLuint;
      ShapeRectLocation, ShapeSizeLocation: GLint;
      TextProgram: GLuint;
      LineStripProgram: GLuint;

      // Vertex information
      MainVAO: GLuint;
      LineStripVAO: GLuint;
      VBO: GLuint;
      EBO: GLuint;
      VBOCursor: GLuint;
      EBOCursor: GLuint;

      // Transformation information
      ProjectionMatrix: Tmatrix4_single;
      OldProjectionMatrix: Tmatrix4_single;
      ViewPortArray: TViewPortArray;

      // Shader Uniform locations
      TransformLocationMain: GLint;
      TransformLocationText: GLint;
      TransformLocationLineStrip: GLint;
      ColorLocationLineStrip: GLint;
      UpdateTransformMain: boolean;
      UpdateTransformText: boolean;

      WhiteTexture: GLuint;
      ShapeTexture: TTexture;
      ErrorCode: GLenum;
      SupportsVAO: boolean;
      SupportsFBO: boolean;
      SupportsRenderTargets: boolean;
      CaptureFBO, CaptureDepth: GLuint;
      CaptureWidth, CaptureHeight: integer;
      CapturePreviousFBO: GLint;
      CaptureViewport: TViewPortArray;
      CaptureActive, CaptureBlend, CapturePreviousBlend: boolean;
      CaptureBlendFactors: array[0..3] of GLint;
      SupportsMappedBuffer: boolean;
      SupportsMipMap: boolean;
      GlyphTextureFormat: GLint;

      MappedBuffer: PGLfloat; // OpenGL 2.0 doesn't support mapped buffers, so we manage it ourself.

      procedure InitShaderPrograms();
      procedure InitBuffers();
      procedure BindMainVertexAttrib();
      procedure BindLineStripVertexAttrib();
      function LoadTexture(Data: PByte; W, H: integer; const Identifier: IPath; Typ: TTextureType; UseMipmaps: boolean): TTexture; overload; override;
      procedure DrawTexture(Texture: TTexture; Prog: GLuint; var UpdateTransform: boolean; TransformLocation: GLint); overload;
      function GetArrayBuffer(var Bytes: GLuint): PGLfloat;
      procedure UploadArray(DataSize: GLuint);
      procedure UpdateTransformationMatrix();
      procedure UploadMatrix(Location: GLuint; var Mat: Tmatrix4_single);
      procedure CheckVersion(); virtual; abstract;
      procedure SetDepthRange(NearVal, FarVal: single); virtual; abstract;
      procedure GetShaderSource(out MainVertex, MainFragment, TextFragment, LineStripVertex, LineStripFragment: string); virtual; abstract;

      {$IFDEF DEBUG_MODE}
      procedure RaiseExceptionIfError();
      {$ENDIF}

    public
      constructor Create(glcontext: TSDL_GLContext; MajorVersion, MinorVersion: integer);
      destructor Destroy; override;
      function LoadGlyph(Data: PByte; W, H: integer): TTexture; overload; override;
      procedure DrawTexture(Texture: TTexture); override;
      procedure DrawGlyph(Texture: TTexture); override;
      procedure DrawRoundedOutline(X, Y, Z, W, H, ColR, ColG, ColB, Alpha,
        Radius, Thickness: single; Reflection: boolean; ReflectionSpacing: single); override;
      procedure DrawQuads(QuadList: TQuadList); override;
      procedure DrawTriangles(TriangleList: TTriangleList); override;
      procedure DrawLines(LineList: TLineList); override;
      procedure DrawParticles(Texture: TTexture; ParticleList: TParticleList); override;
      procedure DrawLineStrip(PointList: TPointList; ScaleX, ScaleY, TranslateX, TranslateY, ColR, ColG, ColB, Alpha: single); override;
      function BeginTextureCapture(Texture: TTexture; Width, Height: integer): boolean; override;
      procedure EndTextureCapture; override;
      procedure SetPremultipliedAlpha(Enabled: boolean); override;
      procedure SetBlend(Enabled: boolean); override;
      function GetBlend(): boolean; override;
      procedure SetDepthTest(Enabled: boolean); override;
      function GetDepthTest(): boolean; override;
      procedure SetScissorRect(X, Y: integer; W, H: cardinal); override;
      procedure SetScissorTest(Scissor: boolean); override;
      function GetScissorTest(): boolean; override;
      procedure SetOrthographicProjection(Left, Right, Bottom, Top, NearVal, FarVal: single); override;
      procedure SetViewPort(x, y: integer; width, height: cardinal); override;
      procedure SetVSync(Enabled: boolean); override;
      function GetVSync(): boolean; override;
      procedure SwapBuffers(); override;
      function GetError(): boolean; override;
      function GetErrorCode(): integer; override;
      procedure SetClearColor(R, G, B, A: single); override;
      procedure ClearFrameBuffer(Buffers: cardinal); override;
      procedure SetTextClipBoundary(X: single; Direction: ClippingDirection); override;
      procedure SetClipText(Enabled: boolean); override;
      procedure ResetState(); override;
      function GetFrameBufferData(out RowSize: integer): PByte; override;
      function CreateEmptyTexture(const Identifier: IPath): TTexture; override;
      function CreateRenderTarget(Width, Height: integer): TRenderTarget; override;

  end;

  // Renderer subclass for modern OpenGL (3.0 and later)
  TRenderer_OpenGL3 = class(TRenderer_OpenGLBase)
    protected
      procedure SetDepthRange(NearVal, FarVal: single); override;
    public
      constructor Create(glcontext: TSDL_GLContext; MajorVersion, MinorVersion: integer);
      procedure CheckVersion() override;
      procedure GetShaderSource(out MainVertex, MainFragment, TextFragment, LineStripVertex, LineStripFragment: string); override;
    end;

  // Renderer subclass for legacy OpengGL 2.x
  TRenderer_OpenGL2 = class(TRenderer_OpenGLBase)
    protected
      procedure SetDepthRange(NearVal, FarVal: single); override;
    public
      constructor Create(glcontext: TSDL_GLContext; MajorVersion, MinorVersion: integer);
      procedure CheckVersion() override;
      procedure GetShaderSource(out MainVertex, MainFragment, TextFragment, LineStripVertex, LineStripFragment: string); override;
    end;

  // Renderer subclass for OpenGL ES 2.0 and later
  TRenderer_OpenGLES = class(TRenderer_OpenGLBase)
    protected
      procedure SetDepthRange(NearVal, FarVal: single); override;
    public
      constructor Create(glcontext: TSDL_GLContext; MajorVersion, MinorVersion: integer);
      procedure CheckVersion() override;
      procedure GetShaderSource(out MainVertex, MainFragment, TextFragment, LineStripVertex, LineStripFragment: string); override;
    end;


implementation

{$IFDEF FPC}
  {$POINTERMATH ON}
{$ENDIF}

uses
  Math,
  UGraphic,
  ULog,
  SysUtils;

const
  // Offsets for vertex attributes (indices, not bytes)
  X_OFFSET = 0;
  Y_OFFSET = 1;
  Z_OFFSET = 2;
  R_OFFSET = 3;
  G_OFFSET = 4;
  B_OFFSET = 5;
  A_OFFSET = 6;
  TEXX_OFFSET = 7;
  TEXY_OFFSET = 8;
  VERTEX_STRIDE = (TEXY_OFFSET - X_OFFSET + 1);

  VERTEX_STRIDE_BYTES = VERTEX_STRIDE * SizeOf(GLfloat);

  // Offsets for VBO (indices, not bytes)
  VERTEX_TOPRIGHT_ORDER = 0;
  VERTEX_BOTTOMRIGHT_ORDER = 1;
  VERTEX_BOTTOMLEFT_ORDER = 2;
  VERTEX_TOPLEFT_ORDER = 3;
  VERTEX_TOPRIGHT_OFFSET = VERTEX_TOPRIGHT_ORDER * VERTEX_STRIDE;
  VERTEX_BOTTOMRIGHT_OFFSET = VERTEX_BOTTOMRIGHT_ORDER * VERTEX_STRIDE;
  VERTEX_BOTTOMLEFT_OFFSET = VERTEX_BOTTOMLEFT_ORDER * VERTEX_STRIDE;
  VERTEX_TOPLEFT_OFFSET = VERTEX_TOPLEFT_ORDER * VERTEX_STRIDE;
  QUAD_STRIDE = VERTEX_STRIDE * 4;
  QUAD_STRIDE_BYTES = QUAD_STRIDE * SizeOf(GLfloat);
  TRIANGLE_STRIDE = VERTEX_STRIDE * 3;

  // Shader constants
  GLSL_CORE_HEADER = '#version 150 core' + #10; // GLSL Header for OpenGL 3.2+ core profile
  GLSL_COMPAT_HEADER = '#version 130' + #10;  // GLSL header for OpenGL 3.0-3.1
  GLSL_LEGACY_HEADER = '#version 110' + #10; // GLSL header for OpenGL 2.0
  ES_PRECISION_SPECIFIER = 'precision mediump float;' + #10; // GLSL ES shaders require a precision specifier

{
 * Different versions of OpenGL have different syntax for their shaders. To handle this,
 * we introduce abstract syntax in square brackets. When compiling the shaders, the subclass
 * will resolve the abstraction by substituting the syntax required by the specfic version of GLSL being used:
 *
 * [VTX_IN] resolves to 'in' for modern GL, and 'attribute' for legacy GL and GLES
 * [VTX_OUT] resolves to 'out' for modern GL, and 'varying' for legacy GL and GLES
 * [FRAG_IN] resoves to 'in' for modern GL, and 'varying' for legacy GL and GLES
 * [FRAG_OUT_DECL] declares the fragment shader output variable for modern GL, and is unused for legacy GL and GLES
 * [TEXTURE_FUNC] resolves to 'texture' for modern GL, and 'texture2D' for legacy GL and GLES
 * [FRAG_OUT] resolves to 'out_color' for modern GL, and the built-in variable 'gl_FragColor' for legacy GL and GLES
}

  // Main vertex shader source, use for drawing textures, quads, lines, triangles, glyphs
  MAIN_VERTEX_SHADER_SOURCE =
    '[VTX_IN] vec3 pos;                          ' + #10 +
    '[VTX_IN] vec4 color;                        ' + #10 +
    '[VTX_IN] vec2 tex_coords;                   ' + #10 +
    '[VTX_OUT] vec4 col;                         ' + #10 +
    '[VTX_OUT] vec2 tc;                          ' + #10 +
    '[VTX_OUT] vec2 canvas_pos;                  ' + #10 +
    'uniform mat4 transform;                     ' + #10 +
    'void main()                                 ' + #10 +
    '{                                           ' + #10 +
	  '  gl_Position = transform * vec4(pos, 1.0); ' + #10 +
	  '  col = color;                              ' + #10 +
	  '  tc = tex_coords;                          ' + #10 +
    '  canvas_pos = pos.xy;                      ' + #10 +
    '}';

  // Main fragment shader source, use for drawing textures, quads, lines, triangles
  MAIN_FRAGMENT_SHADER_SOURCE =
    '[FRAG_IN] vec4 col;                            ' + #10 +
    '[FRAG_IN] vec2 tc;                             ' + #10 +
    '[FRAG_IN] vec2 canvas_pos;                     ' + #10 +
    '[FRAG_OUT_DECL]                                ' + #10 +
    'uniform sampler2D tex;                         ' + #10 +
    'uniform vec4 shape_rect;                          ' + #10 +
    'uniform vec4 shape_size;                        ' + #10 +
    'void main()                                    ' + #10 +
    '{                                              ' + #10 +
    '  vec4 result_color = [TEXTURE_FUNC](tex, tc) * col;' + #10 +
    '  if (shape_size.z > 0.0 || shape_size.w > 0.0) {                     ' + #10 +
    '    vec2 p = (canvas_pos - shape_rect.xy) / shape_rect.zw;' + #10 +
    '    vec2 q = abs(p - 0.5) * shape_size.xy       ' + #10 +
    '      - shape_size.xy * 0.5 + shape_size.z;     ' + #10 +
    '    float d = length(max(q, vec2(0.0)))        ' + #10 +
    '      + min(max(q.x, q.y), 0.0) - shape_size.z;' + #10 +
    '    result_color.a *= 1.0 - smoothstep(         ' + #10 +
    '      -0.75, 0.75, d);                         ' + #10 +
    '    if (shape_size.w > 0.0)                     ' + #10 +
    '      result_color.a *= smoothstep(-shape_size.w - 0.75, -shape_size.w + 0.75, d);' + #10 +
    '  }                                            ' + #10 +
    '  if ((shape_size.z > 0.0 || shape_size.w > 0.0) && result_color.a <= 0.0) discard;' + #10 +
    '  [FRAG_OUT] = result_color;                    ' + #10 +
    '}';

  // The text rendering requires a special fragment shader because the texture provided by FreeType
  // is a 1 byte per pixel alpha map stored in the red channel. So we set the red value from the texture
  // to the alpha, and use the vertex color for RGB
  TEXT_FRAGMENT_SHADER_SOURCE =
    '[FRAG_IN] vec4 col;                                             ' + #10 +
    '[FRAG_IN] vec2 tc;                                              ' + #10 +
    '[FRAG_OUT_DECL]                                                 ' + #10 +
    'uniform sampler2D tex;                                          ' + #10 +
    'void main()                                                     ' + #10 +
    '{                                                               ' + #10 +
    '  [FRAG_OUT] = vec4(col.rgb, [TEXTURE_FUNC](tex, tc).r * col.a);' + #10 +
    '}';

  // Special vertex shader used to render line strips for the oscilloscope
  LINE_STRIP_VERTEX_SHADER_SOURCE =
    '[VTX_IN] vec2 pos;                               ' + #10 +
    'uniform mat4 transform;                          ' + #10 +
    'void main()                                      ' + #10 +
    '{                                                ' + #10 +
	  '  gl_Position = transform * vec4(pos, 0.0, 1.0); ' + #10 +
    '}';

  // Special fragment shader used to render line strips for the oscilloscope
  LINE_STRIP_FRAGMENT_SHADER_SOURCE =
    '[FRAG_OUT_DECL]        ' + #10 +
    'uniform vec4 color;    ' + #10 +
    'void main()            ' + #10 +
    '{                      ' + #10 +
    '  [FRAG_OUT] = color;  ' + #10 +
    '}';

  VBO_SIZE = (2 * 2 shl 20); // 2 MB
  MAX_QUADS = (VBO_SIZE div QUAD_STRIDE_BYTES); // Number of quads that can be stored in the VBO
  EBO_INDICES = MAX_QUADS * 6; // 2 triangles, 6 total vertices per quad
  EBO_SIZE = EBO_INDICES * SizeOf(GLuint);
  GL_LUMINANCE = $1909;

type
  TTexture_OpenGL = class(TTexture)
    protected
      TexID: GLuint;

    public
      constructor Create(Data: PByte; W, H: integer; const Identifier: IPath; Format: GLint; Alignment: GLint; WrapMode: GLint; UseMipmaps: boolean); overload;
      constructor Create(const Identifier: IPath); overload;
      destructor Destroy; override;
      procedure UpdateData(Data: PByte; Width, Height: word; PixelsPerRow: integer; Typ: TTextureType); override;
      procedure CopyFrameBuffer(X, Y: integer; Width, Height: cardinal); override;
      procedure Release(); override;
      function Clone(): TTexture; overload; override;
  end;

  TGLVertexAttributeState = record
    Enabled, Buffer, Size, Typ, Normalized, Stride: GLint;
    Data: Pointer;
  end;

  TRenderTarget_OpenGL = class(TRenderTarget)
    private
      fRenderer: TRenderer_OpenGLBase;
      fRendering: boolean;
      fSeparateFramebuffers, fRowLength, fPixelBuffers: boolean;
      fFramebuffer, fReadFramebuffer, fRenderbuffer: GLint;
      fViewPort, fScissor: array[0..3] of GLint;
      fProgram, fVertexArray, fArrayBuffer, fElementBuffer: GLint;
      fActiveTexture, fTexture0, fActiveTextureBinding: GLint;
      fBlendSrcRGB, fBlendDstRGB, fBlendSrcAlpha, fBlendDstAlpha: GLint;
      fBlendEquationRGB, fBlendEquationAlpha, fDepthFunc: GLint;
      fPackAlignment, fUnpackAlignment, fUnpackRowLength: GLint;
      fPackBuffer, fUnpackBuffer: GLint;
      fClearColor, fBlendColor: array[0..3] of GLfloat;
      fDepthRange: array[0..1] of GLfloat;
      fColorMask: array[0..3] of GLboolean;
      fDepthMask: GLboolean;
      fBlend, fDepthTest, fScissorTest, fCullFace, fStencilTest, fDither: GLboolean;
      fAttributes: array[0..2] of TGLVertexAttributeState;
    public
      constructor Create(ARenderer: TRenderer_OpenGLBase; Width, Height: integer);
      destructor Destroy; override;
      procedure BeginRender(); override;
      procedure EndRender(); override;
  end;

constructor TRenderTarget_OpenGL.Create(ARenderer: TRenderer_OpenGLBase; Width, Height: integer);
begin
  inherited Create;
  fRenderer := ARenderer;
  fWidth := Width;
  fHeight := Height;
  fNativeAPI := 'opengl';
  // Desktop GL 2 uses ARB_framebuffer_object, which also has separate read
  // and draw bindings. GLES 2 only has the combined framebuffer binding.
  fSeparateFramebuffers := not (fRenderer is TRenderer_OpenGLES) or (fRenderer.MajorVersion >= 3);
  fRowLength := not (fRenderer is TRenderer_OpenGLES) or (fRenderer.MajorVersion >= 3);
  fPixelBuffers := (fRenderer.MajorVersion >= 3) or
    ((fRenderer is TRenderer_OpenGL2) and (fRenderer.MinorVersion >= 1));

  BeginRender;
  try
    fTexture := TTexture_OpenGL.Create(nil, Width, Height, PATH_NONE, GL_RGBA, 4, GL_CLAMP_TO_EDGE, false);
    glGenFramebuffers(1, @fNativeHandle);
    glBindFramebuffer(GL_FRAMEBUFFER, fNativeHandle);
    glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D,
      TTexture_OpenGL(fTexture).TexID, 0);
    if glCheckFramebufferStatus(GL_FRAMEBUFFER) <> GL_FRAMEBUFFER_COMPLETE then
      raise Exception.Create('Could not create a complete video render target');
  finally
    EndRender;
  end;
end;

destructor TRenderTarget_OpenGL.Destroy;
begin
  if fRendering then
    EndRender;
  if fNativeHandle <> 0 then
    glDeleteFramebuffers(1, @fNativeHandle);
  inherited;
end;

// BeginRender saves the state an external renderer such as libmpv may change
// and EndRender restores it. Without a VAO only vertex attributes 0 to 2 are
// saved: InitShaderPrograms binds only the locations pos, color and tex_coords
// (0, 1, 2). Only the active texture unit and unit 0 keep their 2D binding:
// the renderer never selects a texture unit other than GL_TEXTURE0.
procedure TRenderTarget_OpenGL.BeginRender();
var
  I: integer;
begin
  if fRendering then
    raise Exception.Create('Render target is already in use');

  glGetIntegerv(GL_FRAMEBUFFER_BINDING, @fFramebuffer);
  if fSeparateFramebuffers then
    glGetIntegerv(GL_READ_FRAMEBUFFER_BINDING, @fReadFramebuffer);
  glGetIntegerv(GL_RENDERBUFFER_BINDING, @fRenderbuffer);
  glGetIntegerv(GL_VIEWPORT, @fViewPort[0]);
  glGetIntegerv(GL_SCISSOR_BOX, @fScissor[0]);
  glGetIntegerv(GL_CURRENT_PROGRAM, @fProgram);
  glGetIntegerv(GL_ARRAY_BUFFER_BINDING, @fArrayBuffer);
  glGetIntegerv(GL_ELEMENT_ARRAY_BUFFER_BINDING, @fElementBuffer);
  if fRenderer.SupportsVAO then
    glGetIntegerv(GL_VERTEX_ARRAY_BINDING, @fVertexArray)
  else
    for I := Low(fAttributes) to High(fAttributes) do
    begin
      glGetVertexAttribiv(I, GL_VERTEX_ATTRIB_ARRAY_ENABLED, @fAttributes[I].Enabled);
      glGetVertexAttribiv(I, GL_VERTEX_ATTRIB_ARRAY_BUFFER_BINDING, @fAttributes[I].Buffer);
      glGetVertexAttribiv(I, GL_VERTEX_ATTRIB_ARRAY_SIZE, @fAttributes[I].Size);
      glGetVertexAttribiv(I, GL_VERTEX_ATTRIB_ARRAY_TYPE, @fAttributes[I].Typ);
      glGetVertexAttribiv(I, GL_VERTEX_ATTRIB_ARRAY_NORMALIZED, @fAttributes[I].Normalized);
      glGetVertexAttribiv(I, GL_VERTEX_ATTRIB_ARRAY_STRIDE, @fAttributes[I].Stride);
      glGetVertexAttribPointerv(I, GL_VERTEX_ATTRIB_ARRAY_POINTER, @fAttributes[I].Data);
    end;
  glGetIntegerv(GL_ACTIVE_TEXTURE, @fActiveTexture);
  glGetIntegerv(GL_TEXTURE_BINDING_2D, @fActiveTextureBinding);
  glActiveTexture(GL_TEXTURE0);
  glGetIntegerv(GL_TEXTURE_BINDING_2D, @fTexture0);
  glGetIntegerv(GL_BLEND_SRC_RGB, @fBlendSrcRGB);
  glGetIntegerv(GL_BLEND_DST_RGB, @fBlendDstRGB);
  glGetIntegerv(GL_BLEND_SRC_ALPHA, @fBlendSrcAlpha);
  glGetIntegerv(GL_BLEND_DST_ALPHA, @fBlendDstAlpha);
  glGetIntegerv(GL_BLEND_EQUATION_RGB, @fBlendEquationRGB);
  glGetIntegerv(GL_BLEND_EQUATION_ALPHA, @fBlendEquationAlpha);
  glGetFloatv(GL_BLEND_COLOR, @fBlendColor[0]);
  glGetIntegerv(GL_DEPTH_FUNC, @fDepthFunc);
  glGetFloatv(GL_DEPTH_RANGE, @fDepthRange[0]);
  glGetBooleanv(GL_DEPTH_WRITEMASK, @fDepthMask);
  glGetBooleanv(GL_COLOR_WRITEMASK, @fColorMask[0]);
  glGetFloatv(GL_COLOR_CLEAR_VALUE, @fClearColor[0]);
  glGetIntegerv(GL_PACK_ALIGNMENT, @fPackAlignment);
  glGetIntegerv(GL_UNPACK_ALIGNMENT, @fUnpackAlignment);
  if fRowLength then
    glGetIntegerv(GL_UNPACK_ROW_LENGTH, @fUnpackRowLength);
  if fPixelBuffers then
  begin
    glGetIntegerv(GL_PIXEL_PACK_BUFFER_BINDING, @fPackBuffer);
    glGetIntegerv(GL_PIXEL_UNPACK_BUFFER_BINDING, @fUnpackBuffer);
  end;
  fBlend := glIsEnabled(GL_BLEND);
  fDepthTest := glIsEnabled(GL_DEPTH_TEST);
  fScissorTest := glIsEnabled(GL_SCISSOR_TEST);
  fCullFace := glIsEnabled(GL_CULL_FACE);
  fStencilTest := glIsEnabled(GL_STENCIL_TEST);
  fDither := glIsEnabled(GL_DITHER);
  fRendering := true;

  // External renderers expect standard defaults. Detach our VAO before they
  // change vertex attributes or element bindings, preserving its contents.
  if fRenderer.SupportsVAO then
    glBindVertexArray(0)
  else
  begin
    for I := Low(fAttributes) to High(fAttributes) do
      glDisableVertexAttribArray(I);
    glBindBuffer(GL_ELEMENT_ARRAY_BUFFER, 0);
  end;
  glBindBuffer(GL_ARRAY_BUFFER, 0);
  if fPixelBuffers then
  begin
    glBindBuffer(GL_PIXEL_PACK_BUFFER, 0);
    glBindBuffer(GL_PIXEL_UNPACK_BUFFER, 0);
  end;
  glUseProgram(0);
  glBindTexture(GL_TEXTURE_2D, 0);
  glBindFramebuffer(GL_FRAMEBUFFER, fNativeHandle);
  glBindRenderbuffer(GL_RENDERBUFFER, 0);
  glDisable(GL_BLEND);
  glDisable(GL_DEPTH_TEST);
  glDisable(GL_SCISSOR_TEST);
  glDisable(GL_CULL_FACE);
  glDisable(GL_STENCIL_TEST);
  glBlendFuncSeparate(GL_ONE, GL_ZERO, GL_ONE, GL_ZERO);
  glBlendEquationSeparate(GL_FUNC_ADD, GL_FUNC_ADD);
  glBlendColor(0, 0, 0, 0);
  glDepthFunc(GL_LESS);
  fRenderer.SetDepthRange(0, 1);
  glDepthMask(GL_TRUE);
  glColorMask(GL_TRUE, GL_TRUE, GL_TRUE, GL_TRUE);
  glPixelStorei(GL_PACK_ALIGNMENT, 4);
  glPixelStorei(GL_UNPACK_ALIGNMENT, 4);
  if fRowLength then
    glPixelStorei(GL_UNPACK_ROW_LENGTH, 0);
end;

procedure TRenderTarget_OpenGL.EndRender();
var
  I: integer;
  procedure RestoreEnabled(Capability: GLenum; Enabled: GLboolean);
  begin
    if Enabled then
      glEnable(Capability)
    else
      glDisable(Capability);
  end;
begin
  if not fRendering then
    Exit;
  glBindFramebuffer(GL_FRAMEBUFFER, fFramebuffer);
  if fSeparateFramebuffers then
    glBindFramebuffer(GL_READ_FRAMEBUFFER, fReadFramebuffer);
  glBindRenderbuffer(GL_RENDERBUFFER, fRenderbuffer);
  glViewport(fViewPort[0], fViewPort[1], fViewPort[2], fViewPort[3]);
  glScissor(fScissor[0], fScissor[1], fScissor[2], fScissor[3]);
  glBlendFuncSeparate(fBlendSrcRGB, fBlendDstRGB, fBlendSrcAlpha, fBlendDstAlpha);
  glBlendEquationSeparate(fBlendEquationRGB, fBlendEquationAlpha);
  glBlendColor(fBlendColor[0], fBlendColor[1], fBlendColor[2], fBlendColor[3]);
  glDepthFunc(fDepthFunc);
  fRenderer.SetDepthRange(fDepthRange[0], fDepthRange[1]);
  glDepthMask(fDepthMask);
  glColorMask(fColorMask[0], fColorMask[1], fColorMask[2], fColorMask[3]);
  glClearColor(fClearColor[0], fClearColor[1], fClearColor[2], fClearColor[3]);
  RestoreEnabled(GL_BLEND, fBlend);
  RestoreEnabled(GL_DEPTH_TEST, fDepthTest);
  RestoreEnabled(GL_SCISSOR_TEST, fScissorTest);
  RestoreEnabled(GL_CULL_FACE, fCullFace);
  RestoreEnabled(GL_STENCIL_TEST, fStencilTest);
  RestoreEnabled(GL_DITHER, fDither);
  glPixelStorei(GL_PACK_ALIGNMENT, fPackAlignment);
  glPixelStorei(GL_UNPACK_ALIGNMENT, fUnpackAlignment);
  if fRowLength then
    glPixelStorei(GL_UNPACK_ROW_LENGTH, fUnpackRowLength);
  if fPixelBuffers then
  begin
    glBindBuffer(GL_PIXEL_PACK_BUFFER, fPackBuffer);
    glBindBuffer(GL_PIXEL_UNPACK_BUFFER, fUnpackBuffer);
  end;
  glActiveTexture(GL_TEXTURE0);
  glBindTexture(GL_TEXTURE_2D, fTexture0);
  glActiveTexture(fActiveTexture);
  glBindTexture(GL_TEXTURE_2D, fActiveTextureBinding);
  if fRenderer.SupportsVAO then
    glBindVertexArray(fVertexArray)
  else
  begin
    for I := Low(fAttributes) to High(fAttributes) do
    begin
      glBindBuffer(GL_ARRAY_BUFFER, fAttributes[I].Buffer);
      glVertexAttribPointer(I, fAttributes[I].Size, fAttributes[I].Typ,
        GLboolean(fAttributes[I].Normalized <> 0), fAttributes[I].Stride, fAttributes[I].Data);
      if fAttributes[I].Enabled <> 0 then
        glEnableVertexAttribArray(I)
      else
        glDisableVertexAttribArray(I);
    end;
    glBindBuffer(GL_ELEMENT_ARRAY_BUFFER, fElementBuffer);
  end;
  glBindBuffer(GL_ARRAY_BUFFER, fArrayBuffer);
  glUseProgram(fProgram);
  fRendering := false;
end;


constructor TTexture_OpenGL.Create(Data: PByte; W, H: integer; const Identifier: IPath; Format: GLint; Alignment: GLint; WrapMode: GLint; UseMipmaps: boolean);
begin
  inherited Create(Identifier);
  self.W := W;
  self.H := H;
  self.SourceW := W;
  self.SourceH := H;

  // prepare OpenGL texture
  glGenTextures(1, @TexID);
  glBindTexture(GL_TEXTURE_2D, TexID);

  if UseMipmaps and (Assigned(glGenerateMipmap) or Assigned(glGenerateMipmapEXT)) then
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR_MIPMAP_LINEAR)
  else
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);

  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, WrapMode);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, WrapMode);
  glPixelStorei(GL_UNPACK_ALIGNMENT, Alignment);

  // load data into gl texture
  glTexImage2D(GL_TEXTURE_2D, 0, Format, W, H, 0, Format, GL_UNSIGNED_BYTE, Data);
  if UseMipmaps then
  begin
    if Assigned(glGenerateMipmap) then
      glGenerateMipmap(GL_TEXTURE_2D)
    else if Assigned(glGenerateMipmapEXT) then
      glGenerateMipmapEXT(GL_TEXTURE_2D);
  end;
  fIsEmpty := false;
  {$IFDEF DEBUG_MODE}
  TRenderer_OpenGLBase(Renderer).RaiseExceptionIfError;
  {$ENDIF}
end;

// Empty texture constructor
constructor TTexture_OpenGL.Create(const Identifier: IPath);
begin
  inherited Create(Identifier);
  W := 0;
  H := 0;
  TexID := 0;
end;

destructor TTexture_OpenGL.Destroy();
begin
  if (OwnsTex) then
    glDeleteTextures(1, @TexID);
  inherited;
end;

procedure TTexture_OpenGL.UpdateData(Data: PByte; Width, Height: word; PixelsPerRow: integer; Typ: TTextureType);
begin
  glBindTexture(GL_TEXTURE_2D, TexID);
  glPixelStorei(GL_UNPACK_ROW_LENGTH, PixelsPerRow);
  if (Typ = TEXTURE_TYPE_PLAIN) then
    glTexSubImage2D(GL_TEXTURE_2D, 0, 0, 0, Width, Height, GL_RGB, GL_UNSIGNED_BYTE, Data)
  else
    glTexSubImage2D(GL_TEXTURE_2D, 0, 0, 0, Width, Height, GL_RGBA, GL_UNSIGNED_BYTE, Data);
  glPixelStorei(GL_UNPACK_ROW_LENGTH, 0);
  SourceW := Width;
  SourceH := Height;
  fIsEmpty := false;

  {$IFDEF DEBUG_MODE}
  TRenderer_OpenGLBase(Renderer).RaiseExceptionIfError;
  {$ENDIF}
end;

// Copy the current framebuffer contents to the texture (used for screen fades)
procedure TTexture_OpenGL.CopyFrameBuffer(X, Y: integer; Width, Height: cardinal);
begin
  glBindTexture(GL_TEXTURE_2D, TexID);
  glCopyTexSubImage2D(GL_TEXTURE_2D, 0, 0, 0, X, Y, Width, Height);
  {$IFDEF DEBUG_MODE}
  TRenderer_OpenGLBase(Renderer).RaiseExceptionIfError;
  {$ENDIF}
end;

// Delete the corresponding GPU texture
procedure TTexture_OpenGL.Release();
begin
  if (OwnsTex) then
  begin
    glDeleteTextures(1, @TexID);
    TexID := 0;
  end;
  fIsEmpty := true;
  {$IFDEF DEBUG_MODE}
  TRenderer_OpenGLBase(Renderer).RaiseExceptionIfError;
  {$ENDIF}
end;

function TTexture_OpenGL.Clone(): TTexture;
var
  T: TTexture_OpenGL;
begin
  T := TTexture_OpenGL.Create(Name);
  T.TexID := TexID;
  Clone(T);
  Result := T;
end;

constructor TRenderer_OpenGLBase.Create(glcontext: TSDL_GLContext; MajorVersion, MinorVersion: integer);
var
  WhitePixel: array[0..3] of GLubyte = (255, 255, 255, 255);
  S: string;
begin
  inherited Create();
  self.glcontext := glcontext;
  self.MajorVersion := MajorVersion;
  self.MinorVersion := MinorVersion;
  VBOCursor := 0;
  EBOCursor := 0;
  ProjectionMatrix.init_zero;
  InitOpenGL;
  ReadOpenGLCore;
  ReadCoreVersion;

  S := glGetString(GL_RENDERER);
  Log.LogInfo('OpenGL vendor ' + glGetString(GL_VENDOR), 'TRenderer_OpenGLBase.Create');
  Log.LogInfo('OpenGL renderer ' + S, 'TRenderer_OpenGLBase.Create');
  Log.LogInfo('OpenGL version ' + glGetString(GL_VERSION), 'TRenderer_OpenGLBase.Create');

  if (Pos('GDI Generic', S) > 0) or // Microsoft
     (Pos('Software Renderer', S) > 0) or // Apple
     (Pos('Software Rasterizer', S) > 0) or // Mesa (-Ddri-drivers=swrast)
     (Pos('softpipe', S) > 0) or // Mesa (-Dgallium-drivers=swrast -Dllvm=false)
     (Pos('llvmpipe', S) > 0) or // Mesa (-Dgallium-drivers=swrast -Dllvm=true)
     (Pos('SWR', S) > 0) or // Mesa (-Dgallium-drivers=swr)
     (Pos('Mesa X11', S) > 0) or // Mesa (-Dglx=xlib)
     (Pos('SwiftShader', S) > 0) then // Google; OpenGL ES, D3D9 & Vulkan only so far, but who knows...
    SWRendering := true
  else
    SWRendering := false;

  // Basic setup
  CheckVersion;
  InitShaderPrograms;
  InitBuffers;

  // Initialize state
  glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
  glDepthFunc(GL_LEQUAL);
  SetDepthRange(0, 10);
  glUseProgram(MainProgram);
  glActiveTexture(GL_TEXTURE0);

  // Get uniform locations in shader programs
  TransformLocationMain := glGetUniformLocation(MainProgram, 'transform');
  ShapeRectLocation := glGetUniformLocation(MainProgram, 'shape_rect');
  ShapeSizeLocation := glGetUniformLocation(MainProgram, 'shape_size');
  TransformLocationText := glGetUniformLocation(TextProgram, 'transform');
  TransformLocationLineStrip := glGetUniformLocation(LineStripProgram, 'transform');
  ColorLocationLineStrip := glGetUniformLocation(LineStripProgram, 'color');

  // Changing the active shader program is expensive. For drawing basic shapes (quads, triangles, lines), we define
  // a 1x1 white texture to sample color from, which lets us use the same fragment shader for quads that we use
  // for drawing regular textures, thereby avoiding the expensive state change
  glGenTextures(1, @WhiteTexture);
  glBindTexture(GL_TEXTURE_2D, WhiteTexture);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_NEAREST);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_NEAREST);
  glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, 1, 1, 0, GL_RGBA, GL_UNSIGNED_BYTE, PGLvoid(@WhitePixel[0]));
  ShapeTexture := TTexture_OpenGL.Create(PATH_NONE);
  TTexture_OpenGL(ShapeTexture).TexID := WhiteTexture;
  TTexture_OpenGL(ShapeTexture).OwnsTex := false;

  glGetIntegerv(GL_MAX_TEXTURE_SIZE, @fMaxTextureSize);
  Limit := Min(Limit, fMaxTextureSize);

  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF}
end;

destructor TRenderer_OpenGLBase.Destroy();
begin
  if CaptureDepth <> 0 then glDeleteRenderbuffers(1, @CaptureDepth);
  if CaptureFBO <> 0 then glDeleteFramebuffers(1, @CaptureFBO);
  glDeleteProgram(MainProgram);
  glDeleteProgram(TextProgram);
  glDeleteProgram(LineStripProgram);
  if (SupportsVAO) then
  begin
    glDeleteVertexArrays(1, @MainVAO);
    glDeleteVertexArrays(1, @LineStripVAO);
  end;
  glDeleteBuffers(1, @VBO);
  glDeleteBuffers(1, @EBO);
  ShapeTexture.Free;
  if (WhiteTexture <> 0) then
    glDeleteTextures(1, @WhiteTexture);
  FreeMem(MappedBuffer);
  inherited;
  SDL_GL_DeleteContext(glcontext);
end;

// Compile all shaders and link programs. The shader source is provided by the subclass, derived from the abstracted version
procedure TRenderer_OpenGLBase.InitShaderPrograms();
var
  VertexShader, MainFragmentShader, TextFragmentShader, LineStripVertexShader, LineStripFragmentShader: GLuint;
  MainVertexSource, MainFragmentSource, TextFragmentSource, LineStripVertexSource, LineStripFragmentSource: string;
  CompileResult: GLint;
  ErrorBuf: array[0..511] of GLcharARB;

  function CompileShader(ShaderType: GLenum; Source: string; Name: string): GLuint;
  begin
    Result := glCreateShader(ShaderType);
    glShaderSource(Result, 1, PPGLcharARB(@Source), nil);
    glCompileShader(Result);
    glGetShaderiv(Result, GL_COMPILE_STATUS, @CompileResult);
    if (ByteBool(CompileResult) = GL_FALSE) then
    begin
      glGetShaderInfoLog(Result, SizeOf(ErrorBuf), nil, @ErrorBuf[0]);
      raise Exception.Create('Failed to compile ' + Name + ' shader. OpenGL Error: ' + ErrorBuf);
    end;
  end;

begin
  // Get shader sources from subclass
  GetShaderSource(MainVertexSource, MainFragmentSource, TextFragmentSource, LineStripVertexSource, LineStripFragmentSource);

  // Compile vertex and fragment shaders
  VertexShader := CompileShader(GL_VERTEX_SHADER, MainVertexSource, 'main vertex');
  MainFragmentShader := CompileShader(GL_FRAGMENT_SHADER, MainFragmentSource, 'main fragment');
  TextFragmentShader := CompileShader(GL_FRAGMENT_SHADER, TextFragmentSource, 'text fragment');
  LineStripVertexShader := CompileShader(GL_VERTEX_SHADER, LineStripVertexSource, 'line strip vertex');
  LineStripFragmentShader := CompileShader(GL_FRAGMENT_SHADER, LineStripFragmentSource, 'line strip fragment');

  // Link main shader program
  MainProgram := glCreateProgram();
  glAttachShader(MainProgram, VertexShader);
  glAttachShader(MainProgram, MainFragmentShader);
  glBindAttribLocation(MainProgram, 0, 'pos');
  glBindAttribLocation(MainProgram, 1, 'color');
  glBindAttribLocation(MainProgram, 2, 'tex_coords');
  glLinkProgram(MainProgram);
  glGetProgramiv(MainProgram, GL_LINK_STATUS, @CompileResult);
  if (ByteBool(CompileResult) = GL_FALSE) then
  begin
    glGetProgramInfoLog(MainProgram, SizeOf(ErrorBuf), nil, @ErrorBuf[0]);
    raise Exception.Create('Failed to link main shader program. OpenGL Error: ' + ErrorBuf);
  end;

  // Link text shader program
  TextProgram := glCreateProgram();
  glAttachShader(TextProgram, VertexShader);
  glAttachShader(TextProgram, TextFragmentShader);
  glBindAttribLocation(TextProgram, 0, 'pos');
  glBindAttribLocation(TextProgram, 1, 'color');
  glBindAttribLocation(TextProgram, 2, 'tex_coords');
  glLinkProgram(TextProgram);
  glGetProgramiv(TextProgram, GL_LINK_STATUS, @CompileResult);
  if (ByteBool(CompileResult) = GL_FALSE) then
  begin
    glGetProgramInfoLog(TextProgram, SizeOf(ErrorBuf), nil, @ErrorBuf[0]);
    raise Exception.Create('Failed to link text shader program. OpenGL Error: ' + ErrorBuf);
  end;

  // Link line strip shader program
  LineStripProgram := glCreateProgram();
  glAttachShader(LineStripProgram, LineStripVertexShader);
  glAttachShader(LineStripProgram, LineStripFragmentShader);
  glBindAttribLocation(LineStripProgram, 0, 'pos');
  glLinkProgram(LineStripProgram);
  glGetProgramiv(LineStripProgram, GL_LINK_STATUS, @CompileResult);
  if (ByteBool(CompileResult) = GL_FALSE) then
  begin
    glGetProgramInfoLog(LineStripProgram, SizeOf(ErrorBuf), nil, @ErrorBuf[0]);
    raise Exception.Create('Failed to link line strip shader program. OpenGL Error: ' + ErrorBuf);
  end;

  glDeleteShader(VertexShader);
  glDeleteShader(MainFragmentShader);
  glDeleteShader(TextFragmentShader);
  glDeleteShader(LineStripVertexShader);
  glDeleteShader(LineStripFragmentShader);

  {$IFDEF DEBUG_MODE}
  TRenderer_OpenGLBase(Renderer).RaiseExceptionIfError;
  {$ENDIF}
end;

procedure TRenderer_OpenGLBase.InitBuffers();
var
  I, Quad: Cardinal;
  EBOData: array of GLuint;
begin
  if (SupportsVAO) then
  begin
    glGenVertexArrays(1, @MainVAO);
    glGenVertexArrays(1, @LineStripVAO);
  end;

  glGenBuffers(1, @VBO);
  glGenBuffers(1, @EBO);
  if (SupportsVAO) then
    glBindVertexArray(MainVAO);

  glBindBuffer(GL_ARRAY_BUFFER, VBO);
  glBufferData(GL_ARRAY_BUFFER, VBO_SIZE, nil, GL_STREAM_DRAW);

  // Modern OpenGL requires us to decompose quads into two triangles. The purpose of the EBO is that
  // it serves as a pointer into the VBO to indicate which vertices to draw. It allows us to specify only 4 vertices for
  // each quad instead of 6, which saves memory and bandwidth. So the EBO will point to VBO indices (0,1,3) and (1,2,3)
  // for the first quad, and so on. We fill up the EBO to point to every possible vertex location in the VBO for drawing quads
  SetLength(EBOData, EBO_INDICES);
  I := 0;
  Quad := 0;
  while (I < EBO_INDICES) do
  begin
    // First triangle
    EBOData[I + 0] := Quad + 0;
    EBOData[I + 1] := Quad + 1;
    EBOData[I + 2] := Quad + 3;

    // Second triangle
    EBOData[I + 3] := Quad + 1;
    EBOData[I + 4] := Quad + 2;
    EBOData[I + 5] := Quad + 3;

    I := I + 6;
    Quad := Quad + 4;
  end;
  glBindBuffer(GL_ELEMENT_ARRAY_BUFFER, EBO);
  glBufferData(GL_ELEMENT_ARRAY_BUFFER, EBO_SIZE, PGLvoid(EBOData), GL_STATIC_DRAW);

  if (SupportsVAO) then
  begin
    BindMainVertexAttrib;
    glBindVertexArray(LineStripVAO);
    BindLineStripVertexAttrib;
    glBindVertexArray(0);
  end;

  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

// Setup vertex attributes for main vertex shader
procedure TRenderer_OpenGLBase.BindMainVertexAttrib();
begin
  // Position
  glVertexAttribPointer(0, 3, GL_FLOAT, GL_FALSE, VERTEX_STRIDE_BYTES, PGLvoid(0));
  glEnableVertexAttribArray(0);

  // RGBA
  glVertexAttribPointer(1, 4, GL_FLOAT, GL_FALSE, VERTEX_STRIDE_BYTES, PGLvoid(R_OFFSET * SizeOf(GLfloat)));
  glEnableVertexAttribArray(1);

  // Texture Coords
  glVertexAttribPointer(2, 2, GL_FLOAT, GL_FALSE, VERTEX_STRIDE_BYTES, PGLvoid(TEXX_OFFSET * SizeOf(GLfloat)));
  glEnableVertexAttribArray(2);

  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

// Setup vertex attributes for line strip vertex shader used for oscilloscope
procedure TRenderer_OpenGLBase.BindLineStripVertexAttrib();
begin
  glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, 0, PGLvoid(0));
  glEnableVertexAttribArray(0);

  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

{*
 * We use a single VBO for all drawing, in a ringbuffer-like streaming setup. A cursor keeps track of where the last
 * write operation ended. When we reach the end of the VBO, the buffer is orphaned and the cursor is reset to the beginning.
 * This strategy ensures that the CPU will never write where the GPU is currently reading from, which prevents pipeline stalls.
}
function TRenderer_OpenGLBase.GetArrayBuffer(var Bytes: GLuint): PGLfloat;
begin
  glBindBuffer(GL_ARRAY_BUFFER, VBO);
  Bytes := QUAD_STRIDE_BYTES *
    Max(1, (Bytes + QUAD_STRIDE_BYTES - 1) div QUAD_STRIDE_BYTES);
  if (GLuint(VBOCursor) * SizeOf(GLfloat) + Bytes >= VBO_SIZE) then
  begin
    glBufferData(GL_ARRAY_BUFFER, VBO_SIZE, nil, GL_STREAM_DRAW);
    VBOCursor := 0;
    EBOCursor := 0;
  end;
  if (SupportsMappedBuffer) then
    Result := PGLfloat(glMapBufferRange(GL_ARRAY_BUFFER, VBOCursor * SizeOf(GLfloat), Bytes, GL_MAP_WRITE_BIT or GL_MAP_UNSYNCHRONIZED_BIT))
  else
  begin
    MappedBuffer := GetMem(Bytes);
    Result := MappedBuffer;
  end;

  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

procedure TRenderer_OpenGLBase.UploadArray(DataSize: GLuint);
begin
  if (SupportsMappedBuffer) then
    glUnmapBuffer(GL_ARRAY_BUFFER)
  else
  begin
    glBufferSubData(GL_ARRAY_BUFFER, VBOCursor * SizeOf(GLfloat), DataSize, MappedBuffer);
    FreeMem(MappedBuffer);
    MappedBuffer := nil;
  end;
end;

procedure TRenderer_OpenGLBase.UpdateTransformationMatrix();
begin
  UpdateTransformMain := true;
  UpdateTransformText := true;
end;

procedure TRenderer_OpenGLBase.UploadMatrix(Location: GLuint; var Mat: Tmatrix4_single);
var
  Transposed: Tmatrix4_single;
begin
  Transposed := Mat.transpose;
  glUniformMatrix4fv(Location, 1, GL_FALSE, PGLfloat(@Transposed));
end;

procedure TRenderer_OpenGLBase.DrawTexture(Texture: TTexture; Prog: GLuint; var UpdateTransform: boolean; TransformLocation: GLint);
var
  Tex: TTexture_OpenGL;
  NumQuads: GLuint;
  Buffer: PGLfloat;
  Bytes: GLuint;
  ColorR, ColorG, ColorB: single;
  X2, Y2: single;
  ShapeW, ShapeH: single;
  HasShape: boolean;
begin
  Tex := TTexture_OpenGL(Texture);
  if (Tex.TexID = 0) then
    Exit;

  // Setup shader
  if (SupportsVAO) then
    glBindVertexArray(MainVAO)
  else
    BindMainVertexAttrib;
  glUseProgram(Prog);
  if (UpdateTransform) then
  begin
    UploadMatrix(TransformLocation, ProjectionMatrix);
    UpdateTransform := false;
  end;
  glBindTexture(GL_TEXTURE_2D, Tex.TexID);
  if (Tex.Reflection) then
    NumQuads := 2
  else
    NumQuads := 1;

  // Map VBO to system memory
  Bytes := QUAD_STRIDE_BYTES * NumQuads;
  Buffer := GetArrayBuffer(Bytes);
  if (Buffer = nil) then
    Exit;

  // Fill in VBO mapped memory with vertex information from our texture
  glBindTexture(GL_TEXTURE_2D, Tex.TexID);
  with Tex do
  begin
    ColorR := Int * ColR;
    ColorG := Int * ColG;
    ColorB := Int * ColB;
    X2 := X + W;
    Y2 := Y + H;

    // Top right vertex
    Buffer[VERTEX_TOPRIGHT_OFFSET + X_OFFSET] := X2;
    Buffer[VERTEX_TOPRIGHT_OFFSET + Y_OFFSET] := Y;
    Buffer[VERTEX_TOPRIGHT_OFFSET + Z_OFFSET] := Z;
    Buffer[VERTEX_TOPRIGHT_OFFSET + R_OFFSET] := ColorR;
    Buffer[VERTEX_TOPRIGHT_OFFSET + G_OFFSET] := ColorG;
    Buffer[VERTEX_TOPRIGHT_OFFSET + B_OFFSET] := ColorB;
    Buffer[VERTEX_TOPRIGHT_OFFSET + TEXX_OFFSET] := TexX2;
    Buffer[VERTEX_TOPRIGHT_OFFSET + TEXY_OFFSET] := TexY1;

    // Bottom right vertex
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + X_OFFSET] := X2;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Y_OFFSET] := Y2;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Z_OFFSET] := Z;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + R_OFFSET] := ColorR;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + G_OFFSET] := ColorG;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + B_OFFSET] := ColorB;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + TEXX_OFFSET] := TexX2;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + TEXY_OFFSET] := TexY2;

    // Bottom left vertex
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + X_OFFSET] := X;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + Y_OFFSET] := Y2;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + Z_OFFSET] := Z;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + R_OFFSET] := ColorR;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + G_OFFSET] := ColorG;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + B_OFFSET] := ColorB;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + TEXX_OFFSET] := TexX1;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + TEXY_OFFSET] := TexY2;

    // Top left vertex
    Buffer[VERTEX_TOPLEFT_OFFSET + X_OFFSET] := X;
    Buffer[VERTEX_TOPLEFT_OFFSET + Y_OFFSET] := Y;
    Buffer[VERTEX_TOPLEFT_OFFSET + Z_OFFSET] := Z;
    Buffer[VERTEX_TOPLEFT_OFFSET + R_OFFSET] := ColorR;
    Buffer[VERTEX_TOPLEFT_OFFSET + G_OFFSET] := ColorG;
    Buffer[VERTEX_TOPLEFT_OFFSET + B_OFFSET] := ColorB;
    Buffer[VERTEX_TOPLEFT_OFFSET + TEXX_OFFSET] := TexX1;
    Buffer[VERTEX_TOPLEFT_OFFSET + TEXY_OFFSET] := TexY1;

    // Alpha (may have a gradient)
    if (AlphaGradient = gdNone) then
    begin
      Buffer[VERTEX_TOPRIGHT_OFFSET + A_OFFSET] := Alpha;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + A_OFFSET] := Alpha;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + A_OFFSET] := Alpha;
      Buffer[VERTEX_TOPLEFT_OFFSET + A_OFFSET] := Alpha;
    end
    else if (AlphaGradient = gdVertical) then
    begin
      Buffer[VERTEX_TOPRIGHT_OFFSET + A_OFFSET] := Alpha;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + A_OFFSET] := Alpha2;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + A_OFFSET] := Alpha2;
      Buffer[VERTEX_TOPLEFT_OFFSET + A_OFFSET] := Alpha;
    end
    else if (AlphaGradient = gdHorizontal) then
    begin
      Buffer[VERTEX_TOPRIGHT_OFFSET + A_OFFSET] := Alpha2;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + A_OFFSET] := Alpha2;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + A_OFFSET] := Alpha;
      Buffer[VERTEX_TOPLEFT_OFFSET + A_OFFSET] := Alpha;
    end;

    // Shear effect for italic text
    if (Shear <> 0) then
    begin
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + X_OFFSET] := Buffer[VERTEX_BOTTOMRIGHT_OFFSET + X_OFFSET] + Shear;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + X_OFFSET] := Buffer[VERTEX_BOTTOMLEFT_OFFSET + X_OFFSET] + Shear;
    end;

    // Now do the reflection
    if (Reflection) then
    begin
      Buffer := Buffer + QUAD_STRIDE;

      // Top right vertex
      Buffer[VERTEX_TOPRIGHT_OFFSET + X_OFFSET] := X2;
      Buffer[VERTEX_TOPRIGHT_OFFSET + Y_OFFSET] := Y + H + ReflectionSpacing;
      Buffer[VERTEX_TOPRIGHT_OFFSET + Z_OFFSET] := Z;
      Buffer[VERTEX_TOPRIGHT_OFFSET + R_OFFSET] := ColorR;
      Buffer[VERTEX_TOPRIGHT_OFFSET + G_OFFSET] := ColorG;
      Buffer[VERTEX_TOPRIGHT_OFFSET + B_OFFSET] := ColorB;
      Buffer[VERTEX_TOPRIGHT_OFFSET + A_OFFSET] := Alpha - ReflectionAlphaDiff;
      Buffer[VERTEX_TOPRIGHT_OFFSET + TEXX_OFFSET] := TexX2;
      Buffer[VERTEX_TOPRIGHT_OFFSET + TEXY_OFFSET] := ReflectionTexY1;

      // Bottom right vertex
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + X_OFFSET] := X2;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Y_OFFSET] := Y + H + ReflectionSpacing + (H * ReflectionHeight) ;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Z_OFFSET] := Z;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + R_OFFSET] := ColorR;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + G_OFFSET] := ColorG;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + B_OFFSET] := ColorB;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + A_OFFSET] := 0;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + TEXX_OFFSET] := TexX2;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + TEXY_OFFSET] := ReflectionTexY2;

      // Bottom left vertex
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + X_OFFSET] := X;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + Y_OFFSET] := Y + H + ReflectionSpacing + (H * ReflectionHeight);
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + Z_OFFSET] := Z;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + R_OFFSET] := ColorR;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + G_OFFSET] := ColorG;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + B_OFFSET] := ColorB;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + A_OFFSET] := 0;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + TEXX_OFFSET] := TexX1;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + TEXY_OFFSET] := ReflectionTexY2;

      // Top left vertex
      Buffer[VERTEX_TOPLEFT_OFFSET + X_OFFSET] := X;
      Buffer[VERTEX_TOPLEFT_OFFSET + Y_OFFSET] := Y + H + ReflectionSpacing;
      Buffer[VERTEX_TOPLEFT_OFFSET + Z_OFFSET] := Z;
      Buffer[VERTEX_TOPLEFT_OFFSET + R_OFFSET] := ColorR;
      Buffer[VERTEX_TOPLEFT_OFFSET + G_OFFSET] := ColorG;
      Buffer[VERTEX_TOPLEFT_OFFSET + B_OFFSET] := ColorB;
      Buffer[VERTEX_TOPLEFT_OFFSET + A_OFFSET] := Alpha - ReflectionAlphaDiff;
      Buffer[VERTEX_TOPLEFT_OFFSET + TEXX_OFFSET] := TexX1;
      Buffer[VERTEX_TOPLEFT_OFFSET + TEXY_OFFSET] := ReflectionTexY1;
    end;
  end;

  // Upload our vertex data to the GPU
  UploadArray(Bytes);

  // Geometry, not source UVs, defines the mask (including cropped images).
  HasShape := (Prog = MainProgram) and ((Texture.CornerRadius > 0) or (Texture.OutlineWidth > 0)) and
    (Texture.W > 0) and (Texture.H > 0);
  if HasShape then
  begin
    ShapeW := Abs(Texture.W * GetLayoutScaleX);
    ShapeH := Abs(Texture.H * GetLayoutScaleY);
    glUniform4f(ShapeRectLocation, Texture.X, Texture.Y, Texture.W, Texture.H);
    glUniform4f(ShapeSizeLocation, ShapeW, ShapeH,
      EnsureRange(Texture.CornerRadius, 0.0, 0.5) * Min(ShapeW, ShapeH),
      EnsureRange(Texture.OutlineWidth, 0.0, 0.5) * Min(ShapeW, ShapeH));
    glDrawElements(GL_TRIANGLES, 6, GL_UNSIGNED_INT, PGLvoid(EBOCursor * SizeOf(GLuint)));
    if Texture.Reflection then
    begin
      // Mirror the original shape; a shortened reflection fades before its
      // far edge rather than introducing a second pair of rounded corners.
      glUniform4f(ShapeRectLocation, Texture.X,
        Texture.Y + 2 * Texture.H + Texture.ReflectionSpacing, Texture.W, -Texture.H);
      glDrawElements(GL_TRIANGLES, 6, GL_UNSIGNED_INT, PGLvoid((EBOCursor + 6) * SizeOf(GLuint)));
    end;
    glUniform4f(ShapeSizeLocation, 0, 0, 0, 0);
  end
  else
    glDrawElements(GL_TRIANGLES, NumQuads * 6, GL_UNSIGNED_INT, PGLvoid(EBOCursor * SizeOf(GLuint)));
  VBOCursor := VBOCursor + (NumQuads * 4 * VERTEX_STRIDE);
  EBOCursor := EBOCursor + (NumQuads * 6);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

procedure TRenderer_OpenGLBase.DrawTexture(Texture: TTexture);
var
  MainTexture: TTexture;
  EdgeTexture: TTexture;
  SourceAspect: single;
  TargetAspect: single;
  Scale: single;
  CropAmount: single;
  U1, U2, V1, V2: single;
  EdgeU, EdgeV: single;
  BlurU, BlurV: single;
  LayoutScaleCorrection: single;
  DrawX, DrawY, DrawW, DrawH: single;
  LeftPad, RightPad, TopPad, BottomPad: single;

  procedure DrawEdge(X, Y, W, H, TexX1, TexY1, TexX2, TexY2: single);
  begin
    if (W <= 0) or (H <= 0) then
      Exit;
    EdgeTexture := MainTexture.Clone;
    try
      EdgeTexture.X := X;
      EdgeTexture.Y := Y;
      EdgeTexture.W := W;
      EdgeTexture.H := H;
      EdgeTexture.TexX1 := TexX1;
      EdgeTexture.TexY1 := TexY1;
      EdgeTexture.TexX2 := TexX2;
      EdgeTexture.TexY2 := TexY2;
      EdgeTexture.ScaleMode := lsStretch;
      EdgeTexture.EdgeExtend := false;
      EdgeTexture.Reflection := false;
      DrawTexture(EdgeTexture, MainProgram, UpdateTransformMain, TransformLocationMain);
    finally
      EdgeTexture.Free;
    end;
  end;

  procedure DrawSolidEdge(X, Y, W, H: single);
  begin
    if (W <= 0) or (H <= 0) then
      Exit;
    DrawQuad(X, Y, MainTexture.Z, W, H,
      MainTexture.EdgeExtendFillR,
      MainTexture.EdgeExtendFillG,
      MainTexture.EdgeExtendFillB,
      MainTexture.Alpha);
  end;
begin
  MainTexture := Texture.Clone;
  try
    U1 := MainTexture.TexX1;
    U2 := MainTexture.TexX2;
    V1 := MainTexture.TexY1;
    V2 := MainTexture.TexY2;

    if (GetLayoutScaleX > 0) and (GetLayoutScaleY > 0) then
      LayoutScaleCorrection := GetLayoutScaleY / GetLayoutScaleX
    else
      LayoutScaleCorrection := 1;

    if (MainTexture.SourceW > 0) and (MainTexture.SourceH > 0) and
       (MainTexture.W > 0) and (MainTexture.H > 0) then
    begin
      SourceAspect := (MainTexture.SourceW * Abs(U2 - U1)) /
        (MainTexture.SourceH * Abs(V2 - V1));

      if MainTexture.ScaleMode = lsUniform then
      begin
        if MainTexture.EdgeExtend then
        begin
          // Logical coordinates are stretched independently on each axis.
          // Preserve the source aspect in physical pixels, then fill only
          // the remaining area with the requested edge treatment.
          DrawW := SourceAspect * MainTexture.H * LayoutScaleCorrection;
          DrawH := MainTexture.H;
          if DrawW > MainTexture.W then
          begin
            DrawH := DrawH * MainTexture.W / DrawW;
            DrawW := MainTexture.W;
          end;
          DrawX := MainTexture.X + (MainTexture.W - DrawW) / 2;
          DrawY := MainTexture.Y + (MainTexture.H - DrawH) / 2;

          // Keep the edge next to the image sharp, but gradually sample
          // farther into the image toward the outside of each pad.  This is
          // the legacy background behaviour; stretching one wide strip here
          // makes the extension visibly harsher.
          EdgeU := (1 / MainTexture.SourceW) * Abs(U2 - U1);
          BlurU := (MainTexture.EdgeExtendPixels / MainTexture.SourceW) *
            Abs(U2 - U1);
          if BlurU <= EdgeU then
            BlurU := EdgeU * 2;

          LeftPad := DrawX - MainTexture.X;
          RightPad := MainTexture.X + MainTexture.W - (DrawX + DrawW);

          if MainTexture.EdgeExtendSolidFill then
          begin
            DrawSolidEdge(MainTexture.X, MainTexture.Y,
              LeftPad, MainTexture.H);
            DrawSolidEdge(DrawX + DrawW, MainTexture.Y,
              RightPad, MainTexture.H);
          end
          else
          begin
            // The one logical-pixel overlap avoids a seam between the edge
            // strip and the centred image.
            DrawEdge(MainTexture.X, MainTexture.Y,
              LeftPad + 1, MainTexture.H,
              Min(U1 + BlurU, U2), V1, Min(U1 + EdgeU * 0.5, U2), V2);
            DrawEdge(DrawX + DrawW - 1, MainTexture.Y,
              RightPad + 1, MainTexture.H,
              Max(U2 - EdgeU * 0.5, U1), V1, Max(U2 - BlurU, U1), V2);
          end;

          TopPad := DrawY - MainTexture.Y;
          BottomPad := MainTexture.Y + MainTexture.H - (DrawY + DrawH);
          if MainTexture.EdgeExtendSolidFill then
          begin
            DrawSolidEdge(MainTexture.X, MainTexture.Y, MainTexture.W, TopPad);
            DrawSolidEdge(MainTexture.X, DrawY + DrawH, MainTexture.W, BottomPad);
          end
          else
          begin
            EdgeV := (1 / MainTexture.SourceH) * Abs(V2 - V1);
            BlurV := Max(MainTexture.EdgeExtendPixels, 2) * EdgeV;
            if TopPad > 0 then
              DrawEdge(MainTexture.X, MainTexture.Y, MainTexture.W, TopPad + 1,
                U1, Min(V1 + BlurV, V2), U2, Min(V1 + EdgeV * 0.5, V2));
            if BottomPad > 0 then
              DrawEdge(MainTexture.X, DrawY + DrawH - 1, MainTexture.W, BottomPad + 1,
                U1, Max(V2 - EdgeV * 0.5, V1), U2, Max(V2 - BlurV, V1));
          end;

          MainTexture.X := DrawX;
          MainTexture.Y := DrawY;
          MainTexture.W := DrawW;
          MainTexture.H := DrawH;
          MainTexture.ScaleMode := lsStretch;
          MainTexture.EdgeExtend := false;
        end
        else
          ResolveLayoutRect(MainTexture.X, MainTexture.Y,
            MainTexture.W, MainTexture.H, lsUniform);
      end
      else if MainTexture.ScaleMode = lsCrop then
      begin
        // Crop against the on-screen aspect, not the stretched logical box.
        TargetAspect := (MainTexture.W / MainTexture.H) / LayoutScaleCorrection;
        if (SourceAspect > 0) and (TargetAspect > 0) then
        begin
          if TargetAspect > SourceAspect then
          begin
            Scale := SourceAspect / TargetAspect;
            CropAmount := (V2 - V1) * (1 - Scale) / 2;
            V1 := V1 + CropAmount;
            V2 := V2 - CropAmount;
          end
          else
          begin
            Scale := TargetAspect / SourceAspect;
            CropAmount := (U2 - U1) * (1 - Scale) / 2;
            U1 := U1 + CropAmount;
            U2 := U2 - CropAmount;
          end;
          MainTexture.TexX1 := U1;
          MainTexture.TexX2 := U2;
          MainTexture.TexY1 := V1;
          MainTexture.TexY2 := V2;
        end;
      end;
    end;

    DrawTexture(MainTexture, MainProgram, UpdateTransformMain, TransformLocationMain);
  finally
    MainTexture.Free;
  end;
end;

procedure TRenderer_OpenGLBase.DrawRoundedOutline(X, Y, Z, W, H, ColR, ColG,
  ColB, Alpha, Radius, Thickness: single; Reflection: boolean; ReflectionSpacing: single);
begin
  ShapeTexture.X := X;
  ShapeTexture.Y := Y;
  ShapeTexture.Z := Z;
  ShapeTexture.W := W;
  ShapeTexture.H := H;
  ShapeTexture.ColR := ColR;
  ShapeTexture.ColG := ColG;
  ShapeTexture.ColB := ColB;
  ShapeTexture.Alpha := Alpha;
  ShapeTexture.CornerRadius := Radius;
  ShapeTexture.OutlineWidth := Thickness;
  ShapeTexture.Reflection := Reflection;
  ShapeTexture.ReflectionSpacing := ReflectionSpacing;
  DrawTexture(ShapeTexture, MainProgram, UpdateTransformMain, TransformLocationMain);
end;

procedure TRenderer_OpenGLBase.DrawGlyph(Texture: TTexture);
begin
  DrawTexture(Texture, TextProgram, UpdateTransformText, TransformLocationText);
end;

// Procedure to draw colored quads
procedure TRenderer_OpenGLBase.DrawQuads(QuadList: TQuadList);
var
  NumQuads: GLuint;
  Buffer: PGLfloat;
  Bytes: GLuint;
  X2, Y2: single;
  I: integer;
begin
  NumQuads := Length(QuadList);
  if (NumQuads = 0) then
    Exit;

  // Setup shader
  if (SupportsVAO) then
    glBindVertexArray(MainVAO)
  else
    BindMainVertexAttrib;
  glUseProgram(MainProgram);
  if (UpdateTransformMain) then
  begin
    UploadMatrix(TransformLocationMain, ProjectionMatrix);
    UpdateTransformMain := false;
  end;

  // Map VBO to system memory
  Bytes := QUAD_STRIDE_BYTES * NumQuads;
  Buffer := GetArrayBuffer(Bytes);
  if (Buffer = nil) then
    Exit;

  // Fill in VBO mapped memory with vertex information
  glBindTexture(GL_TEXTURE_2D, WhiteTexture);
  for I := Low(QuadList) to High(QuadList) do
  begin
    X2 := QuadList[I].X + QuadList[I].W;
    Y2 := QuadList[I].Y + QuadList[I].H;

    // Top right vertex
    Buffer[VERTEX_TOPRIGHT_OFFSET + X_OFFSET] := X2;
    Buffer[VERTEX_TOPRIGHT_OFFSET + Y_OFFSET] := QuadList[I].Y;
    Buffer[VERTEX_TOPRIGHT_OFFSET + Z_OFFSET] := QuadList[I].Z;
    Buffer[VERTEX_TOPRIGHT_OFFSET + TEXX_OFFSET] := 1;
    Buffer[VERTEX_TOPRIGHT_OFFSET + TEXY_OFFSET] := 0;

    // Bottom right vertex
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + X_OFFSET] := X2;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Y_OFFSET] := Y2;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Z_OFFSET] := QuadList[I].Z;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + TEXX_OFFSET] := 1;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + TEXY_OFFSET] := 1;

    // Bottom left vertex
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + X_OFFSET] := QuadList[I].X;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + Y_OFFSET] := Y2;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + Z_OFFSET] := QuadList[I].Z;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + TEXX_OFFSET] := 0;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + TEXY_OFFSET] := 1;

    // Top left vertex
    Buffer[VERTEX_TOPLEFT_OFFSET + X_OFFSET] := QuadList[I].X;
    Buffer[VERTEX_TOPLEFT_OFFSET + Y_OFFSET] := QuadList[I].Y;
    Buffer[VERTEX_TOPLEFT_OFFSET + Z_OFFSET] := QuadList[I].Z;
    Buffer[VERTEX_TOPLEFT_OFFSET + TEXX_OFFSET] := 0;
    Buffer[VERTEX_TOPLEFT_OFFSET + TEXY_OFFSET] := 0;

    // RGBA may have a gradient
    if (QuadList[I].Gradient = gdNone) then
    begin

      // Top right vertex
      Buffer[VERTEX_TOPRIGHT_OFFSET + R_OFFSET] := QuadList[I].ColR;
      Buffer[VERTEX_TOPRIGHT_OFFSET + G_OFFSET] := QuadList[I].ColG;
      Buffer[VERTEX_TOPRIGHT_OFFSET + B_OFFSET] := QuadList[I].ColB;
      Buffer[VERTEX_TOPRIGHT_OFFSET + A_OFFSET] := QuadList[I].Alpha;

      // Bottom Right vertex
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + R_OFFSET] := QuadList[I].ColR;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + G_OFFSET] := QuadList[I].ColG;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + B_OFFSET] := QuadList[I].ColB;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + A_OFFSET] := QuadList[I].Alpha;

      // Bottom Left vertex
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + R_OFFSET] := QuadList[I].ColR;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + G_OFFSET] := QuadList[I].ColG;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + B_OFFSET] := QuadList[I].ColB;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + A_OFFSET] := QuadList[I].Alpha;

      // Top Left vertex
      Buffer[VERTEX_TOPLEFT_OFFSET + R_OFFSET] := QuadList[I].ColR;
      Buffer[VERTEX_TOPLEFT_OFFSET + G_OFFSET] := QuadList[I].ColG;
      Buffer[VERTEX_TOPLEFT_OFFSET + B_OFFSET] := QuadList[I].ColB;
      Buffer[VERTEX_TOPLEFT_OFFSET + A_OFFSET] := QuadList[I].Alpha;
    end
    else if (QuadList[I].Gradient = gdVertical) then
    begin

      // Top right vertex
      Buffer[VERTEX_TOPRIGHT_OFFSET + R_OFFSET] := QuadList[I].ColR;
      Buffer[VERTEX_TOPRIGHT_OFFSET + G_OFFSET] := QuadList[I].ColG;
      Buffer[VERTEX_TOPRIGHT_OFFSET + B_OFFSET] := QuadList[I].ColB;
      Buffer[VERTEX_TOPRIGHT_OFFSET + A_OFFSET] := QuadList[I].Alpha;

      // Bottom right vertex
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + R_OFFSET] := QuadList[I].ColR2;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + G_OFFSET] := QuadList[I].ColG2;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + B_OFFSET] := QuadList[I].ColB2;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + A_OFFSET] := QuadList[I].Alpha2;

      // Bottom left vertex
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + R_OFFSET] := QuadList[I].ColR2;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + G_OFFSET] := QuadList[I].ColG2;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + B_OFFSET] := QuadList[I].ColB2;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + A_OFFSET] := QuadList[I].Alpha2;

      // Top left vertex
      Buffer[VERTEX_TOPLEFT_OFFSET + R_OFFSET] := QuadList[I].ColR;
      Buffer[VERTEX_TOPLEFT_OFFSET + G_OFFSET] := QuadList[I].ColG;
      Buffer[VERTEX_TOPLEFT_OFFSET + B_OFFSET] := QuadList[I].ColB;
      Buffer[VERTEX_TOPLEFT_OFFSET + A_OFFSET] := QuadList[I].Alpha;
    end
    else if (QuadList[I].Gradient = gdHorizontal) then
    begin

      // Top right vertex
      Buffer[VERTEX_TOPRIGHT_OFFSET + R_OFFSET] := QuadList[I].ColR2;
      Buffer[VERTEX_TOPRIGHT_OFFSET + G_OFFSET] := QuadList[I].ColG2;
      Buffer[VERTEX_TOPRIGHT_OFFSET + B_OFFSET] := QuadList[I].ColB2;
      Buffer[VERTEX_TOPRIGHT_OFFSET + A_OFFSET] := QuadList[I].Alpha2;

      // Bottom right vertex
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + R_OFFSET] := QuadList[I].ColR2;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + G_OFFSET] := QuadList[I].ColG2;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + B_OFFSET] := QuadList[I].ColB2;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + A_OFFSET] := QuadList[I].Alpha2;

      // Bottom left vertex
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + R_OFFSET] := QuadList[I].ColR;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + G_OFFSET] := QuadList[I].ColG;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + B_OFFSET] := QuadList[I].ColB;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + A_OFFSET] := QuadList[I].Alpha;

      // Top left vertex
      Buffer[VERTEX_TOPLEFT_OFFSET + R_OFFSET] := QuadList[I].ColR;
      Buffer[VERTEX_TOPLEFT_OFFSET + G_OFFSET] := QuadList[I].ColG;
      Buffer[VERTEX_TOPLEFT_OFFSET + B_OFFSET] := QuadList[I].ColB;
      Buffer[VERTEX_TOPLEFT_OFFSET + A_OFFSET] := QuadList[I].Alpha;
    end;

    Buffer := Buffer + QUAD_STRIDE;
  end;

  // Upload our vertex data to the GPU
  UploadArray(Bytes);

  // Draw elements and update VBO and EBO positions
  glDrawElements(GL_TRIANGLES, NumQuads * 6, GL_UNSIGNED_INT, PGLvoid(EBOCursor * SizeOf(GLuint)));
  VBOCursor := VBOCursor + (NumQuads * QUAD_STRIDE);
  EBOCursor := EBOCursor + (NumQuads * 6);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

procedure TRenderer_OpenGLBase.DrawTriangles(TriangleList: TTriangleList);
var
  NumTriangles: GLuint;
  EquivalentQuads: GLuint;
  Buffer: PGLfloat;
  Bytes: GLuint;
  I: integer;
begin
  NumTriangles := Length(TriangleList);
  if (NumTriangles = 0) then
    Exit;

  // Setup shader
  if (SupportsVAO) then
    glBindVertexArray(MainVAO)
  else
    BindMainVertexAttrib;
  glUseProgram(MainProgram);
  if (UpdateTransformMain) then
  begin
    UploadMatrix(TransformLocationMain, ProjectionMatrix);
    UpdateTransformMain := false;
  end;

  // Map VBO to system memory
  Bytes := VERTEX_STRIDE_BYTES * 3 * NumTriangles;
  Buffer := GetArrayBuffer(Bytes);
  if (Buffer = nil) then
    Exit;

  // Fill in VBO mapped memory with vertex information
  glBindTexture(GL_TEXTURE_2D, WhiteTexture);
  for I := Low(TriangleList) to High(TriangleList) do
  begin

    // First Vertex
    Buffer[VERTEX_TOPRIGHT_OFFSET + X_OFFSET] := TriangleList[I].X1;
    Buffer[VERTEX_TOPRIGHT_OFFSET + Y_OFFSET] := TriangleList[I].Y1;
    Buffer[VERTEX_TOPRIGHT_OFFSET + Z_OFFSET] := TriangleList[I].Z;
    Buffer[VERTEX_TOPRIGHT_OFFSET + R_OFFSET] := TriangleList[I].ColR;
    Buffer[VERTEX_TOPRIGHT_OFFSET + G_OFFSET] := TriangleList[I].ColG;
    Buffer[VERTEX_TOPRIGHT_OFFSET + B_OFFSET] := TriangleList[I].ColB;
    Buffer[VERTEX_TOPRIGHT_OFFSET + A_OFFSET] := TriangleList[I].Alpha;
    Buffer[VERTEX_TOPRIGHT_OFFSET + TEXX_OFFSET] := 1;
    Buffer[VERTEX_TOPRIGHT_OFFSET + TEXY_OFFSET] := 0;

    // Second Vertex
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + X_OFFSET] := TriangleList[I].X2;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Y_OFFSET] := TriangleList[I].Y2;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Z_OFFSET] := TriangleList[I].Z;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + R_OFFSET] := TriangleList[I].ColR;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + G_OFFSET] := TriangleList[I].ColG;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + B_OFFSET] := TriangleList[I].ColB;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + A_OFFSET] := TriangleList[I].Alpha;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + TEXX_OFFSET] := 1;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + TEXY_OFFSET] := 1;

    // Third Vertex
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + X_OFFSET] := TriangleList[I].X3;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + Y_OFFSET] := TriangleList[I].Y3;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + Z_OFFSET] := TriangleList[I].Z;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + R_OFFSET] := TriangleList[I].ColR;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + G_OFFSET] := TriangleList[I].ColG;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + B_OFFSET] := TriangleList[I].ColB;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + A_OFFSET] := TriangleList[I].Alpha;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + TEXX_OFFSET] := 0;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + TEXY_OFFSET] := 1;

    Buffer := Buffer + TRIANGLE_STRIDE;
  end;

  // Upload our vertex data to the GPU
  UploadArray(Bytes);

  // Draw elements
  glDrawArrays(GL_TRIANGLES, VBOCursor div VERTEX_STRIDE, NumTriangles * 3);

  // We didn't draw quads, but the VBO is optimized for drawing quads. So we
  // calculate the equivalent quad sizes for the amount of bytes we used
  // and update the VBO and EBO positions accordingly
  EquivalentQuads := Bytes div QUAD_STRIDE_BYTES;
  VBOCursor := VBOCursor + (EquivalentQuads * QUAD_STRIDE);
  EBOCursor := EBOCursor + (EquivalentQuads * 6);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

// Procedure to draw lines. Because modern OpenGL no longer supports thick lines,
// we have to decompose the lines into quads. We could use a geometry shader for this,
// but to keep support for older OpenGL versions, we will do it on the CPU instead
procedure TRenderer_OpenGLBase.DrawLines(LineList: TLineList);
var
  VecX, VecY, VecPerpX, VecPerpY, Dist, LineThicknessW, LineThicknessH, HalfLineThicknessW, HalfLineThicknessH, X1, X2, Y1, Y2: single;
  I, NumQuads: integer;
  Buffer: PGLfloat;
  Bytes: GLuint;
begin
  NumQuads := Length(LineList);
  if (NumQuads = 0) then
    Exit;

  // Setup shader
  if (SupportsVAO) then
    glBindVertexArray(MainVAO)
  else
    BindMainVertexAttrib;
  glUseProgram(MainProgram);
  if (UpdateTransformMain) then
  begin
    UploadMatrix(TransformLocationMain, ProjectionMatrix);
    UpdateTransformMain := false;
  end;

  // Map VBO to system memory
  Bytes := QUAD_STRIDE_BYTES * NumQuads;
  Buffer := GetArrayBuffer(Bytes);
  if (Buffer = nil) then
    Exit;

  // Fill in VBO mapped memory with vertex information
  glBindTexture(GL_TEXTURE_2D, WhiteTexture);
  for I := Low(LineList) to High(LineList) do
  begin

    // Calculate line thickness in 800x600 vertex space
    LineThicknessW := LineList[I].Thickness * PixelW;
    LineThicknessH := LineList[I].Thickness * PixelH;
    HalfLineThicknessW := LineThicknessW * 0.5;
    HalfLineThicknessH := LineThicknessH * 0.5;

    // Start with specialized cases for horizontal and vertical lines, because those are simpler. For
    // diagnoal lines, it gets more complicated

    // Horizontal line case
    if (SameValue(LineList[I].Y1, LineList[I].Y2, 0.001)) then
    begin
      // Snap vertex to nearest window pixel to prevent quantization artifacts
      Y1 := Round((LineList[I].Y1 - HalfLineThicknessH) * VertexH) * PixelH;
      Y2 := Y1 + LineThicknessH;

      // Top right
      Buffer[VERTEX_TOPRIGHT_OFFSET + X_OFFSET] := LineList[I].X2;
      Buffer[VERTEX_TOPRIGHT_OFFSET + Y_OFFSET] := Y1;

      // Bottom right
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + X_OFFSET] := LineList[I].X2;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Y_OFFSET] := Y2;

      // Bottom left
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + X_OFFSET] := LineList[I].X1;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + Y_OFFSET] := Y2;

      // Top left
      Buffer[VERTEX_TOPLEFT_OFFSET + X_OFFSET] := LineList[I].X1;
      Buffer[VERTEX_TOPLEFT_OFFSET + Y_OFFSET] := Y1;

    end

    // Vertical line case
    else if (SameValue(LineList[I].X1, LineList[I].X2, 0.001)) then
    begin
      // Snap vertex to nearest window pixel to prevent quantization artifacts
      X1 := Round((LineList[I].X1 - HalfLineThicknessW) * VertexW) * PixelW;
      X2 := X1 + LineThicknessW;

      // Top right
      Buffer[VERTEX_TOPRIGHT_OFFSET + X_OFFSET] := X2;
      Buffer[VERTEX_TOPRIGHT_OFFSET + Y_OFFSET] := LineList[I].Y1;

      // Bottom right
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + X_OFFSET] := X2;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Y_OFFSET] := LineList[I].Y2;

      // Bottom left
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + X_OFFSET] := X1;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + Y_OFFSET] := LineList[I].Y2;

      // Top left
      Buffer[VERTEX_TOPLEFT_OFFSET + X_OFFSET] := X1;
      Buffer[VERTEX_TOPLEFT_OFFSET + Y_OFFSET] := LineList[I].Y1;
    end

    // Diaganol line (general case)
    else
    begin
      // Snap vertices to nearest window pixel to prevent quantization artifacts
      X1 := Round(LineList[I].X1 * VertexW) * PixelW;
      X2 := Round(LineList[I].X2 * VertexW) * PixelW;
      Y1 := Round(LineList[I].Y1 * VertexH) * PixelH;
      Y2 := Round(LineList[I].Y2 * VertexH) * PixelH;

      // Calculate perpendicular unit vector
      VecX := X2 - X1;
      VecY := Y2 - Y1;
      Dist := Sqrt(VecX * VecX + VecY * VecY);
      VecX := VecX / Dist;
      VecY := VecY / Dist;
      VecPerpX := -VecY;
      VecPerpY := VecX;

      // Scale vector by desired thickness
      VecPerpX := VecPerpX * HalfLineThicknessW;
      VecPerpY := VecPerpY * HalfLineThicknessH;

      // Top right
      Buffer[VERTEX_TOPRIGHT_OFFSET + X_OFFSET] := X2 + VecPerpX;
      Buffer[VERTEX_TOPRIGHT_OFFSET + Y_OFFSET] := Y2 + VecPerpY;

      // Bottom right
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + X_OFFSET] := X2 - VecPerpX;
      Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Y_OFFSET] := Y2 - VecPerpY;

      // Bottom left
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + X_OFFSET] := X1 - VecPerpX;
      Buffer[VERTEX_BOTTOMLEFT_OFFSET + Y_OFFSET] := Y1 - VecPerpY;

      // Top left
      Buffer[VERTEX_TOPLEFT_OFFSET + X_OFFSET] := X1 + VecPerpX;
      Buffer[VERTEX_TOPLEFT_OFFSET + Y_OFFSET] := Y1 + VecPerpY;
    end;

    // Now fill in Z position and colors...
    // Top right
    Buffer[VERTEX_TOPRIGHT_OFFSET + Z_OFFSET] := LineList[I].Z;
    Buffer[VERTEX_TOPRIGHT_OFFSET + R_OFFSET] := LineList[I].ColR;
    Buffer[VERTEX_TOPRIGHT_OFFSET + G_OFFSET] := LineList[I].ColG;
    Buffer[VERTEX_TOPRIGHT_OFFSET + B_OFFSET] := LineList[I].ColB;
    Buffer[VERTEX_TOPRIGHT_OFFSET + A_OFFSET] := LineList[I].Alpha;
    Buffer[VERTEX_TOPRIGHT_OFFSET + TEXX_OFFSET] := 1;
    Buffer[VERTEX_TOPRIGHT_OFFSET + TEXY_OFFSET] := 0;

    // Bottom right
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Z_OFFSET] := LineList[I].Z;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + R_OFFSET] := LineList[I].ColR;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + G_OFFSET] := LineList[I].ColG;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + B_OFFSET] := LineList[I].ColB;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + A_OFFSET] := LineList[I].Alpha;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + TEXX_OFFSET] := 1;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + TEXY_OFFSET] := 1;

    // Bottom left
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + Z_OFFSET] := LineList[I].Z;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + R_OFFSET] := LineList[I].ColR;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + G_OFFSET] := LineList[I].ColG;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + B_OFFSET] := LineList[I].ColB;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + A_OFFSET] := LineList[I].Alpha;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + TEXX_OFFSET] := 0;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + TEXY_OFFSET] := 1;

    // Top left
    Buffer[VERTEX_TOPLEFT_OFFSET + Z_OFFSET] := LineList[I].Z;
    Buffer[VERTEX_TOPLEFT_OFFSET + R_OFFSET] := LineList[I].ColR;
    Buffer[VERTEX_TOPLEFT_OFFSET + G_OFFSET] := LineList[I].ColG;
    Buffer[VERTEX_TOPLEFT_OFFSET + B_OFFSET] := LineList[I].ColB;
    Buffer[VERTEX_TOPLEFT_OFFSET + A_OFFSET] := LineList[I].Alpha;
    Buffer[VERTEX_TOPLEFT_OFFSET + TEXX_OFFSET] := 0;
    Buffer[VERTEX_TOPLEFT_OFFSET + TEXY_OFFSET] := 0;
    Buffer := Buffer + QUAD_STRIDE;
  end;

  // Upload our vertex data to the GPU
  UploadArray(Bytes);

  // Draw elements and update VBO and EBO positions
  glDrawElements(GL_TRIANGLES, NumQuads * 6, GL_UNSIGNED_INT, PGLvoid(EBOCursor * SizeOf(GLuint)));
  VBOCursor := VBOCursor + (NumQuads * QUAD_STRIDE);
  EBOCursor := EBOCursor + (NumQuads * 6);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

procedure TRenderer_OpenGLBase.DrawParticles(Texture: TTexture; ParticleList: TParticleList);
var
  Tex: TTexture_OpenGL;
  NumQuads: GLuint;
  Buffer: PGLfloat;
  Bytes: GLuint;
  X2, Y2: single;
  I: integer;
begin
  Tex := TTexture_OpenGL(Texture);
  if (Tex.TexID = 0) then
    Exit;
  NumQuads := Length(ParticleList);
  if (NumQuads = 0) then
    Exit;

  // Setup shader
  if (SupportsVAO) then
    glBindVertexArray(MainVAO)
  else
    BindMainVertexAttrib;
  glUseProgram(MainProgram);
  if (UpdateTransformMain) then
  begin
    UploadMatrix(TransformLocationMain, ProjectionMatrix);
    UpdateTransformMain := false;
  end;

  // Map VBO to system memory
  Bytes := QUAD_STRIDE_BYTES * NumQuads;
  Buffer := GetArrayBuffer(Bytes);
  if (Buffer = nil) then
    Exit;

  // Fill in VBO mapped memory with vertex information
  glBindTexture(GL_TEXTURE_2D, Tex.TexID);
  for I := Low(ParticleList) to High(ParticleList) do
  begin

    X2 := ParticleList[I].X + ParticleList[I].W;
    Y2 := ParticleList[I].Y + ParticleList[I].H;

    // Top right
    Buffer[VERTEX_TOPRIGHT_OFFSET + X_OFFSET] := X2;
    Buffer[VERTEX_TOPRIGHT_OFFSET + Y_OFFSET] := ParticleList[I].Y;
    Buffer[VERTEX_TOPRIGHT_OFFSET + Z_OFFSET] := 0;
    Buffer[VERTEX_TOPRIGHT_OFFSET + R_OFFSET] := ParticleList[I].ColR;
    Buffer[VERTEX_TOPRIGHT_OFFSET + G_OFFSET] := ParticleList[I].ColG;
    Buffer[VERTEX_TOPRIGHT_OFFSET + B_OFFSET] := ParticleList[I].ColB;
    Buffer[VERTEX_TOPRIGHT_OFFSET + A_OFFSET] := ParticleList[I].Alpha;
    Buffer[VERTEX_TOPRIGHT_OFFSET + TEXX_OFFSET] := ParticleList[I].TexX1;
    Buffer[VERTEX_TOPRIGHT_OFFSET + TEXY_OFFSET] := ParticleList[I].TexY1;

    // Bottom right
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + X_OFFSET] := X2;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Y_OFFSET] := Y2;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + Z_OFFSET] := 0;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + R_OFFSET] := ParticleList[I].ColR;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + G_OFFSET] := ParticleList[I].ColG;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + B_OFFSET] := ParticleList[I].ColB;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + A_OFFSET] := ParticleList[I].Alpha;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + TEXX_OFFSET] := ParticleList[I].TexX2;
    Buffer[VERTEX_BOTTOMRIGHT_OFFSET + TEXY_OFFSET] := ParticleList[I].TexY1;

    // Bottom left
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + X_OFFSET] := ParticleList[I].X;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + Y_OFFSET] := Y2;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + Z_OFFSET] := 0;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + R_OFFSET] := ParticleList[I].ColR;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + G_OFFSET] := ParticleList[I].ColG;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + B_OFFSET] := ParticleList[I].ColB;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + A_OFFSET] := ParticleList[I].Alpha;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + TEXX_OFFSET] := ParticleList[I].TexX2;
    Buffer[VERTEX_BOTTOMLEFT_OFFSET + TEXY_OFFSET] := ParticleList[I].TexY2;

    // Top left
    Buffer[VERTEX_TOPLEFT_OFFSET + X_OFFSET] := ParticleList[I].X;
    Buffer[VERTEX_TOPLEFT_OFFSET + Y_OFFSET] := ParticleList[I].Y;
    Buffer[VERTEX_TOPLEFT_OFFSET + Z_OFFSET] := 0;
    Buffer[VERTEX_TOPLEFT_OFFSET + R_OFFSET] := ParticleList[I].ColR;
    Buffer[VERTEX_TOPLEFT_OFFSET + G_OFFSET] := ParticleList[I].ColG;
    Buffer[VERTEX_TOPLEFT_OFFSET + B_OFFSET] := ParticleList[I].ColB;
    Buffer[VERTEX_TOPLEFT_OFFSET + A_OFFSET] := ParticleList[I].Alpha;
    Buffer[VERTEX_TOPLEFT_OFFSET + TEXX_OFFSET] := ParticleList[I].TexX1;
    Buffer[VERTEX_TOPLEFT_OFFSET + TEXY_OFFSET] := ParticleList[I].TexY2;
    Buffer := Buffer + QUAD_STRIDE;
  end;

  // Upload our vertex data to the GPU
  UploadArray(Bytes);

  // Draw elements and update VBO and EBO positions
  glDrawElements(GL_TRIANGLES, NumQuads * 6, GL_UNSIGNED_INT, PGLvoid(EBOCursor * SizeOf(GLuint)));
  VBOCursor := VBOCursor + (NumQuads * 4 * VERTEX_STRIDE);
  EBOCursor := EBOCursor + (NumQuads * 6);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

// Line strip procedure for oscilloscope
procedure TRenderer_OpenGLBase.DrawLineStrip(PointList: TPointList; ScaleX, ScaleY, TranslateX, TranslateY, ColR, ColG, ColB, Alpha: single);
var
  Transform: Tmatrix4_single;
  NumPoints, EquivalentQuads: integer;
  Buffer: PGLfloat;
  Bytes: GLuint;
begin
  NumPoints := Length(PointList);
  if (NumPoints = 0) then
    Exit;

  // Setup shader
  if (SupportsVAO) then
    glBindVertexArray(LineStripVAO)
  else
    BindLineStripVertexAttrib;
  glUseProgram(LineStripProgram);

  // Use combination scale/translation matrix for model matrix (scale first, then translate)
  Transform.init_identity;
  Transform.data[0,0] := ScaleX;
  Transform.data[0,3] := TranslateX;
  Transform.data[1,1] := ScaleY;
  Transform.data[1,3] := TranslateY;
  Transform := ProjectionMatrix * Transform;
  UploadMatrix(TransformLocationLineStrip, Transform);

  // Set colors
  glUniform4f(ColorLocationLineStrip, ColR, ColG, ColB, Alpha);

  // Map VBO to system memory
  Bytes := 2 * SizeOf(GLfloat) * NumPoints;
  Buffer := GetArrayBuffer(Bytes);
  if (Buffer = nil) then
    Exit;

  // Because our list of points is already in the correct data format, we can just directly copy
  // it into the mapped VBO without further modification
  Move(PointList[0], Buffer[0], NumPoints * SizeOf(TPoint));

  // Upload our vertex data to the GPU
  UploadArray(Bytes);

  // Draw elements
  glDrawArrays(GL_LINE_STRIP, VBOCursor div 2, NumPoints);

  // We didn't draw quads, but the VBO is optimized for drawing quads. So we
  // calculate the equivalent quad sizes for the amount of bytes we used
  // and update the VBO and EBO positions accordingly
  EquivalentQuads := Bytes div QUAD_STRIDE_BYTES;
  VBOCursor := VBOCursor + (EquivalentQuads * QUAD_STRIDE);
  EBOCursor := EBOCursor + (EquivalentQuads * 6);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

function TRenderer_OpenGLBase.BeginTextureCapture(Texture: TTexture; Width, Height: integer): boolean;
var PreviousRenderbuffer: GLint;
begin
  Result := false;
  if not SupportsFBO then Exit;
  glGetIntegerv(GL_FRAMEBUFFER_BINDING, @CapturePreviousFBO);
  CaptureViewport := ViewPortArray;
  CapturePreviousBlend := GetBlend;
  CaptureBlend := CapturePreviousBlend;
  glGetIntegerv(GL_BLEND_SRC_RGB, @CaptureBlendFactors[0]);
  glGetIntegerv(GL_BLEND_DST_RGB, @CaptureBlendFactors[1]);
  glGetIntegerv(GL_BLEND_SRC_ALPHA, @CaptureBlendFactors[2]);
  glGetIntegerv(GL_BLEND_DST_ALPHA, @CaptureBlendFactors[3]);
  if CaptureFBO = 0 then glGenFramebuffers(1, @CaptureFBO);
  if CaptureDepth = 0 then glGenRenderbuffers(1, @CaptureDepth);
  glBindFramebuffer(GL_FRAMEBUFFER, CaptureFBO);
  glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D,
    TTexture_OpenGL(Texture).TexID, 0);
  glGetIntegerv(GL_RENDERBUFFER_BINDING, @PreviousRenderbuffer);
  glBindRenderbuffer(GL_RENDERBUFFER, CaptureDepth);
  if (Width <> CaptureWidth) or (Height <> CaptureHeight) then
  begin
    glRenderbufferStorage(GL_RENDERBUFFER, GL_DEPTH_COMPONENT16, Width, Height);
    CaptureWidth := Width;
    CaptureHeight := Height;
  end;
  glFramebufferRenderbuffer(GL_FRAMEBUFFER, GL_DEPTH_ATTACHMENT, GL_RENDERBUFFER, CaptureDepth);
  glBindRenderbuffer(GL_RENDERBUFFER, PreviousRenderbuffer);
  if glCheckFramebufferStatus(GL_FRAMEBUFFER) <> GL_FRAMEBUFFER_COMPLETE then
  begin
    glBindFramebuffer(GL_FRAMEBUFFER, CapturePreviousFBO);
    Exit;
  end;
  CaptureActive := true;
  SetBlend(CaptureBlend);
  Result := true;
end;

procedure TRenderer_OpenGLBase.EndTextureCapture;
begin
  CaptureActive := false;
  glBindFramebuffer(GL_FRAMEBUFFER, CapturePreviousFBO);
  SetViewPort(CaptureViewport[0], CaptureViewport[1], CaptureViewport[2], CaptureViewport[3]);
  SetBlend(CapturePreviousBlend);
  glBlendFuncSeparate(CaptureBlendFactors[0], CaptureBlendFactors[1],
      CaptureBlendFactors[2], CaptureBlendFactors[3]);
end;

procedure TRenderer_OpenGLBase.SetPremultipliedAlpha(Enabled: boolean);
begin
  if Enabled then glBlendFunc(GL_ONE, GL_ONE_MINUS_SRC_ALPHA)
  else glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
end;

procedure TRenderer_OpenGLBase.SetBlend(Enabled: boolean);
begin
  if CaptureActive then
  begin
    CaptureBlend := Enabled;
    glEnable(GL_BLEND);
    if Enabled then
      glBlendFuncSeparate(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA, GL_ONE, GL_ONE_MINUS_SRC_ALPHA)
    else
      // Unblended draws replace the pixel, but still store premultiplied RGB.
      glBlendFuncSeparate(GL_SRC_ALPHA, GL_ZERO, GL_ONE, GL_ZERO);
    Exit;
  end;
  if (Enabled) then
    glEnable(GL_BLEND)
  else
    glDisable(GL_BLEND);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

function TRenderer_OpenGLBase.GetBlend(): boolean;
begin
  if CaptureActive then Result := CaptureBlend
  else Result := glIsEnabled(GL_BLEND) = GL_TRUE;
end;

function TRenderer_OpenGLBase.LoadTexture(Data: PByte; W, H: integer; const Identifier: IPath; Typ: TTextureType; UseMipmaps: boolean): TTexture;
begin
  if (UseMipmaps and (not SupportsMipMap)) then
    UseMipmaps := false;
  if (Typ = TEXTURE_TYPE_TRANSPARENT) or (Typ = TEXTURE_TYPE_COLORIZED) then
    Result := TTexture_OpenGL.Create(Data, W, H, Identifier, GL_RGBA, 4, GL_CLAMP_TO_EDGE, UseMipmaps)
  else // TEXTURE_TYPE_PLAIN
    Result := TTexture_OpenGL.Create(Data, W, H, Identifier, GL_RGB, 4, GL_CLAMP_TO_EDGE, UseMipmaps);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

// Special loading function for glyphs. The source data is a 1 byte per pixel alpha map. We
// store this in the red channel, and later assign it to alpha in the fragment shader
function TRenderer_OpenGLBase.LoadGlyph(Data: PByte; W, H: integer): TTexture;
begin
  Result := TTexture_OpenGL.Create(Data, W, H, PATH_NONE, GlyphTextureFormat, 1, GL_CLAMP_TO_EDGE, false);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

function TRenderer_OpenGLBase.CreateEmptyTexture(const Identifier: IPath): TTexture;
begin
  Result := TTexture_OpenGL.Create(Identifier);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

function TRenderer_OpenGLBase.CreateRenderTarget(Width, Height: integer): TRenderTarget;
begin
  Result := nil;
  if not SupportsRenderTargets or (Width < 1) or (Height < 1) or
    (Width > MaxTextureSize) or (Height > MaxTextureSize) or
    not Assigned(glGenFramebuffers) or not Assigned(glBindFramebuffer) or
    not Assigned(glBindRenderbuffer) or
    not Assigned(glFramebufferTexture2D) or not Assigned(glCheckFramebufferStatus) or
    not Assigned(glDeleteFramebuffers) then
    Exit;
  try
    Result := TRenderTarget_OpenGL.Create(Self, Width, Height);
  except
    on E: Exception do
      Log.LogError(E.Message, 'TRenderer_OpenGLBase.CreateRenderTarget');
  end;
end;

procedure TRenderer_OpenGLBase.SetDepthTest(Enabled: boolean);
begin
  if (Enabled) then
    glEnable(GL_DEPTH_TEST)
  else
    glDisable(GL_DEPTH_TEST);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

function TRenderer_OpenGLBase.GetDepthTest(): boolean;
begin
  Result := glIsEnabled(GL_DEPTH_TEST) = GL_TRUE;
end;

procedure TRenderer_OpenGLBase.SetScissorRect(X, Y: integer; W, H: cardinal);
begin
  glScissor(X, Y, W, H);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

procedure TRenderer_OpenGLBase.SetScissorTest(Scissor: boolean);
begin
  if (Scissor) then
    glEnable(GL_SCISSOR_TEST)
  else
    glDisable(GL_SCISSOR_TEST);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

function TRenderer_OpenGLBase.GetScissorTest(): boolean;
begin
  Result := glIsEnabled(GL_SCISSOR_TEST) = GL_TRUE;
end;

// The equations for the orthographic projection matrix can be easily found online, e.g. in the Khronos documentation
// for the glOrtho() function
procedure TRenderer_OpenGLBase.SetOrthographicProjection(Left, Right, Bottom, Top, NearVal, FarVal: single);
begin
  ProjectionMatrix.init_zero;
  ProjectionMatrix.data[0,0] := 2 / (Right - Left);
  ProjectionMatrix.data[0,3] := -1 * ((Right + Left) / (Right - Left));
  ProjectionMatrix.data[1,1] := 2 / (Top - Bottom);
  ProjectionMatrix.data[1,3] := -1 * ((Top + Bottom) / (Top - Bottom));
  ProjectionMatrix.data[2,2] := -2 / (FarVal - NearVal);
  ProjectionMatrix.data[2,3] := -1 * ((FarVal + NearVal) / (FarVal - NearVal));
  ProjectionMatrix.data[3,3] := 1;
  UpdateTransformationMatrix;
end;

procedure TRenderer_OpenGLBase.SetViewPort(x, y: integer; width, height: cardinal);
begin
  fViewportX := x;
  glViewPort(x, y, width, height);
  ViewPortArray[0] := x;
  ViewPortArray[1] := y;
  ViewPortArray[2] := width;
  ViewPortArray[3] := height;
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

procedure TRenderer_OpenGLBase.SetVSync(Enabled: boolean);
begin
  if (Enabled) then
    SDL_GL_SetSwapInterval(1)
  else
    SDL_GL_SetSwapInterval(0);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

function TRenderer_OpenGLBase.GetVSync(): boolean;
begin
  Result := SDL_GL_GetSwapInterval() = 1;
end;

procedure TRenderer_OpenGLBase.SwapBuffers();
begin
  SDL_GL_SwapWindow(SDL_GL_GetCurrentWindow);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

function TRenderer_OpenGLBase.GetError(): boolean;
begin
  ErrorCode := glGetError();
  Result := ErrorCode <> GL_NO_ERROR;
end;

function TRenderer_OpenGLBase.GetErrorCode(): integer;
begin
  Result := Integer(ErrorCode);
  ErrorCode := GL_NO_ERROR;
end;

procedure TRenderer_OpenGLBase.SetClearColor(R, G, B, A: single);
begin
  glClearColor(R, G, B, A);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

procedure TRenderer_OpenGLBase.ClearFrameBuffer(Buffers: cardinal);
var
  GLBuffers: cardinal;
begin
  GLBuffers := 0;
  if ((Buffers and CLEAR_COLOR) <> 0) then
    GLBuffers := GLBuffers or GL_COLOR_BUFFER_BIT;
  if ((Buffers and CLEAR_DEPTH) <> 0) then
    GLBuffers := GLBuffers or GL_DEPTH_BUFFER_BIT;
  glClear(GLBuffers);
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

{
 * The text cliping works by setting the edge of the orthographic projection matrix to the X boundary, and
 * adjusting the viewport so that it aligns to the correct pixel boundary. To prevent quantization artifacts,
 * we calculate the window (pixel) coordinate of X, then recalculate X in vertex space based on that window coordinate
}
procedure TRenderer_OpenGLBase.SetTextClipBoundary(X: single; Direction: ClippingDirection);
var
  WindowBoundary: integer; // X converted to window coordinate
  NewX: single; // Recaculated vertex from window coordinate
begin
  WindowBoundary := Round(X * VertexW);
  NewX := (WindowBoundary * PixelW);
  WindowBoundary := WindowBoundary + ViewPortArray[0];

  // Partial update of the projection matrix based on the values that are actually changing
  // see SetOrthographicProjection() function for equations
  if (Direction = cdLeft) then
  begin
    ProjectionMatrix.data[0,0] := 2 / (RenderW - NewX);
    ProjectionMatrix.data[0,3] := -1 * ((RenderW + NewX) / (RenderW - NewX));
    glViewport(WindowBoundary, ViewPortArray[1], ViewPortArray[0] + ViewPortArray[2] - WindowBoundary, ViewPortArray[3]);
  end
  else
  begin
    ProjectionMatrix.data[0,0] := 2 / NewX;
    ProjectionMatrix.data[0,3] := -1;
    glViewPort(ViewPortArray[0], ViewPortArray[1], WindowBoundary - ViewPortArray[0], ViewPortArray[3]);
  end;
  UpdateTransformText := true;
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

procedure TRenderer_OpenGLBase.SetClipText(Enabled: boolean);
begin
  if (Enabled) then
    OldProjectionMatrix := ProjectionMatrix
  else
  begin
    ProjectionMatrix := OldProjectionMatrix;
    SetViewPort(ViewPortArray[0], ViewPortArray[1], ViewPortArray[2], ViewPortArray[3]);
    UpdateTransformText := true;
  end;
  {$IFDEF DEBUG_MODE}
  RaiseExceptionIfError;
  {$ENDIF};
end;

// Reset various OpenGL state variables after ProjectM renders a frame, otherwise we get very odd glitches
procedure TRenderer_OpenGLBase.ResetState();
begin
  inherited;
  SetViewPort(ViewPortArray[0], ViewPortArray[1], ViewPortArray[2], ViewPortArray[3]);
  glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
  glDepthFunc(GL_LEQUAL);
  SetDepthRange(0, 10);
  if (SupportsFBO) then
    glBindFramebuffer(GL_FRAMEBUFFER, 0);
end;

// Return framebuffer data, used for screenshot function. Caller is responsible for freeing return value
function TRenderer_OpenGLBase.GetFrameBufferData(out RowSize: integer): PByte;
var
  Align: integer;
begin
  // we must take the row-alignment (4byte by default) into account
  glGetIntegerv(GL_PACK_ALIGNMENT, @Align);
  // calc aligned row-size
  RowSize := ((ScreenW*3 + (Align-1)) div Align) * Align;

  GetMem(Result, RowSize * ScreenH);
  glReadPixels(0, 0, ScreenW, ScreenH, GL_RGB, GL_UNSIGNED_BYTE, Result);
end;

{$IFDEF DEBUG_MODE}
procedure TRenderer_OpenGLBase.RaiseExceptionIfError();
var
  ErrCode: GLenum;
begin
  ErrCode := glGetError();
  if (ErrCode <> GL_NO_ERROR) then
    raise Exception.Create('OpenGL error: ' + IntToStr(Integer(ErrCode)));
end;
{$ENDIF}

constructor TRenderer_OpenGL3.Create(glcontext: TSDL_GLContext; MajorVersion, MinorVersion: integer);
begin
  inherited Create(glcontext, MajorVersion, MinorVersion);
end;

procedure TRenderer_OpenGL3.SetDepthRange(NearVal, FarVal: single);
begin
  glDepthRange(NearVal, FarVal);
end;

procedure TRenderer_OpenGL3.CheckVersion();
begin
  if (MajorVersion < 3) then
    raise Exception.Create('Could not initialize OpenGL 3.0 or later');
  Log.LogInfo('Using Modern OpenGL renderer', 'TRenderer_OpenGL3.CheckVersion');
  SupportsVAO := true;
  SupportsFBO := true;
  SupportsRenderTargets := true;
  SupportsMappedBuffer := true;
  {$IFDEF MSWINDOWS}
  // Intel's Windows driver can spend most of a frame synchronizing each
  // map/unmap. Use the existing upload path on the active Intel context.
  if Pos('INTEL', UpperCase(string(glGetString(GL_VENDOR)))) > 0 then
  begin
    SupportsMappedBuffer := false;
    Log.LogInfo('Using glBufferSubData for Intel Windows driver',
      'TRenderer_OpenGL3.CheckVersion');
  end;
  {$ENDIF}
  SupportsMipMap := true;
  GlyphTextureFormat := GL_RED;
  if ((MajorVersion > 3) or ((MajorVersion = 3) and (MinorVersion >= 3))) then
    fSupportsProjectM := true;
end;

procedure TRenderer_OpenGL3.GetShaderSource(out MainVertex, MainFragment, TextFragment, LineStripVertex, LineStripFragment: string);
var
  Header: string;
  function GetVertexShader(const ShaderSource: string): string;
  begin
    Result := Header + ShaderSource;
    Result := StringReplace(Result, '[VTX_IN]', 'in', [rfReplaceAll]);
    Result := StringReplace(Result, '[VTX_OUT]', 'out', [rfReplaceAll]);
  end;
  function GetFragmentShader(const ShaderSource: string): string;
  begin
    Result := Header + ShaderSource;
    Result := StringReplace(Result, '[FRAG_IN]', 'in', [rfReplaceAll]);
    Result := StringReplace(Result, '[FRAG_OUT_DECL]', 'out vec4 [FRAG_OUT];', [rfReplaceAll]);
    Result := StringReplace(Result, '[FRAG_OUT]', 'out_col', [rfReplaceAll]);
    Result := StringReplace(Result, '[TEXTURE_FUNC]', 'texture', [rfReplaceAll]);
  end;
begin
  if ((MajorVersion > 3) or ((MajorVersion = 3) and (MinorVersion >= 2))) then
    Header := GLSL_CORE_HEADER
  else
    Header := GLSL_COMPAT_HEADER;

  MainVertex := GetVertexShader(MAIN_VERTEX_SHADER_SOURCE);
  MainFragment := GetFragmentShader(MAIN_FRAGMENT_SHADER_SOURCE);
  TextFragment := GetFragmentShader(TEXT_FRAGMENT_SHADER_SOURCE);
  LineStripVertex := GetVertexShader(LINE_STRIP_VERTEX_SHADER_SOURCE);
  LineStripFragment := GetFragmentShader(LINE_STRIP_FRAGMENT_SHADER_SOURCE);
end;

constructor TRenderer_OpenGLES.Create(glcontext: TSDL_GLContext; MajorVersion, MinorVersion: integer);
begin
  inherited Create(glcontext, MajorVersion, MinorVersion);
end;

procedure TRenderer_OpenGLES.SetDepthRange(NearVal, FarVal: single);
begin
  if not Assigned(glDepthRangef) then
    raise Exception.Create('OpenGL ES does not provide glDepthRangef');
  glDepthRangef(NearVal, FarVal);
end;

procedure TRenderer_OpenGLES.CheckVersion();
var
  Extensions: string;
  GL_OES_vertex_array_object: boolean;
  GL_OES_element_index_uint: boolean;
  GL_EXT_texture_rg: boolean;
  GL_OES_texture_npot: boolean;
begin
  if (MajorVersion < 2) then
    raise Exception.Create('Could not initialize OpenGL ES 2.0 or later');
  Log.LogInfo('Using OpenGL ES renderer', 'TRenderer_OpenGLES.CheckVersion');
  if (MajorVersion >= 3) then
  begin
    SupportsVAO := true;
    fSupportsProjectM := true;
    SupportsMappedBuffer := true;
    SupportsMipMap := true;
    GlyphTextureFormat := GL_RED;
  end
  else
  begin
    Extensions := Int_GetExtensionString;
    GL_OES_element_index_uint := Int_CheckExtension(Extensions, 'GL_OES_element_index_uint');
    if (not GL_OES_element_index_uint) then
      raise Exception.Create('OpenGL ES driver does not support the required GL_OES_element_index_uint extension');
    GL_OES_vertex_array_object := Int_CheckExtension(Extensions, 'GL_OES_vertex_array_object');
    if (GL_OES_vertex_array_object) then
      SupportsVAO := true;
    GL_EXT_texture_rg := Int_CheckExtension(Extensions, 'GL_EXT_texture_rg');
    if (GL_EXT_texture_rg) then
      GlyphTextureFormat := GL_RED
    else
      GlyphTextureFormat := GL_LUMINANCE;
    GL_OES_texture_npot := Int_CheckExtension(Extensions, 'GL_OES_texture_npot');
    if (GL_OES_texture_npot) then
      SupportsMipMap := true
    else
      Log.LogInfo('OpenGL ES driver does not support mipmapping for NPOT textures. Mipmapping will be disabled', 'TRenderer_OpenGLES.CheckVersion');
  end;
  SupportsFBO := true;
  SupportsRenderTargets := true;
end;

procedure TRenderer_OpenGLES.GetShaderSource(out MainVertex, MainFragment, TextFragment, LineStripVertex, LineStripFragment: string);
  function GetVertexShader(const ShaderSource: string): string;
  begin
    Result := StringReplace(ShaderSource, '[VTX_IN]', 'attribute', [rfReplaceAll]);
    Result := StringReplace(Result, '[VTX_OUT]', 'varying', [rfReplaceAll]);
  end;
  function GetFragmentShader(const ShaderSource: string): string;
  begin
    Result := ES_PRECISION_SPECIFIER + ShaderSource;
    Result := StringReplace(Result, '[FRAG_IN]', 'varying', [rfReplaceAll]);
    Result := StringReplace(Result, '[FRAG_OUT_DECL]', '', [rfReplaceAll]);
    Result := StringReplace(Result, '[FRAG_OUT]', 'gl_FragColor', [rfReplaceAll]);
    Result := StringReplace(Result, '[TEXTURE_FUNC]', 'texture2D', [rfReplaceAll]);
  end;
begin
  MainVertex := GetVertexShader(MAIN_VERTEX_SHADER_SOURCE);
  MainFragment := GetFragmentShader(MAIN_FRAGMENT_SHADER_SOURCE);
  TextFragment := GetFragmentShader(TEXT_FRAGMENT_SHADER_SOURCE);
  LineStripVertex := GetVertexShader(LINE_STRIP_VERTEX_SHADER_SOURCE);
  LineStripFragment := GetFragmentShader(LINE_STRIP_FRAGMENT_SHADER_SOURCE);
end;

constructor TRenderer_OpenGL2.Create(glcontext: TSDL_GLContext; MajorVersion, MinorVersion: integer);
begin
  inherited Create(glcontext, MajorVersion, MinorVersion);
end;

procedure TRenderer_OpenGL2.SetDepthRange(NearVal, FarVal: single);
begin
  glDepthRange(NearVal, FarVal);
end;

procedure TRenderer_OpenGL2.CheckVersion();
var
  Extensions: string;
begin
  if (MajorVersion < 2) then
    raise Exception.Create('Could not initialize OpenGL 2.0 or later');
  Log.LogInfo('Using Legacy OpenGL renderer', 'TRenderer_OpenGL2.CheckVersion');
  Extensions := Int_GetExtensionString;
  GL_ARB_vertex_array_object := Int_CheckExtension(Extensions, 'GL_ARB_vertex_array_object');
  if (GL_ARB_vertex_array_object) then
    SupportsVAO := true;
  GL_ARB_map_buffer_range := Int_CheckExtension(Extensions, 'GL_ARB_map_buffer_range');
  if (GL_ARB_map_buffer_range) then
    SupportsMappedBuffer := true;
  SupportsMipMap := true;
  fSupportsProjectM := false;
  SupportsFBO := false;
  // MPV targets must not enable the legacy renderer's menu-fade captures.
  SupportsRenderTargets := Int_CheckExtension(Extensions, 'GL_ARB_framebuffer_object');
  GlyphTextureFormat := GL_LUMINANCE;
end;

procedure TRenderer_OpenGL2.GetShaderSource(out MainVertex, MainFragment, TextFragment, LineStripVertex, LineStripFragment: string);
  function GetVertexShader(const ShaderSource: string): string;
  begin
    Result := GLSL_LEGACY_HEADER + ShaderSource;
    Result := StringReplace(Result, '[VTX_IN]', 'attribute', [rfReplaceAll]);
    Result := StringReplace(Result, '[VTX_OUT]', 'varying', [rfReplaceAll]);
  end;
  function GetFragmentShader(const ShaderSource: string): string;
  begin
    Result := GLSL_LEGACY_HEADER + ShaderSource;
    Result := StringReplace(Result, '[FRAG_IN]', 'varying', [rfReplaceAll]);
    Result := StringReplace(Result, '[FRAG_OUT_DECL]', '', [rfReplaceAll]);
    Result := StringReplace(Result, '[FRAG_OUT]', 'gl_FragColor', [rfReplaceAll]);
    Result := StringReplace(Result, '[TEXTURE_FUNC]', 'texture2D', [rfReplaceAll]);
  end;
begin
  MainVertex := GetVertexShader(MAIN_VERTEX_SHADER_SOURCE);
  MainFragment := GetFragmentShader(MAIN_FRAGMENT_SHADER_SOURCE);
  TextFragment := GetFragmentShader(TEXT_FRAGMENT_SHADER_SOURCE);
  LineStripVertex := GetVertexShader(LINE_STRIP_VERTEX_SHADER_SOURCE);
  LineStripFragment := GetFragmentShader(LINE_STRIP_FRAGMENT_SHADER_SOURCE);
end;

end.
