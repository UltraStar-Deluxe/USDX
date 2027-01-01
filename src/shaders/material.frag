in vec2 p;
out vec4 out_color;
uniform sampler2D tex;
uniform sampler2D back;    // picture behind the surface including mipmaps
uniform vec4 view;         // part of the screen in pixels
uniform vec2 size;         // half size in pixels
uniform vec4 uvr;          // part of the picture
uniform vec4 tint;         // color and opacity
uniform vec4 fade;         // opacity at four edges: left, right, top, bottom
uniform float radius;
uniform float bevel;
uniform float blurring;
uniform float gloss;
uniform float glow;
uniform float grow;
uniform float time;
uniform float beat;

uniform float amount;      // share of the bright head of a note being sung
uniform int kind;
uniform int mirrored;
uniform int yuv;           // 0: RGB, 1: planar YUV 4:2:0, 2: NV12
uniform mat3 yuv_matrix;
uniform vec3 yuv_offset;
uniform sampler2D tex_u;
uniform sampler2D tex_v;

vec3 picture(vec2 t)
{
  if (yuv == 0) return texture(tex, t).rgb;
  vec3 c;
  c.x = texture(tex, t).r;
  c.yz = yuv == 2 ? texture(tex_u, t).UV_SWIZZLE : vec2(texture(tex_u, t).r, texture(tex_v, t).r);
  return clamp(yuv_matrix * (c - yuv_offset), 0.0, 1.0);
}

float box(vec2 q, vec2 h, float r)
{
  vec2 a = abs(q) - h + r;
  return min(max(a.x, a.y), 0.0) + length(max(a, 0.0)) - r;
}
float hash(vec2 q) { return fract(sin(dot(q, vec2(12.9898, 78.233))) * 43758.5453); }
float noise(vec2 q)
{
  vec2 i = floor(q), f = fract(q); f = f * f * (3.0 - 2.0 * f);
  return mix(mix(hash(i), hash(i + vec2(1, 0)), f.x), mix(hash(i + vec2(0, 1)), hash(i + vec2(1, 1)), f.x), f.y);
}
vec3 behind(vec2 s, float lod)
{
  vec2 t = 1.0 / view.zw;
  if (lod < 0.05) return textureLod(back, s, 0.0).rgb;
  float r = exp2(lod) * 0.9;
  vec3 c = textureLod(back, s, lod).rgb * 0.16;
  for (int i = 0; i < 6; i++)
  {
    float a = float(i) * 1.0472 + 0.4;
    vec2 o = vec2(cos(a), sin(a)) * r * t;
    c += textureLod(back, s + o, lod).rgb * 0.085 + textureLod(back, s + o * 2.1, lod).rgb * 0.055;
  }
  return c;
}
vec3 vivid(vec3 c, float s) { float l = dot(c, vec3(0.3, 0.59, 0.11)); return max(vec3(0.0), mix(vec3(l), c, s)); }

void main()
{
  vec2 q = p;
  float a = tint.a;
  if (mirrored == 1) q.y = -q.y;
  vec2 u = (q / size) * 0.5 + 0.5;
  a *= mix(fade.x, fade.y, clamp(u.x, 0.0, 1.0)) * mix(fade.z, fade.w, clamp(u.y, 0.0, 1.0));
  float r = min(radius < 0.0 ? 1e5 : radius, min(size.x, size.y));
  float d = box(q, size, r);

  if (kind == 3)                                              // shadow or glow
  {
    float s = 1.0 - smoothstep(-grow * 0.15, grow, d);
    out_color = vec4(tint.rgb, a * s * s);
    if (out_color.a < 0.004) discard;
    return;
  }
  float cover = clamp(0.5 - d, 0.0, 1.0);
  if (cover * a < 0.004) discard;

  vec2 e = vec2(1.0, 0.0);
  vec2 n = normalize(vec2(box(q + e.xy, size, r) - box(q - e.xy, size, r), box(q + e.yx, size, r) - box(q - e.yx, size, r)) + 1e-5);
  float b = clamp(-d / max(bevel, 1.0), 0.0, 1.0);
  float slope = pow(1.0 - b, 2.2);
  vec2 sn = n; if (mirrored == 1) sn.y = -sn.y;
  float up = dot(n, normalize(vec2(-0.45, -0.9)));
  float line = smoothstep(1.7, 0.2, -d);
  vec3 c;

  if (kind == 1)                                              // picture: cover, face, photo
  {
    c = picture(mix(uvr.xy, uvr.zw, clamp(u, 0.0, 1.0))) * tint.rgb;
    float sheen = smoothstep(0.62, 0.0, u.y + (u.x - 0.5) * 0.35);
    c += gloss * (0.10 * sheen + 0.45 * slope * max(up, 0.0));
    c *= 1.0 - gloss * 0.35 * slope * max(-up, 0.0);
    c += line * (0.18 + 0.5 * max(up, 0.0));
    out_color = vec4(c, a * cover);
    return;
  }

  if (kind == 6)                                              // background made of the video itself
  {
    vec2 m = mix(uvr.xy, uvr.zw, u);
    vec2 h = (uvr.zw - uvr.xy) * blurring * vec2(size.y / size.x, 1.0);
    c = vec3(0.0);
    for (int i = 0; i < 48; i++)
    {
      float w = (float(i) + 0.5) / 48.0, t = float(i) * 2.39996;
      c += picture(clamp(m + h * sqrt(w) * vec2(cos(t), sin(t)), uvr.xy, uvr.zw));
    }
    c = vivid(c / 48.0, 1.15) * tint.rgb * 0.55;
    c *= 1.0 - 0.45 * dot(u - 0.5, u - 0.5) * 2.0;
    c += (hash(gl_FragCoord.xy + time) - 0.5) / 170.0;
    out_color = vec4(c, a * cover);
    return;
  }

  vec2 s = gl_FragCoord.xy - view.xy;
  vec2 bend = vec2(sn.x, -sn.y) * slope * min(bevel * 1.5, 26.0);
  vec3 g;
  g = behind((s - bend) / view.zw, blurring);
  if (slope > 0.02)                                           // color fringe only at the edge
  {
    g.r = behind((s - bend * 1.10) / view.zw, blurring).r;
    g.b = behind((s - bend * 0.90) / view.zw, blurring).b;
  }
  g = vivid(g, 1.25);
  g /= 1.0 + 1.6 * dot(g, vec3(0.3, 0.59, 0.11));             // dim bright videos to keep text readable

  if (kind == 0 || kind == 5)                                 // glass panel, bar with fill level
  {
    float body = 0.62 + 0.38 * (1.0 - u.y);
    c = mix(g, tint.rgb * body, clamp(glow * 0.40 + 0.40, 0.0, 0.92));
    vec2 lamp = u - vec2(0.5 + 0.18 * sin(time * 0.9), 0.30);
    c += glow * (tint.rgb * 0.45 + 0.10) * exp(-5.0 * dot(lamp, lamp));
    c += tint.rgb * glow * (0.30 * exp(-3.0 * dot(u - vec2(0.5, 1.05), u - vec2(0.5, 1.05))) + 0.35 * slope);
    c += gloss * 0.075 * exp(-3.2 * u.y) * (0.6 + 0.4 * u.x);
    float sweep = u.x * 0.9 + u.y * 0.45;
    c += gloss * 0.030 * smoothstep(0.30, 0.36, sweep) * smoothstep(0.62, 0.50, sweep) * (1.0 - u.y);
    c += gloss * slope * (0.34 * pow(max(up, 0.0), 1.5) + 0.12 * pow(max(-up, 0.0), 2.0));
    c += line * (0.16 + 0.55 * pow(max(up, 0.0), 1.3) + 0.22 * pow(max(-up, 0.0), 3.0)) * (0.55 + 0.45 * gloss);
  }
  else                                                        // note capsule: 2 open, 4 sung
  {
    float y = q.y / size.y;
    float tube = sqrt(max(0.0, 1.0 - y * y));
    if (kind == 2)
    {
      vec3 full = vivid(tint.rgb, 1.35);                      // open: dark body, glowing edge
      c = mix(g * 0.35, full * (0.15 + 0.13 * tube), 0.86);
      c += full * 1.05 * smoothstep(3.4, 1.4, -d);
    }
    else
    {
      float w = noise(vec2(q.x * 0.035 - time * 1.9, y * 1.3 + time * 0.3)) * 0.6 + noise(vec2(q.x * 0.09 - time * 3.1, y * 2.5)) * 0.4;
      vec3 full = vivid(tint.rgb, 1.35);
      c = full * (0.70 + 0.85 * tube * tube) + full * w * 0.60 + vec3(0.55) * pow(tube, 10.0) * (0.35 + 0.65 * w) * (0.8 + 0.4 * beat);
      float head = exp(-max(0.0, size.x - q.x) / 16.0) * amount;
      c += head * (tint.rgb * 0.6 + 0.8);
      c += 0.55 * smoothstep(2.4, 0.8, -d);                   // bright edge
    }
    c += (kind == 2 ? 0.10 : 0.75) * smoothstep(0.17, 0.0, abs(y + 0.52)) * smoothstep(0.0, 7.0, size.x - abs(q.x) - r * 0.45) * gloss;
    if (kind == 4) c += 0.18 * smoothstep(0.22, 0.0, abs(y - 0.72)) * gloss;
    if (glow > 0.0)                                           // golden note: moving gloss
    {
      float f = fract((q.x + q.y * 0.6) / 260.0 - time * 0.45);
      c += vec3(1.0, 0.86, 0.45) * glow * (0.9 * exp(-pow((f - 0.5) * 16.0, 2.0)) + 0.18);
    }
    if (bevel < 0.0) c *= 0.72 + 0.28 * step(0.5, fract((q.x + q.y) / 15.0));   // rap: diagonal stripes
  }
  c += (hash(gl_FragCoord.xy + time) - 0.5) / 170.0;
  out_color = vec4(c, a * cover);
}
