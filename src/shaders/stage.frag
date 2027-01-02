in vec2 uv;
out vec4 out_color;
uniform sampler2D mood;       // four light colors, they follow the cover
uniform float time;
uniform float beat;           // bass, 0..1
uniform float level;          // volume, 0..1
uniform float bands[16];
uniform float aspect;
uniform float calm;           // 0 = full show, 1 = calm menus
uniform int kind;             // 0 = stage, 1 = light above a video
float hash(vec2 q) { return fract(sin(dot(q, vec2(12.9898, 78.233))) * 43758.5453); }
float noise(vec2 q)
{
  vec2 i = floor(q), f = fract(q); f = f * f * (3.0 - 2.0 * f);
  return mix(mix(hash(i), hash(i + vec2(1, 0)), f.x), mix(hash(i + vec2(0, 1)), hash(i + vec2(1, 1)), f.x), f.y);
}
float fbm(vec2 q) { return noise(q) * 0.55 + noise(q * 2.1 + 7.0) * 0.28 + noise(q * 4.3 + 3.0) * 0.17; }
vec3 tone(float i) { return texture(mood, vec2((mod(i, 4.0) + 0.5) / 4.0, 0.5)).rgb; }

vec3 beams(vec2 q, float haze)
{
  vec3 c = vec3(0.0);
  float power = mix(0.66 + 0.80 * beat, 0.62 + 0.12 * beat, calm);
  for (int i = 0; i < 8; i++)
  {
    float k = float(i);
    vec2 o = vec2((k - 3.5) / 3.5 * aspect * 0.52, 1.08);
    float swing = sin(time * (0.23 + 0.05 * mod(k, 3.0)) + k * 1.7) * mix(0.42, 0.20, calm) - o.x * 0.30;
    vec2 v = q - o;
    float down = -v.y;
    float off = v.x - swing * down;
    float wide = 0.012 + 0.085 * down;
    float m = exp(-off * off / (wide * wide)) + 0.35 * exp(-off * off / (wide * wide * 0.12));
    float fall = exp(-down * 1.25) * smoothstep(0.0, 0.05, down);
    c += tone(k) * m * fall * haze * power;
    float lens = length(v * vec2(1.0, 1.4));
    c += (tone(k) + 0.25) * 0.0016 / (lens * lens + 0.0011) * power * 0.55;
  }
  return c;
}

void main()
{
  vec2 q = vec2((uv.x - 0.5) * aspect, uv.y);
  if (kind == 1)                                              // light at the edges, the center stays clear
  {
    float side = pow(abs(uv.x - 0.5) * 2.0, 3.5);
    float wave = 0.55 + 0.45 * noise(vec2(uv.y * 3.0 + time * 0.5 * sign(uv.x - 0.5), time * 0.4));
    vec3 l = mix(tone(0.0), tone(1.0), uv.y) * step(uv.x, 0.5) + mix(tone(2.0), tone(3.0), uv.y) * step(0.5, uv.x);
    float a = side * wave * (0.10 + 0.62 * beat + 0.2 * level);
    out_color = vec4(l * 1.2 * a, 1.0);
    return;
  }
  float horizon = 0.235;
  vec3 deep = mix(vec3(0.010, 0.022, 0.034), tone(1.0) * 0.10, 0.55);
  vec2 w = q;
  float ground = 0.0;
  if (uv.y < horizon)
  {
    ground = (horizon - uv.y) / horizon;
    w.y = horizon + (horizon - uv.y) * 1.55;
    w.x += (noise(vec2(q.x * 26.0 / (0.25 + ground), ground * 40.0)) - 0.5) * 0.030 * ground;
  }
  float haze = 0.50 + 0.75 * fbm(vec2(w.x * 1.5 + time * 0.05, w.y * 1.8 - time * 0.035));
  vec3 c = deep * (0.7 + 0.9 * haze);
  c += (tone(0.0) * 0.6 + tone(2.0) * 0.5) * 0.16 * exp(-pow((w.y - horizon) * 3.4, 2.0)) * (0.8 + 0.9 * level);

  // LED wall: light dots show the spectrum of the music
  vec2 cell = vec2(w.x * 38.0, (w.y - horizon) * 38.0);
  vec2 id = floor(cell);
  vec2 f = fract(cell) - 0.5;
  float col = abs(id.x + 0.5) / (aspect * 19.0) * 15.0;
  int bi = int(clamp(col, 0.0, 15.0));
  float idle = 0.17 + 0.12 * sin(id.x * 0.33 + time * 0.7) * sin(id.x * 0.11 - time * 0.4);
  float h = max(bands[bi], idle) * 20.0;
  float lit = smoothstep(h + 0.8, h - 0.8, id.y);
  float dot_ = smoothstep(0.34, 0.16, length(f));
  float rnd = hash(id);
  vec3 led = mix(tone(0.0), tone(2.0), clamp(id.y / 17.0, 0.0, 1.0));
  c += led * dot_ * (0.035 + lit * mix(0.80, 0.34, calm) * (0.7 + 0.3 * rnd) + 0.16 * step(0.985, hash(id + floor(time * 1.5)))) * smoothstep(24.0, 12.0, id.y) * step(0.0, id.y);

  c += beams(w, haze);
  if (uv.y < horizon)
  {
    float gl = exp(-ground * 1.7);
    c = c * (0.16 + 0.42 * gl) + deep * 0.35;
    for (int i = 0; i < 4; i++)                               // light cones on the floor
    {
      float k = float(i);
      vec2 o = vec2(sin(time * (0.21 + 0.06 * k) + k * 2.1) * aspect * 0.38, 0.45);
      vec2 v = vec2((q.x - o.x) / (0.24 + 0.18 * ground), (ground - o.y) * 1.7);
      c += tone(k) * 0.20 * exp(-dot(v, v) * 3.0) * (0.55 + 0.8 * beat);
    }
  }
  // dust in the light
  for (int i = 0; i < 3; i++)
  {
    float k = float(i);
    float s = 9.0 - 2.5 * k;
    vec2 g = q * s + vec2(time * (0.05 + 0.03 * k), -time * (0.10 + 0.04 * k)) + k * 13.0;
    vec2 gi = floor(g);
    vec2 o = vec2(hash(gi), hash(gi + 5.0)) * 0.7 + 0.15;
    float dd = length(fract(g) - o);
    float sz = 0.012 + 0.035 * hash(gi + 9.0) * (k + 0.4);
    float tw = 0.5 + 0.5 * sin(time * (0.8 + hash(gi)) + hash(gi) * 6.28);
    c += (tone(floor(hash(gi + 2.0) * 4.0)) + 0.15) * smoothstep(sz, sz * 0.35, dd) * tw * (0.42 - 0.13 * k) * step(0.45, hash(gi + 3.0));
  }
  vec2 v = uv - vec2(0.5, 0.45);
  c *= 1.0 - 0.85 * dot(v, v);
  c = c / (1.0 + 0.55 * c);                                   // soft lights
  c += (hash(gl_FragCoord.xy + fract(time)) - 0.5) / 200.0;
  out_color = vec4(c, 1.0);
}
