in vec2 uv;
out vec4 out_color;
uniform sampler2D tex;
uniform vec3 house[4];
uniform float mixing;      // share per frame
uniform int cover;         // 1 = take colors from the picture
void main()
{
  int i = int(clamp(floor(uv.x * 4.0), 0.0, 3.0));
  vec3 c = house[i];
  if (cover == 1)
  {
    vec3 best = vec3(0.0);
    float top = -1.0;
    for (int k = 0; k < 9; k++)                               // strongest color of the quarter of the picture
    {
      vec2 o = vec2(float(k - (k / 3) * 3), float(k / 3)) / 3.0 * 0.5 + 0.08;
      vec2 s = o + vec2(float(i - (i / 2) * 2), float(i / 2)) * 0.5;
      vec3 t = textureLod(tex, s, 4.5).rgb;
      float hi = max(t.r, max(t.g, t.b)), lo = min(t.r, min(t.g, t.b));
      float v = (hi - lo) * 1.6 + hi * 0.25;
      if (v > top) { top = v; best = t; }
    }
    float hi = max(best.r, max(best.g, best.b)), lo = min(best.r, min(best.g, best.b));
    float sat = (hi - lo) / max(hi, 0.02);
    vec3 pure = clamp((best - lo * 0.75) / max(hi - lo * 0.75, 0.02), 0.0, 1.0);
    c = mix(c, pure * 0.95, smoothstep(0.08, 0.32, sat) * smoothstep(0.04, 0.16, hi));
  }
  out_color = vec4(c, mixing);
}
