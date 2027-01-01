in vec3 pos;
in vec4 color;
in vec2 tex_coords;
uniform mat4 transform;
uniform vec4 rect;     // x, y, w, h on the 800 x 600 raster
uniform float depth;
uniform vec2 px;       // pixels per raster unit
uniform vec2 tilt;     // rotation around the vertical and the horizontal axis
uniform float grow;    // margin for shadow and glow in pixels
out vec2 p;            // position relative to the center in pixels
void main()
{
  vec2 h = rect.zw * 0.5 * px + grow;
  vec2 l = (tex_coords * 2.0 - 1.0) * h;
  p = l;
  vec3 q = vec3(l.x * cos(tilt.x), l.y * cos(tilt.y), l.x * sin(tilt.x) + l.y * sin(tilt.y));
  float w = max(0.2, 1.0 + q.z / 1100.0);
  vec2 c = rect.xy + rect.zw * 0.5;
  vec4 o = transform * vec4(c + q.xy / w / px, depth, 1.0);
  gl_Position = vec4(o.xyz * w, w) + 0.0 * color + 0.0 * vec4(pos, 0.0);
}
