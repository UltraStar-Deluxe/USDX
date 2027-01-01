in vec3 pos;
in vec4 color;
in vec2 tex_coords;
out vec2 uv;
void main() { uv = tex_coords; gl_Position = vec4(tex_coords * 2.0 - 1.0, 0.0, 1.0) + 0.0 * color + 0.0 * vec4(pos, 0.0); }
