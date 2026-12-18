#version 410 core

out vec4 out_color;

uniform sampler2D framebuffer_tex;

uniform vec2 u_tex_y;
uniform vec2 u_tex_scale;

flat in vec4 fragment_color;
in vec2 tex_coord;

void main() {
  vec4 color = fragment_color;

  // correct color
  color *= 2;

  // correct texture coordinates
  vec2 texture_coords = vec2(tex_coord.x, (1.0f - tex_coord.y) - (1 - (SCISSOR_HEIGHT / 512.0)) / 2);
  texture_coords.y = texture_coords.y * u_tex_y.x + u_tex_y.y;
  texture_coords *= u_tex_scale;

  // sample framebuffer texture
  out_color = color * texture(framebuffer_tex, texture_coords);
}
