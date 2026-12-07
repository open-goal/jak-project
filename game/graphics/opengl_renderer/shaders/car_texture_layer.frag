#version 410 core

uniform sampler2D tex_T0;
uniform vec4 rgba;
uniform float alpha_scale;

in vec2 tex_coord;
out vec4 color;

void main() {
  color = texture(tex_T0, tex_coord) * rgba;
  color.a *= alpha_scale;
}
