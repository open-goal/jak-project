#version 410 core

out vec4 color;

uniform sampler2D tex_y;
uniform sampler2D tex_u;
uniform sampler2D tex_v;
uniform float alpha;

in vec2 tex;

void main() {
    float y = (texture(tex_y, tex).r - 16. / 255.) * 255. / 219.;
    float u = (texture(tex_u, tex).r - 128. / 255.) * 255. / 224.;
    float v = (texture(tex_v, tex).r - 128. / 255.) * 255. / 224.;
    // convert to rgb
    color = vec4(y + 1.402 * v, y - 0.344136 * u - 0.714136 * v, y + 1.772 * u, alpha);
}
