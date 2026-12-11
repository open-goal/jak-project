#version 410 core

layout (location = 0) in int index_in;

uniform vec2 flip;

out vec2 tex;

void main() {
    vec2 corner = vec2(index_in / 2, index_in % 2);
    gl_Position = vec4(corner * 2 - 1, 0, 1);
    tex = mix(corner, 1 - corner, flip);
}
