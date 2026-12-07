#version 410 core

out vec4 out_color;
in vec2 tex;

uniform sampler2D tex_T0;
uniform vec4 rect;
uniform vec2 pixel;
uniform vec2 blur_size;
uniform float amount;

const float PASS_WEIGHTS[4] = float[4](0.125, 0.25, 0.375, 0.5);
const float MASK_SIZE = 110.8;

void main() {
    vec2 from_center = tex * 2 - 1;
    float dist = max(abs(from_center.x), abs(from_center.y));
    vec2 dir = dist > 0 ? from_center / dist : vec2(0);

    vec3 blurred = vec3(0);
    for (int i = 0; i < 16; i++) {
        float weight = 1;
        for (int p = 0; p < 4; p++) {
            weight *= ((i >> p) & 1) != 0 ? PASS_WEIGHTS[p] : 1 - PASS_WEIGHTS[p];
        }
        vec2 uv = clamp(tex - i * pixel * dir, 0, 1);
        blurred += weight * texture(tex_T0, rect.xy + uv * rect.zw).rgb;
    }

    vec2 mask_pos = abs(tex - 0.5) * blur_size / MASK_SIZE;
    float mask = max(mask_pos.x, mask_pos.y) > 1 ? 1 : smoothstep(0.43, 1.05, length(mask_pos));

    out_color = vec4(blurred, mask * amount);
}
