#version 450

layout(location = 0) in vec3 vertex_normal;
layout(location = 1) in vec2 vertex_uv;

layout(location = 0) out vec4 outColor;

layout(set=2, binding=0) uniform sampler2D textureSampler;

const vec3 light_main_position = normalize(vec3(0.0, 0.0, 1.0));
const vec3 light_warm_position = normalize(vec3(0.5, -1.0, -1.0));
const vec3 light_cold_position = normalize(vec3(-0.5, 1.0, -1.0));

// https://rgbcolorpicker.com/0-1
const vec3 light_main_color = vec3(1.0, 1.0, 1.0);
const vec3 light_warm_color = vec3(1.0, 0.8, 0.4);
const vec3 light_cold_color = vec3(0.4, 0.8, 1.0);

void main() {
    const vec3 fragment_normal = normalize(vertex_normal);
    const vec3 source_color = texture(textureSampler, vertex_uv).rgb;
    const vec3 light_main = source_color * light_main_color * sin(dot(light_main_position, fragment_normal) * 0.5 + 0.5);
    const vec3 light_warm = source_color * light_warm_color * sin(dot(light_warm_position, fragment_normal) * 0.5 + 0.5);
    const vec3 light_cold = source_color * light_cold_color * sin(dot(light_cold_position, fragment_normal) * 0.5 + 0.5);
    outColor = vec4(light_main + 0.1 * light_warm + 0.1 * light_cold, 1.0);
}
