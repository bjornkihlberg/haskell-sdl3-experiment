#version 450

layout(location = 0) in vec3 vertex_position;
layout(location = 1) in vec3 vertex_normal;
layout(location = 2) in vec2 vertex_uv;
layout(location = 3) in vec3 instance_position;

layout(location = 0) out vec3 fragment_normal;
layout(location = 1) out vec2 fragment_uv;

layout(set=1, binding=0) uniform constants {
  mat4 camera;
} push;

void main() {
    fragment_normal = vertex_normal;
    fragment_uv = vertex_uv;
    gl_Position = push.camera * vec4(vertex_position + instance_position, 1.0);
}
