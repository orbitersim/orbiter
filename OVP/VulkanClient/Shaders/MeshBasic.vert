#version 450

// ==============================================================
// MeshBasic.vert
// Basic lit/textured mesh vertex shader for Phase 2 vessels
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

layout(set = 0, binding = 0) uniform MeshDrawUBO {
	mat4 mViewProj;
	mat4 mWorld;
	vec4 sunDir;      // xyz = sun->scene normalized direction, w = sun.Ambient
	vec4 sunColor;    // rgb = scaled sun color, w = sun.Transmission
	vec4 matDiffuse;  // rgba
	vec4 matAmbient;  // rgba
	vec4 matSpecular; // rgb, a = specular power
	vec4 matEmissive; // rgba
	vec4 flags;       // x = mtrlAlpha, y = textured (1/0), z = fullyLit (1/0), w = noColor (1/0)
} ubo;

layout(location = 0) in vec3 inPos;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec3 inTangent;
layout(location = 3) in vec3 inUV;

layout(location = 0) out vec3 vToCamW;
layout(location = 1) out vec3 vNormalW;
layout(location = 2) out vec2 vUV;

void main()
{
	vec4 posW = ubo.mWorld * vec4(inPos, 1.0);
	gl_Position = ubo.mViewProj * posW;
	vToCamW = -posW.xyz;
	vNormalW = (ubo.mWorld * vec4(inNormal, 0.0)).xyz;
	vUV = inUV.xy;
}
