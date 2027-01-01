#version 450

// ==============================================================
// BaseTile.vert
// Legacy base surface tile overlay vertex shader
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
	vec4 flags;       // x = mtrlAlpha, y = textured (1/0), z = hasEmis (1/0), w = unused
} ubo;

layout(location = 0) in vec3 inPos;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec3 inTangent;
layout(location = 3) in vec3 inTex0;

layout(location = 0) out vec3 vCamW;
layout(location = 1) out vec2 vTex0;
layout(location = 2) out vec3 vNormalW;

void main()
{
	vec4 posW = ubo.mWorld * vec4(inPos, 1.0);
	vec3 nrmW = (ubo.mWorld * vec4(inNormal, 0.0)).xyz;

	gl_Position = ubo.mViewProj * posW;
	vCamW = -posW.xyz;
	vTex0 = inTex0.xy;
	vNormalW = nrmW;
}
