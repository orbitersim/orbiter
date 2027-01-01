#version 450

// ==============================================================
// Billboard.vert
// Billboard quad vertex shader (used by VkVStar solar disc)
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

layout(push_constant) uniform BillboardPushConstants {
	mat4 mWVP;
	vec4 vColor;
} pc;

layout(location = 0) in vec3 inPos;
layout(location = 1) in vec3 inUV;

layout(location = 0) out vec2 vUV;

void main()
{
	gl_Position = pc.mWVP * vec4(inPos, 1.0);
	vUV = inUV.xy;
}
