#version 450

// ==============================================================
// MeshVessel.vert
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "Common.glsl"

layout(constant_id = 0) const bool bUseShadowMap = false;
layout(constant_id = 1) const bool bUseLocalLights = false;
layout(constant_id = 2) const uint uMtrlCount = 64;

layout(set = 0, binding = 0) uniform SceneParamsUBO
{
	structScene scene;
};

layout (push_constant) uniform PushConstants // size = 84 bytes out of 128max
{
	mat4 mWorld;
	uint matIdx;
	bool bTextured;
	bool bNoColor;
	bool bFullyLit;
	bool bCockpit;
} pc;

layout(location = 0) in vec3 inPos;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec3 inTangent;
layout(location = 3) in vec3 inUV;

layout(location = 0) out vec3 vToCamW;
layout(location = 1) out vec3 vNormalW;
layout(location = 2) out vec4 vTangentW;
layout(location = 3) out vec4 vShdH;
layout(location = 4) out vec2 vUV;

void main()
{
	vec4 posW = pc.mWorld * vec4(inPos, 1.0);
	vec4 nrmW = pc.mWorld * vec4(inNormal, 0.0);
	vec4 tanW = pc.mWorld * vec4(inTangent, 0.0);
	
	vToCamW = -posW.xyz;
	vNormalW = nrmW.xyz;
	vTangentW.xyz = tanW.xyz;
	vTangentW.w = inUV.z;

	//if (bUseShadowMap)
	//	vShdH = shd.mLVP * vec4(posW.xyz, 1.0f);
	vShdH = vec4(0);
	vUV = inUV.xy;

	gl_Position = scene.mViewProj * posW;
}
