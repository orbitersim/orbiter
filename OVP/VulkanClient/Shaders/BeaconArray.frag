#version 450

// ==============================================================
// BeaconArray.frag
// Point-sprite fragment shader for runway/taxiway beacons
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

layout(set = 1, binding = 0) uniform sampler2D uTexDiff;

layout(location = 0) in vec4 vColor;
layout(location = 1) in float vDisp;

layout(location = 0) out vec4 outColor;

void main()
{
	if (vDisp <= 0.0 || vColor.a <= 0.002)
		discard;

	vec4 cTex = texture(uTexDiff, gl_PointCoord);
	float lum = max(cTex.a, max(cTex.r, max(cTex.g, cTex.b)));
	if (lum <= 0.002)
		discard;

	// Additive-compatible soft glow scaled by radial sprite alpha so day & night edges stay crisp
	vec3 rgb = cTex.rgb * vColor.rgb;
	float a = clamp(cTex.a * vColor.a, 0.0, 1.0);
	outColor = vec4(rgb * a, a);
}
