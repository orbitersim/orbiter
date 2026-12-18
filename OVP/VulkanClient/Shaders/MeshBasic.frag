#version 450

// ==============================================================
// MeshBasic.frag
// Basic Blinn-Phong lit/textured mesh fragment shader for Phase 2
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

layout(set = 1, binding = 0) uniform sampler2D uTex;

layout(location = 0) in vec3 vToCamW;
layout(location = 1) in vec3 vNormalW;
layout(location = 2) in vec2 vUV;

layout(location = 0) out vec4 outColor;

vec3 SafeNormalize(vec3 v, vec3 fallback)
{
	float len2 = dot(v, v);
	return (len2 > 1e-12) ? (v * inversesqrt(len2)) : fallback;
}

void main()
{
	vec4 cDiff = (ubo.flags.y > 0.5) ? texture(uTex, vUV) : vec4(1.0);

	if (ubo.flags.z > 0.5) {
		if (ubo.flags.w > 0.5)
			cDiff.rgb = vec3(1.0);
		cDiff.rgb *= clamp(ubo.matDiffuse.rgb + ubo.matEmissive.rgb, 0.0, 1.0);
	} else {
		vec3 nrmW = SafeNormalize(vNormalW, vec3(0.0, 1.0, 0.0));
		vec3 sDir = SafeNormalize(ubo.sunDir.xyz, vec3(0.0, 0.0, 1.0));
		vec3 cSun = clamp(ubo.sunColor.rgb, 0.0, 1.0);
		float dLN = clamp(-dot(sDir, nrmW), 0.0, 1.0);

		if (ubo.flags.w > 0.5)
			cDiff.rgb = vec3(1.0);

		vec3 lit = (ubo.matDiffuse.rgb * (dLN * cSun)) +
			(ubo.matAmbient.rgb * ubo.sunDir.w) +
			ubo.matEmissive.rgb;
		cDiff.rgb *= clamp(lit, 0.0, 1.0);

		vec3 camD = SafeNormalize(vToCamW, vec3(0.0, 0.0, -1.0));
		vec3 hlfW = SafeNormalize(camD - sDir, nrmW);
		float fSun = 0.0;
		if (dLN > 0.0 && ubo.matSpecular.a >= 0.1)
			fSun = pow(clamp(dot(hlfW, nrmW), 0.0, 1.0), max(ubo.matSpecular.a, 1.0));

		cDiff.rgb += ubo.matSpecular.rgb * (fSun * cSun);
	}

	cDiff.rgb *= ubo.sunColor.w;
	cDiff.a *= ubo.flags.x;
	outColor = cDiff;
}
