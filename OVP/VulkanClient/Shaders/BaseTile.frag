#version 450

// ==============================================================
// BaseTile.frag
// Legacy base surface tile overlay fragment shader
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

layout(set = 1, binding = 0) uniform sampler2D uTexDiff;
layout(set = 1, binding = 1) uniform sampler2D uTexEmis;

layout(location = 0) in vec3 vCamW;
layout(location = 1) in vec2 vTex0;
layout(location = 2) in vec3 vNormalW;

layout(location = 0) out vec4 outColor;

vec3 SafeNormalize(vec3 v, vec3 fallback)
{
	float len2 = dot(v, v);
	return (len2 > 1e-12) ? (v * inversesqrt(len2)) : fallback;
}

void main()
{
	vec3 nrmW = SafeNormalize(vNormalW, vec3(0.0, 1.0, 0.0));
	vec3 camW = SafeNormalize(vCamW, vec3(0.0, 0.0, 1.0));
	vec3 sDir = SafeNormalize(ubo.sunDir.xyz, vec3(0.0, 0.0, 1.0));

	vec4 cTex = (ubo.flags.y > 0.5) ? texture(uTexDiff, vTex0) : vec4(1.0);
	vec3 r = reflect(sDir, nrmW);
	float d = clamp(-dot(sDir, nrmW), 0.0, 1.0);
	float specDot = clamp(dot(r, camW), 0.0, 1.0);
	float s = (d > 0.0 && specDot > 0.0) ? pow(specDot, 20.0) * (1.0 - cTex.a) : 0.0;

	vec3 cSun = clamp(ubo.sunColor.rgb, 0.0, 1.0);
	vec3 clr = cTex.rgb * clamp(d * cSun + s * cSun + vec3(ubo.sunDir.w), 0.0, 1.0);

	if (ubo.flags.z > 0.5)
		clr += texture(uTexEmis, vTex0).rgb;

	outColor = vec4(clr * ubo.sunColor.w, cTex.a);
}
