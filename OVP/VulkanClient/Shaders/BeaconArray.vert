#version 450

// ==============================================================
// BeaconArray.vert
// Directional & animated runway/taxiway point-sprite beacons
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

layout(set = 0, binding = 0) uniform MeshDrawUBO {
	mat4 mViewProj;
	mat4 mWorld;
	vec4 sunDir;      // unused
	vec4 sunColor;    // rgb = atmospheric transmission
	vec4 matDiffuse;  // unused
	vec4 matAmbient;  // unused
	vec4 matSpecular; // unused
	vec4 matEmissive; // unused
	vec4 flags;       // x = timePhase, y = pointScale, z = maxPtSize, w = rwyBrightness
} ubo;

layout(location = 0) in vec3 inPos;
layout(location = 1) in vec3 inDir;
layout(location = 2) in vec4 inParams; // x = size, y = cos(halfCone), z = on, w = off
layout(location = 3) in vec2 inLight;  // x = bright, y = falloff
layout(location = 4) in vec4 inColor;  // ARGB unpacked from B8G8R8A8_UNORM

layout(location = 0) out vec4 vColor;
layout(location = 1) out float vDisp;

void main()
{
	vec3 posW = (ubo.mWorld * vec4(inPos, 1.0)).xyz;
	float dist = length(posW);
	vec3 cposW = (dist > 1e-4) ? (posW / dist) : vec3(0.0, 1.0, 0.0);

	float dirLen2 = dot(inDir, inDir);
	vec3 dirW = (dirLen2 > 1e-8)
		? normalize((ubo.mWorld * vec4(inDir, 0.0)).xyz)
		: -cposW;

	float timePhase     = ubo.flags.x;
	float pointScale    = ubo.flags.y;
	float maxPtSize     = max(ubo.flags.z, 1.0);
	float rwyBrightness = ubo.flags.w;

	float disp = 1.0;

	// Strobe phase gate (on < 0.0 denotes continuous emission)
	if (inParams.z >= 0.0 || inParams.w < 1.0) {
		if (inParams.z <= inParams.w) {
			if (timePhase < inParams.z || timePhase > inParams.w)
				disp = 0.0;
		} else {
			if (timePhase < inParams.z && timePhase > inParams.w)
				disp = 0.0;
		}
	}

	// Cone visibility & angular falloff
	float dota = dot(-dirW, cposW);
	float angf = 1.0;
	if (dota < inParams.y) {
		disp = 0.0;
	} else if (inLight.y > 0.0 && inParams.y > -0.99) {
		angf = clamp((dota - inParams.y) / max(1.0 - inParams.y, 1e-4), 0.0, 1.0);
		angf = pow(angf, inLight.y);
	}

	// Soft distance attenuation so approach lights stay visible from far out without popping
	float att = 1.0 / (1.0 + dist * 6e-5 + dist * dist * 4e-9);
	float pxSize = (5.5 + inParams.x * pointScale / max(dist, 1.0));

	if (disp <= 0.0) {
		gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
		gl_PointSize = 0.0;
	} else {
		gl_Position = ubo.mViewProj * vec4(posW, 1.0);
		gl_PointSize = clamp(pxSize, 1.5, maxPtSize);
	}

	vec3 atmoTrans = clamp(ubo.sunColor.rgb, vec3(0.15), vec3(1.0));
	float intensity = inLight.x * rwyBrightness * angf;
	vColor = vec4(inColor.rgb * atmoTrans * intensity, inColor.a * disp * att);
	vDisp = disp;
}
