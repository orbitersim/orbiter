#version 450

layout(set = 0, binding = 0) uniform PlanetDrawUBO {
	mat4 mViewProj;
	mat4 mWorld;
	vec4 vTexOff;      // Ring: x = innerRad, y = outerRad
	vec4 camPos;       // xyz = geocentric camera pos [m], w = planetRad [m]
	vec4 toSun;        // xyz = unit sun direction (world space), w = camAlt [m]
	vec4 sunColor;     // rgb = sun color/intensity, w = ambientLevel
	vec4 atmoColor;
	vec4 horizonColor;
	vec4 flags0;       // x = passMode (3=RingTech1 .tex, 4=RingTech2 1D LUT .dds)
	vec4 flags1;
	vec4 vMSc[3];
	vec4 flags2;
} ubo;

layout(set = 1, binding = 0) uniform sampler2D tDiff;

layout(location = 0) in vec2 inTexUV;
layout(location = 1) in vec3 inPosW;
layout(location = 2) in vec3 inNrmW;
layout(location = 3) in vec3 inPlGeo;
layout(location = 4) in vec3 inLocalPos;

layout(location = 0) out vec4 outColor;

void main()
{
	vec4 color;
	if (ubo.flags0.x > 3.5) {
		float r = length(inLocalPos);
		float irad = ubo.vTexOff.x;
		float orad = max(ubo.vTexOff.y, irad + 1e-4);
		if (r < irad || r > orad)
			discard;
		float u = clamp((r - irad) / (orad - irad), 0.0, 1.0);
		color = texture(tDiff, vec2(u, 0.5));
		color.a = clamp(color.r * 0.78, 0.0, 1.0);
	} else {
		color = texture(tDiff, inTexUV);
	}

	if (color.a <= 0.002)
		discard;

	vec3 nrmW = normalize(inNrmW);
	vec3 toCam = normalize(-inPosW);
	vec3 toSun = normalize(ubo.toSun.xyz);

	// Dim unlit face when camera and Sun are on opposite sides of the ring plane.
	if (dot(nrmW, toCam) * dot(nrmW, toSun) < 0.0)
		color.rgb *= 0.35;

	// Planet shadow cast onto ring plane in planet-radius coordinates.
	vec3 pUnit = inPlGeo / max(ubo.camPos.w, 1.0);
	float pLen = max(length(pUnit), 1e-5);
	float da = dot(pUnit / pLen, toSun);
	if (da < 0.0) {
		float rPerp = pLen * sqrt(max(0.0, 1.0 - da * da));
		float penumbra = smoothstep(0.985, 1.015, rPerp);
		float shadowMask = (1.0 - penumbra) * smoothstep(0.0, -0.05, da);
		color.rgb *= mix(1.0, 0.05, shadowMask);
	}

	color.rgb *= ubo.sunColor.rgb;
	outColor = vec4(clamp(color.rgb, 0.0, 1.0), color.a);
}
