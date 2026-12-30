#version 450

layout(set = 0, binding = 0) uniform PlanetDrawUBO {
	mat4 mViewProj;
	mat4 mWorld;
	vec4 vTexOff;      // xy = uv offset, zw = uv scale
	vec4 camPos;       // xyz = geocentric camera pos [m], w = planetRad [m]
	vec4 toSun;        // xyz = unit sun direction (world space), w = camAlt [m]
	vec4 sunColor;     // rgb = sun color/intensity, w = ambientLevel
	vec4 atmoColor;    // rgb = Rayleigh/sky scatter tint, w = atmoVisualAlt [m]
	vec4 horizonColor; // rgb = horizon/sunset tint, w = trGamma
	vec4 flags0;       // x = passMode (0=surf, 1=cloudAbove, 2=cloudBelow), y = hasTex, z = hasMask, w = bSpherical
	vec4 flags1;       // x = hasAtmo, y = nightLightScale, z = cloudAlpha, w = trExpo
	vec4 vMSc[3];      // xy = micro uv offset, zw = micro uv scale
	vec4 flags2;       // x = microMode (0=none, 1=surface, 2=cloud), y = bNormals, z = blendMode, w = cloudMicroMix
} ubo;

layout(location = 0) in vec3 inPos;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec2 inTex0;
layout(location = 3) in float inElev;

layout(location = 0) out vec2 outTexUV;
layout(location = 1) out vec3 outPosW;
layout(location = 2) out vec3 outNrmW;
layout(location = 3) out vec3 outPlGeo;

void main()
{
	vec3 vPosW = (ubo.mWorld * vec4(inPos, 1.0)).xyz;
	vec3 vNrmW = normalize(mat3(ubo.mWorld) * inNormal);
	vec3 vGeo = ubo.camPos.xyz + vPosW;

	if (ubo.flags0.w > 0.5) {
		vec3 vPlN = normalize(vGeo);
		vPosW = vPlN * ubo.camPos.w - ubo.camPos.xyz;
		vGeo = vPlN * ubo.camPos.w;
		vNrmW = vPlN;
	}

	outTexUV = inTex0;
	outPosW = vPosW;
	outNrmW = vNrmW;
	outPlGeo = vGeo;
	gl_Position = ubo.mViewProj * vec4(vPosW, 1.0);
}
