#version 450

layout(set = 0, binding = 0) uniform PlanetDrawUBO {
	mat4 mViewProj;
	mat4 mWorld;
	vec4 vTexOff;      // Ring: x = innerRad, y = outerRad
	vec4 camPos;       // xyz = geocentric camera pos [m], w = planetRad [m]
	vec4 toSun;        // xyz = unit sun direction (world space), w = camAlt [m]
	vec4 sunColor;     // rgb = sun color/intensity, w = ambientLevel
	vec4 atmoColor;    // rgb = Rayleigh/sky scatter tint, w = atmoVisualAlt [m]
	vec4 horizonColor; // rgb = horizon/sunset tint, w = trGamma
	vec4 flags0;       // x = passMode (3=RingTech1, 4=RingTech2)
	vec4 flags1;       // x = hasAtmo, y = nightLightScale, z = cloudAlpha, w = trExpo
	vec4 vMSc[3];
	vec4 flags2;
} ubo;

layout(location = 0) in vec3 inPos;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec2 inTex0;
layout(location = 3) in float inElev;

layout(location = 0) out vec2 outTexUV;
layout(location = 1) out vec3 outPosW;
layout(location = 2) out vec3 outNrmW;
layout(location = 3) out vec3 outPlGeo;
layout(location = 4) out vec3 outLocalPos;

void main()
{
	vec3 vPosW = (ubo.mWorld * vec4(inPos, 1.0)).xyz;
	vec3 vNrmW = normalize(mat3(ubo.mWorld) * inNormal);
	outTexUV = inTex0;
	outPosW = vPosW;
	outNrmW = vNrmW;
	outPlGeo = ubo.camPos.xyz + vPosW;
	outLocalPos = inPos;
	gl_Position = ubo.mViewProj * vec4(vPosW, 1.0);
}
