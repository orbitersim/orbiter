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

layout(set = 1, binding = 0) uniform sampler2D tDiff;
layout(set = 1, binding = 1) uniform sampler2D tMask;
layout(set = 1, binding = 2) uniform sampler2D tMicroA;
layout(set = 1, binding = 3) uniform sampler2D tMicroB;
layout(set = 1, binding = 4) uniform sampler2D tMicroC;

layout(location = 0) in vec2 inTexUV;
layout(location = 1) in vec3 inPosW;
layout(location = 2) in vec3 inNrmW;
layout(location = 3) in vec3 inPlGeo;

layout(location = 0) out vec4 outColor;

void main()
{
	vec2 uvSrf = inTexUV * ubo.vTexOff.zw + ubo.vTexOff.xy;
	vec3 vPlN = normalize(inPlGeo);
	vec3 nvrW = normalize(inNrmW);
	vec3 vRay = normalize(-inPosW);
	vec3 toSun = normalize(ubo.toSun.xyz);
	vec3 poleW = normalize((ubo.mWorld * vec4(0.0, 1.0, 0.0, 0.0)).xyz);

	// Sphere-aligned tangent frame matching +u (east) and +v (south)
	vec3 vT = cross(nvrW, poleW);
	if (dot(vT, vT) < 1e-6)
		vT = cross(nvrW, vec3(1.0, 0.0, 0.0));
	vT = normalize(vT);
	vec3 vB = normalize(cross(nvrW, vT));

	float fDPS = dot(vPlN, toSun);
	float fDCN = clamp(dot(vPlN, vRay), 0.0, 1.0);
	float fDRS = dot(-vRay, toSun);

	if (ubo.flags0.x >= 0.5) {
		vec4 cCloud = (ubo.flags0.y > 0.5) ? texture(tDiff, uvSrf) : vec4(1.0);
		float fCloudNrm = 1.0;

		if (ubo.flags2.x > 1.5) {
			vec2 uvMic = inTexUV * ubo.vMSc[0].zw + ubo.vMSc[0].xy;
			vec4 cMic = texture(tMicroA, uvMic);

			if (ubo.flags2.y > 0.5) {
				vec4 cMicNorm = texture(tMicroB, uvMic);
				float d = 2.0 / 512.0;
				float x1 = texture(tDiff, uvSrf + vec2(-d, 0.0)).a;
				float x2 = texture(tDiff, uvSrf + vec2(+d, 0.0)).a;
				float y1 = texture(tDiff, uvSrf + vec2(0.0, -d)).a;
				float y2 = texture(tDiff, uvSrf + vec2(0.0, +d)).a;
				vec3 cNrm;
				cNrm.x = (x1 * x1 - x2 * x2);
				cNrm.y = (y1 * y1 - y2 * y2);
				float edgeMask = clamp(cCloud.a * 10.0 - 3.0, 0.0, 1.0) * clamp((1.0 - cCloud.a) * 10.0 - 1.0, 0.0, 1.0);
				float dMN = clamp(fDPS, 0.0, 1.0);
				cNrm.xy = (cNrm.xy + edgeMask * (cMicNorm.rg - 0.5)) * (1.0 + 0.5 * dMN);
				float xy2 = dot(cNrm.xy, cNrm.xy);
				cNrm.z = sqrt(max(0.0, 1.0 - min(xy2, 0.99)));
				vec3 clNrmW = normalize(vT * cNrm.x + vB * cNrm.y + nvrW * cNrm.z);
				float dCS = dot(clNrmW, toSun);
				dCS = clamp((1.0 - dMN) * (dCS * (1.0 - dCS)) + dCS, 0.0, 1.0);
				dCS = clamp((1.0 - dMN) * (dCS * (1.0 - dCS)) + dCS, 0.0, 1.0);
				dCS = mix(0.2 * dMN, 1.0, dCS);
				fCloudNrm = mix(1.0, dCS + (1.0 - dCS) * 0.2, clamp(ubo.flags2.w, 0.0, 1.0));
			}

			float f = cCloud.a;
			float g = mix(1.0, cMic.a, 1.0 - abs(dot(poleW, vPlN)));
			float h = (g + 4.0) * 0.2;
			float microA = clamp(mix(g, h, f) * f, 0.0, 1.0);
			float microMix = clamp(ubo.flags2.w, 0.0, 1.0);
			cCloud.a = mix(cCloud.a, microA, microMix);
			// Add gentle density luminance texture when base cloud deck is nearly opaque (e.g. Venus)
			cCloud.rgb *= mix(1.0, mix(1.0, 0.88 + 0.20 * cMic.a, f * f), microMix);
		}

		float term = smoothstep(-0.14, 0.24, fDPS);
		float sunset = smoothstep(0.28, -0.06, fDPS) * smoothstep(-0.18, 0.04, fDPS);
		vec3 sunTint = mix(ubo.sunColor.rgb, ubo.horizonColor.rgb * 1.15, sunset * 0.60);
		float mie = pow(max(0.0, fDRS), 6.0) * 0.22 * term;

		vec3 cLit = cCloud.rgb * (sunTint * (term * 0.92 * fCloudNrm + mie) + ubo.atmoColor.rgb * (0.10 * term) + vec3(ubo.sunColor.w));
		if (ubo.flags0.x < 1.5 && ubo.flags1.x > 0.5) {
			float limb = pow(1.0 - fDCN, 3.0) * term;
			cLit = mix(cLit, ubo.atmoColor.rgb * sunTint, clamp(limb * 0.45, 0.0, 0.65));
		}
		outColor = vec4(clamp(cLit, 0.0, 1.0), clamp(cCloud.a * ubo.flags1.z, 0.0, 1.0));
		return;
	}

	vec4 cTex = (ubo.flags0.y > 0.5) ? texture(tDiff, uvSrf) : vec4(0.55, 0.55, 0.55, 1.0);
	vec3 nrmW = nvrW;

	if (ubo.flags2.x > 0.5 && ubo.flags2.x < 1.5) {
		float dst = length(inPosW);
		float step1 = smoothstep(15000.0, 3000.0, dst);
		step1 *= (step1 * step1);
		if (step1 > 0.001) {
			vec2 uvA = inTexUV * ubo.vMSc[0].zw + ubo.vMSc[0].xy;
			vec2 uvB = inTexUV * ubo.vMSc[1].zw + ubo.vMSc[1].xy;
			vec2 uvC = inTexUV * ubo.vMSc[2].zw + ubo.vMSc[2].xy;

			if (ubo.flags2.y > 0.5) {
				vec3 cLow = texture(tMicroA, uvA).agb;
				vec3 cMed = texture(tMicroB, uvB).agb;
				vec3 cFar = texture(tMicroC, uvC).agb;
				float lum = clamp(1.333 * (cFar.b + cMed.b + cLow.b) - 1.0, 0.0, 2.0);
				cTex.rgb *= mix(1.0, lum, step1);

				vec2 cMix;
				if (ubo.flags2.z < 0.5)
					cMix = (cFar.rg + cMed.rg + cLow.rg) * 0.6666;
				else if (ubo.flags2.z < 1.5)
					cMix = (cFar.rg + 0.5) * (cMed.rg + 0.5) * (cLow.rg + 0.5);
				else
					cMix = cFar.rg * cMed.rg * cLow.rg * 8.0;

				vec3 cNrm = vec3((cMix - 1.0) * 2.0, 0.0) * step1;
				cNrm.z = cos(clamp(cNrm.x * cNrm.y * 1.57, -1.5, 1.5));
				nrmW = normalize(vT * cNrm.x + vB * cNrm.y + nvrW * cNrm.z);
				nrmW = normalize(nrmW + toSun * 0.06);
			} else {
				vec3 cLow = texture(tMicroA, uvA).rgb;
				vec3 cMed = texture(tMicroB, uvB).rgb;
				vec3 cFar = texture(tMicroC, uvC).rgb;
				vec3 cFnl = clamp(1.333 * (cFar + cMed + cLow) - 1.0, 0.0, 2.0);
				cTex.rgb *= mix(vec3(1.0), cFnl, step1);
			}
		}
	}

	float fDNS = dot(nrmW, toSun);

	float fWater = 0.0;
	vec3 cityLights = vec3(0.0);
	if (ubo.flags0.z > 0.5) {
		vec4 cMsk = texture(tMask, uvSrf);
		fWater = 1.0 - cMsk.a;
		float nightTerm = smoothstep(0.05, -0.14, fDPS);
		cityLights = (cMsk.rgb * cMsk.rgb) * (ubo.flags1.y * nightTerm * 1.6);
	}

	if (ubo.flags1.x > 0.5) {
		float sunVis = smoothstep(-0.10, 0.16, fDPS);
		float slopeLit = max(0.0, fDNS) * smoothstep(-0.08, 0.08, fDPS);
		float landDiff = 0.25 * sunVis + 0.85 * slopeLit;
		float fDiff = mix(landDiff, max(0.0, fDPS), fWater);

		float sunset = smoothstep(0.25, -0.05, fDPS) * smoothstep(-0.15, 0.04, fDPS);
		vec3 sunTint = mix(ubo.sunColor.rgb, ubo.horizonColor.rgb, sunset * 0.55);

		vec3 vH = normalize(vRay + toSun);
		float ndh = max(0.0, dot(nrmW, vH));
		float fresnel = 0.04 + 0.96 * pow(1.0 - max(0.0, dot(nrmW, vRay)), 4.0);
		float spec = fWater * smoothstep(-0.02, 0.10, fDPS) *
			(0.28 * pow(ndh, 36.0) + 0.72 * pow(ndh, 128.0)) * fresnel;

		vec3 cLit = cTex.rgb * (sunTint * fDiff + ubo.atmoColor.rgb * (0.07 * sunVis) + vec3(ubo.sunColor.w));
		cLit += sunTint * spec * 1.15;

		float camAlt = max(0.0, ubo.toSun.w);
		float visAlt = max(ubo.atmoColor.w, 1000.0);
		float spaceBlend = clamp(camAlt / visAlt, 0.0, 1.0);
		float dist = length(inPosW);
		float airMass = pow(1.0 - fDCN, 2.4);
		float dstFog = 1.0 - exp(-dist * 3.5e-6 * (1.0 - 0.75 * spaceBlend));
		float hazeMix = mix(dstFog, airMass * 0.78, spaceBlend);
		vec3 cHaze = mix(ubo.atmoColor.rgb, ubo.horizonColor.rgb, sunset * 0.5) * sunVis;
		cLit = mix(cLit, cHaze, clamp(hazeMix, 0.0, 0.82));
		cLit += cityLights;

		outColor = vec4(clamp(cLit, 0.0, 1.0), 1.0);
	} else {
		float term = smoothstep(-0.04, 0.04, fDPS);
		float ndl = max(0.0, fDNS);
		float lommel = (2.0 * ndl) / max(ndl + fDCN + 0.35, 0.001);
		float opposition = 1.0 + 0.12 * pow(clamp(-fDRS, 0.0, 1.0), 4.0);
		vec3 cLit = cTex.rgb * (ubo.sunColor.rgb * clamp(lommel, 0.0, 1.25) * term * opposition + vec3(ubo.sunColor.w));
		outColor = vec4(clamp(cLit, 0.0, 1.0), 1.0);
	}
}
