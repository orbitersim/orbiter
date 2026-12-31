#version 450

// ==============================================================
// MeshVessel.frag
// DirectX7 compatibility shader
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

layout(constant_id = 0) const bool bUseShadowMap = false;
layout(constant_id = 1) const bool bUseLocalLights = true;
layout(constant_id = 2) const bool bSpecLocal = true;
layout(constant_id = 3) const uint uMtrlCount = 64;
layout(constant_id = 4) const uint uQuality = 1;

#include "Common.glsl"


/*struct VkMeshSets {
	static const uint32_t Scene = 0;
	static const uint32_t Textures = 1;
	static const uint32_t Samplers = 2;
	static const uint32_t Materials = 3;
	static const uint32_t Lights = 4;
	static const uint32_t Shadow = 5;
};*/


layout(set = 0, binding = 0) uniform SceneParamsUBO
{
	structScene scene;
};

layout(set = 4, binding = 0) uniform LocalLightUBO
{
	uint nPacks;				//16 byte aligned  number of packs in use 1, 2 or 3
	structLight lights_a[4];
	structLight lights_b[4];
	structLight lights_c[4];
};

layout(set = 3, binding = 0) uniform MaterialUBO
{
	structMaterialDX7 Materials[uMtrlCount];
};

layout(set = 1, binding = 0) uniform texture2D tDiff;
layout(set = 1, binding = 1) uniform texture2D tNorm;
layout(set = 1, binding = 2) uniform texture2D tEmis;
layout(set = 1, binding = 3) uniform texToggleUBO
{
	bool bNorm;
	bool bEmis;
	bool bRoug;
	bool bMetl;
	bool bSpec;
	bool bTrlu;
	bool bTrtm;
	bool bHeat;
	bool bRefl;
} tex;

layout(set = 2, binding = 0) uniform sampler sDiff;
layout(set = 2, binding = 1) uniform sampler sNorm;
layout(set = 2, binding = 2) uniform sampler sEmis;


layout (push_constant) uniform PushConstants // size = 84 bytes out of 128max
{
	mat4	mWorld;
	float	fModMatAlpha;
	uint	matIdx;
	bool	bTextured;
	bool	bNoColor;
	bool	bFullyLit;
} pc;


layout(location = 0) in vec3 vToCamW;
layout(location = 1) in vec3 vNormalW;
layout(location = 2) in vec4 vTangentW;
layout(location = 3) in vec4 vShdH;
layout(location = 4) in vec2 vUV;

layout(location = 0) out vec4 outColor;
	


void main()
{
	vec3 cEmis;
	vec3 cDiffLocal = vec3(0);
	vec3 cSpecLocal = vec3(0);
	vec4 cDiff;

	float fShadow = 1.0f;
	structMaterialDX7 mat;

	if (pc.matIdx > 0xFFF) mat = default_material;
	else mat = Materials[pc.matIdx];

	// Start fetching texture data -------------------------------------------
	//
	if (pc.bTextured) cDiff = texture(sampler2D(tDiff, sDiff), vUV);
	else			  cDiff = vec4(1.0);
	if (pc.bNoColor)  cDiff.rgb = vec3(1.0); //NoColor

	// TODO: if (gOITEnable) if (cDiff.a < 0.5f) clip(-1);

	if (pc.bFullyLit) { // FullyLit
		cDiff.rgb *= saturate(mat.Diffuse.rgb + mat.Emissive.rgb);
	}
	else
	{
		vec3 nrmW = vNormalW;
		
		if (tex.bNorm) {
			vec3 nrmT = vec3(texture(sampler2D(tNorm, sNorm), vUV).rg, 1.0f);
			vec3 bitW = cross(vTangentW.xyz, vNormalW.xyz) * vTangentW.w;
			nrmT.rg = nrmT.rg * 2.0f - 1.0f;
			nrmT.b = sqrt(1.0 - (nrmT.r*nrmT.r + nrmT.g*nrmT.g));
			nrmW = vNormalW * nrmT.z + vTangentW.xyz * nrmT.x + bitW * nrmT.y;
		}

		nrmW = normalize(nrmW);
		
		// Sample emission map. (Note: Emissive materials and textures need to go different stages, material is added to light)
		if (tex.bEmis) cEmis = texture(sampler2D(tEmis, sEmis), vUV).rgb;
		else		   cEmis = vec3(0);

		vec4 cSpec = mat.Specular;
		vec3 cSun  = saturate(scene.sunColor.rgb);
		float dLN  = saturate(-dot(scene.sunDir, nrmW));

		
		// ----------------------------------------------------------------------
		// Add vessel self-shadows
		// ----------------------------------------------------------------------

		//if (bUseShadowMap) {
			//if (!pc.bCockpit) fShadow = smoothstep(0, 0.72, ComputeShadow(vShdH, dLN, sc));
			//dLN *= fShadow;
		//}


		// ----------------------------------------------------------------------
		// Compute Local Light Sources
		// ----------------------------------------------------------------------

		if (bUseLocalLights && (nPacks > 0)) 
		{
			LocalLightsBeckman(cDiffLocal, cSpecLocal, nrmW, -vToCamW, 0.2, lights_a, false);
			if (nPacks >= 2)
			LocalLightsBeckman(cDiffLocal, cSpecLocal, nrmW, -vToCamW, 0.2, lights_b, false);
			if (nPacks >= 3)
			LocalLightsBeckman(cDiffLocal, cSpecLocal, nrmW, -vToCamW, 0.2, lights_c, false);

			float intens = rgbmax(cDiffLocal);
			cDiffLocal = (intens < 0.001f) ? cDiffLocal : normalize(cDiffLocal) * lightfunc(intens);
		}
	

		// ----------------------------------------------------------------------
		// Compute Earth glow
		// ----------------------------------------------------------------------

		float angl = saturate((-dot(scene.camPos, nrmW) - scene.proxySize) * scene.invProxySize);
		cDiffLocal += scene.atmColor.rgb * max(0, angl * scene.glowConst);



		cDiff.rgb *= saturate( (mat.Diffuse.rgb * (dLN * cSun + cDiffLocal)) + (mat.Ambient.rgb * scene.ambient) + mat.Emissive.rgb );
		
		vec3 CamD = normalize(vToCamW);
		vec3 HlfW = normalize(CamD - scene.sunDir);
		float fSun = pow(saturate(dot(HlfW, nrmW)), mat.Specular.a);

		//if (bUseShadowMap) {
		//	fSun *= fShadow;
		//}

		if (dLN == 0) fSun = 0;

		vec3 specLight;
		if (bUseLocalLights) specLight = saturate((fSun * cSun) + cSpecLocal);
		else specLight = (fSun * cSun);

		cDiff.rgb += (cSpec.rgb * specLight);


		// ----------------------------------------------------------------------
		// Bake emission map to output
		// ----------------------------------------------------------------------

		if (uQuality == 1) cDiff.rgb = sqrt(cDiff.rgb * cDiff.rgb + cEmis * cEmis);
		else cDiff.rgb = max(cDiff.rgb, cEmis);
	}

	cDiff.a *= pc.fModMatAlpha;

	// cDiff.rgb *= gSun.Transmission;
	// cDiff.rgb += gSun.Inscatter;

	outColor = cDiff;
}