
// ==============================================================
// Shared resources
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

// ----------------------------------------------
// Per scene data
//
struct structScene
{
	mat4	mViewProj;		// View projection matrix for main scene
	vec4	sunColor;		// rgb = scaled sun color, w = sun.Transmission
	vec3	camPos;			// geocentric camera position (ecliptic frame)
	vec3	sunDir;			// xyz = sun->scene normalized direction
	vec3	atmColor;		// Planet glow color
	float	_pading;		// !! NOT ON C++ SIDE !! (32bit data following vec3 requires a padding)
	float	ambient;		// Ambient light level
	float	proxySize;		// Planet glow param.
	float	invProxySize;	// Planet glow param.
	float	glowConst;		// Planet glow intensity
	bool	bCockpit;		// Camera in virtual cockpit mode
};


struct structLight
{
	vec4	param;			// -unused-, falloff, theta, phi
	vec3	diffuse;		// diffuse color of light
	vec3	position;		// position in world space
	vec3	direction;		// direction in world space
	vec3	attenuation;	// Attenuation
	float	_pad1;			// !! NOT ON C++ SIDE !! (32bit data following vec3 requires a padding)
	int		type;			// Is it spotlight (0 = point, 1 = spot)
};

/*struct data   96 bytes
{
	vec4	a;
	vec3	b;
	vec3	c;
	vec3	d;
	vec3	e;
	float	f;			
	int		g;
};*/


struct shadowMapUBO {
	mat4 mLVP;
};


struct structMaterialDX7
{
	vec4 Diffuse;  // rgb, a = alpha
	vec4 Specular; // rgb, a = specular power
	vec3 Ambient;  // rgb
	vec3 Emissive; // rgb
};

// Construct an instance with initial values
structMaterialDX7 default_material = structMaterialDX7(
	vec4(1.0, 1.0, 1.0, 1.0),
    vec4(0.0, 0.0, 0.0, 10.0), 
	vec3(1.0, 1.0, 1.0),
	vec3(0.0, 0.0, 0.0)
);


// doesn't work.  Why ?
// genType saturate(genType x) { return clamp(x, 0, 1); }

vec4 saturate(vec4 x) { return clamp(x, 0, 1); }
vec3 saturate(vec3 x) { return clamp(x, 0, 1); }
vec2 saturate(vec2 x) { return clamp(x, 0, 1); }
float saturate(float x) { return clamp(x, 0, 1); }

vec4 rcp(vec4 x) { return 1.0f / x; }
vec3 rcp(vec3 x) { return 1.0f / x; }
vec2 rcp(vec2 x) { return 1.0f / x; }
float rcp(float x) { return 1.0f / x; }

float rgbmax(vec3 x) { return max(max(x.x, x.y), x.z); }

float lightfunc(float x) { return x * 2.0 * inversesqrt(3.0 + x*x); }

void LocalLightsBeckman(
	inout vec3 diff_out,
	inout vec3 spec_out,
	in vec3 nrmW,
	in vec3 posW,
	in float fRgh,
	in structLight lights[4],
	in const bool bSpecLocal)
{

	vec3 camW = normalize(-posW);
	vec3 p[4];
	vec3 H[4];
	vec4 spe;
	vec4 dHN;
	
	// Relative positions
	p[0] = posW - lights[0].position;
	p[1] = posW - lights[1].position;
	p[2] = posW - lights[2].position;
	p[3] = posW - lights[3].position;

	// Square distances
	vec4 sd;
	sd[0] = dot(p[0], p[0]);
	sd[1] = dot(p[1], p[1]);
	sd[2] = dot(p[2], p[2]);
	sd[3] = dot(p[3], p[3]);

	// Normalize
	sd = inversesqrt(sd);
	p[0] *= sd[0];
	p[1] *= sd[1];
	p[2] *= sd[2];
	p[3] *= sd[3];

	// Distances
	vec4 dst = rcp(sd);

	if (bSpecLocal) {

		// Halfway Vectors
		vec4 hd;
		H[0] = (camW - p[0]);
		H[1] = (camW - p[1]);
		H[2] = (camW - p[2]);
		H[3] = (camW - p[3]);

		hd[0] = dot(H[0], H[0]);
		hd[1] = dot(H[1], H[1]);
		hd[2] = dot(H[2], H[2]);
		hd[3] = dot(H[3], H[3]);

		hd = inversesqrt(hd);

		H[0] *= hd[0];
		H[1] *= hd[1];
		H[2] *= hd[2];
		H[3] *= hd[3];

		dHN[0] = dot(H[0], nrmW);
		dHN[1] = dot(H[1], nrmW);
		dHN[2] = dot(H[2], nrmW);
		dHN[3] = dot(H[3], nrmW);
	}

	// Attennuation factors
	vec4 att;
	att[0] = dot(lights[0].attenuation.xyz, vec3(1.0, dst[0], dst[0] * dst[0]));
	att[1] = dot(lights[1].attenuation.xyz, vec3(1.0, dst[1], dst[1] * dst[1]));
	att[2] = dot(lights[2].attenuation.xyz, vec3(1.0, dst[2], dst[2] * dst[2]));
	att[3] = dot(lights[3].attenuation.xyz, vec3(1.0, dst[3], dst[3] * dst[3]));

	att = rcp(att);

	// Spotlight factors
	vec4 spt;
	spt[0] = (dot(p[0], lights[0].direction) - lights[0].param[3]) * lights[0].param[2];
	spt[1] = (dot(p[1], lights[1].direction) - lights[1].param[3]) * lights[1].param[2];
	spt[2] = (dot(p[2], lights[2].direction) - lights[2].param[3]) * lights[2].param[2];
	spt[3] = (dot(p[3], lights[3].direction) - lights[3].param[3]) * lights[3].param[2];
	spt[0] = (lights[0].type == 1) ? spt[0] : 1.0f;
	spt[1] = (lights[1].type == 1) ? spt[1] : 1.0f;
	spt[2] = (lights[2].type == 1) ? spt[2] : 1.0f;
	spt[3] = (lights[3].type == 1) ? spt[3] : 1.0f;

	spt = saturate(spt);

	// Diffuse light factors
	vec4 dif;
	dif[0] = dot(-p[0], nrmW);
	dif[1] = dot(-p[1], nrmW);
	dif[2] = dot(-p[2], nrmW);
	dif[3] = dot(-p[3], nrmW);

	dif = saturate(dif);

	// Specular lights factors
	if (bSpecLocal) {
		float r2 = fRgh * fRgh;
		vec4 d2 = dHN * dHN;
		vec4 w = rcp(3.14 * r2 * d2 * d2);
		vec4 q = rcp(r2 * d2);
		spe = (att * spt * dif) * w * exp((d2 - 1.0f) * q);
	}

	dif *= (att * spt);

	vec3 od[4];
	od[0] = lights[0].diffuse.rgb * dif[0];
	od[1] = lights[1].diffuse.rgb * dif[1];
	od[2] = lights[2].diffuse.rgb * dif[2];
	od[3] = lights[3].diffuse.rgb * dif[3];

	//diff_out += sqrt(od[0]*od[0] + od[1]*od[1] + od[2]*od[2] + od[3]*od[3]);
	diff_out = od[0] + od[1] + od[2] + od[3];

	if (bSpecLocal) {
		spec_out += lights[0].diffuse.rgb * spe[0];
		spec_out += lights[1].diffuse.rgb * spe[1];
		spec_out += lights[2].diffuse.rgb * spe[2];
		spec_out += lights[3].diffuse.rgb * spe[3];
	}
}
