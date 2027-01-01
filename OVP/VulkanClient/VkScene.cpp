// ==============================================================
// VkScene.cpp
// 3D scene coordinator, camera stack and visual management
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkScene.h"
#include "VkCelSphere.h"
#include "VkMeshRenderer.h"
#include "VkPlanetRenderer.h"
#include "VkVBase.h"
#include "VkVPlanet.h"
#include "VkVVessel.h"
#include "VkAbstract.h"
#include "VulkanClient.h"
#include "VkSwapchain.h"
#include "VkConfig.h"
#include "VkLog.h"
#include "VkPad.h"
#include <algorithm>
#include <cmath>
#include <limits>
#include <sstream>
#include <string>

slmBuffer* g_pSceneConstUBO = nullptr;
slmBuffer* g_pLightsUBO = nullptr;

extern oapi::VulkanClient *g_vkClient;

VkScene::VkScene(oapi::VulkanClient *client, DWORD w, DWORD h)
	: gc(client)
	, viewW(w)
	, viewH(h)
{
	Camera.mView.Ident();
	Camera.mProj.Ident();
	Camera.mProjView.Ident();
	Camera.mProjViewInf.Ident();
	Camera.viewportW = w;
	Camera.viewportH = h;
	SetCameraAperture(0.5f, (h > 0) ? float(w) / float(h) : 1.0f);
	SetCameraFrustumLimits(1.0, 1e6);
}

VkScene::~VkScene()
{
	if (gc) {
		for (int i = 0; i < 4; ++i) {
			if (labelFont[i]) {
				gc->clbkReleaseFont(labelFont[i]);
				labelFont[i] = nullptr;
			}
		}
	}
	g_pSceneConstUBO = nullptr;
	g_pLightsUBO = nullptr;
	planetList.clear();
	DeleteAllVisuals();
	planetRenderer.reset();
	meshRenderer.reset();
	celSphere.reset();
}

void VkScene::SetViewportSize(DWORD w, DWORD h)
{
	viewW = w;
	viewH = h;
	Camera.viewportW = w;
	Camera.viewportH = h;
	if (celSphere)
		celSphere->SetViewportSize(w, h);
}

void VkScene::Initialise()
{
	hSun = oapiGetGbodyByIndex(0);

	DWORD ambient = 0;
	if (gc) {
		if (const void *prm = gc->GetConfigParam(CFGPRM_AMBIENTLEVEL))
			ambient = *static_cast<const DWORD *>(prm);
	}

	sunLight.Color = oapi::FVECTOR4(1.0f, 1.0f, 1.0f, 1.0f);
	sunLight.Ambient = float(ambient) * 0.0039f;
	sunLight.Transmission = 1.0f;
	sunLight.Inscatter = 0.0f;

	if (hSun) {
		VECTOR3 rpos, cpos;
		oapiGetGlobalPos(hSun, &rpos);
		oapiCameraGlobalPos(&cpos);
		rpos -= cpos;
		if (length(rpos) > 1.0)
			sunLight.Dir = VkVec3(-unit(rpos));
	}

	if (gc) {
		celSphere = std::make_unique<VkCelSphere>(gc, this);
		if (!celSphere->Init())
			VkLogWarn("VkScene: VkCelSphere initialisation incomplete");

		if (VkSwapchain *swap = gc->GetSwapchain()) {
			meshRenderer = std::make_unique<VkMeshRenderer>();
			if (!meshRenderer->Init(*gc, *swap)) {
				VkLogWarn("VkScene: VkMeshRenderer initialisation failed");
				meshRenderer.reset();
			}

			planetRenderer = std::make_unique<VkPlanetRenderer>();
			if (!planetRenderer->Init(*gc, *swap)) {
				VkLogWarn("VkScene: VkPlanetRenderer initialisation failed");
				planetRenderer.reset();
			}
		}

		const DWORD nGbody = oapiGetGbodyCount();
		for (DWORD i = 0; i < nGbody; ++i) {
			if (OBJHANDLE hBody = oapiGetGbodyByIndex(int(i)))
				CheckVisual(hBody);
		}

		ClearLocalLights();
    
		static constexpr int kLabelFontSizes[4] = { 12, 16, 20, 26 };
		for (int i = 0; i < 4; ++i)
			labelFont[i] = gc->clbkCreateFont(kLabelFontSizes[i], true, "Arial", FONT_BOLD);
	}
}

void VkScene::OnOptionChanged(int cat, int item)
{
	if (celSphere)
		celSphere->OnOptionChanged(cat, item);
}

double VkScene::GetObjectAppRad(OBJHANDLE hObj) const
{
	VECTOR3 gpos;
	oapiGetGlobalPos(hObj, &gpos);
	const double dst = dist(gpos, Camera.pos);
	if (dst < 1e-3)
		return 1e6;
	const double rad = oapiGetSize(hObj);
	const double ap = std::max(0.01, double(Camera.aperture));
	return (rad * double(viewH)) / (dst * ap);
}

double VkScene::GetObjectAppRad2(OBJHANDLE hObj) const
{
	VECTOR3 gpos;
	oapiGetGlobalPos(hObj, &gpos);
	const double dst = dist(gpos, Camera.pos);
	if (dst < 1e-3)
		return 1e6;
	return oapiGetSize(hObj) / dst;
}

VkScene::VOBJREC *VkScene::FindVisual(OBJHANDLE hObj) const
{
	for (VOBJREC *pv = vobjFirst; pv; pv = pv->next) {
		if (pv->vobj && pv->vobj->Object() == hObj)
			return pv;
	}
	return nullptr;
}

VkVObject *VkScene::GetVisObject(OBJHANDLE hObj) const
{
	const VOBJREC *pv = FindVisual(hObj);
	return pv ? pv->vobj : nullptr;
}

VkScene::VOBJREC *VkScene::AddVisualRec(OBJHANDLE hObj)
{
	if (!hObj)
		return nullptr;

	if (VOBJREC *existing = FindVisual(hObj))
		return existing;

	auto *pv = new VOBJREC();
	pv->vobj = VkVObject::Create(hObj, this);
	pv->type = oapiGetObjectType(hObj);
	pv->apprad = float(GetObjectAppRad(hObj));
	pv->prev = vobjLast;
	pv->next = nullptr;

	if (vobjLast)
		vobjLast->next = pv;
	else
		vobjFirst = pv;
	vobjLast = pv;

	if (gc)
		gc->RegisterVisObject(hObj, reinterpret_cast<VISHANDLE>(pv->vobj));

	return pv;
}

void VkScene::DelVisualRec(VOBJREC *pv)
{
	if (!pv)
		return;

	if (pv->prev)
		pv->prev->next = pv->next;
	else
		vobjFirst = pv->next;

	if (pv->next)
		pv->next->prev = pv->prev;
	else
		vobjLast = pv->prev;

	if (pv->vobj) {
		if (Camera.vProxy == pv->vobj) Camera.vProxy = nullptr;
		if (Camera.vNear == pv->vobj)  Camera.vNear = nullptr;
		if (Camera.vGravRef == pv->vobj) Camera.vGravRef = nullptr;

		RenderList.remove(pv->vobj);
		if (gc)
			gc->UnregisterVisObject(pv->vobj->Object());
		delete pv->vobj;
	}

	delete pv;
}

void VkScene::DeleteAllVisuals()
{
	while (vobjFirst)
		DelVisualRec(vobjFirst);
	vobjFirst = nullptr;
	vobjLast = nullptr;
	RenderList.clear();
}

void VkScene::CheckVisual(OBJHANDLE hObj)
{
	if (!hObj)
		return;

	VECTOR3 pos;
	oapiGetGlobalPos(hObj, &pos);
	const double rad = oapiGetSize(hObj);
	const double dst = dist(pos, Camera.pos);
	double apprad = 1e6;
	if (dst >= 1e-3)
		apprad = (rad * double(viewH)) / (dst * std::max(0.01, double(Camera.aperture)));
	else if (hObj != oapiCameraTarget() && hObj != oapiGetFocusObject())
		return;

	const int objtp = oapiGetObjectType(hObj);

	VOBJREC *pv = FindVisual(hObj);

	// Keep celestial bodies / vessels active above ~0.5 px or always for nearby focus/star
	if (objtp == OBJTP_SURFBASE) {
		const OBJHANDLE hParent = oapiGetBasePlanet(hObj);
		if (hParent) {
			const double pdst = dist(pos, Camera.pos);
			apprad = (rad * double(viewH)) / (std::max(1.0, pdst) * std::max(0.01, double(Camera.aperture)));
		}
	}

	if (pv) {
		if (apprad < 0.25 && hObj != oapiCameraTarget() && hObj != oapiGetFocusObject() && hObj != Camera.hObj_proxy && hObj != Camera.hNear)
			DelVisualRec(pv);
		else
			pv->apprad = float(apprad);
	} else {
		if (apprad > 0.5 || hObj == oapiCameraTarget() || hObj == oapiGetFocusObject() || hObj == Camera.hObj_proxy || hObj == Camera.hNear || objtp == OBJTP_STAR) {
			pv = AddVisualRec(hObj);
			if (pv && pv->vobj)
				pv->vobj->Update(true);
		}
	}
}

void VkScene::NewVessel(OBJHANDLE hVessel)
{
	CheckVisual(hVessel);
}

void VkScene::DeleteVessel(OBJHANDLE hVessel)
{
	if (VOBJREC *pv = FindVisual(hVessel))
		DelVisualRec(pv);
}

VECTOR3 VkScene::ComputeSkyColour() const
{
	VECTOR3 col{ 0.0, 0.0, 0.0 };
	const OBJHANDLE hProxy = Camera.hObj_proxy;
	if (!hProxy || !oapiPlanetHasAtmosphere(hProxy))
		return col;

	const ATMCONST *atmc = oapiGetPlanetAtmConstants(hProxy);
	if (!atmc || atmc->rho0 <= 0.0)
		return col;

	VECTOR3 ppos;
	oapiGetGlobalPos(hProxy, &ppos);
	const VECTOR3 dp = Camera.pos - ppos;
	const double r = length(dp);
	if (r <= 1.0)
		return col;

	ATMPARAM prm{};
	oapiGetPlanetAtmParams(hProxy, r, &prm);
	if (prm.rho <= 0.0)
		return col;

	const double rhoRatio = std::clamp(prm.rho / atmc->rho0, 0.0, 1.0);
	double sunFactor = 1.0;
	if (hSun) {
		VECTOR3 spos;
		oapiGetGlobalPos(hSun, &spos);
		const VECTOR3 sdir = unit(spos - ppos);
		const VECTOR3 up = dp / r;
		const double cosSun = dotp(sdir, up);
		sunFactor = std::clamp((cosSun + 0.15) * 1.4, 0.0, 1.0);
	}

	const double scale = std::pow(rhoRatio, 0.7) * sunFactor;
	col.x = std::clamp(atmc->color0.x * scale, 0.0, 1.0);
	col.y = std::clamp(atmc->color0.y * scale, 0.0, 1.0);
	col.z = std::clamp(atmc->color0.z * scale, 0.0, 1.0);
	return col;
}

void VkScene::Update()
{
	UpdateCameraFromOrbiter(RENDERPASS_MAINSCENE);

	const DWORD nobj = oapiGetObjectCount();
	if (nobj > 0) {
		if (iVCheck >= nobj)
			iVCheck = 0;
		const OBJHANDLE hObj = oapiGetObjectByIndex(int(iVCheck));
		CheckVisual(hObj);
		++iVCheck;
	}
	if (hSun && !FindVisual(hSun))
		CheckVisual(hSun);
	if (OBJHANDLE hFocus = oapiGetFocusObject(); hFocus && !FindVisual(hFocus))
		CheckVisual(hFocus);
	if (Camera.hTarget && !FindVisual(Camera.hTarget))
		CheckVisual(Camera.hTarget);

	if (hSun) {
		VECTOR3 rpos;
		oapiGetGlobalPos(hSun, &rpos);
		rpos -= Camera.pos;
		if (length(rpos) > 1.0)
			sunLight.Dir = VkVec3(-unit(rpos));
	}

	for (VOBJREC *pv = vobjFirst; pv; pv = pv->next) {
		if (pv->vobj) {
			pv->vobj->Update(true);
			pv->vobj->CheckResolution();
		}
	}
}

float VkScene::ComputeNearClipPlane()
{
	float nearpt = 1e9f;
	float farpt = 0.0f;
	float neardist = 1e9f;

	for (VOBJREC *pv = vobjFirst; pv; pv = pv->next) {
		VkVObject *vo = pv->vobj;
		if (!vo || !vo->IsActive() || vo->bOmit)
			continue;
		if (vo->Type() == OBJTP_PLANET) {
			if (auto *pl = dynamic_cast<VkVPlanet *>(vo)) {
				const DWORD nBase = pl->GetBaseCount();
				for (DWORD i = 0; i < nBase; ++i) {
					VkVBase *base = pl->GetBaseByIndex(i);
					if (!base || !base->IsActive() || base->bOmit)
						continue;
					float zmin = 1e9f, zmax = 0.0f, dmin = 1e9f;
					if (base->GetMinMaxDistance(&zmin, &zmax, &dmin)) {
						nearpt = std::min(nearpt, zmin);
						farpt = std::max(farpt, zmax);
						neardist = std::min(neardist, dmin);
					}
				}
			}
			continue;
		}
		if (vo->Type() == OBJTP_STAR)
			continue;

		float zmin = 1e9f, zmax = 0.0f, dmin = 1e9f;
		if (vo->GetMinMaxDistance(&zmin, &zmax, &dmin)) {
			nearpt = std::min(nearpt, zmin);
			farpt = std::max(farpt, zmax);
			neardist = std::min(neardist, dmin);
		}
	}

	float znear = (nearpt >= 1e8f)
		? 1.0f
		: VkNearPlane(nearpt, farpt, neardist, &Camera.mProj, false);

	double camAGL = Camera.elev;
	if (Camera.hObj_proxy && oapiGetObjectType(Camera.hObj_proxy) == OBJTP_PLANET)
		camAGL -= oapiSurfaceElevation(Camera.hObj_proxy, Camera.lng, Camera.lat);
	if (camAGL <= 10.0)
		znear = std::min(znear, std::max(0.25f, float(camAGL * 0.4)));

	return znear;
}

bool VkScene::UpdateCamVis()
{
	sky_color = ComputeSkyColour();
	bglvl = (sky_color.x + sky_color.y + sky_color.z) / 3.0;
	bg_rgba =
		(0xFFu << 24) |
		(DWORD(std::clamp(sky_color.x * 255.0, 0.0, 255.0)) << 16) |
		(DWORD(std::clamp(sky_color.y * 255.0, 0.0, 255.0)) << 8) |
		DWORD(std::clamp(sky_color.z * 255.0, 0.0, 255.0));

	RenderList.clear();
	planetList.clear();

	const bool bInternal = oapiCameraInternal();
	const OBJHANDLE hFocus = oapiGetFocusObject();

	for (VOBJREC *pv = vobjFirst; pv; pv = pv->next) {
		VkVObject *vo = pv->vobj;
		if (!vo)
			continue;
		// Visual lifetime/proximity is controlled by CheckVisual(); never
		// deactivate visuals based on frustum culling, because !active skips
		// VkVObject::Update() and freezes gpos/grot forever (breaking VC->Ext
		// camera transitions and any vessel that temporarily leaves the frustum).
		if (!vo->IsActive())
			vo->Activate(true);
		vo->ReOrigin(Camera.pos);
		const bool isCelestial = (vo->Type() == OBJTP_PLANET || vo->Type() == OBJTP_STAR);
		const bool nearSurface = (vo->Type() == OBJTP_PLANET && vo->CamDist() < vo->GetSize() + 1e5);
		const bool vis = vo->IsVisible() || (bInternal && vo->Object() == hFocus) || nearSurface;
		if (vis && vo->Type() == OBJTP_VESSEL)
			RenderList.push_back(vo);
		else if (vis && isCelestial)
			planetList.push_back(vo);
	}

	std::sort(planetList.begin(), planetList.end(), [](const VkVObject *a, const VkVObject *b) {
		return a->CamDist() > b->CamDist();
	});

	const float znear = ComputeNearClipPlane();
	SetCameraFrustumLimits(znear, std::max(1e6f, float(Camera.alt_proxy * 2.0 + 1e6)));
	return true;
}

void VkScene::ProcessLocalLights()
{
	// Create emitList containing all active local light sources
	//
	emitList.clear();

	for (auto vo : RenderList)
	{
		if (!vo->IsActive()) continue;
		if (vo->Type() != OBJTP_VESSEL) continue;
		VkVVessel *vv = ((VkVVessel*)vo);
		VESSEL* vessel = vv->GetInterface();
		uint32_t nemitter = vessel->LightEmitterCount();
		for (uint32_t j = 0; j < nemitter; j++) {
			const LightEmitter* em = vessel->GetLightEmitter(j);
			if (!em->IsActive()) continue;
			FVECTOR3 pos = TransformCoord(VkVec3(em->GetPosition()), *(vv->MWorld()));
			FVECTOR3 dir = TransformNormal(VkVec3(em->GetDirection()), *(vv->MWorld()));
			_emitters emit = { vv, em, pos, dir, 0.0f };
			emitList.push_back(emit);
		}	
	}
}

// Initialize and clear local lights
//
void VkScene::ClearLocalLights()
{
	if (LocalLights.size() == 0) LocalLights.resize(nLights);
	for (auto &x : LocalLights) x.Reset();

	if (!g_pLightsUBO) {
		uint32_t data[4] = { 0, 0, 0, 0 };
		uint32_t size = sizeof(VkLight) * LocalLights.size();
		g_pLightsUBO = new slmBuffer(VkSwapchain::kMaxFramesInFlight, size + sizeof(data), true, "g_pLightsUBO");
		g_pLightsUBO->Update(data, 16, LocalLights.data(), size);
	}
}


// Activate nLights for a selected vessel visual
//
void VkScene::ActivateLocalLights(VkVVessel *vv, bool bInterior)
{
	if (!vv) return;

	FVECTOR3 tgt_pos = VkVec3(vv->PosFromCamera());
	float rad = vv->GetBoundingSphereRadius();
	std::vector<const _emitters*> list;

	for (auto &emitter : emitList)
	{
		LightEmitter::VISIBILITY vis = emitter.emit->GetVisibility();

		if (vis != LightEmitter::VIS_ALWAYS) {
			if ((vis == LightEmitter::VIS_COCKPIT) && (bInterior == false)) continue;
			if ((vis == LightEmitter::VIS_EXTERNAL) && (bInterior == true)) continue;
		}

		FVECTOR3 dst = tgt_pos - emitter.pos;
		float dist = length(dst);
		float dist2 = dist * dist;
		const double *att = ((PointLight*)emitter.emit)->GetAttenuation();
		const double intens = ((PointLight*)emitter.emit)->GetIntensity();

		emitter.effectivity = intens / (att[0] + att[1] * dist + att[2] * dist2);
		if ((dist > (rad * 3.0f)) && (emitter.effectivity < 0.01f)) continue; // Too dim, ignore

		if (emitter.emit->GetType() == LightEmitter::LT_SPOT)
		{
			float P = float(((SpotLight*)emitter.emit)->GetPenumbra());
			if (P > 3.05f) P = 3.05f;
			float tanp = tan(P * 0.5f);
			float cosp = cos(P * 0.5f);
			float x = dot(dst, emitter.dir);
			float d = (sqrt(dist2 - x * x) - x * tanp) * cosp;
			if (d > rad) continue; // Light cone doesn't intersect the target sphere	
		}
		list.push_back(&emitter);
	}

	//Sort from most effective to least effective
	std::sort(list.begin(), list.end(), [](const _emitters *a, const _emitters *b)
		{ return a->effectivity > b->effectivity;});

	uint32_t count = std::min(list.size(), nLights);
	for (auto &x : LocalLights) x.Reset(); // Reset lights to 'safe' non-emitting state

	for (uint32_t i = 0; i < count; i++) {
		LocalLights[i].UpdateLight(list[i]->emit, list[i]->pos, list[i]->dir);
	}

	// number of 4 light packs
	uint32_t packs = (count + 3) / 4;
	uint32_t data[4] = { packs, 0, 0, 0 };
	uint32_t size = sizeof(VkLight) * packs * 4;

	//Fill the UBO with light count and data arrays
	g_pLightsUBO->Update(data, 16, LocalLights.data(), size);
}


void VkScene::InitializeSceneUBO(VkSwapchain &swap, bool bViewOnly)
{
	// Shared data structure for rendering Vessels and Base objects
	// Object reference is Camera Proxy gbody
	// pSceneConstUBO object can be reinitialized to render secondary scenes such as reflections and custom camera views
	//
	if (!g_pSceneConstUBO) g_pSceneConstUBO = new slmBuffer(VkSwapchain::kMaxFramesInFlight, sizeof(PerSceneUBO), true, "g_pSceneConstUBO");

	if (bViewOnly) {
		ubo.mViewProj = Camera.mProjView;
		g_pSceneConstUBO->Update(&ubo);
		return;
	}

	VECTOR3 pla, sun;
	OBJHANDLE hSun = oapiGetGbodyByIndex(0);
	OBJHANDLE hPlanet = GetCameraProxyBody();
	OBJHANDLE hFocus = oapiGetFocusObject();

	VECTOR3 cam = GetCameraGPos();
	oapiGetGlobalPos(hPlanet, &pla);
	oapiGetGlobalPos(hSun, &sun);

	double rho0 = 1.0;
	double len = length(cam - pla);
	double rad = oapiGetSize(hPlanet);

	sun = unit(sun - cam);	// Vector pointing to sun from camera
	cam = unit(cam - pla);	// Vector pointing to cam from planet

	const ATMCONST *atm = oapiGetPlanetAtmConstants(hPlanet);

	FVECTOR4 color = FVECTOR4(bg_rgba);

	if (atm) {
		color = FVECTOR4(FVECTOR3(atm->color0), 1.0f);
		rho0 = float(atm->rho0);
	}

	color *= g_vkConfig->PlanetGlow;
	float rl = float(rad / len);
	float proxy_size = asin(std::min(1.0f, rl)) + float(40.0 * PI / 180.0);

	

	ubo.atmColor = color.rgb;
	ubo.sunColor = FVECTOR4(1, 1, 1, 0);
	ubo.sunDir = FVECTOR3(-sun); //sunLight.Dir;
	ubo.camPos = FVECTOR3(cam);
	ubo.glowConst = 0.5f; // g_vkConfig->PlanetGlow;
	ubo.mViewProj = Camera.mProjView;
	ubo.proxySize = cos(proxy_size);
	ubo.invProxySize = 1.0f / (1.0f - ubo.proxySize);
	ubo.ambient = 0.01f;

	g_pSceneConstUBO->Update(&ubo);
}


void VkScene::RenderMainScene(VkSwapchain &swapchain)
{
	++g_currentFrame;

	UpdateCameraFromOrbiter(RENDERPASS_MAINSCENE);

	for (VOBJREC *pv = vobjFirst; pv; pv = pv->next) {
		if (pv->vobj) {
			pv->vobj->Update(true);
			if (pv->type == OBJTP_VESSEL)
				pv->vobj->UpdateAnimations(true);
		}
	}

	UpdateCamVis();

	ProcessLocalLights();
	InitializeSceneUBO(swapchain);

	const VkCommandBuffer cmd = swapchain.CurrentCommandBuffer();
	const uint32_t frameIdx = swapchain.CurrentFrameIndex();
	const bool canRecord = swapchain.IsFrameRecording() && cmd != VK_NULL_HANDLE;

	VkVVessel *vFocus = nullptr;
	if (oapiCameraInternal())
		vFocus = dynamic_cast<VkVVessel *>(GetVisObject(oapiGetFocusObject()));

	if (canRecord) {
		if (meshRenderer)
			meshRenderer->BeginFrame(frameIdx);
		if (planetRenderer)
			planetRenderer->BeginFrame(frameIdx);

		for (VkVObject *vo : planetList) {
			if (vo && vo->IsActive())
				vo->PrepareRender(cmd, frameIdx, false);
		}
		for (VkVObject *vo : RenderList) {
			if (vo)
				vo->PrepareRender(cmd, frameIdx, false);
		}
	}

	const VkClearColorValue clearCol = {
		{ float(sky_color.x), float(sky_color.y), float(sky_color.z), 1.0f }
	};

	double camAGL = Camera.elev;
	if (Camera.hObj_proxy && oapiGetObjectType(Camera.hObj_proxy) == OBJTP_PLANET)
		camAGL -= oapiSurfaceElevation(Camera.hObj_proxy, Camera.lng, Camera.lat);
	const bool bSplitDepth = (camAGL > 2e3);

	if (swapchain.BeginScenePass(true, clearCol, true, 1.0f, true)) {
		if (celSphere)
			celSphere->Render(cmd);

		if (bSplitDepth) {
			const float pNear = std::min(1e3f, std::max(100.0f, float(camAGL * 0.25)));
			PushCameraFrustumLimits(pNear, 3e8f);
			for (VkVObject *vo : planetList) {
				if (!vo || !vo->IsActive())
					continue;
				if (vo->Type() == OBJTP_STAR) {
					PushCameraFrustumLimits(1.0f, 1e6f);
					vo->Render(cmd);
					PopCameraFrustumLimits();
				} else {
					vo->Render(cmd);
				}
			}
			PopCameraFrustumLimits();
			swapchain.ClearSceneDepth(1.0f);
		} else {
			for (VkVObject *vo : planetList) {
				if (!vo || !vo->IsActive())
					continue;
				if (vo->Type() == OBJTP_STAR) {
					PushCameraFrustumLimits(1.0f, 1e6f);
					vo->Render(cmd);
					PopCameraFrustumLimits();
				} else {
					vo->Render(cmd);
				}
			}
		}

		for (VkVObject *vo : RenderList) {
			if (auto *vessel = dynamic_cast<VkVVessel *>(vo)) {
				ActivateLocalLights(vessel, false);
				vessel->RenderStage(cmd, false, false);
			}
		}
		for (VkVObject *vo : RenderList) {
			if (auto *vessel = dynamic_cast<VkVVessel *>(vo)) {
				ActivateLocalLights(vessel, false);
				vessel->RenderStage(cmd, false, true);
			}	
		}

		swapchain.EndScenePass();
	}

	if (canRecord && vFocus) {
		vFocus->PrepareRender(cmd, frameIdx, true);

		const float vcFar = std::max(10.0f, float(oapiGetSize(oapiGetFocusObject()) * 2.0));
		PushCameraFrustumLimits(0.05f, vcFar);
		if (swapchain.BeginScenePass(false, clearCol, true, 1.0f, true)) {
			InitializeSceneUBO(swapchain, true);
			ActivateLocalLights(vFocus, true);
			vFocus->RenderStage(cmd, true, false);
			vFocus->RenderStage(cmd, true, true);
			swapchain.EndScenePass();
		}
		PopCameraFrustumLimits();
	}

	/*const VCHUDSPEC *hudspec = nullptr;
	auto surf = (VkSurfNative*)gc->GetVCHUDSurface(&hudspec);
	swapchain.Blit(surf, nullptr, 0, 0, 0);*/


	// Display Orbiter's debug string
	//
	std::string dbg = oapiDebugString();
	if (dbg.size() > 1)	{
		auto pSketch = gc->clbkGetSketchpad(0);
		pSketch->SetTextColor(0xFFFFFFFF);
		std::string str;
		std::stringstream ss(dbg);
		std::vector<std::string> list;
		while (std::getline(ss, str, '\n')) list.push_back(str);
		uint32_t lines = list.size();
		uint32_t lineheight = 20;
		for (uint32_t i = 0; i < lines; i++)
			pSketch->Text(2, viewH - 2 - (lineheight * (lines - i)), list[i].c_str(), list[i].size());
		gc->clbkReleaseSketchpad(pSketch);
	}
}

namespace {

constexpr double kLabelDistLimit = 0.6;

void PrepareMarkerContext(
	VkCelSphere *celSphere,
	oapi::Sketchpad *&pSkp,
	oapi::Font *font,
	COLORREF col,
	oapi::Pen *pen,
	oapi::Sketchpad::TAlign_horizontal tah,
	oapi::Sketchpad::TAlign_vertical tav)
{
	celSphere->EnsureMarkerDrawingContext(&pSkp, font, col, pen);
	if (pSkp) {
		pSkp->SetTextAlign(tah, tav);
		pSkp->SetBrush(nullptr);
	}
}

void DrawObjectMarker(
	const VkScene *scn,
	VkCelSphere *celSphere,
	oapi::Sketchpad *pSkp,
	const VECTOR3 &gpos,
	const std::string &label1,
	const std::string &label2,
	int mode,
	int scale)
{
	if (!pSkp || !celSphere || !scn)
		return;
	const VECTOR3 dp = gpos - scn->GetCameraGPos();
	const double len = length(dp);
	if (len < 1e-9)
		return;
	celSphere->RenderMarker(pSkp, dp / len, label1, label2, mode, scale);
}

void RenderPlanetSurfaceMarkers(
	const VkScene *scn,
	oapi::VulkanClient *gc,
	VkCelSphere *celSphere,
	oapi::Sketchpad *&pSkp,
	OBJHANDLE hObj,
	double cdist,
	DWORD mkrmode,
	DWORD viewH)
{
	const int *pLblEngine = static_cast<const int *>(oapiGetObjectParam(hObj, OBJPRM_PLANET_LABELENGINE));
	const int labelEngine = pLblEngine ? *pLblEngine : 0;
	const double tanAp = std::max(1e-6, scn->GetTanAp());

	MATRIX3 prot{};
	VECTOR3 ppos{};
	oapiGetRotationMatrix(hObj, &prot);
	oapiGetGlobalPos(hObj, &ppos);
	const VECTOR3 cpos = tmul(prot, scn->GetCameraGPos() - ppos);

	if (labelEngine < 2 && (mkrmode & MKR_LMARK)) {
		const double apprad = oapiGetSize(hObj) / (std::max(1.0, cdist) * tanAp);
		const oapi::GraphicsClient::LABELLIST *list = nullptr;
		const DWORD nlist = gc->GetSurfaceMarkers(hObj, &list);

		for (DWORD n = 0; n < nlist; ++n) {
			if (!list[n].active || apprad * list[n].distfac <= kLabelDistLimit)
				continue;

			const int size = int(double(viewH) / 80.0 * list[n].size + 0.5);
			const DWORD col = DWORD(std::max(0, list[n].colour));
			PrepareMarkerContext(
				celSphere, pSkp, celSphere->MarkerFont(), celSphere->MarkerColor(col), celSphere->MarkerPen(col),
				oapi::Sketchpad::CENTER, oapi::Sketchpad::BOTTOM);
			if (!pSkp)
				continue;

			for (const oapi::GraphicsClient::LABELSPEC &ls : list[n].marker) {
				if (dotp(ls.pos, cpos - ls.pos) >= 0.0) {
					const VECTOR3 sp = mul(prot, ls.pos) + ppos;
					DrawObjectMarker(scn, celSphere, pSkp, sp, ls.label[0], ls.label[1], list[n].shape, size);
				}
			}
		}
	}

	if (mkrmode & MKR_BMARK) {
		const DWORD nb = oapiGetBaseCount(hObj);
		if (nb == 0)
			return;

		const int size = int(double(viewH) / 80.0);
		PrepareMarkerContext(
			celSphere, pSkp, celSphere->MarkerFont(), celSphere->MarkerColor(0), celSphere->MarkerPen(0),
			oapi::Sketchpad::CENTER, oapi::Sketchpad::BOTTOM);
		if (!pSkp)
			return;

		for (DWORD b = 0; b < nb; ++b) {
			const OBJHANDLE hBase = oapiGetBaseByIndex(hObj, b);
			VECTOR3 bpos{};
			oapiGetGlobalPos(hBase, &bpos);
			bpos = tmul(prot, bpos - ppos);
			const double apprad = 8000e3 / (std::max(1.0, length(cpos - bpos)) * tanAp);
			if (dotp(bpos, cpos - bpos) >= 0.0 && apprad > kLabelDistLimit) {
				char name[64]{};
				oapiGetObjectName(hBase, name, int(sizeof(name) - 1));
				const VECTOR3 sp = mul(prot, bpos) + ppos;
				DrawObjectMarker(scn, celSphere, pSkp, sp, std::string(name), std::string(), 0, size);
			}
		}
	}
}

void DrawNamedObjectMarker(
	const VkScene *scn,
	VkCelSphere *celSphere,
	oapi::Sketchpad *&pSkp,
	OBJHANDLE hObj,
	int scale)
{
	VECTOR3 pos{};
	char name[256]{};
	oapiGetObjectName(hObj, name, int(sizeof(name) - 1));
	oapiGetGlobalPos(hObj, &pos);
	PrepareMarkerContext(
		celSphere, pSkp, celSphere->MarkerFont(), celSphere->MarkerColor(0), celSphere->MarkerPen(0),
		oapi::Sketchpad::CENTER, oapi::Sketchpad::BOTTOM);
	DrawObjectMarker(scn, celSphere, pSkp, pos, std::string(name), std::string(), 0, scale);
}

} // namespace

void VkScene::RenderObjectMarker(
	oapi::Sketchpad *pSkp,
	const VECTOR3 &gpos,
	const std::string &label1,
	const std::string &label2,
	int mode,
	int scale) const
{
	DrawObjectMarker(this, celSphere.get(), pSkp, gpos, label1, label2, mode, scale);
}

void VkScene::RenderOverlay()
{
	if (celSphere)
		celSphere->RenderOverlay();

	if (!gc || !celSphere)
		return;

	DWORD mkrmode = 0;
	if (const void *prm = gc->GetConfigParam(CFGPRM_SURFMARKERFLAG))
		mkrmode = *static_cast<const DWORD *>(prm);

	oapi::Sketchpad *pSkp = nullptr;
	const int markerScale = int(viewH / 80);

	if (mkrmode & MKR_ENABLE) {
		for (VkVObject *vo : planetList) {
			if (!vo)
				continue;
			const OBJHANDLE hObj = vo->Object();

			if (mkrmode & MKR_CMARK)
				DrawNamedObjectMarker(this, celSphere.get(), pSkp, hObj, markerScale);

			if (vo->IsActive() && (mkrmode & MKR_SURFMARK) && oapiGetObjectType(hObj) == OBJTP_PLANET)
				RenderPlanetSurfaceMarkers(this, gc, celSphere.get(), pSkp, hObj, vo->CamDist(), mkrmode, viewH);
		}

		if (mkrmode & MKR_VMARK) {
			for (VkVObject *vo : RenderList) {
				if (vo && vo->IsActive())
					DrawNamedObjectMarker(this, celSphere.get(), pSkp, vo->Object(), markerScale);
			}
		}
	}

	if ((mkrmode & MKR_ENABLE) && (mkrmode & MKR_LMARK)) {
		int fontIdx = -1;
		for (VkVObject *vo : planetList) {
			if (!vo || oapiGetObjectType(vo->Object()) != OBJTP_PLANET)
				continue;
			auto *vp = static_cast<VkVPlanet *>(vo);
			const int *pLblEngine = static_cast<const int *>(oapiGetObjectParam(vo->Object(), OBJPRM_PLANET_LABELENGINE));
			if (!pLblEngine || *pLblEngine != 2)
				continue;

			if (!vp->LabelsActive())
				vp->ActivateLabels(true);

			celSphere->EnsureMarkerDrawingContext(&pSkp, nullptr, 0, celSphere->MarkerPen(6));
			if (pSkp) {
				vp->RenderLabels(static_cast<VkPad *>(pSkp), labelFont, &fontIdx);
				fontIdx = -1;
			}
		}
		surfLabelsActive = true;
	} else if (surfLabelsActive) {
		for (VOBJREC *pv = vobjFirst; pv; pv = pv->next) {
			if (pv->vobj && pv->type == OBJTP_PLANET)
				static_cast<VkVPlanet *>(pv->vobj)->ActivateLabels(false);
		}
		surfLabelsActive = false;
	}

	if (pSkp)
		gc->clbkReleaseSketchpad(pSkp);
}

void VkScene::SetCameraAperture(float ap, float as)
{
	Camera.aperture = std::max(0.01f, ap);
	Camera.aspect = (as > 0.0f) ? as : 1.0f;

	const float tanap = std::tanf(Camera.aperture);
	Camera.vh = tanap;
	Camera.vw = tanap * Camera.aspect;
	Camera.vhf = std::sqrtf(1.0f + Camera.vh * Camera.vh);
	Camera.vwf = std::sqrtf(1.0f + Camera.vw * Camera.vw);
	Camera.apsq = tanap * std::sqrtf(1.0f + Camera.aspect * Camera.aspect);

	Camera.mProj.Zero();
	Camera.mProj.m11 = 1.0f / (Camera.aspect * tanap);
	Camera.mProj.m22 = 1.0f / tanap;
	const float nfDiff = std::max(0.01f, Camera.farplane - Camera.nearplane);
	Camera.mProj.m33 = Camera.farplane / nfDiff;
	Camera.mProj.m43 = Camera.mProj.m33 * (-Camera.nearplane);
	Camera.mProj.m34 = 1.0f;

	Camera.mProjView = VkMatMul(Camera.mView, Camera.mProj);

	oapi::FMATRIX4 mProjInf = Camera.mProj;
	mProjInf.m33 = 1.0f - 1e-6f;
	mProjInf.m43 = -Camera.nearplane;
	Camera.mProjViewInf = VkMatMul(Camera.mView, mProjInf);
}

void VkScene::SetCameraFrustumLimits(double nearlimit, double farlimit)
{
	Camera.nearplane = float(std::max(0.05, nearlimit));
	Camera.farplane = float(std::max(double(Camera.nearplane) + 10.0, farlimit));
	SetCameraAperture(Camera.aperture, Camera.aspect);
}

bool VkScene::UpdateCameraFromOrbiter(DWORD dwPass)
{
	(void)dwPass;
	oapiCameraGlobalPos(&Camera.pos);
	oapiCameraGlobalDir(&Camera.dir);
	Camera.hTarget = oapiCameraTarget();

	MATRIX3 grot{};
	oapiCameraRotationMatrix(&grot);

	Camera.mView.Ident();
	VkMatSetRotation(&Camera.mView, &grot);

	Camera.x = oapi::FVECTOR3(float(grot.m11), float(grot.m21), float(grot.m31));
	Camera.y = oapi::FVECTOR3(float(grot.m12), float(grot.m22), float(grot.m32));
	Camera.z = oapi::FVECTOR3(float(grot.m13), float(grot.m23), float(grot.m33));

	Camera.hObj_proxy = oapiCameraProxyGbody();
	Camera.hNear = Camera.hObj_proxy;
	Camera.hGravRef = Camera.hObj_proxy;

	if (Camera.hObj_proxy) {
		if (!GetVisObject(Camera.hObj_proxy))
			AddVisualRec(Camera.hObj_proxy);

		Camera.vProxy = GetVisObject(Camera.hObj_proxy);
		Camera.vNear = Camera.vProxy;
		Camera.vGravRef = Camera.vProxy;

		VECTOR3 ppos;
		oapiGetGlobalPos(Camera.hObj_proxy, &ppos);
		const VECTOR3 dp = Camera.pos - ppos;
		const double distProxy = length(dp);
		const double radProxy = oapiGetSize(Camera.hObj_proxy);
		Camera.alt_proxy = distProxy - radProxy;
		Camera.alt_near = Camera.alt_proxy;
		Camera.elev = Camera.alt_proxy;
		if (distProxy > 1.0)
			Camera.upos = VkVec3(dp / distProxy);
		oapiGlobalToEqu(Camera.hObj_proxy, Camera.pos, &Camera.lng, &Camera.lat, &Camera.elev);
		Camera.elev -= radProxy;
	} else {
		Camera.vProxy = nullptr;
		Camera.vNear = nullptr;
		Camera.vGravRef = nullptr;
		Camera.alt_proxy = 0.0;
		Camera.alt_near = 0.0;
		Camera.elev = 0.0;
	}

	const float aspect = (viewH > 0) ? (float(viewW) / float(viewH)) : 1.0f;
	SetCameraAperture(float(oapiCameraAperture()), aspect);
	return true;
}

bool VkScene::SetupInternalCamera(oapi::FMATRIX4 *mView, VECTOR3 *pos, double apr, double asp)
{
	if (!mView || !pos)
		return false;

	Camera.pos = *pos;
	Camera.mView = *mView;
	Camera.x = oapi::FVECTOR3(mView->m11, mView->m21, mView->m31);
	Camera.y = oapi::FVECTOR3(mView->m12, mView->m22, mView->m32);
	Camera.z = oapi::FVECTOR3(mView->m13, mView->m23, mView->m33);
	Camera.dir = _V(double(Camera.z.x), double(Camera.z.y), double(Camera.z.z));
	SetCameraAperture(float(apr), float(asp));
	return true;
}

void VkScene::PushCamera()
{
	CameraStack.push(Camera);
}

void VkScene::PopCamera()
{
	if (!CameraStack.empty()) {
		Camera = CameraStack.top();
		CameraStack.pop();
	}
}

oapi::FMATRIX4 VkScene::PushCameraFrustumLimits(float nearlimit, float farlimit)
{
	FRUSTUM fr{ Camera.nearplane, Camera.farplane };
	FrustumStack.push(fr);
	SetCameraFrustumLimits(nearlimit, farlimit);
	return Camera.mProjView;
}

oapi::FMATRIX4 VkScene::PopCameraFrustumLimits()
{
	if (!FrustumStack.empty()) {
		const FRUSTUM fr = FrustumStack.top();
		FrustumStack.pop();
		SetCameraFrustumLimits(fr.znear, fr.zfar);
	}
	return Camera.mProjView;
}

void VkScene::BeginPass(DWORD dwPass)
{
	PassStack.push(dwPass);
}

void VkScene::PopPass()
{
	if (!PassStack.empty())
		PassStack.pop();
}

DWORD VkScene::GetRenderPass() const
{
	if (PassStack.empty())
		return RENDERPASS_MAINSCENE;
	return PassStack.top();
}

bool VkScene::IsVisibleInCamera(const oapi::FVECTOR3 *pCnt, float radius) const
{
	if (!pCnt)
		return false;

	float z = Camera.z.x * pCnt->x + Camera.z.y * pCnt->y + Camera.z.z * pCnt->z;
	if (z < -radius)
		return false;
	if (z < 0.0f)
		z = -z;

	float y = Camera.y.x * pCnt->x + Camera.y.y * pCnt->y + Camera.y.z * pCnt->z;
	if (y < 0.0f)
		y = -y;
	if (y - (radius * Camera.vhf) > (Camera.vh * z))
		return false;

	float x = Camera.x.x * pCnt->x + Camera.x.y * pCnt->y + Camera.x.z * pCnt->z;
	if (x < 0.0f)
		x = -x;
	if (x - (radius * Camera.vwf) > (Camera.vw * z))
		return false;

	return true;
}

bool VkScene::WorldToScreenSpace(const VECTOR3 &wpos, oapi::IVECTOR2 *pt, const oapi::FMATRIX4 *pVP, float clip) const
{
	if (!pt || viewW == 0 || viewH == 0)
		return false;

	oapi::FVECTOR3 homog;
	const oapi::FVECTOR3 pos = VkVec3(wpos);
	const oapi::FMATRIX4 *vp = pVP ? pVP : &Camera.mProjView;
	if (!VkMatVectorMatrixMultiply(&homog, &pos, vp))
		return false;

	// Check unprojected clip w directly
	const float w = pos.x * vp->m14 + pos.y * vp->m24 + pos.z * vp->m34 + vp->m44;
	if (w < 0.0f)
		return false;

	const bool clipped = (homog.x < -clip || homog.x > clip || homog.y < -clip || homog.y > clip);
	if (std::hypot(homog.x, homog.y) < 1e-6) {
		pt->x = long(viewW / 2);
		pt->y = long(viewH / 2);
	} else {
		pt->x = long((float(viewW) * 0.5f * (1.0f + homog.x)) + 0.5f);
		pt->y = long((float(viewH) * 0.5f * (1.0f - homog.y)) + 0.5f);
	}
	return !clipped;
}

bool VkScene::WorldToScreenSpace2(const VECTOR3 &wpos, oapi::FVECTOR2 *pt, const oapi::FMATRIX4 *pVP, float clip) const
{
	if (!pt || viewW == 0 || viewH == 0)
		return false;

	oapi::FVECTOR3 homog;
	const oapi::FVECTOR3 pos = VkVec3(wpos);
	const oapi::FMATRIX4 *vp = pVP ? pVP : &Camera.mProjView;
	if (!VkMatVectorMatrixMultiply(&homog, &pos, vp))
		return false;

	const float w = pos.x * vp->m14 + pos.y * vp->m24 + pos.z * vp->m34 + vp->m44;
	bool clipped = (w < 0.0f) || (homog.x < -clip || homog.x > clip || homog.y < -clip || homog.y > clip);

	if (std::hypot(homog.x, homog.y) < 1e-6) {
		pt->x = float(viewW) * 0.5f;
		pt->y = float(viewH) * 0.5f;
	} else {
		pt->x = (float(viewW) * 0.5f * (1.0f + homog.x)) + 0.5f;
		pt->y = (float(viewH) * 0.5f * (1.0f - homog.y)) + 0.5f;
	}
	return !clipped;
}

bool VkScene::CameraDirection2Viewport(const VECTOR3 &dir, int &x, int &y) const
{
	const DWORD width = Camera.viewportW ? Camera.viewportW : viewW;
	const DWORD height = Camera.viewportH ? Camera.viewportH : viewH;
	if (width == 0 || height == 0)
		return false;

	const oapi::FVECTOR3 idir(-float(dir.x), -float(dir.y), -float(dir.z));
	const float w =
		idir.x * Camera.mProjView.m14 +
		idir.y * Camera.mProjView.m24 +
		idir.z * Camera.mProjView.m34 +
		Camera.mProjView.m44;
	if (w <= 1e-5f)
		return false;

	oapi::FVECTOR3 homog;
	if (!VkMatVectorMatrixMultiply(&homog, &idir, &Camera.mProjView))
		return false;

	if (homog.x >= -1.0f && homog.x <= 1.0f && homog.y >= -1.0f && homog.y <= 1.0f && homog.z >= 0.0f) {
		if (std::hypot(homog.x, homog.y) < 1e-6) {
			x = int(width / 2);
			y = int(height / 2);
		} else {
			x = int(float(width) * 0.5f * (1.0f + homog.x));
			y = int(float(height) * 0.5f * (1.0f - homog.y));
		}
		return true;
	}
	return false;
}

void VkScene::GetCameraLngLat(double *lng, double *lat) const
{
	if (lng) *lng = Camera.lng;
	if (lat) *lat = Camera.lat;
}
