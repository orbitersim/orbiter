// ==============================================================
// VkVBase.cpp
// Visual representation of a surface base
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkVBase.h"
#include "VkAABBUtil.h"
#include "VkBeaconArray.h"
#include "VkConfig.h"
#include "VkContext.h"
#include "VkLog.h"
#include "VkMeshRenderer.h"
#include "VkRunwayLights.h"
#include "VkScene.h"
#include "VkSurface.h"
#include "VkSwapchain.h"
#include "VkVPlanet.h"
#include "VulkanClient.h"
#include <algorithm>
#include <cmath>

namespace {

inline bool IsValidSurf(const oapi::VulkanClient *gc, const VkSurfNative *s)
{
	return gc && s && gc->IsValidSurface(s) && s->GetImageView() != VK_NULL_HANDLE;
}

VkMeshDrawUBO BuildBaseDrawUBO(
	const VkScene *scn,
	const oapi::FMATRIX4 &mWorld,
	const VkSun &sun)
{
	VkMeshDrawUBO ubo{};
	if (!scn)
		return ubo;

	ubo.mViewProj = *scn->GetProjectionViewMatrix();
	ubo.mWorld    = mWorld;
	ubo.sunDir    = oapi::FVECTOR4(sun.Dir.x, sun.Dir.y, sun.Dir.z, sun.Ambient);
	ubo.sunColor  = oapi::FVECTOR4(sun.Color.x, sun.Color.y, sun.Color.z, sun.Transmission);
	return ubo;
}

} // namespace

VkVBase::VkVBase(OBJHANDLE _hObj, const VkScene *scene, VkVPlanet *_vP)
	: VkVObject(_hObj, scene)
	, vP(_vP)
{
	if (!hObj || !scn)
		return;

	hPlanet = oapiGetBasePlanet(hObj);
	if (!vP && hPlanet)
		vP = dynamic_cast<VkVPlanet *>(scn->GetVisObject(hPlanet));

	const double sunAngleDeg = g_vkConfig ? g_vkConfig->SunAngle : 10.0;
	csun_lights = std::sin(RAD * sunAngleDeg);

	// Compute transformations between base-local and planet-local frames
	if (hPlanet) {
		MATRIX3 plrot{}, baseRot{};
		VECTOR3 relpos{ 0.0, 0.0, 0.0 };
		oapiGetRotationMatrix(hPlanet, &plrot);
		oapiGetRotationMatrix(hObj, &baseRot);
		oapiGetRelativePos(hObj, hPlanet, &relpos);
		vLocalPos  = tmul(plrot, relpos);
		mGlobalRot = mul(transp(plrot), baseRot);
		ToLocal(_V(0.0, 0.0, 0.0), &lng, &lat);
	} else {
		mGlobalRot = identity();
	}

	if (const VkSun *sun = scn->GetSunLight())
		baseSun = *sun;

	if (gc) {
		const DWORD _ntile = gc->GetBaseTileList(_hObj, &tspec);
		if (_ntile > 0 && tspec && (!vP || vP->GetTileVer() < 2)) {
			ntile = _ntile;
			std::vector<const MESHGROUPEX *> grps(ntile);
			std::vector<SURFHANDLE> surfs(ntile);
			for (DWORD i = 0; i < ntile; ++i) {
				const DWORD ng = tspec[i].mesh ? oapiMeshGroupCount(tspec[i].mesh) : 0;
				grps[i]  = (ng > 0) ? oapiMeshGroupEx(tspec[i].mesh, 0) : nullptr;
				surfs[i] = tspec[i].tex;
			}
			tilemesh = std::make_unique<VkMesh>(gc, ntile, grps.data(), surfs.data());
			tilemesh->SetName("BaseTile");
		}

		MESHHANDLE *sbs = nullptr;
		MESHHANDLE *sas = nullptr;
		DWORD nsbs = 0;
		DWORD nsas = 0;
		gc->GetBaseStructures(_hObj, &sbs, &nsbs, &sas, &nsas);

		if (nsbs > 0 && sbs) {
			structure_bs.reserve(nsbs);
			for (DWORD i = 0; i < nsbs; ++i) {
				if (!sbs[i])
					continue;
				structure_bs.push_back(std::make_unique<VkMesh>(gc, sbs[i]));
			}
		}

		if (nsas > 0 && sas) {
			structure_as.reserve(nsas);
			for (DWORD i = 0; i < nsas; ++i) {
				if (!sas[i])
					continue;
				structure_as.push_back(std::make_unique<VkMesh>(gc, sas[i]));
			}
		}

		MESHHANDLE *scol = nullptr;
		DWORD nscol = 0;
		gc->GetBaseCollisionStructures(_hObj, &scol, &nscol);
		if (nscol > 0 && scol) {
			structure_col.reserve(nscol);
			for (DWORD i = 0; i < nscol; ++i) {
				if (!scol[i])
					continue;
				structure_col.push_back(std::make_unique<VkMesh>(gc, scol[i]));
			}
		}
	}

	const double simt = oapiGetSimTime();
	Tchk = simt - 2.0;

	CreateRunwayLights();
	CreateTaxiLights();
	UpdateBoundingBox();
}

VkVBase::~VkVBase() = default;

VECTOR3 VkVBase::ToLocal(const VECTOR3 &pos, double *lngOut, double *latOut) const
{
	const VECTOR3 vLoc = mul(mGlobalRot, pos) + vLocalPos;
	if (hPlanet && (lngOut || latOut)) {
		double l = 0.0;
		double b = 0.0;
		double rad = 0.0;
		oapiLocalToEqu(hPlanet, vLoc, &l, &b, &rad);
		if (lngOut)
			*lngOut = l;
		if (latOut)
			*latOut = b;
	}
	return vLoc;
}

VECTOR3 VkVBase::FromLocal(const VECTOR3 &pos) const
{
	return tmul(mGlobalRot, pos - vLocalPos);
}

void VkVBase::CreateRunwayLights()
{
	if (!gc || !hObj)
		return;
	if (const char *file = oapiGetObjectFileName(hObj))
		VkRunwayLights::CreateRunwayLights(gc, this, scn, file, runwayLights);
}

void VkVBase::CreateTaxiLights()
{
	if (!gc || !hObj)
		return;
	if (const char *file = oapiGetObjectFileName(hObj))
		VkTaxiLights::CreateTaxiLights(gc, hObj, scn, file, taxiLights);
}

DWORD VkVBase::GetMeshCount()
{
	return DWORD(structure_bs.size() + structure_as.size() + (tilemesh ? 1u : 0u));
}

double VkVBase::GetElevation() const
{
	if (!hObj || !hPlanet)
		return 0.0;
	VECTOR3 bp{ 0.0, 0.0, 0.0 };
	oapiGetRelativePos(hObj, hPlanet, &bp);
	return length(bp) - oapiGetSize(hPlanet);
}

void VkVBase::UpdateBoundingBox()
{
	VkInitAABB(&BBox);
	if (tilemesh)
		VkAddAABB(&tilemesh->GetBoundingBox(), nullptr, &BBox);
	for (const auto &m : structure_bs) {
		if (m)
			VkAddAABB(&m->GetBoundingBox(), nullptr, &BBox);
	}
	for (const auto &m : structure_as) {
		if (m)
			VkAddAABB(&m->GetBoundingBox(), nullptr, &BBox);
	}
	if ((!runwayLights.empty() || !taxiLights.empty()) && BBox.bs.w < 1500.0f) {
		const oapi::FVECTOR3 ext(1500.0f, 100.0f, 1500.0f);
		const oapi::FVECTOR3 negExt(-1500.0f, -100.0f, -1500.0f);
		VkAddPointAABB(&BBox, &ext);
		VkAddPointAABB(&BBox, &negExt);
	}
	VkUpdateAABB(&BBox);
}

bool VkVBase::GetMinMaxDistance(float *zmin, float *zmax, float *dmin)
{
	if (!scn || !zmin || !zmax || !dmin)
		return false;
	if (cdist > 10e6)
		return false;

	const oapi::FVECTOR4 fov = VkLinearFieldOfView(scn->GetProjectionMatrix());
	const oapi::FMATRIX4 mWorldView = VkMatMul(mWorld, *scn->GetViewMatrix());

	if (tilemesh)
		tilemesh->ComputeMinMaxDistance(mWorldView, &fov, zmin, zmax, dmin);

	for (const auto &m : structure_bs) {
		if (m)
			VkComputeMinMaxDistance(&m->GetBoundingBox(), &mWorldView, &fov, zmin, zmax, dmin);
	}
	for (const auto &m : structure_as) {
		if (m)
			VkComputeMinMaxDistance(&m->GetBoundingBox(), &mWorldView, &fov, zmin, zmax, dmin);
	}
	return true;
}

bool VkVBase::Update(bool bMainScene)
{
	if (!VkVObject::Update(bMainScene))
		return false;

	if (!vP && hPlanet && scn)
		vP = dynamic_cast<VkVPlanet *>(scn->GetVisObject(hPlanet));

	if (scn && scn->GetSunLight())
		baseSun = *scn->GetSunLight();

	const VECTOR3 sdir = tmul(grot, sundir);
	const double csun = sdir.y;
	const float sunVis = float(std::clamp((csun + 0.03) / 0.11, 0.0, 1.0));
	baseSun.Color.x *= sunVis;
	baseSun.Color.y *= sunVis;
	baseSun.Color.z *= sunVis;

	const double simt = oapiGetSimTime();
	if (std::fabs(simt - Tchk) >= 1.0 || !lightsInitialized) {
		const bool night = (csun < csun_lights);
		if (lights != night || !lightsInitialized) {
			const float mix = night ? 1.0f : 0.0f;
			for (auto &m : structure_bs) {
				if (m)
					m->SetTexMixture(1, mix);
			}
			for (auto &m : structure_as) {
				if (m)
					m->SetTexMixture(1, mix);
			}
			lights = night;
			lightsInitialized = true;
		}
		Tchk = simt;
	}

	return true;
}

void VkVBase::TransitionMeshTextures(VkCommandBuffer cmd, const VkMesh *mesh) const
{
	if (!mesh || !gc || cmd == VK_NULL_HANDLE)
		return;

	auto transitionCatalog = [this, cmd](VkSurfNative *s) {
		if (IsValidSurf(gc, s) && (s->HasDirtyMips() || s->GetLayout() != VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL))
			s->TransitionToShaderRead(cmd);
	};
	auto transitionAux = [cmd](VkSurfNative *aux) {
		if (aux && aux->GetImageView() != VK_NULL_HANDLE && (aux->HasDirtyMips() || aux->GetLayout() != VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL))
			aux->TransitionToShaderRead(cmd);
	};

	const DWORD nGrp = mesh->GetGroupCount();
	for (DWORD g = 0; g < nGrp; ++g) {
		const VkMesh::GroupRec *grp = mesh->GetGroupRec(g);
		if (!grp)
			continue;
		if (grp->TexIdx != 0) {
			VkSurfNative *tex = mesh->GetTexture(grp->TexIdx);
			transitionCatalog(tex);
			if (IsValidSurf(gc, tex)) {
				for (uint32_t slot = 0; slot < MAP_MAX_COUNT; ++slot)
					transitionAux(tex->GetMap(slot));
			}
		}
		if (grp->TexIdxEx[0] != 0)
			transitionCatalog(mesh->GetTexture(grp->TexIdxEx[0]));
	}
}

void VkVBase::PrepareRender(VkCommandBuffer cmd, uint32_t frameIdx, bool internalPass)
{
	(void)frameIdx;
	if (!active || cmd == VK_NULL_HANDLE || !gc || internalPass)
		return;

	TransitionMeshTextures(cmd, tilemesh.get());
	for (const auto &m : structure_bs)
		TransitionMeshTextures(cmd, m.get());
	for (const auto &m : structure_as)
		TransitionMeshTextures(cmd, m.get());
	VkBeaconArray::EnsureShaderRead(cmd, gc);
}

bool VkVBase::RenderSurface(VkCommandBuffer cmd)
{
	if (!active || !scn || !gc || cmd == VK_NULL_HANDLE)
		return false;

	VkMeshRenderer *renderer = scn->GetMeshRenderer();
	VkSwapchain *swap = gc->GetSwapchain();
	if (!renderer || !renderer->IsInitialized() || !swap)
		return false;

	const uint32_t frameIdx = swap->CurrentFrameIndex();
	const VkMeshDrawUBO ubo = BuildBaseDrawUBO(scn, mWorld, baseSun);

	if (tilemesh && (!vP || vP->GetTileVer() < 2))
		tilemesh->RenderBaseTile(cmd, frameIdx, renderer, ubo, lights);

	for (const auto &m : structure_bs) {
		if (m)
			m->RenderBase(cmd, frameIdx, renderer, ubo, true);
	}

	return true;
}

void VkVBase::RenderRunwayLights(VkCommandBuffer cmd)
{
	if (!active || !scn || cmd == VK_NULL_HANDLE)
		return;

	const bool mainPass = (scn->GetRenderPass() == RENDERPASS_MAINSCENE);
	const oapi::FVECTOR3 transmission(baseSun.Transmission, baseSun.Transmission, baseSun.Transmission);

	for (auto &rl : runwayLights) {
		if (!rl)
			continue;
		if (mainPass && vP)
			rl->Update(vP);
		rl->Render(cmd, mWorld, lights, transmission);
	}

	for (auto &tl : taxiLights) {
		if (tl)
			tl->Render(cmd, mWorld, lights, transmission);
	}
}

bool VkVBase::RenderStructures(VkCommandBuffer cmd)
{
	if (!active || !scn || !gc || cmd == VK_NULL_HANDLE)
		return false;

	VkMeshRenderer *renderer = scn->GetMeshRenderer();
	VkSwapchain *swap = gc->GetSwapchain();
	if (!renderer || !renderer->IsInitialized() || !swap)
		return false;

	const uint32_t frameIdx = swap->CurrentFrameIndex();
	const VkMeshDrawUBO ubo = BuildBaseDrawUBO(scn, mWorld, baseSun);

	for (const auto &m : structure_as) {
		if (m)
			m->RenderBase(cmd, frameIdx, renderer, ubo, false);
	}

	return true;
}

void VkVBase::RenderColliders(VkCommandBuffer cmd)
{
	if (!active || !scn || cmd == VK_NULL_HANDLE || structure_col.empty())
		return;
	if (!g_vkConfig || g_vkConfig->bShowBaseColliders == 0)
		return;

	VkMeshRenderer *renderer = scn->GetMeshRenderer();
	if (!renderer || !renderer->IsInitialized())
		return;

	const oapi::FMATRIX4 mWVP = VkMatMul(mWorld, *scn->GetProjectionViewMatrix());
	const oapi::FVECTOR4 colColor(50.0f / 255.0f, 1.0f, 50.0f / 255.0f, 100.0f / 255.0f);

	for (const auto &m : structure_col) {
		if (m)
			m->RenderWireframe(cmd, renderer, mWVP, colColor);
	}
}
