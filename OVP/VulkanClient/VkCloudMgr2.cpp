// ==============================================================
// VkCloudMgr2.cpp
// Quadtree planetary cloud layer manager v2 (Vulkan 1.3)
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkCloudMgr2.h"
#include "VkTileMgr2_imp.hpp"
#include "VkVPlanet.h"
#include "VkPlanetRenderer.h"
#include "VkConfig.h"
#include "VkScene.h"
#include "VkSurface.h"
#include "VkSwapchain.h"
#include "VulkanClient.h"
#include <algorithm>
#include <cmath>
#include <cstdio>
#include <windows.h>

namespace {
bool CloudDirExistsA(const char *path)
{
	if (!path || !*path)
		return false;
	const DWORD attr = GetFileAttributesA(path);
	return (attr != INVALID_FILE_ATTRIBUTES) && ((attr & FILE_ATTRIBUTE_DIRECTORY) != 0);
}
} // namespace

// ==============================================================
// VkCloudTile
// ==============================================================

VkCloudTile::VkCloudTile(VkTileManager2Base *_mgr, int _lvl, int _ilat, int _ilng)
	: VkTile(_mgr, _lvl, _ilat, _ilng)
	, cloudMgr(static_cast<VkCloudManager2 *>(_mgr))
{
	imicrolvl = 6;
	if (cloudMgr) {
		cloudalt = cloudMgr->CloudAlt();
	}
	if (g_vkConfig && g_vkConfig->TileMipmaps == 1)
		bMipmaps = true;
}

VkTile *VkCloudTile::GetParent() const
{
	return (node && node->Parent()) ? node->Parent()->Entry() : nullptr;
}

void VkCloudTile::LoadCpu()
{
	if (!cloudMgr)
		return;

	stagedDiffDds.clear();
	stagedMesh.reset();

	if (lvl >= 0) {
		GetParentMicroTexRange(&microrange);

		bool loaded = false;
		if (cloudMgr->HasLooseDir() && !cloudMgr->DataDir().empty()) {
			char path[MAX_PATH]{};
			std::snprintf(path, sizeof(path), "%s\\Cloud\\%02d\\%06d\\%06d.dds",
				cloudMgr->DataDir().c_str(), lvl + 4, ilat, ilng);
			loaded = ReadTextureFileBytes(path, stagedDiffDds);
		}
		if (!loaded) {
			if (VkZTreeMgr *ztree = cloudMgr->ZTreeManager(0)) {
				uint8_t *buf = nullptr;
				const DWORD ndata = ztree->ReadData(lvl + 4, ilat, ilng, &buf);
				if (ndata > 0 && buf) {
					stagedDiffDds.assign(buf, buf + ndata);
					ztree->ReleaseData(buf);
				}
			}
		}

		const int res = cloudMgr->GridRes();
		if (lvl == 0) {
			stagedMesh = CreateMesh_hemisphere(res, nullptr, cloudalt);
		} else {
			stagedMesh = CreateMesh_quadpatch(
				res, res, nullptr, 1.0, cloudalt, &texrange, lvl >= 4, &vtxshift);
		}
	}
}

void VkCloudTile::UploadGpu(oapi::VulkanClient &gc, VkCommandBuffer cmd)
{
	VkContext *ctx = gc.GetContext();
	VkSwapchain *swap = gc.GetSwapchain();

	if (stagedMesh && ctx && swap) {
		if (stagedMesh->Upload(*ctx, *swap, false))
			mesh = std::move(stagedMesh);
	}
	stagedMesh.reset();

	owntex = true;
	if (!stagedDiffDds.empty()) {
		char dbg[64]{};
		std::snprintf(dbg, sizeof(dbg), "CloudTile:%d/%d/%d", lvl + 4, ilat, ilng);
		tex = CreateTextureFromBytes(gc, stagedDiffDds, dbg, 0);
		stagedDiffDds.clear();
	}

	if (!tex) {
		if (GetParentSubTexRange(&texrange)) {
			if (VkTile *parent = GetParent()) {
				tex = parent->Tex();
				owntex = false;
			}
		}
	} else if (cmd != VK_NULL_HANDLE) {
		tex->TransitionToShaderRead(cmd);
	}
}

void VkCloudTile::EnsureShaderRead(VkCommandBuffer cmd) const
{
	if (cmd != VK_NULL_HANDLE && tex && tex->GetImageView() != VK_NULL_HANDLE &&
	    tex->GetLayout() != VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
	{
		tex->TransitionToShaderRead(cmd);
	}
}

void VkCloudTile::Render(VkCommandBuffer cmd)
{
	if (!cloudMgr || !mesh || mesh->vb.buffer == VK_NULL_HANDLE || mesh->ib.buffer == VK_NULL_HANDLE || mesh->nf == 0)
		return;

	const VkScene *scn = cloudMgr->GetScene();
	oapi::VulkanClient *gc = cloudMgr->GetClient();
	const VkVPlanet *vp = cloudMgr->GetPlanetVisual();
	if (!scn || !gc || !vp || !tex || !vp->HasTextures() || !gc->IsValidSurface(tex))
		return;

	VkPlanetRenderer *renderer = scn->GetPlanetRenderer();
	if (!renderer || !renderer->IsInitialized())
		return;

	const bool below = cloudMgr->IsRenderingBelow();
	const VkPlanetPass pass = below
		? VkPlanetPass::CloudsBelow
		: (cloudMgr->IsRenderingWithZBuf() ? VkPlanetPass::CloudsAboveZ : VkPlanetPass::CloudsAboveNoZ);

	VkPlanetDrawUBO ubo = vp->FrameUBO();
	ubo.mViewProj = *scn->GetProjectionViewMatrix();
	ubo.mWorld = mWorld;
	ubo.vTexOff = SubRangeToVec4(&texrange);
	ubo.flags0.x = below ? 2.0f : 1.0f;
	ubo.flags0.y = 1.0f;
	ubo.flags0.z = 0.0f;
	ubo.flags0.w = 0.0f;

	const VkImageView microTexView = VkVPlanet::CloudMicroView();
	const VkImageView microNormView = VkVPlanet::CloudMicroNormView();
	const bool allowCloudMicro =
		g_vkConfig &&
		g_vkConfig->CloudMicro != 0 &&
		microTexView != VK_NULL_HANDLE;
	float microMix = 0.0f;
	if (allowCloudMicro) {
		const double dRel = vp->CamDist() / std::max(1.0, vp->GetSize());
		microMix = float(std::clamp((4.0 - dRel) * 0.5, 0.0, 1.0));
	}

	const bool useCloudMicro = (microMix > 0.001f);
	const bool bCloudNormals = useCloudMicro && g_vkConfig && (g_vkConfig->bCloudNormals != 0) && (microNormView != VK_NULL_HANDLE);
	const VkImageView microViews[3] = {
		microTexView,
		bCloudNormals ? microNormView : VK_NULL_HANDLE,
		VK_NULL_HANDLE
	};
	if (useCloudMicro) {
		ubo.vMSc[0] = SubRangeToVec4(&microrange);
		ubo.flags2 = oapi::FVECTOR4(2.0f, bCloudNormals ? 1.0f : 0.0f, 0.0f, microMix);
	} else {
		ubo.flags2 = oapi::FVECTOR4(0.0f, 0.0f, 0.0f, 0.0f);
	}

	const uint32_t frameIdx = gc->GetSwapchain() ? gc->GetSwapchain()->CurrentFrameIndex() : 0u;
	renderer->DrawTile(cmd, frameIdx, pass, ubo, tex->GetImageView(), VK_NULL_HANDLE, *mesh, useCloudMicro ? microViews : nullptr);
}

// ==============================================================
// VkCloudManager2
// ==============================================================

VkCloudManager2::VkCloudManager2(
	oapi::VulkanClient *gclient,
	OBJHANDLE hPlanet,
	const VkScene *scene,
	double objSize,
	int maxres,
	int gridres,
	VkVPlanet *vp)
	: VkTileManager2<VkCloudTile>(gclient, hPlanet, scene, objSize, maxres, gridres, vp)
{
	if (hPlanet) {
		if (const double *pAlt = static_cast<const double *>(oapiGetObjectParam(hPlanet, OBJPRM_PLANET_CLOUDALT)))
			cloudAlt = *pAlt;
	}

	const auto &cfg = VkTileManager2Base::GetConfigPrm();
	if ((cfg.tileLoadFlags & 0x0002u) && !dataDir.empty())
		treeMgr[0] = VkZTreeMgr::CreateFromFile(dataDir.c_str(), VkZTreeMgr::LAYER_CLOUD);

	if ((cfg.tileLoadFlags & 0x0001u) && !dataDir.empty()) {
		char path[MAX_PATH]{};
		std::snprintf(path, sizeof(path), "%s\\Cloud", dataDir.c_str());
		hasLooseDir = CloudDirExistsA(path);
	}

	InitRootTiles();
}

VkCloudManager2::~VkCloudManager2()
{
	ShutdownManager();
}

void VkCloudManager2::EnsureTreeShaderRead(VkCommandBuffer cmd, QuadTreeNode<VkCloudTile> *node) const
{
	if (!node || !node->Entry())
		return;
	VkCloudTile *tile = node->Entry();
	if (tile->State() == VkTile::ForRender) {
		tile->EnsureShaderRead(cmd);
	} else if (tile->State() == VkTile::Active) {
		for (int i = 0; i < 4; ++i) {
			if (QuadTreeNode<VkCloudTile> *ch = node->Child(i)) {
				if (ch->Entry() && (ch->Entry()->State() & TILE_ACTIVE))
					EnsureTreeShaderRead(cmd, ch);
			}
		}
	}
}

void VkCloudManager2::Prepare(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm)
{
	SetElevMode(eVkElevMode::Spherical);
	VkTileManager2<VkCloudTile>::Prepare(cmd, dwmat, use_zbuf, rprm);

	if (cmd != VK_NULL_HANDLE) {
		for (int i = 0; i < 2; ++i) {
			if (tiletree[i])
				EnsureTreeShaderRead(cmd, tiletree[i]);
		}
	}
}

void VkCloudManager2::Render(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm)
{
	bool pushed = false;
	if (!use_zbuf && scn) {
		const double R = obj_size;
		const double Rc = R + rprm.cloudalt;
		const double D = prm.cdist * R;
		double zmin = 2.0, zmax = 1e6;
		if (D > Rc) {
			zmax = std::sqrt(std::max(0.0, D * D - Rc * Rc));
			zmin = D - Rc;
		} else {
			zmax = std::sqrt(std::max(0.0, D * D - R * R)) + std::sqrt(std::max(0.0, Rc * Rc - R * R));
			zmax = std::max(zmax, (Rc - D) + 1e4);
			zmin = std::max(2.0, Rc - D);
		}
		zmin = std::max(2.0, std::min(zmax * 1e-4, zmin));
		const_cast<VkScene *>(scn)->PushCameraFrustumLimits(float(zmin), float(zmax));
		pushed = true;
	}

	renderingWithZBuf = use_zbuf;
	VkTileManager2<VkCloudTile>::Render(cmd, dwmat, use_zbuf, rprm);

	if (pushed && scn)
		const_cast<VkScene *>(scn)->PopCameraFrustumLimits();
}

template class VkTileManager2<VkCloudTile>;
