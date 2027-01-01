// ==============================================================
// VkVStar.cpp
// Visual representation of a central star rendered as a billboard quad
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkVStar.h"
#include "VkScene.h"
#include "VkMeshRenderer.h"
#include "VkSurface.h"
#include "VkVertex.h"
#include "VulkanClient.h"
#include "VkLog.h"
#include <algorithm>
#include <cmath>
#include <cstdint>

namespace {

const VkNMVERTEX kBillboardVtx[4] = {
	{ 0.0f, -1.0f,  1.0f,  -1.0f, 0.0f, 0.0f,  0.0f, 0.0f, 1.0f,  0.0f, 0.0f, 1.0f },
	{ 0.0f,  1.0f,  1.0f,  -1.0f, 0.0f, 0.0f,  0.0f, 0.0f, 1.0f,  0.0f, 1.0f, 1.0f },
	{ 0.0f, -1.0f, -1.0f,  -1.0f, 0.0f, 0.0f,  0.0f, 0.0f, 1.0f,  1.0f, 0.0f, 1.0f },
	{ 0.0f,  1.0f, -1.0f,  -1.0f, 0.0f, 0.0f,  0.0f, 0.0f, 1.0f,  1.0f, 1.0f, 1.0f }
};

const uint16_t kBillboardIdx[6] = { 0, 1, 2, 3, 2, 1 };

} // namespace

VkSurfNative *VkVStar::deftex = nullptr;
VkGpuBuffer VkVStar::billboardVb{};
VkGpuBuffer VkVStar::billboardIb{};

VkVStar::VkVStar(OBJHANDLE _hObj, const VkScene *scene)
	: VkVObject(_hObj, scene)
{
	maxdist = scene ? (0.5 * double(scene->GetCameraFarPlane())) : 5e5;
}

void VkVStar::GlobalInit(oapi::VulkanClient *gc)
{
	if (!gc)
		return;

	SURFHANDLE hTex = gc->clbkLoadTexture("star.dds", 0);
	deftex = reinterpret_cast<VkSurfNative *>(hTex);
	if (!deftex)
		VkLogWarn("VkVStar::GlobalInit: failed to load star.dds");

	VkContext *ctx = gc->GetContext();
	if (ctx && ctx->IsValid()) {
		billboardVb.UploadStatic(*ctx, kBillboardVtx, sizeof(kBillboardVtx), VK_BUFFER_USAGE_VERTEX_BUFFER_BIT);
		billboardIb.UploadStatic(*ctx, kBillboardIdx, sizeof(kBillboardIdx), VK_BUFFER_USAGE_INDEX_BUFFER_BIT);
	}
}

void VkVStar::GlobalExit(oapi::VulkanClient *gc)
{
	if (gc) {
		if (deftex) {
			gc->clbkReleaseTexture(reinterpret_cast<SURFHANDLE>(deftex));
			deftex = nullptr;
		}
		if (VkContext *ctx = gc->GetContext(); ctx && ctx->IsValid()) {
			billboardVb.Destroy(*ctx);
			billboardIb.Destroy(*ctx);
		}
	} else {
		deftex = nullptr;
		billboardVb = {};
		billboardIb = {};
	}
}

bool VkVStar::IsVisible()
{
	if (!scn || !active || cdist < 1.0)
		return false;
	const oapi::FVECTOR3 fcpos = VkVec3(cpos);
	const float sizeHack = float(1.0 + std::pow(cdist, 0.6) * 1e-6);
	const float rad = float(size) * std::max(sizeHack, 7.5f);
	return scn->IsVisibleInCamera(&fcpos, rad);
}

bool VkVStar::Update(bool bMainScene)
{
	if (!active)
		return false;
	return VkVObject::Update(bMainScene);
}

void VkVStar::PrepareRender(VkCommandBuffer cmd, uint32_t frameIdx, bool internalPass)
{
	(void)frameIdx;
	if (internalPass || cmd == VK_NULL_HANDLE || !deftex || !scn)
		return;

	oapi::VulkanClient *gc = scn->GetClient();
	if (gc && gc->IsValidSurface(deftex) && deftex->GetImageView() != VK_NULL_HANDLE)
		deftex->TransitionToShaderRead(cmd);
}

bool VkVStar::Render(VkCommandBuffer cmd)
{
	if (!active || !scn || !deftex || !IsVisible() || cdist < 1.0)
		return false;

	oapi::VulkanClient *gc = scn->GetClient();
	VkMeshRenderer *renderer = scn->GetMeshRenderer();
	if (!gc || !renderer || !renderer->IsInitialized() || !gc->IsValidSurface(deftex))
		return false;

	const VkImageView view = deftex->GetImageView();
	if (view == VK_NULL_HANDLE)
		return false;

	const VECTOR3 bdir = cpos / cdist;
	const double hz = std::hypot(bdir.x, bdir.z);

	oapi::FMATRIX4 m = mWorld;
	m.m11 = float(bdir.x);
	m.m12 = float(bdir.y);
	m.m13 = float(bdir.z);
	if (hz > 1e-12) {
		m.m31 = -float(bdir.z / hz);
		m.m32 = 0.0f;
		m.m33 = float(bdir.x / hz);
	} else {
		m.m31 = 1.0f;
		m.m32 = 0.0f;
		m.m33 = 0.0f;
	}
	m.m21 = -(m.m12 * m.m33 - m.m32 * m.m13);
	m.m22 = -(m.m13 * m.m31 - m.m33 * m.m11);
	m.m23 = -(m.m11 * m.m32 - m.m31 * m.m12);

	const float sizeHack = float(1.0 + std::pow(cdist, 0.6) * 1e-6);
	float radScale = float(size) * std::max(sizeHack, 7.5f);

	maxdist = 0.1 * double(scn->GetCameraFarPlane());
	if (cdist > maxdist) {
		const double distScale = maxdist / cdist;
		radScale *= float(distScale);
		m.m41 = float(cpos.x * distScale);
		m.m42 = float(cpos.y * distScale);
		m.m43 = float(cpos.z * distScale);
	}

	m.m11 *= radScale; m.m12 *= radScale; m.m13 *= radScale;
	m.m21 *= radScale; m.m22 *= radScale; m.m23 *= radScale;
	m.m31 *= radScale; m.m32 *= radScale; m.m33 *= radScale;

	const oapi::FMATRIX4 mWVP = VkMatMul(m, *scn->GetProjectionViewMatrix());
	const uint32_t frameIdx = gc->GetSwapchain() ? gc->GetSwapchain()->CurrentFrameIndex() : 0u;
	return renderer->DrawBillboard(
		cmd,
		frameIdx,
		view,
		mWVP,
		oapi::FVECTOR4(1.0f, 1.0f, 1.0f, 1.0f),
		billboardVb,
		billboardIb,
		6);
}
