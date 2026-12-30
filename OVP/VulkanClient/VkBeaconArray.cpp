// ==============================================================
// VkBeaconArray.cpp
// Terrain-conforming & animated point-sprite beacon arrays
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkBeaconArray.h"
#include "VkConfig.h"
#include "VkContext.h"
#include "VkLog.h"
#include "VkMeshRenderer.h"
#include "VkPad.h"
#include "VkScene.h"
#include "VkSurface.h"
#include "VkVBase.h"
#include "VkVPlanet.h"
#include "VulkanClient.h"
#include <algorithm>
#include <cmath>

VkSurfNative *VkBeaconArray::s_rwyLightTex = nullptr;

void VkBeaconArray::GlobalInit(oapi::VulkanClient *gclient)
{
	if (!gclient || s_rwyLightTex)
		return;

	SURFHANDLE hTex = gclient->clbkLoadTexture("D3D9RwyLight.dds", 0);
	s_rwyLightTex = reinterpret_cast<VkSurfNative *>(hTex);
	if (!s_rwyLightTex)
		VkLogWarn("VkBeaconArray: D3D9RwyLight.dds is missing; using fallback white sprite");
}

void VkBeaconArray::GlobalExit(oapi::VulkanClient *gclient)
{
	if (s_rwyLightTex && gclient)
		gclient->clbkReleaseSurface(reinterpret_cast<SURFHANDLE>(s_rwyLightTex));
	s_rwyLightTex = nullptr;
}

void VkBeaconArray::EnsureShaderRead(VkCommandBuffer cmd, const oapi::VulkanClient *gclient)
{
	if (cmd == VK_NULL_HANDLE || !gclient || !s_rwyLightTex)
		return;
	if (gclient->IsValidSurface(s_rwyLightTex) &&
	    s_rwyLightTex->GetImageView() != VK_NULL_HANDLE &&
	    (s_rwyLightTex->HasDirtyMips() || s_rwyLightTex->GetLayout() != VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL))
	{
		s_rwyLightTex->TransitionToShaderRead(cmd);
	}
}

VkBeaconArray::VkBeaconArray(
	oapi::VulkanClient *gclient,
	const VkBeaconArrayEntry *entries,
	uint32_t nEntries,
	const VkVBase *base)
	: gc(gclient)
	, vB(base)
{
	if (!entries || nEntries == 0)
		return;

	GlobalInit(gc);

	vertices.resize(nEntries);
	if (vB)
		beaconPos.resize(nEntries);

	for (uint32_t i = 0; i < nEntries; ++i) {
		const VkBeaconArrayEntry &src = entries[i];
		if (vB) {
			VECTOR3 loc = vB->ToLocal(src.pos, &beaconPos[i].lng, &beaconPos[i].lat);
			const double len = length(loc);
			beaconPos[i].vLoc = (len > 1e-6) ? (loc / len) : _V(0.0, 1.0, 0.0);
		}

		VkBAVertex &dst = vertices[i];
		dst.x       = float(src.pos.x);
		dst.y       = float(src.pos.y);
		dst.z       = float(src.pos.z);
		dst.dx      = float(src.dir.x);
		dst.dy      = float(src.dir.y);
		dst.dz      = float(src.dir.z);
		dst.size    = src.size;
		dst.angle   = std::cosf(src.angle * float(RAD) * 0.5f);
		dst.on      = src.lon;
		dst.off     = src.loff;
		dst.bright  = src.bright;
		dst.falloff = src.fall;
		dst.col     = src.col;
	}

	dirtyMask = (1u << VkSwapchain::kMaxFramesInFlight) - 1u;
}

VkBeaconArray::~VkBeaconArray()
{
	for (VkGpuBuffer &vb : frameVbs) {
		if (gc && gc->CanDeferBufferRetire()) {
			VkBuffer b = VK_NULL_HANDLE;
			VmaAllocation a = VK_NULL_HANDLE;
			vb.Detach(b, a);
			if (b != VK_NULL_HANDLE)
				gc->RetireBuffer(b, a);
		} else if (gc && gc->GetContext() && gc->GetContext()->IsValid()) {
			vb.Destroy(*gc->GetContext());
		}
	}
}

void VkBeaconArray::Update(uint32_t nCount, VkVPlanet *vP)
{
	if (!vB || !vP || vertices.empty() || beaconPos.empty())
		return;

	const uint32_t nVert = uint32_t(vertices.size());
	if (nCount > nVert)
		nCount = nVert;

	const double meanRad = vP->GetSize();
	bool changed = false;

	for (uint32_t i = 0; i < nCount; ++i) {
		double elv = 0.0;
		if (vP->GetElevation(beaconPos[cursorIdx].lng, beaconPos[cursorIdx].lat, &elv)) {
			const VECTOR3 vLoc = beaconPos[cursorIdx].vLoc * (meanRad + elv + 0.15);
			const VECTOR3 basePos = vB->FromLocal(vLoc);
			VkBAVertex &v = vertices[cursorIdx];
			v.x = float(basePos.x);
			v.y = float(basePos.y);
			v.z = float(basePos.z);
			changed = true;
		}
		++cursorIdx;
		if (cursorIdx >= nVert)
			cursorIdx = 0;
	}

	if (changed)
		dirtyMask = (1u << VkSwapchain::kMaxFramesInFlight) - 1u;
}

VkBAVertex *VkBeaconArray::LockVertices()
{
	return vertices.empty() ? nullptr : vertices.data();
}

void VkBeaconArray::UnlockVertices()
{
	dirtyMask = (1u << VkSwapchain::kMaxFramesInFlight) - 1u;
}

void VkBeaconArray::Render(
	VkCommandBuffer cmd,
	const VkScene *scn,
	const oapi::FMATRIX4 &mWorld,
	float timePhase,
	const oapi::FVECTOR3 &transmission)
{
	if (cmd == VK_NULL_HANDLE || !gc || !scn || vertices.empty())
		return;

	VkContext *ctx = gc->GetContext();
	VkSwapchain *swap = gc->GetSwapchain();
	VkMeshRenderer *renderer = scn->GetMeshRenderer();
	if (!ctx || !ctx->IsValid() || !swap || !renderer)
		return;

	const uint32_t frameIdx = swap->CurrentFrameIndex();
	if (frameIdx >= VkSwapchain::kMaxFramesInFlight)
		return;

	const uint32_t bit = 1u << frameIdx;
	if (dirtyMask & bit) {
		const VkDeviceSize byteSize = VkDeviceSize(vertices.size()) * sizeof(VkBAVertex);
		if (!frameVbs[frameIdx].UpdateDynamic(*ctx, vertices.data(), byteSize, VK_BUFFER_USAGE_VERTEX_BUFFER_BIT))
			return;
		dirtyMask &= ~bit;
	}

	VkImageView texView = VK_NULL_HANDLE;
	if (s_rwyLightTex && gc->IsValidSurface(s_rwyLightTex))
		texView = s_rwyLightTex->GetImageView();
	else if (VkPadPipeline *padPipe = gc->GetPadPipeline())
		texView = padPipe->WhiteView();

	if (texView == VK_NULL_HANDLE)
		return;

	const float pointScale = float(0.5 * double(scn->GetViewH()) / std::max(1e-6, scn->GetTanAp()));
	const float maxPtSize = ctx->LargePointsEnabled() ? ctx->MaxPointSize() : 1.0f;
	const float rwyBrightness = g_vkConfig ? float(g_vkConfig->RwyBrightness) : 1.0f;

	VkMeshDrawUBO ubo{};
	ubo.mViewProj = *scn->GetProjectionViewMatrix();
	ubo.mWorld    = mWorld;
	ubo.sunColor  = oapi::FVECTOR4(transmission.x, transmission.y, transmission.z, 1.0f);
	ubo.flags     = oapi::FVECTOR4(timePhase, pointScale, maxPtSize, rwyBrightness);

	renderer->DrawBeaconArray(cmd, frameIdx, ubo, texView, frameVbs[frameIdx], uint32_t(vertices.size()));
}
