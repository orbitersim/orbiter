// ==============================================================
// VkRingMgr.cpp
// Planetary ring system geometry & shader-driven renderer
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkRingMgr.h"
#include "VkVPlanet.h"
#include "VkScene.h"
#include "VkPlanetRenderer.h"
#include "VkTexArchive.h"
#include "VkContext.h"
#include "VkSwapchain.h"
#include "VkSurface.h"
#include "VulkanClient.h"
#include "VkLog.h"
#include <algorithm>
#include <cmath>
#include <cstdio>
#include <fstream>
#include <string>

namespace {
constexpr double kPi = 3.14159265358979323846;

bool FileExistsReadable(const char *path)
{
	if (!path || !path[0])
		return false;
	std::ifstream f(path, std::ios::binary);
	return f.is_open();
}
} // namespace

VkRingManager::VkRingManager(VkVPlanet *vplanet, double innerRad, double outerRad)
	: vp(vplanet)
	, irad(innerRad)
	, orad(outerRad)
{
	LoadTextures();
	if (ringTech != 0)
		BuildMeshes();
}

VkRingManager::~VkRingManager()
{
	oapi::VulkanClient *gc = vp ? vp->GetClient() : nullptr;
	VkContext *ctx = gc ? gc->GetContext() : nullptr;

	for (auto &m : meshes) {
		if (m) {
			m->Destroy(gc, ctx);
			m.reset();
		}
	}

	if (gc) {
		if (tex2) {
			gc->RetireSurface(tex2);
			tex2 = nullptr;
		}
		for (uint32_t i = 0; i < kMaxMesh; ++i) {
			if (tex1[i]) {
				gc->RetireSurface(tex1[i]);
				tex1[i] = nullptr;
			}
		}
	} else {
		tex2 = nullptr;
		tex1.fill(nullptr);
	}
	nTex1 = 0;
}

void VkRingManager::LoadTextures()
{
	if (texturesLoaded || !vp)
		return;
	texturesLoaded = true;

	oapi::VulkanClient *gc = vp->GetClient();
	VkContext *ctx = gc ? gc->GetContext() : nullptr;
	if (!gc || !ctx || !ctx->IsValid())
		return;

	const char *bodyName = vp->GetName();
	if (!bodyName || !bodyName[0])
		return;

	const uint32_t maxDim = std::min(8192u, ctx->Properties().limits.maxImageDimension2D);
	static constexpr uint32_t kRingSizes[3] = { 8192u, 4096u, 2048u };
	for (uint32_t sz : kRingSizes) {
		if (sz > maxDim)
			continue;
		char relName[128]{};
		char fullPath[MAX_PATH]{};
		std::snprintf(relName, sizeof(relName), "%s_ring_%u.dds", bodyName, sz);
		if (gc->TexturePath(relName, fullPath) && FileExistsReadable(fullPath)) {
			SURFHANDLE hTex = gc->clbkLoadTexture(relName, 0);
			if (hTex) {
				tex2 = reinterpret_cast<VkSurfNative *>(hTex);
				ringTech = 2;
				VkLogInfo("VkRingManager: loaded 1D LUT ring '%s' for '%s'", relName, bodyName);
				return;
			}
		}
	}

	const std::string texRel = std::string(bodyName) + "_ring.tex";
	std::string archivePath;
	if (!VkTexArchive::ResolveTexPath(*gc, texRel.c_str(), false, archivePath))
		VkTexArchive::ResolveTexPath(*gc, texRel.c_str(), true, archivePath);

	if (!archivePath.empty()) {
		VkTexArchive arch;
		if (arch.LoadFromFile(archivePath.c_str(), "VkRingManager")) {
			const uint32_t n = std::min(kMaxMesh, uint32_t(arch.Count()));
			for (uint32_t i = 0; i < n; ++i) {
				char dbg[128]{};
				std::snprintf(dbg, sizeof(dbg), "%s#%u", texRel.c_str(), i);
				tex1[i] = arch.CreateManagedSurface(*gc, i, dbg, 0);
				if (tex1[i])
					nTex1 = i + 1;
			}
			if (nTex1 > 0) {
				ringTech = 1;
				VkLogInfo("VkRingManager: loaded legacy '%s' (%u levels) for '%s'", texRel.c_str(), nTex1, bodyName);
				return;
			}
		}
	}

	VkLogWarn("VkRingManager: no ring texture found for '%s'", bodyName);
}

void VkRingManager::BuildMeshes()
{
	if (meshesBuilt || ringTech == 0)
		return;
	meshesBuilt = true;

	static constexpr uint32_t kSectors[kMaxMesh] = { 16u, 32u, 64u };
	for (uint32_t r = 0; r < kMaxMesh; ++r) {
		const uint32_t nsect = kSectors[r];
		const double dphi = kPi / double(nsect);

		// Expand vertex polygon slightly past [irad, orad] in RingTech2 so chord midpoints do not clip circle rims
		const double rIn = (ringTech == 2) ? (irad * 0.985) : irad;
		const double rOut = (ringTech == 2) ? (orad / std::cos(dphi * 0.5) * 1.005) : orad;

		auto mesh = std::make_unique<VkTileMesh>();
		mesh->vtx.resize(size_t(nsect + 1u) * 2u);
		mesh->idx.resize(size_t(nsect) * 6u);
		mesh->nv = uint32_t(mesh->vtx.size());
		mesh->nf = nsect * 2u;

		for (uint32_t i = 0; i <= nsect; ++i) {
			const double phi = double(i) * dphi;
			const float c = float(std::cos(phi));
			const float s = float(std::sin(phi));
			const float u = float(i) / float(nsect);

			VkVertexTile &vi = mesh->vtx[size_t(i) * 2u + 0u];
			vi.x = float(rIn) * c;
			vi.y = 0.0f;
			vi.z = float(rIn) * s;
			vi.nx = 0.0f;
			vi.ny = 1.0f;
			vi.nz = 0.0f;
			vi.tu0 = u;
			vi.tv0 = 0.0f;
			vi.elev = 0.0f;

			VkVertexTile &vo = mesh->vtx[size_t(i) * 2u + 1u];
			vo.x = float(rOut) * c;
			vo.y = 0.0f;
			vo.z = float(rOut) * s;
			vo.nx = 0.0f;
			vo.ny = 1.0f;
			vo.nz = 0.0f;
			vo.tu0 = u;
			vo.tv0 = 1.0f;
			vo.elev = 0.0f;
		}

		for (uint32_t i = 0; i < nsect; ++i) {
			const uint16_t i0 = uint16_t(i * 2u);
			const uint16_t o0 = uint16_t(i * 2u + 1u);
			const uint16_t i1 = uint16_t((i + 1u) * 2u);
			const uint16_t o1 = uint16_t((i + 1u) * 2u + 1u);

			mesh->idx[size_t(i) * 6u + 0u] = i0;
			mesh->idx[size_t(i) * 6u + 1u] = o0;
			mesh->idx[size_t(i) * 6u + 2u] = o1;
			mesh->idx[size_t(i) * 6u + 3u] = i0;
			mesh->idx[size_t(i) * 6u + 4u] = o1;
			mesh->idx[size_t(i) * 6u + 5u] = i1;
		}

		meshes[r] = std::move(mesh);
	}
}

void VkRingManager::Prepare(VkCommandBuffer cmd)
{
	if (ringTech == 0 || cmd == VK_NULL_HANDLE || !vp)
		return;

	oapi::VulkanClient *gc = vp->GetClient();
	VkContext *ctx = gc ? gc->GetContext() : nullptr;
	VkSwapchain *swap = gc ? gc->GetSwapchain() : nullptr;
	if (!gc || !ctx || !ctx->IsValid() || !swap)
		return;

	for (auto &m : meshes) {
		if (m && m->vb.buffer == VK_NULL_HANDLE)
			m->Upload(*ctx, *swap, false);
	}

	if (ringTech == 2) {
		if (tex2 && gc->IsValidSurface(tex2) && tex2->GetImageView() != VK_NULL_HANDLE &&
		    tex2->GetLayout() != VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
		{
			tex2->TransitionToShaderRead(cmd);
		}
	} else {
		for (uint32_t i = 0; i < nTex1; ++i) {
			if (tex1[i] && gc->IsValidSurface(tex1[i]) && tex1[i]->GetImageView() != VK_NULL_HANDLE &&
			    tex1[i]->GetLayout() != VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
			{
				tex1[i]->TransitionToShaderRead(cmd);
			}
		}
	}
}

bool VkRingManager::Render(VkCommandBuffer cmd, bool front)
{
	if (ringTech == 0 || cmd == VK_NULL_HANDLE || !vp)
		return false;

	const VkScene *scn = vp->GetScene();
	oapi::VulkanClient *gc = vp->GetClient();
	if (!scn || !gc)
		return false;

	VkPlanetRenderer *renderer = scn->GetPlanetRenderer();
	if (!renderer || !renderer->IsInitialized())
		return false;

	const uint32_t useRes = std::min(rres, kMaxMesh - 1u);
	const std::unique_ptr<VkTileMesh> &mesh = meshes[useRes];
	if (!mesh || mesh->vb.buffer == VK_NULL_HANDLE || mesh->ib.buffer == VK_NULL_HANDLE || mesh->nf == 0)
		return false;

	VkSurfNative *useTex = nullptr;
	if (ringTech == 2) {
		useTex = tex2;
	} else if (nTex1 > 0) {
		const uint32_t texIdx = std::min(useRes, nTex1 - 1u);
		useTex = tex1[texIdx];
		if (!useTex)
			useTex = tex1[0];
	}
	if (!useTex || !gc->IsValidSurface(useTex) || useTex->GetImageView() == VK_NULL_HANDLE)
		return false;

	// Orient half-disc (+Z in mesh local space) toward camera XZ (front=true) or away (front=false).
	MATRIX3 grot{};
	oapiGetRotationMatrix(vp->Object(), &grot);
	const VECTOR3 camLocal = tmul(grot, -vp->PosFromCamera());
	double ex = 0.0, ez = 1.0;
	const double h = std::hypot(camLocal.x, camLocal.z);
	if (h > 1e-6) {
		ex = camLocal.x / h;
		ez = camLocal.z / h;
	}
	if (!front) {
		ex = -ex;
		ez = -ez;
	}

	const float s = float(vp->GetSize());
	oapi::FMATRIX4 mHalf = VkMatIdentity();
	mHalf.m11 = float(ez) * s;   mHalf.m12 = 0.0f; mHalf.m13 = -float(ex) * s;
	mHalf.m21 = 0.0f;            mHalf.m22 = s;    mHalf.m23 = 0.0f;
	mHalf.m31 = float(ex) * s;   mHalf.m32 = 0.0f; mHalf.m33 = float(ez) * s;

	const oapi::FMATRIX4 mRingWorld = VkMatMul(mHalf, *vp->MWorld());

	VkPlanetDrawUBO ubo = vp->FrameUBO();
	ubo.mViewProj = *scn->GetProjectionViewMatrix();
	ubo.mWorld = mRingWorld;
	ubo.vTexOff = oapi::FVECTOR4(float(irad), float(orad), 0.0f, 0.0f);
	ubo.flags0.x = (ringTech == 2) ? 4.0f : 3.0f;
	ubo.flags0.y = 1.0f;
	ubo.flags0.z = 0.0f;
	ubo.flags0.w = 0.0f;
	ubo.flags2 = oapi::FVECTOR4(0.0f, 0.0f, 0.0f, 0.0f);

	const VkPlanetPass pass = vp->IsUseZBuf() ? VkPlanetPass::RingZ : VkPlanetPass::RingNoZ;
	const uint32_t frameIdx = gc->GetSwapchain() ? gc->GetSwapchain()->CurrentFrameIndex() : 0u;
	return renderer->DrawTile(cmd, frameIdx, pass, ubo, useTex->GetImageView(), VK_NULL_HANDLE, *mesh);
}
