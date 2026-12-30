// ==============================================================
// VkTileMgr.cpp
// Legacy v1 (.tex archive) planetary surface & cloud tile manager
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkTileMgr.h"
#include "VkVPlanet.h"
#include "VkScene.h"
#include "VkConfig.h"
#include "VkContext.h"
#include "VkSwapchain.h"
#include "VkSurface.h"
#include "VulkanClient.h"
#include "VkLog.h"
#include <algorithm>
#include <cmath>
#include <cstdio>

namespace {

constexpr double kPi = 3.14159265358979323846;
constexpr double kPi05 = kPi * 0.5;
constexpr double kPi2 = kPi * 2.0;

constexpr int kNpLevel5[1] = { 4 };
constexpr int kNpLevel6[2] = { 4, 8 };
constexpr int kNpLevel7[4] = { 6, 12, 16, 16 };
constexpr int kNpLevel8[8] = { 6, 12, 18, 24, 28, 30, 32, 32 };

struct LevelLayout {
	int level;
	size_t startIdx;
	uint32_t nband;
	const int *npTable;
};

LevelLayout GetLevelLayout(int lvl)
{
	switch (lvl) {
	case 8:  return { 8, 137u, 8u, kNpLevel8 };
	case 7:  return { 7,  37u, 4u, kNpLevel7 };
	case 6:  return { 6,  13u, 2u, kNpLevel6 };
	case 5:  return { 5,   5u, 1u, kNpLevel5 };
	case 4:  return { 4,   3u, 0u, nullptr };
	case 3:  return { 3,   2u, 0u, nullptr };
	case 2:  return { 2,   1u, 0u, nullptr };
	default: return { 1,   0u, 0u, nullptr };
	}
}

int DetectMaxLevelFromSpans(size_t spanCount)
{
	if (spanCount >= 501u) return 8;
	if (spanCount >= 137u) return 7;
	if (spanCount >=  37u) return 6;
	if (spanCount >=  13u) return 5;
	if (spanCount >=   5u) return 4;
	if (spanCount >=   3u) return 3;
	if (spanCount >=   2u) return 2;
	if (spanCount >=   1u) return 1;
	return 0;
}

std::unique_ptr<VkTileMesh> BuildUnitPatchTileMesh(
	double phiMin,
	double phiMax,
	double latMin,
	double latMax,
	uint32_t segLon,
	uint32_t segLat,
	bool shiftOrigin,
	VECTOR3 &outRefLocal)
{
	auto mesh = std::make_unique<VkTileMesh>();
	const uint32_t cols = segLon + 1u;
	const uint32_t rows = segLat + 1u;
	mesh->vtx.resize(size_t(cols) * size_t(rows));
	mesh->idx.reserve(size_t(segLon) * size_t(segLat) * 6u);

	const double latRef = shiftOrigin ? 0.5 * (latMin + latMax) : 0.0;
	const double phiRef = shiftOrigin ? 0.5 * (phiMin + phiMax) : 0.0;
	outRefLocal = shiftOrigin
		? _V(std::cos(latRef) * std::cos(phiRef), std::sin(latRef), std::cos(latRef) * std::sin(phiRef))
		: _V(0.0, 0.0, 0.0);

	VECTOR3 vMin{ 1e9, 1e9, 1e9 };
	VECTOR3 vMax{ -1e9, -1e9, -1e9 };

	for (uint32_t iy = 0; iy <= segLat; ++iy) {
		const double v = double(iy) / double(segLat);
		const double lat = latMax - v * (latMax - latMin);
		const double sinLat = std::sin(lat);
		const double cosLat = std::cos(lat);

		for (uint32_t ix = 0; ix <= segLon; ++ix) {
			const double u = double(ix) / double(segLon);
			const double phi = phiMin + u * (phiMax - phiMin);
			const double sinPhi = std::sin(phi);
			const double cosPhi = std::cos(phi);

			const double nx = cosLat * cosPhi;
			const double ny = sinLat;
			const double nz = cosLat * sinPhi;

			const float x = float(nx - outRefLocal.x);
			const float y = float(ny - outRefLocal.y);
			const float z = float(nz - outRefLocal.z);

			VkVertexTile &vt = mesh->vtx[size_t(iy) * size_t(cols) + size_t(ix)];
			vt.x = x;
			vt.y = y;
			vt.z = z;
			vt.nx = float(nx);
			vt.ny = float(ny);
			vt.nz = float(nz);
			vt.tu0 = float(u);
			vt.tv0 = float(v);
			vt.elev = 0.0f;

			vMin.x = std::min(vMin.x, double(x)); vMax.x = std::max(vMax.x, double(x));
			vMin.y = std::min(vMin.y, double(y)); vMax.y = std::max(vMax.y, double(y));
			vMin.z = std::min(vMin.z, double(z)); vMax.z = std::max(vMax.z, double(z));
		}
	}

	const VECTOR3 mid = (vMin + vMax) * 0.5;
	mesh->bsCnt = oapi::FVECTOR3(float(mid.x), float(mid.y), float(mid.z));
	float maxR2 = 0.0f;
	for (const VkVertexTile &vt : mesh->vtx) {
		const float dx = vt.x - mesh->bsCnt.x;
		const float dy = vt.y - mesh->bsCnt.y;
		const float dz = vt.z - mesh->bsCnt.z;
		maxR2 = std::max(maxR2, dx * dx + dy * dy + dz * dz);
	}
	mesh->bsRad = std::sqrtf(maxR2) + 1e-4f;
	mesh->bHasBox = false;

	// Clockwise winding viewed from outside sphere (VK_FRONT_FACE_CLOCKWISE).
	for (uint32_t iy = 0; iy < segLat; ++iy) {
		for (uint32_t ix = 0; ix < segLon; ++ix) {
			const uint16_t i00 = uint16_t(iy * cols + ix);
			const uint16_t i10 = uint16_t(iy * cols + (ix + 1u));
			const uint16_t i01 = uint16_t((iy + 1u) * cols + ix);
			const uint16_t i11 = uint16_t((iy + 1u) * cols + (ix + 1u));

			mesh->idx.push_back(i00);
			mesh->idx.push_back(i10);
			mesh->idx.push_back(i11);
			mesh->idx.push_back(i00);
			mesh->idx.push_back(i11);
			mesh->idx.push_back(i01);
		}
	}

	mesh->nv = uint32_t(mesh->vtx.size());
	mesh->nf = uint32_t(mesh->idx.size() / 3u);
	return mesh;
}

} // namespace

std::array<std::vector<VkTileManager::PatchTemplate>, 9> VkTileManager::s_templates{};
bool VkTileManager::s_templatesBuilt = false;

void VkTileManager::GlobalInit(oapi::VulkanClient *gc)
{
	EnsureTemplatesBuilt(gc);
}

void VkTileManager::GlobalExit(oapi::VulkanClient *gc)
{
	VkContext *ctx = gc ? gc->GetContext() : nullptr;
	for (auto &vec : s_templates) {
		for (PatchTemplate &tpl : vec) {
			if (tpl.mesh) {
				tpl.mesh->Destroy(gc, ctx);
				tpl.mesh.reset();
			}
		}
		vec.clear();
	}
	s_templatesBuilt = false;
}

bool VkTileManager::EnsureTemplatesBuilt(oapi::VulkanClient *gc)
{
	(void)gc;
	if (s_templatesBuilt)
		return true;

	// Levels 1..3: full sphere
	for (int lvl = 1; lvl <= 3; ++lvl) {
		const uint32_t segLon = (lvl == 1) ? 24u : ((lvl == 2) ? 32u : 48u);
		const uint32_t segLat = (lvl == 1) ? 16u : ((lvl == 2) ? 24u : 32u);
		PatchTemplate tpl{};
		tpl.latMin = -kPi05;
		tpl.latMax = kPi05;
		tpl.dPhi = kPi2;
		tpl.mesh = BuildUnitPatchTileMesh(-kPi, kPi, -kPi05, kPi05, segLon, segLat, false, tpl.refLocal);
		s_templates[lvl].push_back(std::move(tpl));
	}

	// Level 4: 180 deg hemispheres
	{
		PatchTemplate tpl{};
		tpl.latMin = -kPi05;
		tpl.latMax = kPi05;
		tpl.dPhi = kPi;
		tpl.mesh = BuildUnitPatchTileMesh(-kPi05, kPi05, -kPi05, kPi05, 32u, 32u, false, tpl.refLocal);
		s_templates[4].push_back(std::move(tpl));
	}

	// Levels 5..8: Northern latitude bands (Southern tiles apply RotX(Pi) to mPatch)
	for (int lvl = 5; lvl <= 8; ++lvl) {
		const LevelLayout lo = GetLevelLayout(lvl);
		s_templates[lvl].resize(lo.nband);
		for (uint32_t b = 0; b < lo.nband; ++b) {
			PatchTemplate &tpl = s_templates[lvl][b];
			tpl.latMax = kPi05 * double(lo.nband - b) / double(lo.nband);
			tpl.latMin = kPi05 * double(lo.nband - b - 1u) / double(lo.nband);
			tpl.dPhi = kPi2 / double(lo.npTable[b]);
			const uint32_t segLon = std::max(8u, 64u / uint32_t(lo.npTable[b]));
			const uint32_t segLat = std::max(8u, 48u / lo.nband);
			const bool shiftOrigin = (lvl >= 6);
			tpl.mesh = BuildUnitPatchTileMesh(
				-0.5 * tpl.dPhi,
				0.5 * tpl.dPhi,
				tpl.latMin,
				tpl.latMax,
				segLon,
				segLat,
				shiftOrigin,
				tpl.refLocal);
		}
	}

	s_templatesBuilt = true;
	return true;
}

void VkTileManager::UploadTemplates(VkContext &ctx, VkSwapchain &swap)
{
	for (auto &vec : s_templates) {
		for (PatchTemplate &tpl : vec) {
			if (tpl.mesh && tpl.mesh->vb.buffer == VK_NULL_HANDLE)
				tpl.mesh->Upload(ctx, swap, false);
		}
	}
}

VkTileManager::VkTileManager(VkVPlanet *vplanet, OBJHANDLE hPlanet, int maxLevel, bool isCloudMgr)
	: vp(vplanet)
	, hObj(hPlanet)
	, gc(vplanet ? vplanet->GetClient() : nullptr)
	, bCloud(isCloudMgr)
{
	if (!vp || !hObj || !gc)
		return;

	char buf[128]{};
	oapiGetObjectName(hObj, buf, sizeof(buf));
	objName = buf;
	if (objName.empty())
		return;

	EnsureTemplatesBuilt(gc);

	const std::string relName = bCloud ? (objName + "_cloud.tex") : (objName + ".tex");
	std::string fullPath;
	if (!VkTexArchive::ResolveTexPath(*gc, relName.c_str(), false, fullPath))
		VkTexArchive::ResolveTexPath(*gc, relName.c_str(), true, fullPath);

	if (fullPath.empty() || !texArchive.LoadFromFile(fullPath.c_str(), bCloud ? "VkCloudManager" : "VkSurfManager")) {
		VkLogWarn("%s: unable to load '%s'", bCloud ? "VkCloudManager" : "VkSurfManager", relName.c_str());
		return;
	}

	const int detectedLvl = DetectMaxLevelFromSpans(texArchive.Count());
	maxbaselvl = std::min(maxLevel > 0 ? maxLevel : 8, detectedLvl);
	if (maxbaselvl < 1)
		maxbaselvl = std::min(1, detectedLvl);

	tiles.resize(texArchive.Count());

	if (!bCloud) {
		const std::string lmaskName = objName + "_lmask.tex";
		std::string lmaskPath;
		if (VkTexArchive::ResolveTexPath(*gc, lmaskName.c_str(), false, lmaskPath) ||
		    VkTexArchive::ResolveTexPath(*gc, lmaskName.c_str(), true, lmaskPath))
		{
			if (lmaskArchive.LoadFromFile(lmaskPath.c_str(), "VkSurfManager"))
				hasLMask = (lmaskArchive.Count() >= texArchive.Count());
		}
	}

	loaded = (maxbaselvl >= 1 && !tiles.empty());
	VkLogInfo("%s: loaded '%s' (%zu tiles, maxLvl=%d)",
		bCloud ? "VkCloudManager" : "VkSurfManager",
		relName.c_str(),
		texArchive.Count(),
		maxbaselvl);
}

VkTileManager::~VkTileManager()
{
	if (gc) {
		for (LegacyTile &t : tiles) {
			if (t.tex) {
				gc->RetireSurface(t.tex);
				t.tex = nullptr;
			}
			if (t.ltex) {
				gc->RetireSurface(t.ltex);
				t.ltex = nullptr;
			}
		}
	}
	tiles.clear();
}

int VkTileManager::EffectiveLevel(int patchres) const
{
	const int req = (patchres < 1) ? 1 : patchres;
	return std::clamp(req, 1, maxbaselvl);
}

void VkTileManager::EnsureTileSurface(size_t tileIdx, VkCommandBuffer cmd)
{
	if (!gc || tileIdx >= tiles.size())
		return;

	LegacyTile &t = tiles[tileIdx];
	if (!t.texTried) {
		t.texTried = true;
		char dbg[128]{};
		std::snprintf(dbg, sizeof(dbg), "%s_%s#%zu", objName.c_str(), bCloud ? "cloud" : "surf", tileIdx);
		t.tex = texArchive.CreateManagedSurface(*gc, tileIdx, dbg, 0);
	}
	if (t.tex && cmd != VK_NULL_HANDLE && gc->IsValidSurface(t.tex) &&
	    t.tex->GetImageView() != VK_NULL_HANDLE &&
	    t.tex->GetLayout() != VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
	{
		t.tex->TransitionToShaderRead(cmd);
	}

	if (hasLMask && !t.ltexTried) {
		t.ltexTried = true;
		char dbg[128]{};
		std::snprintf(dbg, sizeof(dbg), "%s_lmask#%zu", objName.c_str(), tileIdx);
		t.ltex = lmaskArchive.CreateManagedSurface(*gc, tileIdx, dbg, 0);
	}
	if (t.ltex && cmd != VK_NULL_HANDLE && gc->IsValidSurface(t.ltex) &&
	    t.ltex->GetImageView() != VK_NULL_HANDLE &&
	    t.ltex->GetLayout() != VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
	{
		t.ltex->TransitionToShaderRead(cmd);
	}
}

oapi::FMATRIX4 VkTileManager::ComputeTileWorld(
	const PatchTemplate &tpl,
	const oapi::FMATRIX4 &mPatch,
	double radScale) const
{
	const oapi::FMATRIX4 mObj = *vp->MWorld();
	oapi::FMATRIX4 mLocal = mPatch;
	mLocal.m11 *= float(radScale); mLocal.m12 *= float(radScale); mLocal.m13 *= float(radScale);
	mLocal.m21 *= float(radScale); mLocal.m22 *= float(radScale); mLocal.m23 *= float(radScale);
	mLocal.m31 *= float(radScale); mLocal.m32 *= float(radScale); mLocal.m33 *= float(radScale);

	oapi::FMATRIX4 mOut = VkMatMul(mLocal, mObj);

	if (tpl.refLocal.x != 0.0 || tpl.refLocal.y != 0.0 || tpl.refLocal.z != 0.0) {
		// Compute double-precision world offset of shifted patch origin so close-up vertices do not jitter.
		const MATRIX4 &dmObj = vp->DMWorld();
		const double rx = tpl.refLocal.x;
		const double ry = tpl.refLocal.y;
		const double rz = tpl.refLocal.z;

		const double px = rx * double(mPatch.m11) + ry * double(mPatch.m21) + rz * double(mPatch.m31);
		const double py = rx * double(mPatch.m12) + ry * double(mPatch.m22) + rz * double(mPatch.m32);
		const double pz = rx * double(mPatch.m13) + ry * double(mPatch.m23) + rz * double(mPatch.m33);

		const double wx = (px * dmObj.m11 + py * dmObj.m21 + pz * dmObj.m31) * radScale + dmObj.m41;
		const double wy = (px * dmObj.m12 + py * dmObj.m22 + pz * dmObj.m32) * radScale + dmObj.m42;
		const double wz = (px * dmObj.m13 + py * dmObj.m23 + pz * dmObj.m33) * radScale + dmObj.m43;

		mOut.m41 = float(wx);
		mOut.m42 = float(wy);
		mOut.m43 = float(wz);
	}

	return mOut;
}

void VkTileManager::GatherLevel5PlusTiles(
	int rlvl,
	double radScale,
	double preRotLng,
	bool createAndTransition,
	VkCommandBuffer cmd,
	std::vector<size_t> *outIndices,
	std::vector<oapi::FMATRIX4> *outWorlds,
	std::vector<const PatchTemplate *> *outTpls,
	std::vector<int> *outNLon,
	std::vector<int> *outNBand)
{
	const VkScene *scn = vp->GetScene();
	const LevelLayout lo = GetLevelLayout(rlvl);
	size_t curIdx = lo.startIdx;

	oapi::FMATRIX4 mCloudRot = VkMatIdentity();
	if (preRotLng != 0.0)
		VkMatRotY(&mCloudRot, -preRotLng);

	for (int hemi = 0; hemi < 2; ++hemi) {
		for (uint32_t band = 0; band < lo.nband; ++band) {
			const PatchTemplate &tpl = s_templates[rlvl][band];
			const int nlon = lo.npTable[band];
			const double dPhi = kPi2 / double(nlon);

			for (int i = 0; i < nlon; ++i) {
				const size_t tileIdx = curIdx++;
				if (tileIdx >= tiles.size() || !tpl.mesh)
					continue;

				const double lngC = -kPi + (double(i) + 0.5) * dPhi;
				oapi::FMATRIX4 mPatch;
				VkMatRotY(&mPatch, -lngC);
				if (hemi == 1) {
					// Southern tiles apply RotX(Pi) on the right in row-vector form (mirrored latitude & longitude).
					mPatch.m12 = -mPatch.m12; mPatch.m13 = -mPatch.m13;
					mPatch.m22 = -mPatch.m22; mPatch.m23 = -mPatch.m23;
					mPatch.m32 = -mPatch.m32; mPatch.m33 = -mPatch.m33;
				}
				if (preRotLng != 0.0)
					mPatch = VkMatMul(mPatch, mCloudRot);

				const oapi::FMATRIX4 mTileWorld = ComputeTileWorld(tpl, mPatch, radScale);
				const oapi::FVECTOR3 &bc = tpl.mesh->bsCnt;
				const oapi::FVECTOR3 worldCnt(
					bc.x * mTileWorld.m11 + bc.y * mTileWorld.m21 + bc.z * mTileWorld.m31 + mTileWorld.m41,
					bc.x * mTileWorld.m12 + bc.y * mTileWorld.m22 + bc.z * mTileWorld.m32 + mTileWorld.m42,
					bc.x * mTileWorld.m13 + bc.y * mTileWorld.m23 + bc.z * mTileWorld.m33 + mTileWorld.m43);
				const float worldRad = tpl.mesh->bsRad * float(radScale);

				if (scn && !scn->IsVisibleInCamera(&worldCnt, worldRad))
					continue;

				if (createAndTransition) {
					EnsureTileSurface(tileIdx, cmd);
				} else if (outIndices && outWorlds && outTpls && outNLon && outNBand) {
					outIndices->push_back(tileIdx);
					outWorlds->push_back(mTileWorld);
					outTpls->push_back(&tpl);
					outNLon->push_back(nlon);
					outNBand->push_back(int(lo.nband));
				}
			}
		}
	}
}

void VkTileManager::Prepare(VkCommandBuffer cmd, double radScale, int patchres, double preRotLng)
{
	if (!loaded || !vp || !gc || cmd == VK_NULL_HANDLE)
		return;

	VkContext *ctx = gc->GetContext();
	VkSwapchain *swap = gc->GetSwapchain();
	if (!ctx || !ctx->IsValid() || !swap)
		return;

	UploadTemplates(*ctx, *swap);

	const int rlvl = EffectiveLevel(patchres);
	const LevelLayout lo = GetLevelLayout(rlvl);

	if (rlvl <= 3) {
		EnsureTileSurface(lo.startIdx, cmd);
	} else if (rlvl == 4) {
		EnsureTileSurface(lo.startIdx + 0u, cmd);
		EnsureTileSurface(lo.startIdx + 1u, cmd);
	} else {
		GatherLevel5PlusTiles(rlvl, radScale, preRotLng, true, cmd, nullptr, nullptr, nullptr, nullptr, nullptr);
	}
}

void VkTileManager::Render(
	VkCommandBuffer cmd,
	double radScale,
	int patchres,
	VkPlanetPass pass,
	float cloudAlpha,
	float cloudMicroMix,
	double preRotLng)
{
	if (!loaded || !vp || !gc || cmd == VK_NULL_HANDLE)
		return;

	const VkScene *scn = vp->GetScene();
	if (!scn)
		return;

	VkPlanetRenderer *renderer = scn->GetPlanetRenderer();
	if (!renderer || !renderer->IsInitialized())
		return;

	const int rlvl = EffectiveLevel(patchres);
	const LevelLayout lo = GetLevelLayout(rlvl);
	const uint32_t frameIdx = gc->GetSwapchain() ? gc->GetSwapchain()->CurrentFrameIndex() : 0u;
	const bool bCloudNormals = (g_vkConfig && g_vkConfig->bCloudNormals != 0);
	const bool useCloudMicro =
		bCloud &&
		g_vkConfig &&
		g_vkConfig->CloudMicro != 0 &&
		cloudMicroMix > 0.001f &&
		VkVPlanet::CloudMicroView() != VK_NULL_HANDLE;

	const VkImageView cloudMicroViews[3] = {
		VkVPlanet::CloudMicroView(),
		VkVPlanet::CloudMicroNormView(),
		VK_NULL_HANDLE
	};

	auto drawOne = [&](size_t tileIdx, const PatchTemplate &tpl, const oapi::FMATRIX4 &mTileWorld, int nlon, int nband) {
		if (tileIdx >= tiles.size() || !tpl.mesh ||
		    tpl.mesh->vb.buffer == VK_NULL_HANDLE || tpl.mesh->ib.buffer == VK_NULL_HANDLE ||
		    tpl.mesh->nf == 0)
		{
			return;
		}
		const LegacyTile &lt = tiles[tileIdx];
		if (!lt.tex || !gc->IsValidSurface(lt.tex) || lt.tex->GetImageView() == VK_NULL_HANDLE)
			return;

		const bool tileHasMask = (!bCloud && lt.ltex && gc->IsValidSurface(lt.ltex) && lt.ltex->GetImageView() != VK_NULL_HANDLE);

		VkPlanetDrawUBO ubo = vp->FrameUBO();
		ubo.mViewProj = *scn->GetProjectionViewMatrix();
		ubo.mWorld = mTileWorld;
		ubo.vTexOff = oapi::FVECTOR4(0.0f, 0.0f, 1.0f, 1.0f);
		ubo.flags0.x = bCloud ? ((pass == VkPlanetPass::CloudsBelow) ? 2.0f : 1.0f) : 0.0f;
		ubo.flags0.y = 1.0f;
		ubo.flags0.z = tileHasMask ? 1.0f : 0.0f;
		ubo.flags0.w = 0.0f;
		if (bCloud)
			ubo.flags1.z = cloudAlpha;

		if (useCloudMicro) {
			const float uRep = (nlon > 0) ? (128.0f / float(nlon)) : 128.0f;
			const float vRep = (nband > 0) ? (32.0f / float(nband)) : 64.0f;
			ubo.vMSc[0] = oapi::FVECTOR4(0.0f, 0.0f, uRep, vRep);
			ubo.flags2 = oapi::FVECTOR4(
				2.0f,
				(bCloudNormals && VkVPlanet::CloudMicroNormView() != VK_NULL_HANDLE) ? 1.0f : 0.0f,
				0.0f,
				cloudMicroMix);
		} else {
			ubo.flags2 = oapi::FVECTOR4(0.0f, 0.0f, 0.0f, 0.0f);
		}

		const VkImageView maskView = tileHasMask ? lt.ltex->GetImageView() : VK_NULL_HANDLE;
		renderer->DrawTile(
			cmd,
			frameIdx,
			pass,
			ubo,
			lt.tex->GetImageView(),
			maskView,
			*tpl.mesh,
			useCloudMicro ? cloudMicroViews : nullptr);
	};

	if (rlvl <= 3) {
		if (!s_templates[rlvl].empty()) {
			const PatchTemplate &tpl = s_templates[rlvl][0];
			oapi::FMATRIX4 mPatch = VkMatIdentity();
			if (preRotLng != 0.0)
				VkMatRotY(&mPatch, -preRotLng);
			drawOne(lo.startIdx, tpl, ComputeTileWorld(tpl, mPatch, radScale), 1, 1);
		}
	} else if (rlvl == 4) {
		if (!s_templates[4].empty()) {
			const PatchTemplate &tpl = s_templates[4][0];
			for (int i = 0; i < 2; ++i) {
				oapi::FMATRIX4 mPatch;
				VkMatRotY(&mPatch, ((i == 0) ? (0.5 * kPi) : (-0.5 * kPi)) - preRotLng);
				drawOne(lo.startIdx + size_t(i), tpl, ComputeTileWorld(tpl, mPatch, radScale), 2, 1);
			}
		}
	} else {
		std::vector<size_t> idxs;
		std::vector<oapi::FMATRIX4> worlds;
		std::vector<const PatchTemplate *> tpls;
		std::vector<int> nlons;
		std::vector<int> nbands;
		GatherLevel5PlusTiles(rlvl, radScale, preRotLng, false, cmd, &idxs, &worlds, &tpls, &nlons, &nbands);
		for (size_t k = 0; k < idxs.size(); ++k)
			drawOne(idxs[k], *tpls[k], worlds[k], nlons[k], nbands[k]);
	}
}
