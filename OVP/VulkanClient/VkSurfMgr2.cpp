// ==============================================================
// VkSurfMgr2.cpp
// Quadtree planetary surface manager v2 (Vulkan 1.3)
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkSurfMgr2.h"
#include "VkTileLabel.h"
#include "VkTileMgr2_imp.hpp"
#include "VkVPlanet.h"
#include "VkPlanetRenderer.h"
#include "VkConfig.h"
#include "VkScene.h"
#include "VkSurface.h"
#include "VkSwapchain.h"
#include "VulkanClient.h"
#include "VkLog.h"
#include <algorithm>
#include <climits>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <windows.h>

namespace {

constexpr int kElevSampleCount = TILE_ELEVSTRIDE * TILE_ELEVSTRIDE;

bool DirectoryExistsA(const char *path)
{
	if (!path || !*path)
		return false;
	const DWORD attr = GetFileAttributesA(path);
	return (attr != INVALID_FILE_ATTRIBUTES) && ((attr & FILE_ATTRIBUTE_DIRECTORY) != 0);
}

void VtxInterpolate(VkVertexTile &res, const VkVertexTile &a, const VkVertexTile &b, double w)
{
	const float w1 = float(w);
	const float w0 = 1.0f - w1;
	res.x  = a.x  * w0 + b.x  * w1;
	res.y  = a.y  * w0 + b.y  * w1;
	res.z  = a.z  * w0 + b.z  * w1;
	res.nx = a.nx * w0 + b.nx * w1;
	res.ny = a.ny * w0 + b.ny * w1;
	res.nz = a.nz * w0 + b.nz * w1;
}

bool ReadFileBytes(const char *fullpath, std::vector<uint8_t> &outBytes)
{
	outBytes.clear();
	if (!fullpath || !*fullpath)
		return false;

	FILE *f = nullptr;
	if (fopen_s(&f, fullpath, "rb") != 0 || !f)
		return false;

	if (std::fseek(f, 0, SEEK_END) != 0) {
		std::fclose(f);
		return false;
	}
	const long sz = std::ftell(f);
	if (sz <= 0) {
		std::fclose(f);
		return false;
	}
	std::rewind(f);

	outBytes.resize(size_t(sz));
	const size_t nread = std::fread(outBytes.data(), 1, outBytes.size(), f);
	std::fclose(f);
	if (nread != outBytes.size()) {
		outBytes.clear();
		return false;
	}
	return true;
}

bool LoadLayerBytes(
	const VkSurfManager2 *mgr,
	int layerIdx,
	const char *subDir,
	const char *ext,
	int elvl,
	int ilat,
	int ilng,
	std::vector<uint8_t> &outBytes)
{
	outBytes.clear();
	if (!mgr)
		return false;

	if (mgr->HasLooseDir(layerIdx) && !mgr->DataDir().empty()) {
		char path[MAX_PATH]{};
		std::snprintf(path, sizeof(path), "%s\\%s\\%02d\\%06d\\%06d.%s",
			mgr->DataDir().c_str(), subDir, elvl, ilat, ilng, ext);
		if (ReadFileBytes(path, outBytes))
			return true;
	}

	if (VkZTreeMgr *ztree = mgr->ZTreeManager(layerIdx)) {
		uint8_t *buf = nullptr;
		const DWORD ndata = ztree->ReadData(elvl, ilat, ilng, &buf);
		if (ndata > 0 && buf) {
			outBytes.assign(buf, buf + ndata);
			ztree->ReleaseData(buf);
			return true;
		}
	}

	return false;
}

bool DecodeElevBuffer(
	const std::vector<uint8_t> &raw,
	double tgtRes,
	ELEVFILEHEADER &outHdr,
	std::vector<INT16> &outInt,
	std::vector<float> &outFloat)
{
	if (raw.size() < sizeof(ELEVFILEHEADER))
		return false;

	std::memcpy(&outHdr, raw.data(), sizeof(ELEVFILEHEADER));
	if (outHdr.hdrsize < int(sizeof(ELEVFILEHEADER)) || size_t(outHdr.hdrsize) > raw.size())
		return false;

	const uint8_t *payload = raw.data() + outHdr.hdrsize;
	const size_t payloadBytes = raw.size() - size_t(outHdr.hdrsize);

	outInt.assign(kElevSampleCount, 0);
	outFloat.assign(kElevSampleCount, 0.0f);

	switch (outHdr.dtype) {
	case 0:
		break;
	case 8:
		if (payloadBytes < size_t(kElevSampleCount))
			return false;
		for (int i = 0; i < kElevSampleCount; ++i)
			outInt[i] = INT16(payload[i]);
		break;
	case -8: {
		if (payloadBytes < size_t(kElevSampleCount))
			return false;
		const int8_t *src = reinterpret_cast<const int8_t *>(payload);
		for (int i = 0; i < kElevSampleCount; ++i)
			outInt[i] = INT16(src[i]);
		break;
	}
	case 16: {
		if (payloadBytes < size_t(kElevSampleCount) * sizeof(uint16_t))
			return false;
		const uint16_t *src = reinterpret_cast<const uint16_t *>(payload);
		for (int i = 0; i < kElevSampleCount; ++i)
			outInt[i] = INT16(src[i]);
		break;
	}
	case -16: {
		if (payloadBytes < size_t(kElevSampleCount) * sizeof(INT16))
			return false;
		std::memcpy(outInt.data(), payload, size_t(kElevSampleCount) * sizeof(INT16));
		break;
	}
	default:
		return false;
	}

	const double scale = (outHdr.scale > 0.0) ? outHdr.scale : 1.0;
	if (scale != tgtRes) {
		const double rescale = scale / tgtRes;
		for (int i = 0; i < kElevSampleCount; ++i)
			outInt[i] = INT16(double(outInt[i]) * rescale);
	}
	if (outHdr.offset != 0.0) {
		const INT16 sofs = INT16(outHdr.offset / tgtRes);
		for (int i = 0; i < kElevSampleCount; ++i)
			outInt[i] = INT16(outInt[i] + sofs);
	}

	for (int i = 0; i < kElevSampleCount; ++i)
		outFloat[i] = float(outInt[i]) * float(tgtRes);

	return true;
}

void ApplyElevModBuffer(
	const std::vector<uint8_t> &raw,
	double tgtRes,
	std::vector<INT16> &inOutInt,
	std::vector<float> &inOutFloat)
{
	if (raw.size() < sizeof(ELEVFILEHEADER) || inOutInt.size() != kElevSampleCount || inOutFloat.size() != kElevSampleCount)
		return;

	ELEVFILEHEADER hdr{};
	std::memcpy(&hdr, raw.data(), sizeof(ELEVFILEHEADER));
	if (hdr.hdrsize < int(sizeof(ELEVFILEHEADER)) || size_t(hdr.hdrsize) > raw.size())
		return;

	const uint8_t *payload = raw.data() + hdr.hdrsize;
	const size_t payloadBytes = raw.size() - size_t(hdr.hdrsize);

	const double hdrScale = (hdr.scale > 0.0) ? hdr.scale : 1.0;
	const bool doRescale = (hdrScale != tgtRes);
	const double rescale = doRescale ? (hdrScale / tgtRes) : 1.0;
	const bool doShift = (hdr.offset != 0.0);
	const INT16 offset = doShift ? INT16(hdr.offset / tgtRes) : 0;

	switch (hdr.dtype) {
	case 0:
		for (int i = 0; i < kElevSampleCount; ++i) {
			inOutInt[i] = offset;
			inOutFloat[i] = float(hdr.offset);
		}
		break;
	case 8:
		if (payloadBytes >= size_t(kElevSampleCount)) {
			for (int i = 0; i < kElevSampleCount; ++i) {
				if (payload[i] != UCHAR_MAX) {
					INT16 val = doRescale ? INT16(double(payload[i]) * rescale) : INT16(payload[i]);
					if (doShift)
						val = INT16(val + offset);
					inOutInt[i] = val;
					inOutFloat[i] = float(val) * float(tgtRes);
				}
			}
		}
		break;
	case -16:
		if (payloadBytes >= size_t(kElevSampleCount) * sizeof(INT16)) {
			const INT16 *src = reinterpret_cast<const INT16 *>(payload);
			for (int i = 0; i < kElevSampleCount; ++i) {
				if (src[i] != SHRT_MAX) {
					INT16 val = doRescale ? INT16(double(src[i]) * rescale) : src[i];
					if (doShift)
						val = INT16(val + offset);
					inOutInt[i] = val;
					inOutFloat[i] = float(val) * float(tgtRes);
				}
			}
		}
		break;
	default:
		break;
	}
}

} // namespace

// ==============================================================
// VkSurfTile
// ==============================================================

VkSurfTile::VkSurfTile(VkTileManager2Base *_mgr, int _lvl, int _ilat, int _ilng)
	: VkTile(_mgr, _lvl, _ilat, _ilng)
	, surfMgr(static_cast<VkSurfManager2 *>(_mgr))
{
	imicrolvl = 14;
	if (g_vkConfig && g_vkConfig->TileMipmaps == 1)
		bMipmaps = true;
}

VkSurfTile::~VkSurfTile()
{
	label.reset();
	if (ltex) {
		if (ownmask)
			ReleaseTileSurface(ltex);
		else
			ltex = nullptr;
	}
}

VkTile *VkSurfTile::GetParent() const
{
	return (node && node->Parent()) ? node->Parent()->Entry() : nullptr;
}

bool VkSurfTile::ReadElevationFile(int elvl, int eilat, int eilng, std::vector<INT16> &outInt, std::vector<float> &outFloat)
{
	outInt.clear();
	outFloat.clear();
	if (!surfMgr)
		return false;

	std::vector<uint8_t> raw;
	if (!LoadLayerBytes(surfMgr, 2, "Elev", "elv", elvl, eilat, eilng, raw))
		return false;

	const double tgtRes = surfMgr->ElevResolution();
	if (!DecodeElevBuffer(raw, tgtRes, ehdr, outInt, outFloat)) {
		outInt.clear();
		outFloat.clear();
		return false;
	}

	std::vector<uint8_t> modRaw;
	if (LoadLayerBytes(surfMgr, 3, "Elev_mod", "elv", elvl, eilat, eilng, modRaw))
		ApplyElevModBuffer(modRaw, tgtRes, outInt, outFloat);

	if (g_vkConfig && g_vkConfig->bFlats && surfMgr->GetClient() && surfMgr->ElevMgr()) {
		if (surfMgr->GetClient()->FilterElevation(surfMgr->ElevMgr(), eilat, eilng, elvl - 4, tgtRes, outInt.data())) {
			for (int i = 0; i < kElevSampleCount; ++i)
				outFloat[i] = float(outInt[i]) * float(tgtRes);
		}
	}

	return true;
}

bool VkSurfTile::InterpolateElevationGrid(const float *in, float *out) const
{
	if (!in || !out)
		return false;

	int q0 = 0;
	const int c = 129;

	if (!(ilat & 1))
		q0 = TILE_ELEVSTRIDE * 128;
	if (ilng & 1)
		q0 += 128;

	for (int i = 0; i <= c; ++i) {
		const int q1 = q0 + 1;
		const int q2 = q0 + TILE_ELEVSTRIDE;
		const int q3 = q1 + TILE_ELEVSTRIDE;
		int x = (TILE_ELEVSTRIDE << 1) * i;

		for (int k = 0; k <= c; ++k) {
			const float f0 = in[k + q0];
			const float f1 = in[k + q1];
			const float f2 = in[k + q2];
			const float f3 = in[k + q3];

			out[x + 0] = (f0 + f1 + f2 + f3) * 0.25f;
			if (k != c)
				out[x + 1] = (f1 + f3) * 0.5f;

			if (i != c) {
				out[x + TILE_ELEVSTRIDE] = (f2 + f3) * 0.5f;
				if (k != c)
					out[x + TILE_ELEVSTRIDE + 1] = f3;
			}
			x += 2;
		}
		q0 += TILE_ELEVSTRIDE;
	}
	return true;
}

bool VkSurfTile::LoadElevationData()
{
	if (!surfMgr)
		return false;

	std::lock_guard<std::recursive_mutex> lock(surfMgr->ElevMutex());

	if (!elev.empty())
		return true;

	hasElevFile = false;
	const int mode = VkTileManager2Base::GetConfigPrm().elevInterpol;
	if (!mode)
		return false;

	if (ReadElevationFile(lvl + 4, ilat, ilng, elevFile, elev)) {
		hasElevFile = true;
		return true;
	}

	if (lvl > 0) {
		QuadTreeNode<VkSurfTile> *pnode = node ? node->Parent() : nullptr;
		if (pnode && pnode->Entry())
			ehdr = pnode->Entry()->ehdr;

		ELEVHANDLE hElev = surfMgr->ElevMgr();
		oapi::VulkanClient *gc = surfMgr->GetClient();
		if (!hElev || !gc)
			return false;

		const double tgtRes = surfMgr->ElevResolution();

		if (mode == 2) {
			int plvl = lvl - 1;
			int pilat = ilat >> 1;
			int pilng = ilng >> 1;
			INT16 *pelevFile = nullptr;
			QuadTreeNode<VkSurfTile> *ancestor = node ? node->Parent() : nullptr;

			for (; plvl >= 0 && ancestor; --plvl) {
				if (ancestor->Entry() && ancestor->Entry()->hasElevFile && !ancestor->Entry()->elevFile.empty()) {
					pelevFile = ancestor->Entry()->elevFile.data();
					break;
				}
				ancestor = ancestor->Parent();
				pilat >>= 1;
				pilng >>= 1;
			}

			if (!pelevFile)
				return false;

			elev.resize(kElevSampleCount, 0.0f);
			gc->ElevationGrid(hElev, ilat, ilng, lvl, pilat, pilng, plvl, pelevFile, elev.data());
			for (int i = 0; i < kElevSampleCount; ++i)
				elev[i] *= float(tgtRes);
		} else {
			if (pnode && pnode->Entry() && !pnode->Entry()->elev.empty()) {
				elev.resize(kElevSampleCount, 0.0f);
				InterpolateElevationGrid(pnode->Entry()->elev.data(), elev.data());
				if (g_vkConfig && g_vkConfig->bFlats)
					gc->FilterElevation(hElev, ilat, ilng, lvl, 1.0, elev.data());
			}
		}
	}

	return !elev.empty();
}

float *VkSurfTile::ElevationData() const
{
	if (!surfMgr)
		return nullptr;

	std::lock_guard<std::recursive_mutex> lock(surfMgr->ElevMutex());

	if (!ggelev) {
		int ancestorDlvl = 3;
		while ((1 << (8 - ancestorDlvl)) < surfMgr->GridRes() && ancestorDlvl > 0)
			--ancestorDlvl;

		if (lvl >= ancestorDlvl) {
			QuadTreeNode<VkSurfTile> *ancestor = node;
			int blockRes = TILE_FILERES;
			while (blockRes > surfMgr->GridRes() && ancestor) {
				ancestor = ancestor->Parent();
				blockRes >>= 1;
			}
			if (ancestor && ancestor->Entry() && ancestor->Entry()->LoadElevationData() && !ancestor->Entry()->elev.empty()) {
				const int nblock = TILE_FILERES / blockRes;
				const int mask = nblock - 1;
				const int ofs = (((mask - ilat) & mask) * TILE_ELEVSTRIDE + (ilng & mask)) * blockRes;
				ggelev = ancestor->Entry()->elev.data() + ofs;
			}
		} else {
			VkSurfTile *ggp = surfMgr->GlobalTile(lvl - ancestorDlvl);
			if (ggp && ggp->LoadElevationData() && !ggp->elev.empty()) {
				const int blockRes = surfMgr->GridRes();
				const int nblock = TILE_FILERES / blockRes;
				const int mask = nblock - 1;
				const int ofs = (((mask - ilat) & mask) * TILE_ELEVSTRIDE + (ilng & mask)) * blockRes;
				ggelev = ggp->elev.data() + ofs;
			}
		}

		if (ggelev)
			ComputeElevationData(ggelev);
	}

	return ggelev;
}

void VkSurfTile::ComputeElevationData(const float *eptr) const
{
	if (hasElevFile || !eptr || !surfMgr)
		return;

	const int res = surfMgr->GridRes();
	ehdr.emax = -1e30;
	ehdr.emin = 1e30;
	ehdr.emean = 0.0;

	for (int j = 0; j <= res; ++j) {
		for (int i = 0; i <= res; ++i) {
			const double val = double(eptr[i]);
			ehdr.emean += val;
			ehdr.emax = std::max(ehdr.emax, val);
			ehdr.emin = std::min(ehdr.emin, val);
		}
		eptr += TILE_ELEVSTRIDE;
	}
	ehdr.emean /= double((res + 1) * (res + 1));
}

int VkSurfTile::GetElevation(
	double lng,
	double lat,
	double *outElev,
	oapi::FVECTOR3 *nrm,
	VkSurfTile **cache,
	bool bFilter,
	bool bGet) const
{
	(void)nrm;
	if (!outElev || !surfMgr)
		return -2;
	if (cache)
		*cache = const_cast<VkSurfTile *>(this);

	if (lat < bnd.minlat || lat > bnd.maxlat)
		return -1;
	if (lng < bnd.minlng || lng > bnd.maxlng)
		return -1;

	if (state == ForRender || bGet) {
		std::lock_guard<std::recursive_mutex> lock(surfMgr->ElevMutex());
		const float *ed = ggelev ? ggelev : ElevationData();
		if (!ed) {
			*outElev = 0.0;
			return 2;
		}

		const double fRes = double(surfMgr->GridRes());
		const double dlat = std::max(1e-12, bnd.maxlat - bnd.minlat);
		const double dlng = std::max(1e-12, bnd.maxlng - bnd.minlng);

		if (!bFilter) {
			const int i = std::clamp(int((lat - bnd.minlat) * fRes / dlat) + 1, 0, surfMgr->GridRes() + 2);
			const int j = std::clamp(int((lng - bnd.minlng) * fRes / dlng) + 1, 0, surfMgr->GridRes() + 2);
			*outElev = double(ed[j + i * TILE_ELEVSTRIDE]);
		} else {
			const float x = float(std::clamp((lat - bnd.minlat) * fRes / dlat, 0.0, fRes)) + 1.0f;
			const float y = float(std::clamp((lng - bnd.minlng) * fRes / dlng, 0.0, fRes)) + 1.0f;
			const float fx = x - std::floorf(x);
			const float fy = y - std::floorf(y);

			const int i0 = int(x) * TILE_ELEVSTRIDE;
			const int i1 = i0 + TILE_ELEVSTRIDE;
			int j0 = int(y);

			if (i0 >= 0 && j0 >= 0 && (j0 + i1 + 1) < kElevSampleCount) {
				const float q = ed[j0 + i0] * (1.0f - fx) + ed[j0 + i1] * fx;
				++j0;
				const float w = ed[j0 + i0] * (1.0f - fx) + ed[j0 + i1] * fx;
				*outElev = double(q * (1.0f - fy) + w * fy);
			} else {
				*outElev = 0.0;
			}
		}
		return 1;
	}

	if (node) {
		for (int i = 0; i < 4; ++i) {
			QuadTreeNode<VkSurfTile> *ch = node->Child(i);
			if (ch && ch->Entry() && ch->Entry()->IsPointInTile(lng, lat))
				return ch->Entry()->GetElevation(lng, lat, outElev, nrm, cache, bFilter, false);
		}
	}

	if (state == Inactive)
		return GetElevation(lng, lat, outElev, nrm, cache, bFilter, true);

	return -3;
}

void VkSurfTile::LoadCpu()
{
	if (!surfMgr)
		return;

	stagedDiffDds.clear();
	stagedMaskDds.clear();
	stagedMesh.reset();

	if (lvl >= 0) {
		GetParentMicroTexRange(&microrange);
		GetParentOverlayRange(&overlayrange);

		LoadLayerBytes(surfMgr, 0, "Surf", "dds", lvl + 4, ilat, ilng, stagedDiffDds);

		const auto &cprm = VkTileManager2Base::GetConfigPrm();
		if (cprm.bSpecular || cprm.bLights)
			LoadLayerBytes(surfMgr, 1, "Mask", "dds", lvl + 4, ilat, ilng, stagedMaskDds);
	}

	const float *eptr = ElevationData();

	if (lvl >= 0) {
		const int res = surfMgr->GridRes();
		const bool shiftOrigin = (lvl >= 4);
		const VkVPlanet *vp = surfMgr->GetPlanetVisual();
		const double bbExcess = vp ? vp->GetTileBBExcess() : 0.0;

		if (lvl == 0) {
			stagedMesh = CreateMesh_hemisphere(res, eptr, 0.0);
		} else {
			stagedMesh = CreateMesh_quadpatch(
				res, res, eptr, 1.0, 0.0, &texrange, shiftOrigin, &vtxshift, bbExcess);
		}
	}
}

void VkSurfTile::UploadGpu(oapi::VulkanClient &gc, VkCommandBuffer cmd)
{
	VkContext *ctx = gc.GetContext();
	VkSwapchain *swap = gc.GetSwapchain();

	if (stagedMesh && ctx && swap) {
		if (stagedMesh->Upload(*ctx, *swap, lvl >= 4))
			mesh = std::move(stagedMesh);
	}
	stagedMesh.reset();

	owntex = true;
	if (!stagedDiffDds.empty()) {
		char dbg[64]{};
		std::snprintf(dbg, sizeof(dbg), "SurfTile:%d/%d/%d", lvl + 4, ilat, ilng);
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

	if (owntex) {
		if (!stagedMaskDds.empty()) {
			char dbg[64]{};
			std::snprintf(dbg, sizeof(dbg), "MaskTile:%d/%d/%d", lvl + 4, ilat, ilng);
			ltex = CreateTextureFromBytes(gc, stagedMaskDds, dbg, 0);
			ownmask = (ltex != nullptr);
			if (ltex && cmd != VK_NULL_HANDLE)
				ltex->TransitionToShaderRead(cmd);
		}
	} else if (VkSurfTile *parent = static_cast<VkSurfTile *>(GetParent())) {
		ltex = parent->Ltex();
		ownmask = false;
	}
	stagedMaskDds.clear();
}

void VkSurfTile::EnsureShaderRead(VkCommandBuffer cmd) const
{
	if (cmd == VK_NULL_HANDLE)
		return;
	if (tex && tex->GetImageView() != VK_NULL_HANDLE && tex->GetLayout() != VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
		tex->TransitionToShaderRead(cmd);
	if (ltex && ltex->GetImageView() != VK_NULL_HANDLE && ltex->GetLayout() != VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
		ltex->TransitionToShaderRead(cmd);
}

void VkSurfTile::FixCorner(const VkSurfTile *nbr)
{
	if (!mesh || !surfMgr)
		return;

	const int res = surfMgr->GridRes();
	if (mesh->vtx.size() <= size_t(mesh->nv + uint32_t(res)))
		return;

	const int vtxIdx = (ilat & 1 ? 0 : (res + 1) * res) + (ilng & 1 ? res : 0);
	const VkVertexTile &vtxStore = mesh->vtx[mesh->nv + uint32_t(ilat & 1 ? 0 : res)];

	const float *ed = ElevationData();
	if (!ed || !nbr)
		return;

	const float *nbrEd = nbr->ElevationData();
	if (!nbrEd)
		return;

	const float cornerElev = ed[TILE_ELEVSTRIDE + 1 + (ilat & 1 ? 0 : TILE_ELEVSTRIDE * res) + (ilng & 1 ? res : 0)];
	const float nbrCornerElev = nbrEd[TILE_ELEVSTRIDE + 1 + (ilat & 1 ? TILE_ELEVSTRIDE * res : 0) + (ilng & 1 ? 0 : res)];

	const double rad = surfMgr->CbodySize();
	const double denom = rad + cornerElev;
	if (std::fabs(denom) < 1.0)
		return;

	const double radfac = (rad + nbrCornerElev) / denom;
	mesh->vtx[vtxIdx].x = float(vtxStore.x * radfac + vtxshift.x * (radfac - 1.0));
	mesh->vtx[vtxIdx].y = float(vtxStore.y * radfac + vtxshift.y * (radfac - 1.0));
	mesh->vtx[vtxIdx].z = float(vtxStore.z * radfac + vtxshift.z * (radfac - 1.0));
}

void VkSurfTile::FixLongitudeBoundary(const VkSurfTile *nbr, bool keepCorner)
{
	if (!mesh || !surfMgr)
		return;

	const int res = surfMgr->GridRes();
	if (mesh->vtx.size() <= size_t(mesh->nv + uint32_t(res)))
		return;

	const int vtxOfs = (ilng & 1 ? res : 0);
	if (!nbr || !nbr->mesh || nbr->mesh->vtx.empty())
		return;

	const int nbrlvl = std::min(nbr->lvl, lvl);
	const VkVertexTile *vtxStore = mesh->vtx.data() + mesh->nv;

	if (nbrlvl == lvl) {
		int i0 = 0;
		int i1 = res;
		if (keepCorner) {
			if (ilat & 1) ++i0;
			else --i1;
		}
		for (int i = i0; i <= i1; ++i)
			mesh->vtx[size_t(vtxOfs + i * (res + 1))] = vtxStore[i];
	} else {
		const int dlvl = lvl - nbrlvl;
		const int nsub = 1 << dlvl;
		if (nsub <= res) {
			const float *ed = ElevationData();
			const float *nbrEd = nbr->ElevationData();
			if (ed && nbrEd) {
				ed += TILE_ELEVSTRIDE + 1 + vtxOfs;
				const int vtxSkip = nsub * (res + 1);
				const int nbrRange = res / nsub;
				const int subidxmask = (1 << dlvl) - 1;
				const int subidx = ilat & subidxmask;
				const int nbrOfs = (subidxmask - subidx) * nbrRange * TILE_ELEVSTRIDE;
				nbrEd += TILE_ELEVSTRIDE + 1 + nbrOfs + (res - vtxOfs);

				const double rad = surfMgr->CbodySize();
				int i0 = 0;
				int i1 = nbrRange;
				if (keepCorner) {
					if (ilat & 1) ++i0;
					else --i1;
				}

				for (int i = i0; i <= i1; ++i) {
					const double denom = rad + ed[i * TILE_ELEVSTRIDE * nsub];
					if (std::fabs(denom) < 1.0)
						continue;
					const double radfac = (rad + nbrEd[i * TILE_ELEVSTRIDE]) / denom;
					const int idx = vtxOfs + i * vtxSkip;
					mesh->vtx[idx].x = float(vtxStore[i * nsub].x * radfac + vtxshift.x * (radfac - 1.0));
					mesh->vtx[idx].y = float(vtxStore[i * nsub].y * radfac + vtxshift.y * (radfac - 1.0));
					mesh->vtx[idx].z = float(vtxStore[i * nsub].z * radfac + vtxshift.z * (radfac - 1.0));
				}

				for (int i = 0; i < nbrRange; ++i) {
					for (int j = 1; j < nsub; ++j) {
						VtxInterpolate(
							mesh->vtx[vtxOfs + j * (res + 1) + i * vtxSkip],
							mesh->vtx[vtxOfs + i * vtxSkip],
							mesh->vtx[vtxOfs + (i + 1) * vtxSkip],
							double(j) / double(nsub));
					}
				}
			}
		}
	}
}

void VkSurfTile::FixLatitudeBoundary(const VkSurfTile *nbr, bool keepCorner)
{
	if (!mesh || !surfMgr)
		return;

	const int res = surfMgr->GridRes();
	if (mesh->vtx.size() <= size_t(mesh->nv + uint32_t(2 * (res + 1) - 1)))
		return;

	const int line = (ilat & 1 ? 0 : res);
	const int vtxOfs = (ilat & 1 ? 0 : line * (res + 1));
	if (!nbr || !nbr->mesh || nbr->mesh->vtx.empty())
		return;

	const int nbrlvl = std::min(nbr->lvl, lvl);
	const VkVertexTile *vtxStore = mesh->vtx.data() + mesh->nv + res + 1;

	if (nbrlvl == lvl) {
		int i0 = 0;
		int i1 = res;
		if (keepCorner) {
			if (ilng & 1) --i1;
			else ++i0;
		}
		for (int i = i0; i <= i1; ++i)
			mesh->vtx[size_t(vtxOfs + i)] = vtxStore[i];
	} else {
		const int dlvl = lvl - nbrlvl;
		const int nsub = 1 << dlvl;
		if (nsub <= res) {
			const float *ed = ElevationData();
			const float *nbrEd = nbr->ElevationData();
			if (ed && nbrEd) {
				ed += (line + 1) * TILE_ELEVSTRIDE + 1;
				const int vtxSkip = nsub;
				const int nbrRange = res / nsub;
				const int subidxmask = (1 << dlvl) - 1;
				const int subidx = ilng & subidxmask;
				const int nbrOfs = subidx * nbrRange;
				nbrEd += TILE_ELEVSTRIDE + 1 + nbrOfs + (res - line) * TILE_ELEVSTRIDE;

				const double rad = surfMgr->CbodySize();
				int i0 = 0;
				int i1 = nbrRange;
				if (keepCorner) {
					if (ilng & 1) --i1;
					else ++i0;
				}

				for (int i = i0; i <= i1; ++i) {
					const double denom = rad + ed[i * nsub];
					if (std::fabs(denom) < 1.0)
						continue;
					const double radfac = (rad + nbrEd[i]) / denom;
					const int idx = vtxOfs + i * vtxSkip;
					mesh->vtx[idx].x = float(vtxStore[i * nsub].x * radfac + vtxshift.x * (radfac - 1.0));
					mesh->vtx[idx].y = float(vtxStore[i * nsub].y * radfac + vtxshift.y * (radfac - 1.0));
					mesh->vtx[idx].z = float(vtxStore[i * nsub].z * radfac + vtxshift.z * (radfac - 1.0));
				}

				for (int i = 0; i < nbrRange; ++i) {
					for (int j = 1; j < nsub; ++j) {
						VtxInterpolate(
							mesh->vtx[vtxOfs + i * vtxSkip + j],
							mesh->vtx[vtxOfs + i * vtxSkip],
							mesh->vtx[vtxOfs + (i + 1) * vtxSkip],
							double(j) / double(nsub));
					}
				}
			}
		}
	}
}

void VkSurfTile::MatchEdges()
{
	if (edgeok)
		return;
	edgeok = true;

	if (lvl <= 0 || !mesh || !surfMgr)
		return;

	const int res = surfMgr->GridRes();
	if (mesh->vtx.size() <= size_t(mesh->nv + uint32_t(2 * res + 1)))
		return;

	// Note: VkTileManager2::FindNode expects (lvl, ilat, ilng)
	QuadTreeNode<VkSurfTile> *lngnbr = surfMgr->FindTileNode(lvl, ilat, ilng + (ilng & 1 ? 1 : -1));
	QuadTreeNode<VkSurfTile> *latnbr = surfMgr->FindTileNode(lvl, ilat + (ilat & 1 ? 1 : -1), ilng);
	QuadTreeNode<VkSurfTile> *dianbr = surfMgr->FindTileNode(lvl, ilat + (ilat & 1 ? 1 : -1), ilng + (ilng & 1 ? 1 : -1));

	if (lngnbr && !(lngnbr->Entry()->State() & TILE_VALID)) lngnbr = nullptr;
	if (latnbr && !(latnbr->Entry()->State() & TILE_VALID)) latnbr = nullptr;
	if (dianbr && !(dianbr->Entry()->State() & TILE_VALID)) dianbr = nullptr;

	const int newLngNbrLvl = lngnbr ? lngnbr->Entry()->Level() : lvl;
	const int newLatNbrLvl = latnbr ? latnbr->Entry()->Level() : lvl;
	const int newDiaNbrLvl = dianbr ? dianbr->Entry()->Level() : lvl;

	bool nbrUpdated = false;
	if (newLngNbrLvl < lvl) {
		lngnbr->Entry()->MatchEdges();
		nbrUpdated = true;
	}
	if (newLatNbrLvl < lvl) {
		latnbr->Entry()->MatchEdges();
		nbrUpdated = true;
	}
	if (!nbrUpdated && newDiaNbrLvl < lvl)
		dianbr->Entry()->MatchEdges();

	if (newLngNbrLvl != lngnbr_lvl || newLatNbrLvl != latnbr_lvl || newDiaNbrLvl != dianbr_lvl) {
		std::lock_guard<std::recursive_mutex> lock(surfMgr->ElevMutex());

		if (newDiaNbrLvl < newLngNbrLvl && newDiaNbrLvl < newLatNbrLvl) {
			FixCorner(dianbr ? dianbr->Entry() : nullptr);
			FixLatitudeBoundary(latnbr ? latnbr->Entry() : nullptr, true);
			FixLongitudeBoundary(lngnbr ? lngnbr->Entry() : nullptr, true);
		} else if (newLatNbrLvl < newLngNbrLvl) {
			FixLatitudeBoundary(latnbr ? latnbr->Entry() : nullptr);
			FixLongitudeBoundary(lngnbr ? lngnbr->Entry() : nullptr, true);
		} else {
			FixLongitudeBoundary(lngnbr ? lngnbr->Entry() : nullptr);
			FixLatitudeBoundary(latnbr ? latnbr->Entry() : nullptr, true);
		}

		if (oapi::VulkanClient *gc = surfMgr->GetClient()) {
			if (VkContext *ctx = gc->GetContext(); ctx && ctx->IsValid())
				mesh->UpdateVertices(*gc, *ctx);
		}

		lngnbr_lvl = newLngNbrLvl;
		latnbr_lvl = newLatNbrLvl;
		dianbr_lvl = newDiaNbrLvl;
	}
}

void VkSurfTile::Render(VkCommandBuffer cmd)
{
	if (!surfMgr || !mesh || mesh->vb.buffer == VK_NULL_HANDLE || mesh->ib.buffer == VK_NULL_HANDLE || mesh->nf == 0)
		return;

	const VkScene *scn = surfMgr->GetScene();
	oapi::VulkanClient *gc = surfMgr->GetClient();
	const VkVPlanet *vp = surfMgr->GetPlanetVisual();
	if (!scn || !gc || !vp)
		return;

	VkPlanetRenderer *renderer = scn->GetPlanetRenderer();
	if (!renderer || !renderer->IsInitialized())
		return;

	const auto &cprm = VkTileManager2Base::GetConfigPrm();
	const bool hasTex = (tex != nullptr && vp->HasTextures() && gc->IsValidSurface(tex));
	const bool hasMask = (ltex != nullptr && (cprm.bSpecular || cprm.bLights) && gc->IsValidSurface(ltex));

	VkPlanetDrawUBO ubo = vp->FrameUBO();
	ubo.mViewProj = *scn->GetProjectionViewMatrix();
	ubo.mWorld = mWorld;
	ubo.vTexOff = SubRangeToVec4(&texrange);
	ubo.flags0.x = 0.0f; // Surface pass mode
	ubo.flags0.y = hasTex ? 1.0f : 0.0f;
	ubo.flags0.z = hasMask ? 1.0f : 0.0f;
	ubo.flags0.w = vp->IsSpherical() ? 1.0f : 0.0f;
	if (!cprm.bLights)
		ubo.flags1.y = 0.0f;

	const VkImageView diffView = hasTex ? tex->GetImageView() : VK_NULL_HANDLE;
	const VkImageView maskView = hasMask ? ltex->GetImageView() : VK_NULL_HANDLE;
	const bool hasMicro = (lvl >= 0 && vp->HasMicroTextures());
	VkImageView microViews[3] = { VK_NULL_HANDLE, VK_NULL_HANDLE, VK_NULL_HANDLE };
	if (hasMicro) {
		const double denom = double(1u << std::clamp(lvl, 0, 24));
		for (int k = 0; k < 3; ++k) {
			const double s = vp->MicroRepeats(k) / denom;
			double u0 = std::fmod(double(ilng) * s, 1.0);
			double v0 = std::fmod(double(ilat) * s, 1.0);
			if (u0 < 0.0)
				u0 += 1.0;
			if (v0 < 0.0)
				v0 += 1.0;
			ubo.vMSc[k] = oapi::FVECTOR4(float(u0), float(v0), float(s), float(s));
			microViews[k] = vp->MicroView(k);
		}
		ubo.flags2 = oapi::FVECTOR4(
			1.0f,
			vp->HasMicroNormals() ? 1.0f : 0.0f,
			float(vp->MicroBlendMode()),
			1.0f);
	} else {
		ubo.flags2 = oapi::FVECTOR4(0.0f, 0.0f, 0.0f, 0.0f);
	}

	const VkPlanetPass pass = vp->IsUseZBuf() ? VkPlanetPass::SurfaceZ : VkPlanetPass::SurfaceNoZ;
	const uint32_t frameIdx = gc->GetSwapchain() ? gc->GetSwapchain()->CurrentFrameIndex() : 0u;

	renderer->DrawTile(cmd, frameIdx, pass, ubo, diffView, maskView, *mesh, hasMicro ? microViews : nullptr);
}

void VkSurfTile::StepIn()
{
	if (!label && !labelsChecked && surfMgr) {
		if (const VkVPlanet *vp = surfMgr->GetPlanetVisual(); vp && vp->LabelsActive())
			EnableLabels(true);
	}
}

void VkSurfTile::EnableLabels(bool enable)
{
	if (enable) {
		if (!label && !labelsChecked) {
			labelsChecked = true;
			label = VkTileLabel::Create(this);
		}
	} else {
		label.reset();
		labelsChecked = false;
	}
}

void VkSurfTile::RenderLabels(VkPad *skp, oapi::Font **labelfont, int *fontidx)
{
	if (!label && !labelsChecked)
		EnableLabels(true);
	if (label)
		label->Render(skp, labelfont, fontidx);
}

// ==============================================================
// VkSurfManager2
// ==============================================================

VkSurfManager2::VkSurfManager2(
	oapi::VulkanClient *gclient,
	OBJHANDLE hPlanet,
	const VkScene *scene,
	double objSize,
	int maxres,
	int gridres,
	VkVPlanet *vp)
	: VkTileManager2<VkSurfTile>(gclient, hPlanet, scene, objSize, maxres, gridres, vp)
{
	emgr = hPlanet ? oapiElevationManager(hPlanet) : nullptr;
	if (hPlanet) {
		if (const double *pRes = static_cast<const double *>(oapiGetObjectParam(hPlanet, OBJPRM_PLANET_ELEVRESOLUTION)))
			elevRes = (*pRes > 0.0) ? *pRes : 1.0;
	}

	const auto &cfg = VkTileManager2Base::GetConfigPrm();
	if ((cfg.tileLoadFlags & 0x0002u) && !dataDir.empty()) {
		treeMgr[0] = VkZTreeMgr::CreateFromFile(dataDir.c_str(), VkZTreeMgr::LAYER_SURF);
		treeMgr[1] = VkZTreeMgr::CreateFromFile(dataDir.c_str(), VkZTreeMgr::LAYER_MASK);
		treeMgr[2] = VkZTreeMgr::CreateFromFile(dataDir.c_str(), VkZTreeMgr::LAYER_ELEV);
		treeMgr[3] = VkZTreeMgr::CreateFromFile(dataDir.c_str(), VkZTreeMgr::LAYER_ELEVMOD);
		treeMgr[4] = VkZTreeMgr::CreateFromFile(dataDir.c_str(), VkZTreeMgr::LAYER_LABEL);
	}

	if ((cfg.tileLoadFlags & 0x0001u) && !dataDir.empty()) {
		static const char *const kSubDirs[5] = { "Surf", "Mask", "Elev", "Elev_mod", "Label" };
		for (int i = 0; i < 5; ++i) {
			char dirPath[MAX_PATH]{};
			std::snprintf(dirPath, sizeof(dirPath), "%s\\%s", dataDir.c_str(), kSubDirs[i]);
			hasLooseDir[i] = DirectoryExistsA(dirPath);
		}
	}

	InitRootTiles();
}

VkSurfManager2::~VkSurfManager2()
{
	ShutdownManager();
}

void VkSurfManager2::EnsureTreeShaderRead(VkCommandBuffer cmd, QuadTreeNode<VkSurfTile> *node) const
{
	if (!node || !node->Entry())
		return;
	VkSurfTile *tile = node->Entry();
	if (tile->State() == VkTile::ForRender) {
		tile->EnsureShaderRead(cmd);
	} else if (tile->State() == VkTile::Active) {
		for (int i = 0; i < 4; ++i) {
			if (QuadTreeNode<VkSurfTile> *ch = node->Child(i)) {
				if (ch->Entry() && (ch->Entry()->State() & TILE_ACTIVE))
					EnsureTreeShaderRead(cmd, ch);
			}
		}
	}
}

void VkSurfManager2::Prepare(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm)
{
	VkTileManager2<VkSurfTile>::Prepare(cmd, dwmat, use_zbuf, rprm);

	if (cmd != VK_NULL_HANDLE) {
		for (int i = 0; i < 2; ++i) {
			if (tiletree[i])
				EnsureTreeShaderRead(cmd, tiletree[i]);
		}
	}
}

void VkSurfManager2::Render(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm)
{
	bool pushed = false;
	if (!use_zbuf && scn) {
		const double R = obj_size;
		const double D = prm.cdist * R;
		if (D > R * 1.001) {
			const double zmax = (D - R * R / D) * 1.5;
			const double zmin = std::max(2.0, std::min(zmax * 1e-4, (D - R) * 0.8));
			const_cast<VkScene *>(scn)->PushCameraFrustumLimits(float(zmin), float(zmax));
			pushed = true;
		}
	}

	VkTileManager2<VkSurfTile>::Render(cmd, dwmat, use_zbuf, rprm);

	if (pushed && scn)
		const_cast<VkScene *>(scn)->PopCameraFrustumLimits();
}

bool VkSurfManager2::ReadLabelBytes(int alvl, int ilat, int ilng, std::vector<uint8_t> &outBytes) const
{
	return LoadLayerBytes(this, 4, "Label", "lab", alvl, ilat, ilng, outBytes);
}

void VkSurfManager2::CreateLabels()
{
	for (int i = 0; i < 3; ++i) {
		if (globtile[i])
			globtile[i]->EnableLabels(true);
	}
	VkTileManager2<VkSurfTile>::CreateLabels();
}

void VkSurfManager2::DeleteLabels()
{
	VkTileManager2<VkSurfTile>::DeleteLabels();
	for (int i = 0; i < 3; ++i) {
		if (globtile[i])
			globtile[i]->EnableLabels(false);
	}
}

int VkSurfManager2::GetElevation(
	double lng,
	double lat,
	double *outElev,
	oapi::FVECTOR3 *nrm,
	VkSurfTile **cache) const
{
	if (!outElev)
		return -2;

	std::lock_guard<std::recursive_mutex> lock(elevMutex);
	static constexpr double kPi = 3.14159265358979323846;
	static constexpr double kPi2 = kPi * 2.0;
	while (lng < -kPi) lng += kPi2;
	while (lng >= kPi) lng -= kPi2;

	QuadTreeNode<VkSurfTile> *root = (lng < 0.0) ? tiletree[0] : tiletree[1];
	if (!root || !root->Entry())
		return -3;
	return root->Entry()->GetElevation(lng, lat, outElev, nrm, cache, true, false);
}

template class VkTileManager2<VkSurfTile>;
