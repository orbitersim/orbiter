// ==============================================================
// VkTileMgr2.cpp
// Quadtree planetary tile manager infrastructure (Vulkan 1.3)
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkTileMgr2.h"
#include "VkConfig.h"
#include "VkContext.h"
#include "VkLog.h"
#include "VkScene.h"
#include "VkSurface.h"
#include "VkSwapchain.h"
#include "VulkanClient.h"
#include <algorithm>
#include <cmath>
#include <cstdio>

namespace {

constexpr double kPi = 3.14159265358979323846;
constexpr double kPi05 = kPi * 0.5;
constexpr double kPi2 = kPi * 2.0;

void TransformPoint4(const VECTOR3 &v, const MATRIX4 &m, double &ox, double &oy, double &oz, double &ow)
{
	ox = v.x * m.m11 + v.y * m.m21 + v.z * m.m31 + m.m41;
	oy = v.x * m.m12 + v.y * m.m22 + v.z * m.m32 + m.m42;
	oz = v.x * m.m13 + v.y * m.m23 + v.z * m.m33 + m.m43;
	ow = v.x * m.m14 + v.y * m.m24 + v.z * m.m34 + m.m44;
}

MATRIX4 FMatToDMat(const oapi::FMATRIX4 &m)
{
	return _M(
		double(m.m11), double(m.m12), double(m.m13), double(m.m14),
		double(m.m21), double(m.m22), double(m.m23), double(m.m24),
		double(m.m31), double(m.m32), double(m.m33), double(m.m34),
		double(m.m41), double(m.m42), double(m.m43), double(m.m44));
}

oapi::FMATRIX4 DMatToFMat(const MATRIX4 &m)
{
	oapi::FMATRIX4 out;
	out.m11 = float(m.m11); out.m12 = float(m.m12); out.m13 = float(m.m13); out.m14 = float(m.m14);
	out.m21 = float(m.m21); out.m22 = float(m.m22); out.m23 = float(m.m23); out.m24 = float(m.m24);
	out.m31 = float(m.m31); out.m32 = float(m.m32); out.m33 = float(m.m33); out.m34 = float(m.m34);
	out.m41 = float(m.m41); out.m42 = float(m.m42); out.m43 = float(m.m43); out.m44 = float(m.m44);
	return out;
}

VECTOR3 SafeNormalise(const VECTOR3 &v)
{
	const double len = length(v);
	return (len > 1e-12) ? (v / len) : _V(0.0, 1.0, 0.0);
}

const TEXCRDRANGE2 kFullRange{ 0.0f, 1.0f, 0.0f, 1.0f };

} // namespace

// ==============================================================
// VkTile

VkTile::VkTile(VkTileManager2Base *mgr_, int lvl_, int ilat_, int ilng_)
	: mgr(mgr_)
	, lvl(lvl_)
	, ilat(ilat_)
	, ilng(ilng_)
	, lngnbr_lvl(lvl_)
	, latnbr_lvl(lvl_)
	, dianbr_lvl(lvl_)
	, texrange(kFullRange)
	, microrange(kFullRange)
	, overlayrange(kFullRange)
	, cnt(Centre())
{
	const double f = 1.0 / double(lvl >= 0 ? (1 << lvl) : 1);
	const double x = kPi * (0.5 - double(ilat + 1) * f);
	width = float(kPi * std::cos(x) * f);
	height = float(kPi * f);
	Extents(&bnd.minlat, &bnd.maxlat, &bnd.minlng, &bnd.maxlng);
	if (mgr)
		mgr->tilesLoaded++;
}

VkTile::~VkTile()
{
	if (mgr)
		mgr->tilesLoaded--;
	state = Invalid;
	if (mesh) {
		VkContext *ctx = (mgr && mgr->GetClient()) ? mgr->GetClient()->GetContext() : nullptr;
		mesh->Destroy(mgr ? mgr->GetClient() : nullptr, ctx);
		mesh.reset();
	}
	if (owntex)
		ReleaseTileSurface(tex);
	else
		tex = nullptr;
	ReleaseTileSurface(overlay);
}

void VkTile::ReleaseTileSurface(VkSurfNative *&surf)
{
	if (!surf)
		return;
	if (mgr && mgr->GetClient())
		mgr->GetClient()->RetireSurface(surf);
	else
		delete surf;
	surf = nullptr;
}

bool VkTile::PreDelete()
{
	if (VkTileLoader *loader = VkTileManager2Base::GetLoader())
		return loader->PreDeleteTile(this);
	return (state != Loading);
}

bool VkTile::ReadTextureFileBytes(const char *fullpath, std::vector<uint8_t> &outBytes)
{
	outBytes.clear();
	if (!fullpath || !fullpath[0])
		return false;

	std::FILE *f = nullptr;
	if (fopen_s(&f, fullpath, "rb") != 0 || !f)
		return false;

	if (_fseeki64(f, 0, SEEK_END) != 0) {
		std::fclose(f);
		return false;
	}
	const int64_t fsize = _ftelli64(f);
	if (fsize <= 0 || _fseeki64(f, 0, SEEK_SET) != 0) {
		std::fclose(f);
		return false;
	}

	outBytes.resize(size_t(fsize));
	const size_t nread = std::fread(outBytes.data(), 1, outBytes.size(), f);
	std::fclose(f);
	if (nread != outBytes.size()) {
		outBytes.clear();
		return false;
	}
	return true;
}

VkSurfNative *VkTile::CreateTextureFromBytes(
	oapi::VulkanClient &gc,
	const std::vector<uint8_t> &ddsBytes,
	const char *debugName,
	DWORD surfFlags)
{
	if (ddsBytes.empty())
		return nullptr;

	VkContext *ctx = gc.GetContext();
	VkSwapchain *swap = gc.GetSwapchain();
	if (!ctx || !ctx->IsValid() || !swap)
		return nullptr;

	if (!bMipmaps)
		surfFlags |= OAPISURFACE_NOMIPMAPS;

	VkSurfNative *surf = VkSurfNative::LoadFromDdsMemory(
		*ctx, *swap, ddsBytes.data(), ddsBytes.size(), debugName, surfFlags);
	if (surf)
		gc.RegisterSurface(surf);
	return surf;
}

bool VkTile::InView(const MATRIX4 &transform) const
{
	if (!lvl || !mesh || !mesh->bHasBox)
		return true;

	bool bx1 = false, bx2 = false, by1 = false, by2 = false, bz1 = false;
	for (int v = 0; v < 8; ++v) {
		double vx = 0.0, vy = 0.0, vz = 0.0, vw = 0.0;
		TransformPoint4(mesh->Box[v], transform, vx, vy, vz, vw);
		if (vz > 0.0)
			bz1 = true;
		if (std::abs(vw) < 1e-12)
			return true;
		double hx = vx / vw;
		double hy = vy / vw;
		if (vw < 0.0) {
			hx = -hx;
			hy = -hy;
		}
		if (hx > -1.0) bx1 = true;
		if (hx <  1.0) bx2 = true;
		if (hy > -1.0) by1 = true;
		if (hy <  1.0) by2 = true;
		if (bx1 && bx2 && by1 && by2 && bz1)
			return true;
	}
	return false;
}

VECTOR3 VkTile::Centre() const
{
	const int nlng = (lvl >= 0 ? 2 << lvl : 1);
	const int nlat = (lvl >= 0 ? 1 << lvl : 1);
	const double minlat = kPi * (0.5 * double(nlat) - double(ilat) - 1.0) / double(nlat);
	const double maxlat = kPi * (0.5 * double(nlat) - double(ilat)) / double(nlat);
	const double lat = 0.5 * (minlat + maxlat);
	const double lng = kPi2 * (double(ilng) + 0.5) / double(nlng) - kPi;
	const double clat = std::cos(lat);
	return _V(clat * std::cos(lng), std::sin(lat), clat * std::sin(lng));
}

void VkTile::Extents(double *latmin, double *latmax, double *lngmin, double *lngmax) const
{
	const int nlng = (lvl >= 0 ? 2 << lvl : 1);
	const int nlat = (lvl >= 0 ? 1 << lvl : 1);
	if (latmin) *latmin = kPi * (0.5 * double(nlat) - double(ilat) - 1.0) / double(nlat);
	if (latmax) *latmax = kPi * (0.5 * double(nlat) - double(ilat)) / double(nlat);
	if (lngmin) *lngmin = kPi2 * double(ilng) / double(nlng) - kPi;
	if (lngmax) *lngmax = kPi2 * double(ilng + 1) / double(nlng) - kPi;
}

bool VkTile::IsPointInTile(double lng, double lat) const
{
	while (lng < -kPi) lng += kPi2;
	while (lng >= kPi) lng -= kPi2;
	return (lat >= bnd.minlat && lat <= bnd.maxlat && lng >= bnd.minlng && lng <= bnd.maxlng);
}

bool VkTile::GetParentSubTexRange(TEXCRDRANGE2 *subrange) const
{
	if (!subrange)
		return false;

	const VkTile *parent = GetParent();
	if (!parent)
		return false;

	if (!(ilat & 1)) {
		subrange->tvmin = parent->texrange.tvmin;
		subrange->tvmax = (parent->texrange.tvmin + parent->texrange.tvmax) * 0.5f;
	} else {
		subrange->tvmin = (parent->texrange.tvmin + parent->texrange.tvmax) * 0.5f;
		subrange->tvmax = parent->texrange.tvmax;
	}
	if (!(ilng & 1)) {
		subrange->tumin = parent->texrange.tumin;
		subrange->tumax = (parent->texrange.tumin + parent->texrange.tumax) * 0.5f;
	} else {
		subrange->tumin = (parent->texrange.tumin + parent->texrange.tumax) * 0.5f;
		subrange->tumax = parent->texrange.tumax;
	}
	return true;
}

bool VkTile::GetParentOverlayRange(TEXCRDRANGE2 *subrange) const
{
	if (!subrange)
		return false;

	const VkTile *parent = GetParent();
	if (!parent)
		return false;

	if (!(ilat & 1)) {
		subrange->tvmin = parent->overlayrange.tvmin;
		subrange->tvmax = (parent->overlayrange.tvmin + parent->overlayrange.tvmax) * 0.5f;
	} else {
		subrange->tvmin = (parent->overlayrange.tvmin + parent->overlayrange.tvmax) * 0.5f;
		subrange->tvmax = parent->overlayrange.tvmax;
	}
	if (!(ilng & 1)) {
		subrange->tumin = parent->overlayrange.tumin;
		subrange->tumax = (parent->overlayrange.tumin + parent->overlayrange.tumax) * 0.5f;
	} else {
		subrange->tumin = (parent->overlayrange.tumin + parent->overlayrange.tumax) * 0.5f;
		subrange->tumax = parent->overlayrange.tumax;
	}
	return true;
}

bool VkTile::GetParentMicroTexRange(TEXCRDRANGE2 *subrange) const
{
	if (!subrange)
		return false;

	const int dlev = imicrolvl - lvl;
	if (dlev >= 0) {
		const float f = float(1 << dlev);
		subrange->tumin = 0.0f;
		subrange->tvmin = 0.0f;
		subrange->tumax = f;
		subrange->tvmax = f;
		return true;
	}

	const VkTile *parent = GetParent();
	if (!parent)
		return false;

	if (!(ilat & 1)) {
		subrange->tvmin = parent->microrange.tvmin;
		subrange->tvmax = (parent->microrange.tvmin + parent->microrange.tvmax) * 0.5f;
	} else {
		subrange->tvmin = (parent->microrange.tvmin + parent->microrange.tvmax) * 0.5f;
		subrange->tvmax = parent->microrange.tvmax;
	}
	if (!(ilng & 1)) {
		subrange->tumin = parent->microrange.tumin;
		subrange->tumax = (parent->microrange.tumin + parent->microrange.tumax) * 0.5f;
	} else {
		subrange->tumin = (parent->microrange.tumin + parent->microrange.tumax) * 0.5f;
		subrange->tumax = parent->microrange.tumax;
	}
	return true;
}

oapi::FVECTOR4 VkTile::SubRangeToVec4(const TEXCRDRANGE2 *subrange)
{
	if (!subrange)
		return oapi::FVECTOR4(0.0f, 0.0f, 1.0f, 1.0f);
	return oapi::FVECTOR4(
		subrange->tumin,
		subrange->tvmin,
		subrange->tumax - subrange->tumin,
		subrange->tvmax - subrange->tvmin);
}

std::unique_ptr<VkTileMesh> VkTile::CreateMesh_quadpatch(
	int grdlat,
	int grdlng,
	const float *elev,
	double elev_scale,
	double globelev,
	const TEXCRDRANGE2 *range,
	bool shift_origin,
	VECTOR3 *shift,
	double bb_excess)
{
	(void)range;
	const int nlng = (lvl >= 0 ? 2 << lvl : 1);
	const int nlat = (lvl >= 0 ? 1 << lvl : 1);
	const bool north = (ilat < nlat / 2);

	const double minlat = kPi * double(nlat / 2 - ilat - 1) / double(nlat);
	const double maxlat = kPi * double(nlat / 2 - ilat) / double(nlat);
	const double minlng = 0.0;
	const double maxlng = kPi2 / double(nlng);
	const double radius = mgr ? mgr->obj_size : 1.0;

	const int nvtx = (grdlat + 1) * (grdlng + 1);
	const int nvtxbuf = nvtx + grdlat + 1 + grdlng + 1;

	auto outMesh = std::make_unique<VkTileMesh>();
	outMesh->vtx.resize(size_t(nvtxbuf));
	outMesh->nv = uint32_t(nvtx);

	const double clat0 = std::cos(minlat), slat0 = std::sin(minlat);
	const double clng0 = std::cos(minlng), slng0 = std::sin(minlng);
	const double clat1 = std::cos(maxlat), slat1 = std::sin(maxlat);
	const double clng1 = std::cos(maxlng), slng1 = std::sin(maxlng);

	VECTOR3 ex = SafeNormalise(_V(clat0 * clng1 - clat0 * clng0, 0.0, clat0 * slng1 - clat0 * slng0));
	VECTOR3 ey = SafeNormalise(_V(0.5 * (clng0 + clng1) * (clat1 - clat0), slat1 - slat0, 0.5 * (slng0 + slng1) * (clat1 - clat0)));
	VECTOR3 ez = crossp(ey, ex);
	MATRIX3 R = { ex.x, ex.y, ex.z, ey.x, ey.y, ey.z, ez.x, ez.y, ez.z };
	VECTOR3 pref = { radius * clat0 * 0.5 * (clng1 + clng0), radius * slat0, radius * clat0 * 0.5 * (slng1 + slng0) };
	VECTOR3 tpmin{}, tpmax{};

	double dx = 0.0, dy = 0.0;
	if (shift_origin) {
		dx = (north ? clat0 : clat1) * radius;
		dy = (north ? slat0 : slat1) * radius;
	}
	if (shift) {
		shift->x = dx;
		shift->y = dy;
		shift->z = 0.0;
	}

	int n = 0;
	for (int i = 0; i <= grdlat; ++i) {
		const double lat = minlat + (maxlat - minlat) * double(i) / double(grdlat);
		const double slat = std::sin(lat), clat = std::cos(lat);
		for (int j = 0; j <= grdlng; ++j) {
			const double lng = minlng + (maxlng - minlng) * double(j) / double(grdlng);
			const double slng = std::sin(lng), clng = std::cos(lng);

			float e = 0.0f;
			double eradius = radius + globelev;
			if (elev) {
				e = elev[(i + 1) * TILE_ELEVSTRIDE + j + 1] * float(elev_scale);
				eradius += double(e);
			}

			const VECTOR3 nml = _V(clat * clng, slat, clat * slng);
			const VECTOR3 pos = nml * eradius;
			const VECTOR3 tpos = mul(R, pos - pref);
			if (n == 0) {
				tpmin = tpos;
				tpmax = tpos;
			} else {
				tpmin.x = (std::min)(tpmin.x, tpos.x);
				tpmax.x = (std::max)(tpmax.x, tpos.x);
				tpmin.y = (std::min)(tpmin.y, tpos.y);
				tpmax.y = (std::max)(tpmax.y, tpos.y);
				tpmin.z = (std::min)(tpmin.z, tpos.z);
				tpmax.z = (std::max)(tpmax.z, tpos.z);
			}

			VkVertexTile &v = outMesh->vtx[size_t(n)];
			v.x = float(pos.x - dx);
			v.y = float(pos.y - dy);
			v.z = float(pos.z);
			v.nx = float(nml.x);
			v.ny = float(nml.y);
			v.nz = float(nml.z);
			v.tu0 = float(j) / float(grdlng);
			v.tv0 = float(grdlat - i) / float(grdlat);
			v.elev = e;
			++n;
		}
	}

	const int nidx = 2 * grdlat * grdlng * 3;
	outMesh->idx.resize(size_t(nidx));
	outMesh->nf = uint32_t(nidx / 3);
	uint16_t *idx = outMesh->idx.data();

	if (elev) {
		int nofs0 = 0;
		for (int i = 0, k = 0; i < grdlat; ++i) {
			const int nofs1 = nofs0 + grdlng + 1;
			for (int j = 0; j < grdlng; ++j) {
				const float *e1 = elev + TILE_ELEVSTRIDE + 2 + j + TILE_ELEVSTRIDE * i;
				const float *e2 = e1 + TILE_ELEVSTRIDE - 1;
				const float *e1n = e1 - TILE_ELEVSTRIDE + 1;
				const float *e2n = e2 + TILE_ELEVSTRIDE - 1;
				const float err1 = std::fabsf(*e1 * 2.0f - *e2 - *e1n) + std::fabsf(*e2 * 2.0f - *e1 - *e2n);

				e1 = elev + TILE_ELEVSTRIDE + 1 + j + TILE_ELEVSTRIDE * i;
				e2 = e1 + TILE_ELEVSTRIDE + 1;
				e1n = e1 - TILE_ELEVSTRIDE - 1;
				e2n = e2 + TILE_ELEVSTRIDE + 1;
				const float err2 = std::fabsf(*e1 * 2.0f - *e2 - *e1n) + std::fabsf(*e2 * 2.0f - *e1 - *e2n);

				if (err1 < err2) {
					idx[k++] = uint16_t(nofs0 + j);
					idx[k++] = uint16_t(nofs1 + j);
					idx[k++] = uint16_t(nofs0 + j + 1);
					idx[k++] = uint16_t(nofs0 + j + 1);
					idx[k++] = uint16_t(nofs1 + j);
					idx[k++] = uint16_t(nofs1 + j + 1);
				} else {
					idx[k++] = uint16_t(nofs0 + j);
					idx[k++] = uint16_t(nofs1 + j + 1);
					idx[k++] = uint16_t(nofs0 + j + 1);
					idx[k++] = uint16_t(nofs1 + j + 1);
					idx[k++] = uint16_t(nofs0 + j);
					idx[k++] = uint16_t(nofs1 + j);
				}
			}
			nofs0 = nofs1;
		}
	} else {
		int nofs0 = 0;
		for (int i = 0, k = 0; i < grdlat; ++i) {
			const int nofs1 = nofs0 + grdlng + 1;
			for (int j = 0; j < grdlng; ++j) {
				idx[k++] = uint16_t(nofs0 + j);
				idx[k++] = uint16_t(nofs1 + j);
				idx[k++] = uint16_t(nofs0 + j + 1);
				idx[k++] = uint16_t(nofs1 + j + 1);
				idx[k++] = uint16_t(nofs0 + j + 1);
				idx[k++] = uint16_t(nofs1 + j);
			}
			nofs0 = nofs1;
		}
	}

	if (elev) {
		const double dyCell = radius * kPi / double(nlat * grdlat);
		int vn = 0;
		for (int i = 0; i <= grdlat; ++i) {
			const double lat = minlat + (maxlat - minlat) * double(i) / double(grdlat);
			const double slat = std::sin(lat), clat = std::cos(lat);
			const double dzCell = radius * kPi2 * std::cos(lat) / double(nlng * grdlng);
			const double dydz = dyCell * dzCell;
			for (int j = 0; j <= grdlng; ++j) {
				const double lng = minlng + (maxlng - minlng) * double(j) / double(grdlng);
				const double slng = std::sin(lng), clng = std::cos(lng);
				const int en = (i + 1) * TILE_ELEVSTRIDE + (j + 1);

				VECTOR3 slopeNml = {
					2.0 * dydz,
					dzCell * elev_scale * double(elev[en - TILE_ELEVSTRIDE] - elev[en + TILE_ELEVSTRIDE]),
					dyCell * elev_scale * double(elev[en - 1] - elev[en + 1])
				};
				slopeNml = SafeNormalise(slopeNml);
				const double nx1 = slopeNml.x * clat - slopeNml.y * slat;
				const double ny1 = slopeNml.x * slat + slopeNml.y * clat;
				const double nz1 = slopeNml.z;

				outMesh->vtx[size_t(vn)].nx = float(nx1 * clng - nz1 * slng);
				outMesh->vtx[size_t(vn)].ny = float(ny1);
				outMesh->vtx[size_t(vn)].nz = float(nx1 * slng + nz1 * clng);
				++vn;
			}
		}
	}

	// Copy adaptable perimeter vertices into trailing staging slots for MatchEdges()
	int edgeIdx = nvtx;
	for (int i = 0; i <= grdlat; ++i)
		outMesh->vtx[size_t(edgeIdx++)] = outMesh->vtx[size_t(i * (grdlng + 1) + ((ilng & 1) ? grdlng : 0))];
	for (int i = 0; i <= grdlng; ++i)
		outMesh->vtx[size_t(edgeIdx++)] = outMesh->vtx[size_t(i + ((ilat & 1) ? 0 : (grdlng + 1) * grdlat))];

	if (bb_excess > 0.0) {
		const double bb_dx = tpmax.x - tpmin.x;
		const double bb_dy = tpmax.y - tpmin.y;
		const double bb_dz = tpmax.z - tpmin.z;
		const double pad = std::sqrt(bb_dx * bb_dx + bb_dy * bb_dy + bb_dz * bb_dz) / (2.0 * std::sqrt(3.0)) * bb_excess;
		tpmin.x -= pad; tpmax.x += pad;
		tpmin.y -= pad; tpmax.y += pad;
		tpmin.z -= pad; tpmax.z += pad;
	}
	pref.x -= dx;
	pref.y -= dy;

	outMesh->Box[0] = tmul(R, _V(tpmin.x, tpmin.y, tpmin.z)) + pref;
	outMesh->Box[1] = tmul(R, _V(tpmax.x, tpmin.y, tpmin.z)) + pref;
	outMesh->Box[2] = tmul(R, _V(tpmin.x, tpmax.y, tpmin.z)) + pref;
	outMesh->Box[3] = tmul(R, _V(tpmax.x, tpmax.y, tpmin.z)) + pref;
	outMesh->Box[4] = tmul(R, _V(tpmin.x, tpmin.y, tpmax.z)) + pref;
	outMesh->Box[5] = tmul(R, _V(tpmax.x, tpmin.y, tpmax.z)) + pref;
	outMesh->Box[6] = tmul(R, _V(tpmin.x, tpmax.y, tpmax.z)) + pref;
	outMesh->Box[7] = tmul(R, _V(tpmax.x, tpmax.y, tpmax.z)) + pref;
	outMesh->bHasBox = true;
	outMesh->ComputeSphere();
	return outMesh;
}

std::unique_ptr<VkTileMesh> VkTile::CreateMesh_hemisphere(int grd, const float *elev, double globelev)
{
	const int texres = 512;
	const double radius = (mgr ? mgr->obj_size : 1.0) + globelev;

	const int nVtx = (grd - 1) * (grd + 1) + 2;
	const int nIdx = 6 * (grd * (grd - 2) + grd);

	auto outMesh = std::make_unique<VkTileMesh>();
	outMesh->vtx.resize(size_t(nVtx));
	outMesh->idx.resize(size_t(nIdx));
	outMesh->nv = uint32_t(nVtx);
	outMesh->nf = uint32_t(nIdx / 3);

	const double fDAng = kPi / double(grd);
	const int x1 = grd;
	const int x2 = x1 + 1;
	const float du = 0.5f / float(texres);
	const float a = (1.0f - 2.0f * du) / float(x1);

	int nvtx = 0;
	double colat = fDAng;
	for (int y = 1; y < grd; ++y) {
		const double slat = std::sin(colat), clat = std::cos(colat);
		const float tv = float(colat / kPi);
		for (int x = 0; x < x2; ++x) {
			double lng = double(x) * fDAng - kPi;
			if (ilng)
				lng += kPi;
			const double slng = std::sin(lng), clng = std::cos(lng);

			double e = 0.0;
			if (elev)
				e = double(elev[(grd + 1 - y) * TILE_ELEVSTRIDE + x + 1]);
			const double eradius = radius + e;

			const VECTOR3 nml = _V(slat * clng, clat, slat * slng);
			const VECTOR3 pos = nml * eradius;
			VkVertexTile &v = outMesh->vtx[size_t(nvtx++)];
			v.x = float(pos.x); v.nx = float(nml.x);
			v.y = float(pos.y); v.ny = float(nml.y);
			v.z = float(pos.z); v.nz = float(nml.z);
			v.tu0 = a * float(x) + du;
			v.tv0 = tv;
			v.elev = float(e);
		}
		colat += fDAng;
	}

	int nidx = 0;
	for (int y = 0; y < grd - 2; ++y) {
		for (int x = 0; x < x1; ++x) {
			outMesh->idx[size_t(nidx++)] = uint16_t((y + 0) * x2 + (x + 0));
			outMesh->idx[size_t(nidx++)] = uint16_t((y + 0) * x2 + (x + 1));
			outMesh->idx[size_t(nidx++)] = uint16_t((y + 1) * x2 + (x + 0));
			outMesh->idx[size_t(nidx++)] = uint16_t((y + 0) * x2 + (x + 1));
			outMesh->idx[size_t(nidx++)] = uint16_t((y + 1) * x2 + (x + 1));
			outMesh->idx[size_t(nidx++)] = uint16_t((y + 1) * x2 + (x + 0));
		}
	}

	const uint16_t wNorthVtx = uint16_t(nvtx);
	{
		double mn = 0.0;
		if (elev) {
			for (int x = 0; x < x2; ++x)
				mn += double(elev[TILE_ELEVSTRIDE * (grd + 1) + x + 1]);
			mn /= double(x2);
		}
		VkVertexTile &v = outMesh->vtx[size_t(nvtx++)];
		v.x = 0.0f; v.y = float(radius + mn); v.z = 0.0f;
		v.nx = 0.0f; v.ny = 1.0f; v.nz = 0.0f;
		v.tu0 = 0.5f; v.tv0 = 0.0f; v.elev = float(mn);
	}

	const uint16_t wSouthVtx = uint16_t(nvtx);
	{
		double mn = 0.0;
		if (elev) {
			for (int x = 0; x < x2; ++x)
				mn += double(elev[TILE_ELEVSTRIDE + x + 1]);
			mn /= double(x2);
		}
		VkVertexTile &v = outMesh->vtx[size_t(nvtx++)];
		v.x = 0.0f; v.y = -float(radius + mn); v.z = 0.0f;
		v.nx = 0.0f; v.ny = -1.0f; v.nz = 0.0f;
		v.tu0 = 0.5f; v.tv0 = 1.0f; v.elev = float(mn);
	}

	for (int x = 0; x < x1; ++x) {
		outMesh->idx[size_t(nidx++)] = wSouthVtx;
		outMesh->idx[size_t(nidx++)] = uint16_t((grd - 2) * x2 + x);
		outMesh->idx[size_t(nidx++)] = uint16_t((grd - 2) * x2 + x + 1);
	}
	for (int x = 0; x < x1; ++x) {
		outMesh->idx[size_t(nidx++)] = wNorthVtx;
		outMesh->idx[size_t(nidx++)] = uint16_t(x + 1);
		outMesh->idx[size_t(nidx++)] = uint16_t(x);
	}

	if (elev) {
		const double dyCell = radius * kPi / double(grd);
		int vn = 0;
		for (int y = 1; y < grd; ++y) {
			const double lat = kPi05 - double(y) * fDAng;
			const double slat = std::sin(lat), clat = std::cos(lat);
			const double dzCell = radius * kPi * std::cos(lat) / double(grd);
			const double dydz = dyCell * dzCell;
			for (int x = 0; x < x2; ++x) {
				double lng = double(x) * fDAng;
				if (!ilng)
					lng -= kPi;
				const double slng = std::sin(lng), clng = std::cos(lng);
				const int en = (grd + 1 - y) * TILE_ELEVSTRIDE + x + 1;

				VECTOR3 slopeNml = {
					2.0 * dydz,
					dzCell * double(elev[en - TILE_ELEVSTRIDE] - elev[en + TILE_ELEVSTRIDE]),
					dyCell * double(elev[en - 1] - elev[en + 1])
				};
				slopeNml = SafeNormalise(slopeNml);
				const double nx1 = slopeNml.x * clat - slopeNml.y * slat;
				const double ny1 = slopeNml.x * slat + slopeNml.y * clat;
				const double nz1 = slopeNml.z;

				outMesh->vtx[size_t(vn)].nx = float(nx1 * clng - nz1 * slng);
				outMesh->vtx[size_t(vn)].ny = float(ny1);
				outMesh->vtx[size_t(vn)].nz = float(nx1 * slng + nz1 * clng);
				++vn;
			}
		}
	}

	outMesh->bHasBox = false;
	outMesh->ComputeSphereFromVertices();
	return outMesh;
}

// ==============================================================
// VkTileLoader

VkTileLoader::VkTileLoader(oapi::VulkanClient *gclient)
	: gc(gclient)
	, loadFrequency(g_vkConfig ? (std::max)(1, g_vkConfig->PlanetLoadFrequency) : 50)
	, workerThread(&VkTileLoader::WorkerThreadProc, this)
{
	VkLogInfo("VkTileLoader: CPU tile worker started (%d Hz)", loadFrequency);
}

VkTileLoader::~VkTileLoader()
{
	ShutDown();
}

void VkTileLoader::ShutDown()
{
	{
		std::lock_guard<std::mutex> lock(mtx);
		if (stopRequested && !workerThread.joinable())
			return;
		stopRequested = true;
		for (VkTile *t : pendingQueue) {
			if (t)
				t->state = VkTile::Invalid;
		}
		pendingQueue.clear();
		for (VkTile *t : uploadQueue) {
			if (t)
				t->state = VkTile::Invalid;
		}
		uploadQueue.clear();
	}
	cv.notify_all();
	if (workerThread.joinable()) {
		workerThread.join();
		VkLogInfo("VkTileLoader: CPU tile worker stopped");
	}
}

bool VkTileLoader::LoadTileAsync(VkTile *tile)
{
	if (!tile)
		return false;

	std::lock_guard<std::mutex> lock(mtx);
	if (stopRequested || tile->state != VkTile::Invalid)
		return false;

	if (pendingQueue.size() >= VK_MAXQUEUE2) {
		size_t maxIdx = 0;
		int maxLvl = pendingQueue[0]->lvl;
		for (size_t i = 1; i < pendingQueue.size(); ++i) {
			if (pendingQueue[i]->lvl > maxLvl) {
				maxLvl = pendingQueue[i]->lvl;
				maxIdx = i;
			}
		}
		if (maxLvl > tile->lvl) {
			pendingQueue[maxIdx]->state = VkTile::Invalid;
			pendingQueue[maxIdx] = tile;
			tile->state = VkTile::InQueue;
			cv.notify_one();
			return true;
		}
		return false;
	}

	tile->state = VkTile::InQueue;
	pendingQueue.push_back(tile);
	cv.notify_one();
	return true;
}

bool VkTileLoader::PreDeleteTile(VkTile *tile)
{
	if (!tile)
		return true;

	std::lock_guard<std::mutex> lock(mtx);
	if (tile->state == VkTile::Loading || activeWorkerTile == tile)
		return false;

	if (tile->state == VkTile::InQueue) {
		auto it = std::find(pendingQueue.begin(), pendingQueue.end(), tile);
		if (it != pendingQueue.end())
			pendingQueue.erase(it);
		tile->state = VkTile::Invalid;
	} else if (tile->state == VkTile::CpuReady) {
		auto it = std::find(uploadQueue.begin(), uploadQueue.end(), tile);
		if (it != uploadQueue.end())
			uploadQueue.erase(it);
		tile->state = VkTile::Invalid;
	}
	return true;
}

void VkTileLoader::Unqueue(VkTileManager2Base *mgr)
{
	if (!mgr)
		return;

	std::lock_guard<std::mutex> lock(mtx);
	pendingQueue.erase(
		std::remove_if(pendingQueue.begin(), pendingQueue.end(),
			[mgr](VkTile *t) {
				if (t && t->mgr == mgr) {
					t->state = VkTile::Invalid;
					return true;
				}
				return false;
			}),
		pendingQueue.end());

	uploadQueue.erase(
		std::remove_if(uploadQueue.begin(), uploadQueue.end(),
			[mgr](VkTile *t) {
				if (t && t->mgr == mgr) {
					t->state = VkTile::Invalid;
					return true;
				}
				return false;
			}),
		uploadQueue.end());
}

void VkTileLoader::WaitUntilIdle(VkTileManager2Base *mgr)
{
	if (!mgr)
		return;
	Unqueue(mgr);
	std::unique_lock<std::mutex> lock(mtx);
	workerDoneCv.wait(lock, [this, mgr]() {
		return !activeWorkerTile || activeWorkerTile->mgr != mgr;
	});
}

uint32_t VkTileLoader::FlushUploads(VkTileManager2Base *mgr, VkCommandBuffer cmd, uint32_t maxUploads)
{
	if (!mgr || !gc)
		return 0;

	std::vector<VkTile *> batch;
	{
		std::lock_guard<std::mutex> lock(mtx);
		for (auto it = uploadQueue.begin(); it != uploadQueue.end() && batch.size() < maxUploads;) {
			VkTile *tile = *it;
			if (tile && tile->mgr == mgr) {
				batch.push_back(tile);
				it = uploadQueue.erase(it);
			} else {
				++it;
			}
		}
	}

	uint32_t uploaded = 0;
	for (VkTile *tile : batch) {
		tile->UploadGpu(*gc, cmd);
		std::lock_guard<std::mutex> lock(mtx);
		tile->state = VkTile::Inactive;
		++uploaded;
	}
	return uploaded;
}

size_t VkTileLoader::PendingCount() const
{
	std::lock_guard<std::mutex> lock(mtx);
	return pendingQueue.size();
}

size_t VkTileLoader::UploadQueueCount() const
{
	std::lock_guard<std::mutex> lock(mtx);
	return uploadQueue.size();
}

void VkTileLoader::WorkerThreadProc()
{
	const int packetSize = 8;
	while (true) {
		VkTile *tile = nullptr;
		{
			std::unique_lock<std::mutex> lock(mtx);
			cv.wait(lock, [this]() { return stopRequested || !pendingQueue.empty(); });
			if (stopRequested)
				break;

			tile = pendingQueue.front();
			pendingQueue.pop_front();
			if (!tile || tile->state != VkTile::InQueue) {
				continue;
			}
			tile->state = VkTile::Loading;
			activeWorkerTile = tile;
		}

		tile->LoadCpu();

		{
			std::lock_guard<std::mutex> lock(mtx);
			activeWorkerTile = nullptr;
			if (!stopRequested) {
				tile->state = VkTile::CpuReady;
				uploadQueue.push_back(tile);
			} else {
				tile->state = VkTile::Invalid;
			}
			workerDoneCv.notify_all();
		}

		// Yield gently between larger bursts so disk I/O stays responsive to main-thread cancellation
		if ((UploadQueueCount() % size_t(packetSize)) == 0)
			std::this_thread::yield();
	}
}

// ==============================================================
// VkTileManager2Base

VkTileManager2Base::ConfigPrm VkTileManager2Base::cprm{};
oapi::VulkanClient *VkTileManager2Base::s_gc = nullptr;
std::unique_ptr<VkTileLoader> VkTileManager2Base::loader;

void VkTileManager2Base::GlobalInit(oapi::VulkanClient *gclient)
{
	s_gc = gclient;
	if (!loader && gclient)
		loader = std::make_unique<VkTileLoader>(gclient);

	cprm.elevInterpol = 2;
	if (gclient) {
		if (const int *mode = static_cast<const int *>(gclient->GetConfigParam(CFGPRM_ELEVATIONMODE)))
			cprm.elevInterpol = *mode;
		if (const bool *spec = static_cast<const bool *>(gclient->GetConfigParam(CFGPRM_SURFACEREFLECT)))
			cprm.bSpecular = *spec;
		if (const bool *lights = static_cast<const bool *>(gclient->GetConfigParam(CFGPRM_SURFACELIGHTS)))
			cprm.bLights = *lights;
		if (const bool *cshad = static_cast<const bool *>(gclient->GetConfigParam(CFGPRM_CLOUDSHADOWS)))
			cprm.bCloudShadow = *cshad;
		if (const double *lfac = static_cast<const double *>(gclient->GetConfigParam(CFGPRM_SURFACELIGHTBRT)))
			cprm.lightfac = *lfac;
		if (const DWORD *tflags = static_cast<const DWORD *>(gclient->GetConfigParam(CFGPRM_TILELOADFLAGS)))
			cprm.tileLoadFlags = *tflags;
	} else {
		cprm.tileLoadFlags = 3;
	}
}

void VkTileManager2Base::GlobalExit()
{
	if (loader) {
		loader->ShutDown();
		loader.reset();
	}
	s_gc = nullptr;
}

VkTileManager2Base::VkTileManager2Base(
	oapi::VulkanClient *gclient,
	OBJHANDLE hPlanet,
	const VkScene *scene,
	double objSize,
	int maxres,
	int gridres,
	VkVPlanet *vp)
	: gc(gclient)
	, obj(hPlanet)
	, scn(scene)
	, vplanet(vp)
	, obj_size(objSize)
	, maxlvl(maxres)
	, gridRes(gridres)
{
	if (obj) {
		char nameBuf[128]{};
		oapiGetObjectName(obj, nameBuf, sizeof(nameBuf));
		nameBuf[sizeof(nameBuf) - 1] = '\0';
		cbodyName = nameBuf;
	}
	if (gc && !cbodyName.empty()) {
		char pathBuf[MAX_PATH]{};
		if (gc->PlanetTexturePath(cbodyName.c_str(), pathBuf))
			dataDir = pathBuf;
	}
	if (g_vkConfig)
		resolutionScale = std::pow(2.0, -g_vkConfig->LODBias);
}

VkTileManager2Base::~VkTileManager2Base()
{
	if (loader)
		loader->WaitUntilIdle(this);
}

uint32_t VkTileManager2Base::FlushUploads(VkCommandBuffer cmd, uint32_t maxUploads)
{
	if (!loader)
		return 0;
	return loader->FlushUploads(this, cmd, maxUploads);
}

void VkTileManager2Base::SetRenderPrm(MATRIX4 &dwmat, double prerot, bool use_zbuf, const VkPlanetRenderPrm &rprm)
{
	(void)use_zbuf;
	const double minalt = (std::max)(0.002, rprm.horizon_excess);
	VECTOR3 obj_pos{}, cam_pos{};

	prm.rprm = &rprm;
	if (obj) {
		oapiGetRotationMatrix(obj, &prm.grot);
		oapiGetGlobalPos(obj, &obj_pos);
	} else {
		prm.grot = _M(1,0,0, 0,1,0, 0,0,1);
	}
	if (scn) {
		cam_pos = scn->GetCameraGPos();
		oapi::FMATRIX4 mproj = *scn->GetProjectionMatrix();
		mproj.m33 = 1.0f;
		mproj.m43 = -1.0f;
		prm.dviewproj = FMatToDMat(VkMatMul(*scn->GetViewMatrix(), mproj));
	}

	if (prerot != 0.0) {
		const double srot = std::sin(prerot), crot = std::cos(prerot);
		const MATRIX4 RM4 = { crot, 0, -srot, 0,  0, 1, 0, 0,  srot, 0, crot, 0,  0, 0, 0, 1 };
		prm.dwmat = mul(RM4, dwmat);
		prm.grot = mul(prm.grot, _M(crot, 0, srot, 0, 1, 0, -srot, 0, crot));
	} else {
		prm.dwmat = dwmat;
	}
	prm.dwmat_tmp = prm.dwmat;
	prm.cpos = obj_pos - cam_pos;
	prm.cdir = tmul(prm.grot, -prm.cpos);
	const double cdist = length(prm.cdir);
	prm.cdist = (obj_size > 0.0) ? (cdist / obj_size) : 1.0;
	prm.cdir = SafeNormalise(prm.cdir);
	prm.sdir = SafeNormalise(tmul(prm.grot, -obj_pos));

	const double denom = (std::max)((cdist + 5e3) / (std::max)(1.0, obj_size), 1.0 + minalt);
	prm.viewap = std::acos((std::min)(1.0, 1.0 / denom));
	prm.scale = 1.0;
}

MATRIX4 VkTileManager2Base::WorldMatrix(const VkTile *tile)
{
	const int ilng = tile->ilng;
	const int ilat = tile->ilat;
	const int nlng = 2 << tile->lvl;
	const int nlat = 1 << tile->lvl;
	return WorldMatrix(ilng, nlng, ilat, nlat);
}

MATRIX4 VkTileManager2Base::WorldMatrix(int ilng, int nlng, int ilat, int nlat)
{
	if (nlat < 2)
		return prm.dwmat;

	const double lng = kPi2 * double(ilng) / double(nlng) + kPi;
	const double slng = std::sin(lng), clng = std::cos(lng);
	const MATRIX4 lrot = { clng, 0, slng, 0,  0, 1.0, 0, 0,  -slng, 0, clng, 0,  0, 0, 0, 1.0 };

	if (nlat <= 8)
		return mul(lrot, prm.dwmat);

	const bool north = (ilat < nlat / 2);
	const double lat = north
		? (kPi * double(nlat / 2 - ilat - 1) / double(nlat))
		: (kPi * double(nlat / 2 - ilat) / double(nlat));

	const double dx = obj_size * std::cos(lng) * std::cos(lat);
	const double dy = obj_size * std::sin(lat);
	const double dz = obj_size * std::sin(lng) * std::cos(lat);

	prm.dwmat_tmp.m41 = (dx * prm.grot.m11 + dy * prm.grot.m12 + dz * prm.grot.m13 + prm.cpos.x) * prm.scale;
	prm.dwmat_tmp.m42 = (dx * prm.grot.m21 + dy * prm.grot.m22 + dz * prm.grot.m23 + prm.cpos.y) * prm.scale;
	prm.dwmat_tmp.m43 = (dx * prm.grot.m31 + dy * prm.grot.m32 + dz * prm.grot.m33 + prm.cpos.z) * prm.scale;
	return mul(lrot, prm.dwmat_tmp);
}
