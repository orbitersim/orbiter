// ==============================================================
// VkMesh.cpp
// Device-specific Vulkan 3D mesh, Copy-on-Write groups & materials
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkMesh.h"
#include "VkMeshRenderer.h"
#include "VkPad.h"
#include "VulkanClient.h"
#include "VkContext.h"
#include "VkSurface.h"
#include "VkLog.h"

#include <algorithm>
#include <cmath>
#include <cstring>

namespace {

inline VkImageView ValidTexView(oapi::VulkanClient *gc, VkSurfNative *s)
{
	if (!s || !gc || !gc->IsValidSurface(s))
		return VK_NULL_HANDLE;
	return s->GetImageView();
}

inline VkImageView AuxTexView(VkSurfNative *s)
{
	return s ? s->GetImageView() : VK_NULL_HANDLE;
}

inline oapi::FVECTOR3 NormalizeSafe(const oapi::FVECTOR3 &v)
{
	const float len2 = v.x * v.x + v.y * v.y + v.z * v.z;
	if (len2 <= 1e-12f)
		return oapi::FVECTOR3(1.0f, 0.0f, 0.0f);
	const float inv = 1.0f / std::sqrt(len2);
	return oapi::FVECTOR3(v.x * inv, v.y * inv, v.z * inv);
}

inline oapi::FVECTOR3 PerpendicularVec(const oapi::FVECTOR3 &n)
{
	const oapi::FVECTOR3 nn = NormalizeSafe(n);
	const oapi::FVECTOR3 axis = (std::fabs(nn.x) < 0.85f)
		? oapi::FVECTOR3(1.0f, 0.0f, 0.0f)
		: oapi::FVECTOR3(0.0f, 1.0f, 0.0f);
	// cross(nn, axis)
	return NormalizeSafe(oapi::FVECTOR3(
		nn.y * axis.z - nn.z * axis.y,
		nn.z * axis.x - nn.x * axis.z,
		nn.x * axis.y - nn.y * axis.x));
}

} // namespace

void VkCreateMatExt(const MATERIAL *in, VkMatExt *out)
{
	if (!out)
		return;
	if (!in) {
		VkCreateDefaultMat(out);
		return;
	}
	out->Ambient  = oapi::FVECTOR3(in->ambient.r, in->ambient.g, in->ambient.b);
	out->Diffuse  = oapi::FVECTOR4(in->diffuse.r, in->diffuse.g, in->diffuse.b, in->diffuse.a);
	out->Emissive = oapi::FVECTOR3(in->emissive.r, in->emissive.g, in->emissive.b);
	out->Specular = oapi::FVECTOR4(in->specular.r, in->specular.g, in->specular.b, in->power);
	out->Reflect  = oapi::FVECTOR3(0.0f, 0.0f, 0.0f);
	out->Fresnel  = oapi::FVECTOR3(1.0f, 0.0f, 1024.0f);
	out->Emission2 = oapi::FVECTOR3(1.0f, 1.0f, 1.0f);
	out->Roughness = 1.0f;
	out->Smoothness = 1.0f;
	out->SpecialFX = oapi::FVECTOR4(0.0f, 0.0f, 0.0f, 0.0f);
	out->Metalness = 0.0f;
	out->ModFlags  = 0;
}

void VkGetMatExt(const VkMatExt *in, MATERIAL *out)
{
	if (!in || !out)
		return;
	out->diffuse  = { in->Diffuse.x, in->Diffuse.y, in->Diffuse.z, in->Diffuse.w };
	out->ambient  = { in->Ambient.x, in->Ambient.y, in->Ambient.z, 1.0f };
	out->specular = { in->Specular.x, in->Specular.y, in->Specular.z, 1.0f };
	out->emissive = { in->Emissive.x, in->Emissive.y, in->Emissive.z, 1.0f };
	out->power    = in->Specular.w;
}

void VkCreateDefaultMat(VkMatExt *out)
{
	if (!out)
		return;
	out->Ambient   = oapi::FVECTOR3(1.0f, 1.0f, 1.0f);
	out->Diffuse   = oapi::FVECTOR4(1.0f, 1.0f, 1.0f, 1.0f);
	out->Emissive  = oapi::FVECTOR3(0.0f, 0.0f, 0.0f);
	out->Specular  = oapi::FVECTOR4(0.0f, 0.0f, 0.0f, 10.0f);
	out->Reflect   = oapi::FVECTOR3(0.0f, 0.0f, 0.0f);
	out->Fresnel   = oapi::FVECTOR3(1.0f, 0.0f, 1024.0f);
	out->Emission2 = oapi::FVECTOR3(1.0f, 1.0f, 1.0f);
	out->Roughness = 1.0f;
	out->Smoothness = 1.0f;
	out->SpecialFX = oapi::FVECTOR4(0.0f, 0.0f, 0.0f, 0.0f);
	out->Metalness = 0.0f;
	out->ModFlags  = 0;
}

void VkCreateMfdMat(VkMatExt *out)
{
	if (!out)
		return;
	VkCreateDefaultMat(out);
	out->Emissive = oapi::FVECTOR3(1.0f, 1.0f, 1.0f);
}

VkMesh::GroupGeom::~GroupGeom()
{
	if (gc && gc->CanDeferBufferRetire()) {
		VkBuffer b = VK_NULL_HANDLE;
		VmaAllocation a = VK_NULL_HANDLE;
		staticVb.Detach(b, a);
		if (b != VK_NULL_HANDLE)
			gc->RetireBuffer(b, a);
		staticIb.Detach(b, a);
		if (b != VK_NULL_HANDLE)
			gc->RetireBuffer(b, a);
		for (VkGpuBuffer &db : dynVb) {
			db.Detach(b, a);
			if (b != VK_NULL_HANDLE)
				gc->RetireBuffer(b, a);
		}
		return;
	}

	if (ctx && ctx->IsValid()) {
		staticVb.Destroy(*ctx);
		staticIb.Destroy(*ctx);
		for (VkGpuBuffer &db : dynVb)
			db.Destroy(*ctx);
	}
}

VkMesh::VkMesh(oapi::VulkanClient *gclient, MESHHANDLE hMesh, bool asTemplate)
	: gc(gclient)
	, isTemplate(asTemplate)
{
	VkCreateDefaultMat(&defaultMat);
	VkCreateMfdMat(&mfdMat);
	VkZeroAABB(&meshBBox);
	LoadFromHandle(hMesh);
}

VkMesh::VkMesh(oapi::VulkanClient *gclient, DWORD nGroups, const MESHGROUPEX **hGroup, const SURFHANDLE *hSurf)
	: gc(gclient)
{
	VkCreateDefaultMat(&defaultMat);
	VkCreateMfdMat(&mfdMat);
	VkZeroAABB(&meshBBox);

	if (!gc || !gc->GetContext() || !gc->GetContext()->IsValid() || nGroups == 0 || !hGroup) {
		VkLogErr("VkMesh: invalid arguments in multi-group tile constructor");
		return;
	}

	name = "BaseTile";
	textures.assign(nGroups + 1, nullptr);
	groups.resize(nGroups);
	for (DWORD g = 0; g < nGroups; ++g) {
		if (hGroup[g])
			BuildGroupFromSpec(g, hGroup[g]);
		GroupRec &rec = groups[g];
		rec.MtrlIdx = VK_SPEC_DEFAULT;
		if (hSurf && hSurf[g]) {
			textures[g + 1] = reinterpret_cast<VkSurfNative *>(hSurf[g]);
			rec.TexIdx = g + 1;
		} else {
			rec.TexIdx = 0;
		}
		std::fill(std::begin(rec.TexIdxEx), std::end(rec.TexIdxEx), 0u);
		std::fill(std::begin(rec.TexMixEx), std::end(rec.TexMixEx), 0.0f);
	}

	grpTransforms.assign(nGroups, VkMatIdentity());
	grpCombinedTF.assign(nGroups, VkMatIdentity());
	grpTransformed.assign(nGroups, 0);

	RecomputeMeshBBox();
	UpdateFlags();
	ok = true;
}

bool VkMesh::LoadFromHandle(MESHHANDLE hMesh)
{
	InvalidateWireframeCache();
	ok = false;
	groups.clear();
	materials.clear();
	textures.clear();
	grpTransforms.clear();
	grpCombinedTF.clear();
	grpTransformed.clear();
	mTransform = VkMatIdentity();
	bGlobalTF = false;
	meshFlags = 0;
	VkZeroAABB(&meshBBox);

	if (!gc || !hMesh || !gc->GetContext() || !gc->GetContext()->IsValid()) {
		VkLogErr("VkMesh: invalid client/mesh/context in LoadFromHandle");
		return false;
	}

	const DWORD nTex = oapiMeshTextureCount(hMesh) + 1;
	textures.assign(nTex, nullptr);
	for (DWORD i = 1; i < nTex; ++i)
		textures[i] = reinterpret_cast<VkSurfNative *>(oapiGetTextureHandle(hMesh, i));

	const DWORD nMtrl = oapiMeshMaterialCount(hMesh);
	materials.resize(nMtrl);
	for (DWORD i = 0; i < nMtrl; ++i)
		SetMaterial(oapiMeshMaterial(hMesh, i), i, false);

	const DWORD nGrp = oapiMeshGroupCount(hMesh);
	groups.resize(nGrp);
	for (DWORD g = 0; g < nGrp; ++g) {
		const MESHGROUPEX *mg = oapiMeshGroupEx(hMesh, g);
		if (mg)
			BuildGroupFromSpec(g, mg);
	}

	// Resolve SPEC_INHERIT / SPEC_DEFAULT and shift 0-based texture indices to 1-based Tex[]
	for (DWORD g = 0; g < nGrp; ++g) {
		GroupRec &rec = groups[g];
		if (rec.MtrlIdx == VK_SPEC_INHERIT)
			rec.MtrlIdx = (g > 0) ? groups[g - 1].MtrlIdx : VK_SPEC_DEFAULT;
		if (rec.MtrlIdx != VK_SPEC_DEFAULT && rec.MtrlIdx >= nMtrl)
			rec.MtrlIdx = VK_SPEC_DEFAULT;

		if (rec.TexIdx == VK_SPEC_INHERIT) {
			rec.TexIdx = (g > 0) ? groups[g - 1].TexIdx : 0;
		} else if (rec.TexIdx == VK_SPEC_DEFAULT) {
			rec.TexIdx = 0;
		} else {
			rec.TexIdx += 1;
		}
		if (rec.TexIdx >= nTex)
			rec.TexIdx = 0;

		for (DWORD t = 0; t < MAXTEX; ++t) {
			if (rec.TexIdxEx[t] == VK_SPEC_INHERIT) {
				rec.TexIdxEx[t] = (g > 0) ? groups[g - 1].TexIdxEx[t] : 0;
			} else if (rec.TexIdxEx[t] == VK_SPEC_DEFAULT) {
				rec.TexIdxEx[t] = 0;
			} else {
				rec.TexIdxEx[t] += 1;
			}
			if (rec.TexIdxEx[t] >= nTex)
				rec.TexIdxEx[t] = 0;
		}
	}

	grpTransforms.assign(nGrp, VkMatIdentity());
	grpCombinedTF.assign(nGrp, VkMatIdentity());
	grpTransformed.assign(nGrp, 0);

	RecomputeMeshBBox();
	UpdateFlags();
	UpdateMaterialsUBO();
	ok = true;
	return true;
}

bool VkMesh::ReloadFromHandle(MESHHANDLE hMesh)
{
	return LoadFromHandle(hMesh);
}

VkMesh::VkMesh(oapi::VulkanClient *gclient, MESHHANDLE hMesh, const VkMesh &tpl)
	: gc(gclient)
	, materials(tpl.materials)
	, textures(tpl.textures)
	, defaultMat(tpl.defaultMat)
	, mfdMat(tpl.mfdMat)
	, meshBBox(tpl.meshBBox)
	, meshFlags(tpl.meshFlags)
	, modulateMatAlpha(tpl.modulateMatAlpha)
	, isTemplate(false)
	, name(tpl.name)
{
	(void)hMesh;

	groups.reserve(tpl.groups.size());
	for (const GroupRec &src : tpl.groups) {
		GroupRec dst = src;
		// CoW: dst.geom shares tpl's GroupGeom until EditGroup mutates vertices
		groups.push_back(std::move(dst));
	}

	ResetTransformations();
	UpdateFlags();
	UpdateMaterialsUBO();
	ok = tpl.ok;
}

VkMesh::~VkMesh()
{
	InvalidateWireframeCache();
}

void VkMesh::SetName(const char *meshName)
{
	name = meshName ? meshName : "";
}

void VkMesh::BuildGroupFromSpec(DWORD idx, const MESHGROUPEX *mg)
{
	GroupRec &rec = groups[idx];
	rec.MtrlIdx = mg->MtrlIdx;
	rec.TexIdx  = mg->TexIdx;
	rec.UsrFlag = mg->UsrFlag;
	rec.zBias   = mg->zBias;
	rec.Flags   = mg->Flags;
	std::memcpy(rec.TexIdxEx, mg->TexIdxEx, sizeof(rec.TexIdxEx));
	std::memcpy(rec.TexMixEx, mg->TexMixEx, sizeof(rec.TexMixEx));

	auto geom = std::make_shared<GroupGeom>();
	geom->gc  = gc;
	geom->ctx = gc->GetContext();
	VkZeroAABB(&geom->bbox);

	if (mg->nVtx > 0 && mg->Vtx && mg->nIdx > 0 && mg->Idx) {
		geom->vtx.resize(mg->nVtx);
		geom->idx.assign(mg->Idx, mg->Idx + mg->nIdx);

		VkInitAABB(&geom->bbox);
		for (DWORD i = 0; i < mg->nVtx; ++i) {
			const NTVERTEX &s = mg->Vtx[i];
			VkNMVERTEX &d = geom->vtx[i];
			d.x  = s.x;
			d.y  = s.y;
			d.z  = s.z;
			d.nx = s.nx;
			d.ny = s.ny;
			d.nz = s.nz;
			d.tx = 1.0f;
			d.ty = 0.0f;
			d.tz = 0.0f;
			d.tu = s.tu;
			d.tv = s.tv;
			d.h  = 1.0;
			const oapi::FVECTOR3 pos(s.x, s.y, s.z);
			VkAddPointAABB(&geom->bbox, &pos);
		}
		VkUpdateAABB(&geom->bbox);

		const bool textured = (mg->TexIdx != VK_SPEC_DEFAULT);
		UpdateTangentSpace(
			geom->vtx.data(),
			geom->idx.data(),
			uint32_t(geom->vtx.size()),
			uint32_t(geom->idx.size() / 3),
			textured);

		const VkDeviceSize vbBytes = VkDeviceSize(geom->vtx.size()) * sizeof(VkNMVERTEX);
		const VkDeviceSize ibBytes = VkDeviceSize(geom->idx.size()) * sizeof(uint16_t);
		geom->staticVb.UploadStatic(*geom->ctx, geom->vtx.data(), vbBytes, VK_BUFFER_USAGE_VERTEX_BUFFER_BIT);
		geom->staticIb.UploadStatic(*geom->ctx, geom->idx.data(), ibBytes, VK_BUFFER_USAGE_INDEX_BUFFER_BIT);
	}

	rec.geom = std::move(geom);
}

void VkMesh::RecomputeMeshBBox()
{
	UpdateBoundingBox(nullptr);
}

void VkMesh::UpdateFlags()
{
	meshFlags = 0;
	for (const GroupRec &rec : groups) {
		if (rec.UsrFlag & 0x20u)
			meshFlags |= 0x20u;
	}
}

void VkMesh::InvalidateWireframeCache() const
{
	if (gc && gc->CanDeferBufferRetire()) {
		RetireGroupBuffer(wireVb);
		RetireGroupBuffer(wireIb);
	} else if (gc && gc->GetContext() && gc->GetContext()->IsValid()) {
		wireVb.Destroy(*gc->GetContext());
		wireIb.Destroy(*gc->GetContext());
	}
	wireIdxCount = 0;
	wireReady = false;
}

void VkMesh::RetireGroupBuffer(VkGpuBuffer &buf) const
{
	if (!gc)
		return;
	VkBuffer b = VK_NULL_HANDLE;
	VmaAllocation a = VK_NULL_HANDLE;
	buf.Detach(b, a);
	if (b != VK_NULL_HANDLE)
		gc->RetireBuffer(b, a);
}

const VkMesh::GroupRec *VkMesh::GetGroupRec(DWORD idx) const
{
	if (!ok || idx >= groups.size())
		return nullptr;
	return &groups[idx];
}

VkSurfNative *VkMesh::GetTexture(DWORD idx) const
{
	if (idx >= textures.size())
		return nullptr;
	return textures[idx];
}

const VkMatExt *VkMesh::GetMaterial(DWORD idx) const
{
	if (idx >= materials.size())
		return nullptr;
	return &materials[idx];
}

oapi::FVECTOR3 VkMesh::GetGroupSize(DWORD idx) const
{
	if (idx >= groups.size() || !groups[idx].geom)
		return oapi::FVECTOR3(0.0f, 0.0f, 0.0f);
	const VkBBox &b = groups[idx].geom->bbox;
	return oapi::FVECTOR3(
		b.max.x - b.min.x,
		b.max.y - b.min.y,
		b.max.z - b.min.z);
}

void VkMesh::GetGroupMaterial(DWORD grpIdx, VkMatExt &out) const
{
	if (grpIdx < groups.size()) {
		const DWORD mi = groups[grpIdx].MtrlIdx;
		if (mi != VK_SPEC_DEFAULT && mi < materials.size()) {
			out = materials[mi];
			return;
		}
		if (groups[grpIdx].MFDScreenId != 0) {
			out = mfdMat;
			return;
		}
	}
	out = defaultMat;
}

bool VkMesh::IsGroupAdditive(DWORD grpIdx) const
{
	if (grpIdx >= groups.size())
		return false;
	return (groups[grpIdx].UsrFlag & 0x08u) != 0 || (groups[grpIdx].MFDScreenId == 0x100u);
}

bool VkMesh::IsGroupTranslucent(DWORD grpIdx, VkSurfNative *texOverride) const
{
	if (grpIdx >= groups.size())
		return false;

	const GroupRec &g = groups[grpIdx];
	if (g.UsrFlag & (0x08u | 0x20u))
		return true;

	VkSurfNative *tex = texOverride ? texOverride : GetTexture(g.TexIdx);
	VkMatExt mat;
	GetGroupMaterial(grpIdx, mat);
	if ((!tex || modulateMatAlpha) && mat.Diffuse.w < 0.999f)
		return true;

	return false;
}

bool VkMesh::SetTexture(DWORD texidx, SURFHANDLE surf)
{
	if (!ok || texidx == 0 || texidx >= textures.size()) {
		if (texidx >= textures.size())
			VkLogErr("VkMesh(%s)::SetTexture(%u) index out of range (nTex=%zu)", name.c_str(), texidx, textures.size());
		return false;
	}
	textures[texidx] = reinterpret_cast<VkSurfNative *>(surf);
	return true;
}

void VkMesh::SetTexMixture(DWORD ntex, float mix)
{
	if (!ok || ntex == 0)
		return;
	const DWORD idx = ntex - 1;
	if (idx >= MAXTEX)
		return;
	for (GroupRec &g : groups) {
		if (g.TexIdxEx[idx] != 0)
			g.TexMixEx[idx] = mix;
	}
}

void VkMesh::SetMFDScreenId(DWORD grpIdx, WORD id)
{
	if (grpIdx < groups.size())
		groups[grpIdx].MFDScreenId = id;
}

int VkMesh::SetMaterial(const MATERIAL *mat, DWORD matidx, bool updateStatus)
{
	if (matidx >= materials.size())
		return 4;

	VkMatExt ext{};
	// Guard against corrupted pointer sentinels occasionally seen from legacy Orbiter add-ons
	if (reinterpret_cast<uintptr_t>(mat) <= 0x100u)
		VkCreateDefaultMat(&ext);
	else
		VkCreateMatExt(mat, &ext);

	return SetMaterial(&ext, matidx, updateStatus);
}

int VkMesh::SetMaterial(const VkMatExt *mat, DWORD matidx, bool updateStatus)
{
	(void)updateStatus;
	if (matidx >= materials.size())
		return 4;
	if (!mat)
		return 3;

	materials[matidx] = *mat;
	if (materials[matidx].Specular.w < 0.1f) {
		materials[matidx].Specular.x = 0.0f;
		materials[matidx].Specular.y = 0.0f;
		materials[matidx].Specular.z = 0.0f;
	}

	bMaterialModified = true;
	return 0;
}

int VkMesh::GetMaterial(DWORD matidx, MATERIAL *mat) const
{
	if (matidx >= materials.size())
		return 4;
	if (!mat)
		return 3;
	VkGetMatExt(&materials[matidx], mat);
	return 0;
}

int VkMesh::SetMaterialEx(DWORD matidx, MatProp prop, const oapi::FVECTOR4 *in)
{
	if (matidx >= materials.size())
		return 4;

	bMaterialModified = true;

	VkMatExt &m = materials[matidx];
	if (in) {
		switch (prop) {
		case MatProp::Diffuse:
			m.Diffuse = *in;
			m.ModFlags |= VK_MATEX_DIFFUSE;
			return 0;
		case MatProp::Ambient:
			m.Ambient = oapi::FVECTOR3(in->x, in->y, in->z);
			m.ModFlags |= VK_MATEX_AMBIENT;
			return 0;
		case MatProp::Specular:
			m.Specular = *in;
			m.ModFlags |= VK_MATEX_SPECULAR;
			return 0;
		case MatProp::Light:
			m.Emissive = oapi::FVECTOR3(in->x, in->y, in->z);
			m.ModFlags |= VK_MATEX_EMISSIVE;
			return 0;
		case MatProp::Emission:
			m.Emission2 = oapi::FVECTOR3(in->x, in->y, in->z);
			m.ModFlags |= VK_MATEX_EMISSION2;
			return 0;
		case MatProp::Reflect:
			m.Reflect = oapi::FVECTOR3(in->x, in->y, in->z);
			m.ModFlags |= VK_MATEX_REFLECT;
			return 0;
		case MatProp::Smooth:
			m.Roughness = in->y;
			m.Smoothness = in->x;
			m.ModFlags |= VK_MATEX_ROUGHNESS;
			return 0;
		case MatProp::Fresnel:
			m.Fresnel = oapi::FVECTOR3(in->x, in->y, in->z);
			m.ModFlags |= VK_MATEX_FRESNEL;
			return 0;
		case MatProp::Metal:
			m.Metalness = in->x;
			m.ModFlags |= VK_MATEX_METALNESS;
			return 0;
		case MatProp::SpecialFX:
			m.SpecialFX = *in;
			m.ModFlags |= VK_MATEX_SPECIALFX;
			return 0;
		}
		return 5;
	}

	switch (prop) {
	case MatProp::Diffuse:
		m.Diffuse = oapi::FVECTOR4(1.0f, 1.0f, 1.0f, 1.0f);
		m.ModFlags &= ~VK_MATEX_DIFFUSE;
		return 0;
	case MatProp::Ambient:
		m.Ambient = oapi::FVECTOR3(1.0f, 1.0f, 1.0f);
		m.ModFlags &= ~VK_MATEX_AMBIENT;
		return 0;
	case MatProp::Specular:
		m.Specular = oapi::FVECTOR4(1.0f, 1.0f, 1.0f, 20.0f);
		m.ModFlags &= ~VK_MATEX_SPECULAR;
		return 0;
	case MatProp::Light:
		m.Emissive = oapi::FVECTOR3(0.0f, 0.0f, 0.0f);
		m.ModFlags &= ~VK_MATEX_EMISSIVE;
		return 0;
	case MatProp::Emission:
		m.Emission2 = oapi::FVECTOR3(1.0f, 1.0f, 1.0f);
		m.ModFlags &= ~VK_MATEX_EMISSION2;
		return 0;
	case MatProp::Reflect:
		m.Reflect = oapi::FVECTOR3(0.0f, 0.0f, 0.0f);
		m.ModFlags &= ~VK_MATEX_REFLECT;
		return 0;
	case MatProp::Smooth:
		m.Roughness = 0.0f;
		m.Smoothness = 1.0f;
		m.ModFlags &= ~VK_MATEX_ROUGHNESS;
		return 0;
	case MatProp::Fresnel:
		m.Fresnel = oapi::FVECTOR3(1.0f, 0.0f, 1024.0f);
		m.ModFlags &= ~VK_MATEX_FRESNEL;
		return 0;
	case MatProp::Metal:
		m.Metalness = 0.0f;
		m.ModFlags &= ~VK_MATEX_METALNESS;
		return 0;
	case MatProp::SpecialFX:
		m.SpecialFX = oapi::FVECTOR4(0.0f, 0.0f, 0.0f, 0.0f);
		m.ModFlags &= ~VK_MATEX_SPECIALFX;
		return 0;
	}
	return 5;
}

int VkMesh::GetMaterialEx(DWORD matidx, MatProp prop, oapi::FVECTOR4 *out) const
{
	if (matidx >= materials.size())
		return 4;
	if (!out)
		return 5;

	const VkMatExt &m = materials[matidx];
	switch (prop) {
	case MatProp::Diffuse:
		*out = m.Diffuse;
		return 0;
	case MatProp::Ambient:
		*out = oapi::FVECTOR4(m.Ambient.x, m.Ambient.y, m.Ambient.z, 1.0f);
		return 0;
	case MatProp::Specular:
		*out = m.Specular;
		return 0;
	case MatProp::Light:
		*out = oapi::FVECTOR4(m.Emissive.x, m.Emissive.y, m.Emissive.z, 1.0f);
		return 0;
	case MatProp::Emission:
		if ((m.ModFlags & VK_MATEX_EMISSION2) == 0)
			return -2;
		*out = oapi::FVECTOR4(m.Emission2.x, m.Emission2.y, m.Emission2.z, 1.0f);
		return 0;
	case MatProp::Reflect:
		if ((m.ModFlags & VK_MATEX_REFLECT) == 0)
			return -2;
		*out = oapi::FVECTOR4(m.Reflect.x, m.Reflect.y, m.Reflect.z, 1.0f);
		return 0;
	case MatProp::Smooth:
		if ((m.ModFlags & VK_MATEX_ROUGHNESS) == 0)
			return -2;
		out->x = m.Smoothness;
		out->y = m.Roughness;
		out->z = 0.0f;
		out->w = 0.0f;
		return 0;
	case MatProp::Fresnel:
		if ((m.ModFlags & VK_MATEX_FRESNEL) == 0)
			return -2;
		*out = oapi::FVECTOR4(m.Fresnel.x, m.Fresnel.y, m.Fresnel.z, 1.0f);
		return 0;
	case MatProp::Metal:
		if ((m.ModFlags & VK_MATEX_METALNESS) == 0)
			return -2;
		out->x = m.Metalness;
		out->y = 0.0f;
		out->z = 0.0f;
		out->w = 0.0f;
		return 0;
	case MatProp::SpecialFX:
		if ((m.ModFlags & VK_MATEX_SPECIALFX) == 0)
			return -2;
		*out = m.SpecialFX;
		return 0;
	}
	return 5;
}

int VkMesh::EditGroup(DWORD grpidx, GROUPEDITSPEC *ges)
{
	if (!ok || grpidx >= groups.size() || !ges)
		return 1;

	GroupRec &g = groups[grpidx];
	const DWORD flag = ges->flags;

	if (flag & GRPEDIT_SETUSERFLAG)
		g.UsrFlag = ges->UsrFlag;
	else if (flag & GRPEDIT_ADDUSERFLAG)
		g.UsrFlag |= ges->UsrFlag;
	else if (flag & GRPEDIT_DELUSERFLAG)
		g.UsrFlag &= ~ges->UsrFlag;

	if (flag & (GRPEDIT_SETUSERFLAG | GRPEDIT_ADDUSERFLAG | GRPEDIT_DELUSERFLAG))
		UpdateFlags();

	if ((flag & GRPEDIT_VTXMOD) && g.geom && !g.geom->vtx.empty() && ges->nVtx > 0 && ges->Vtx) {
		// Copy-on-Write when group geometry is still shared with the template or another instance
		if (g.geom.use_count() > 1) {
			auto cow = std::make_shared<GroupGeom>();
			cow->gc   = g.geom->gc;
			cow->ctx  = g.geom->ctx;
			cow->vtx  = g.geom->vtx;
			cow->idx  = g.geom->idx;
			cow->bbox = g.geom->bbox;
			if (cow->ctx && cow->ctx->IsValid() && !cow->idx.empty()) {
				const VkDeviceSize ibBytes = VkDeviceSize(cow->idx.size()) * sizeof(uint16_t);
				cow->staticIb.UploadStatic(*cow->ctx, cow->idx.data(), ibBytes, VK_BUFFER_USAGE_INDEX_BUFFER_BIT);
			}
			g.geom = std::move(cow);
		}

		const uint32_t nv = uint32_t(g.geom->vtx.size());
		VkNMVERTEX *vtx = g.geom->vtx.data();

		for (DWORD i = 0; i < ges->nVtx; ++i) {
			const DWORD vi = ges->vIdx ? ges->vIdx[i] : i;
			if (vi >= nv)
				continue;

			const NTVERTEX &s = ges->Vtx[i];
			VkNMVERTEX &d = vtx[vi];

			if      (flag & GRPEDIT_VTXCRDX)    d.x  = s.x;
			else if (flag & GRPEDIT_VTXCRDADDX) d.x += s.x;
			if      (flag & GRPEDIT_VTXCRDY)    d.y  = s.y;
			else if (flag & GRPEDIT_VTXCRDADDY) d.y += s.y;
			if      (flag & GRPEDIT_VTXCRDZ)    d.z  = s.z;
			else if (flag & GRPEDIT_VTXCRDADDZ) d.z += s.z;

			if      (flag & GRPEDIT_VTXNMLX)    d.nx  = s.nx;
			else if (flag & GRPEDIT_VTXNMLADDX) d.nx += s.nx;
			if      (flag & GRPEDIT_VTXNMLY)    d.ny  = s.ny;
			else if (flag & GRPEDIT_VTXNMLADDY) d.ny += s.ny;
			if      (flag & GRPEDIT_VTXNMLZ)    d.nz  = s.nz;
			else if (flag & GRPEDIT_VTXNMLADDZ) d.nz += s.nz;

			if      (flag & GRPEDIT_VTXTEXU)    d.tu  = s.tu;
			else if (flag & GRPEDIT_VTXTEXADDU) d.tu += s.tu;
			if      (flag & GRPEDIT_VTXTEXV)    d.tv  = s.tv;
			else if (flag & GRPEDIT_VTXTEXADDV) d.tv += s.tv;
		}

		if (flag & (GRPEDIT_VTXCRD | GRPEDIT_VTXCRDADD)) {
			VkInitAABB(&g.geom->bbox);
			for (uint32_t i = 0; i < nv; ++i) {
				const oapi::FVECTOR3 pos(vtx[i].x, vtx[i].y, vtx[i].z);
				VkAddPointAABB(&g.geom->bbox, &pos);
			}
			VkUpdateAABB(&g.geom->bbox);
			RecomputeMeshBBox();
		}

		UpdateTangentSpace(
			vtx,
			g.geom->idx.data(),
			nv,
			uint32_t(g.geom->idx.size() / 3),
			g.TexIdx != 0);

		g.geom->isDynamic = true;
		g.geom->dynDirtyMask = (1u << VkSwapchain::kMaxFramesInFlight) - 1u;
	}

	return 0;
}

int VkMesh::GetGroup(DWORD grpidx, GROUPREQUESTSPEC *grs) const
{
	if (!ok || grpidx >= groups.size() || !grs)
		return 1;

	const GroupRec &g = groups[grpidx];
	if (!g.geom)
		return 1;

	const DWORD nv = DWORD(g.geom->vtx.size());
	const DWORD ni = DWORD(g.geom->idx.size());
	const VkNMVERTEX *vtx = g.geom->vtx.data();
	const uint16_t *idx = g.geom->idx.data();
	int ret = 0;

	const NTVERTEX zero{};
	if (grs->nVtx && grs->Vtx) {
		if (grs->VtxPerm) {
			for (DWORD i = 0; i < grs->nVtx; ++i) {
				const DWORD vi = grs->VtxPerm[i];
				if (vi < nv) {
					const VkNMVERTEX &s = vtx[vi];
					grs->Vtx[i] = { s.x, s.y, s.z, s.nx, s.ny, s.nz, s.tu, s.tv };
				} else {
					grs->Vtx[i] = zero;
					ret = 1;
				}
			}
		} else {
			if (grs->nVtx > nv)
				grs->nVtx = nv;
			for (DWORD i = 0; i < grs->nVtx; ++i) {
				const VkNMVERTEX &s = vtx[i];
				grs->Vtx[i] = { s.x, s.y, s.z, s.nx, s.ny, s.nz, s.tu, s.tv };
			}
		}
	}

	if (grs->nIdx && grs->Idx) {
		if (grs->IdxPerm) {
			for (DWORD i = 0; i < grs->nIdx; ++i) {
				const DWORD ii = grs->IdxPerm[i];
				if (ii < ni) {
					grs->Idx[i] = idx[ii];
				} else {
					grs->Idx[i] = 0;
					ret = 1;
				}
			}
		} else {
			if (grs->nIdx > ni)
				grs->nIdx = ni;
			std::memcpy(grs->Idx, idx, size_t(grs->nIdx) * sizeof(WORD));
		}
	}

	grs->MtrlIdx = g.MtrlIdx;
	grs->TexIdx  = g.TexIdx;
	return ret;
}

void VkMesh::UpdateBoundingBox(const oapi::FMATRIX4 *m)
{
	bool any = false;
	VkInitAABB(&meshBBox);
	for (DWORD g = 0; g < groups.size(); ++g) {
		const GroupRec &rec = groups[g];
		if (!rec.geom || rec.geom->vtx.empty())
			continue;
		if ((rec.UsrFlag & 0x3u) == 0x3u)
			continue;

		const oapi::FMATRIX4 *groupTF = nullptr;
		oapi::FMATRIX4 combined;
		if (g < grpCombinedTF.size() && ((g < grpTransformed.size() && grpTransformed[g]) || bGlobalTF)) {
			combined = m ? VkMatMul(grpCombinedTF[g], *m) : grpCombinedTF[g];
			groupTF = &combined;
		} else {
			groupTF = m;
		}
		VkAddAABB(&rec.geom->bbox, groupTF, &meshBBox, !any);
		any = true;
	}
	if (!any) {
		VkZeroAABB(&meshBBox);
	} else {
		VkUpdateAABB(&meshBBox);
	}
}

void VkMesh::ResetTransformations()
{
	mTransform = VkMatIdentity();
	bGlobalTF = false;
	const size_t nGrp = groups.size();
	grpTransforms.assign(nGrp, VkMatIdentity());
	grpCombinedTF.assign(nGrp, VkMatIdentity());
	grpTransformed.assign(nGrp, 0);
	InvalidateWireframeCache();
}

void VkMesh::TransformGroup(DWORD n, const oapi::FMATRIX4 *m)
{
	if (!ok || !m || n >= groups.size())
		return;
	if (grpTransforms.size() != groups.size())
		ResetTransformations();

	grpTransforms[n] = VkMatMul(grpTransforms[n], *m);
	grpTransformed[n] = 1;
	grpCombinedTF[n] = bGlobalTF ? VkMatMul(mTransform, grpTransforms[n]) : grpTransforms[n];
	InvalidateWireframeCache();
}

void VkMesh::Transform(const oapi::FMATRIX4 *m)
{
	if (!ok || !m)
		return;
	if (grpTransforms.size() != groups.size())
		ResetTransformations();

	bGlobalTF = true;
	mTransform = VkMatMul(mTransform, *m);
	for (DWORD g = 0; g < groups.size(); ++g) {
		if (grpTransformed[g])
			grpCombinedTF[g] = VkMatMul(mTransform, grpTransforms[g]);
		else
			grpCombinedTF[g] = mTransform;
	}
	InvalidateWireframeCache();
}

bool VkMesh::HasGroupTransform(DWORD grpIdx) const
{
	if (bGlobalTF)
		return true;
	return grpIdx < grpTransformed.size() && grpTransformed[grpIdx] != 0;
}

oapi::FMATRIX4 VkMesh::GetGroupWorldMatrix(DWORD grpIdx, const oapi::FMATRIX4 &mVesselWorld) const
{
	if (grpIdx < grpCombinedTF.size() && HasGroupTransform(grpIdx))
		return VkMatMul(grpCombinedTF[grpIdx], mVesselWorld);
	return mVesselWorld;
}

void VkMesh::SyncDynamicBuffers(uint32_t frameIdx)
{
	if (frameIdx >= VkSwapchain::kMaxFramesInFlight || !gc || !gc->GetContext() || !gc->GetContext()->IsValid())
		return;

	const uint32_t bit = (1u << frameIdx);
	VkContext &ctx = *gc->GetContext();
	for (GroupRec &rec : groups) {
		if (!rec.geom || !rec.geom->isDynamic || (rec.geom->dynDirtyMask & bit) == 0)
			continue;
		if (!rec.geom->vtx.empty()) {
			const VkDeviceSize vbBytes = VkDeviceSize(rec.geom->vtx.size()) * sizeof(VkNMVERTEX);
			rec.geom->dynVb[frameIdx].UpdateDynamic(ctx, rec.geom->vtx.data(), vbBytes, VK_BUFFER_USAGE_VERTEX_BUFFER_BIT);
		}
		rec.geom->dynDirtyMask &= ~bit;
	}
}

void VkMesh::RenderBase(
	VkCommandBuffer cmd,
	uint32_t frameIdx,
	VkMeshRenderer *renderer,
	const VkMeshDrawUBO &templateUbo,
	bool underShadow) const
{
	if (!ok || !renderer || !gc || cmd == VK_NULL_HANDLE)
		return;

	VkPadPipeline *padPipe = gc->GetPadPipeline();
	if (!padPipe)
		return;
	const VkImageView dummyWhite = padPipe->WhiteView();

	auto drawPass = [&](int passFilter) {
		// passFilter: -1 = under-shadow single sequential pass, 0 = opaque, 1 = translucent/additive
		for (DWORD g = 0; g < groups.size(); ++g) {
			const GroupRec &grp = groups[g];
			if (!grp.geom || grp.geom->vtx.empty() || grp.geom->idx.empty())
				continue;
			if (grp.UsrFlag & 0x2u)
				continue;
			if (grp.TexIdx == 0 && grp.TexIdxEx[0] != 0)
				continue;

			VkSurfNative *tex = GetTexture(grp.TexIdx);
			const VkImageView diffView = ValidTexView(gc, tex);
			const bool bTextured = (diffView != VK_NULL_HANDLE);
			const bool bTranslucent = IsGroupTranslucent(g, bTextured ? tex : nullptr);
			if (passFilter == 0 && bTranslucent)
				continue;
			if (passFilter == 1 && !bTranslucent)
				continue;

			VkMeshPass pass = VkMeshPass::BaseUnderShadow;
			if (!underShadow) {
				if (IsGroupAdditive(g))
					pass = VkMeshPass::Additive;
				else if (bTranslucent)
					pass = VkMeshPass::Translucent;
				else
					pass = VkMeshPass::Opaque;
			}

			VkMatExt mat{};
			GetGroupMaterial(g, mat);
			const float mtrlAlpha = (IsMatAlphaEnabled() || !bTextured) ? mat.Diffuse.w : 1.0f;
			const bool bNoL = (grp.UsrFlag & 0x04u) != 0;
			const bool bNoC = (grp.UsrFlag & 0x10u) != 0;

			VkMeshDrawUBO ubo = templateUbo;
			ubo.mWorld      = GetGroupWorldMatrix(g, templateUbo.mWorld);
			ubo.matDiffuse  = mat.Diffuse;
			ubo.matAmbient  = oapi::FVECTOR4(mat.Ambient.x, mat.Ambient.y, mat.Ambient.z, 1.0f);
			ubo.matSpecular = mat.Specular;
			ubo.matEmissive = oapi::FVECTOR4(mat.Emissive.x, mat.Emissive.y, mat.Emissive.z, 1.0f);
			ubo.flags       = oapi::FVECTOR4(mtrlAlpha, bTextured ? 1.0f : 0.0f, bNoL ? 1.0f : 0.0f, bNoC ? 1.0f : 0.0f);

			renderer->DrawMeshGroup(cmd, frameIdx, pass, ubo, bTextured ? diffView : dummyWhite, true, *this, g);

			if (bTextured) {
				VkImageView emisView = AuxTexView(tex->GetMap(MAP_EMISSION));
				if (emisView == VK_NULL_HANDLE && grp.TexIdxEx[0] != 0 && grp.TexMixEx[0] >= 0.5f)
					emisView = ValidTexView(gc, GetTexture(grp.TexIdxEx[0]));
				if (emisView != VK_NULL_HANDLE) {
					VkMeshDrawUBO emisUbo = ubo;
					emisUbo.matDiffuse  = oapi::FVECTOR4(1.0f, 1.0f, 1.0f, 1.0f);
					emisUbo.matEmissive = oapi::FVECTOR4(0.0f, 0.0f, 0.0f, 1.0f);
					emisUbo.flags       = oapi::FVECTOR4(1.0f, 1.0f, 1.0f, 0.0f);
					const VkMeshPass emisPass = underShadow ? VkMeshPass::HudOverlay : VkMeshPass::Additive;
					renderer->DrawMeshGroup(cmd, frameIdx, emisPass, emisUbo, emisView, true, *this, g);
				}
			}
		}
	};

	if (underShadow) {
		drawPass(-1);
	} else {
		drawPass(0);
		drawPass(1);
	}
}

void VkMesh::RenderBaseTile(
	VkCommandBuffer cmd,
	uint32_t frameIdx,
	VkMeshRenderer *renderer,
	const VkMeshDrawUBO &templateUbo,
	bool nightLights) const
{
	if (!ok || !renderer || !gc || cmd == VK_NULL_HANDLE)
		return;

	VkPadPipeline *padPipe = gc->GetPadPipeline();
	if (!padPipe)
		return;
	const VkImageView dummyWhite = padPipe->WhiteView();
	const VkImageView dummyBlack = padPipe->BlackView();

	for (DWORD g = 0; g < groups.size(); ++g) {
		const GroupRec &grp = groups[g];
		if (!grp.geom || grp.geom->vtx.empty() || grp.geom->idx.empty())
			continue;
		if (grp.UsrFlag & 0x2u)
			continue;

		VkSurfNative *tex = GetTexture(grp.TexIdx);
		const VkImageView diffView = ValidTexView(gc, tex);
		const bool bTextured = (diffView != VK_NULL_HANDLE);

		VkImageView emisView = VK_NULL_HANDLE;
		if (nightLights && bTextured) {
			emisView = AuxTexView(tex->GetMap(MAP_EMISSION));
			if (emisView == VK_NULL_HANDLE && grp.TexIdxEx[0] != 0)
				emisView = ValidTexView(gc, GetTexture(grp.TexIdxEx[0]));
		}
		const bool hasEmis = (emisView != VK_NULL_HANDLE);

		VkMeshDrawUBO ubo = templateUbo;
		ubo.mWorld = GetGroupWorldMatrix(g, templateUbo.mWorld);
		ubo.flags  = oapi::FVECTOR4(1.0f, bTextured ? 1.0f : 0.0f, hasEmis ? 1.0f : 0.0f, 0.0f);

		renderer->DrawBaseTileGroup(
			cmd,
			frameIdx,
			ubo,
			bTextured ? diffView : dummyWhite,
			hasEmis ? emisView : dummyBlack,
			*this,
			g);
	}
}

void VkMesh::RenderWireframe(
	VkCommandBuffer cmd,
	VkMeshRenderer *renderer,
	const oapi::FMATRIX4 &mWVP,
	const oapi::FVECTOR4 &color) const
{
	if (!ok || !renderer || !gc || cmd == VK_NULL_HANDLE)
		return;
	VkContext *ctx = gc->GetContext();
	if (!ctx || !ctx->IsValid())
		return;

	if (!wireReady) {
		InvalidateWireframeCache();

		std::vector<VkVertexXYZ> dbgVtx;
		std::vector<uint32_t> dbgIdx;

		for (DWORD g = 0; g < groups.size(); ++g) {
			const GroupRec &grp = groups[g];
			if ((grp.UsrFlag & 0x2u) || !grp.geom || grp.geom->vtx.empty() || grp.geom->idx.empty())
				continue;

			const uint32_t vOff = uint32_t(dbgVtx.size());
			const bool hasTf = HasGroupTransform(g);
			const oapi::FMATRIX4 tf = hasTf ? GetGroupWorldMatrix(g, VkMatIdentity()) : VkMatIdentity();

			for (const VkNMVERTEX &v : grp.geom->vtx) {
				oapi::FVECTOR3 p(v.x, v.y, v.z);
				if (hasTf)
					VkMatVectorMatrixMultiply(&p, &p, &tf);
				dbgVtx.push_back(VkVertexXYZ{ p.x, p.y, p.z });
			}

			const size_t nFace = grp.geom->idx.size() / 3;
			for (size_t f = 0; f < nFace; ++f) {
				const uint32_t i0 = vOff + uint32_t(grp.geom->idx[f * 3 + 0]);
				const uint32_t i1 = vOff + uint32_t(grp.geom->idx[f * 3 + 1]);
				const uint32_t i2 = vOff + uint32_t(grp.geom->idx[f * 3 + 2]);
				dbgIdx.push_back(i0); dbgIdx.push_back(i1);
				dbgIdx.push_back(i1); dbgIdx.push_back(i2);
				dbgIdx.push_back(i2); dbgIdx.push_back(i0);
			}
		}

		if (!dbgVtx.empty() && !dbgIdx.empty()) {
			wireVb.UploadStatic(*ctx, dbgVtx.data(), VkDeviceSize(dbgVtx.size()) * sizeof(VkVertexXYZ), VK_BUFFER_USAGE_VERTEX_BUFFER_BIT);
			wireIb.UploadStatic(*ctx, dbgIdx.data(), VkDeviceSize(dbgIdx.size()) * sizeof(uint32_t), VK_BUFFER_USAGE_INDEX_BUFFER_BIT);
			wireIdxCount = uint32_t(dbgIdx.size());
		}
		wireReady = true;
	}

	if (wireIdxCount > 0)
		renderer->DrawWireframeLines(cmd, mWVP, color, wireVb, wireIb, wireIdxCount);
}

void VkMesh::ComputeMinMaxDistance(
	const oapi::FMATRIX4 &mWV,
	const oapi::FVECTOR4 *fov,
	float *zmin,
	float *zmax,
	float *dmin) const
{
	if (!ok || !zmin || !zmax || !dmin)
		return;

	for (DWORD g = 0; g < groups.size(); ++g) {
		const GroupRec &grp = groups[g];
		if ((grp.UsrFlag & 0x2u) || !grp.geom || grp.geom->vtx.empty())
			continue;

		const oapi::FMATRIX4 mWVg = HasGroupTransform(g) ? VkMatMul(grpCombinedTF[g], mWV) : mWV;
		if (fov && !VkIsBSVisible(&grp.geom->bbox, &mWVg, fov))
			continue;
		VkComputeMinMaxDistance(&grp.geom->bbox, &mWVg, fov, zmin, zmax, dmin);
	}
}

bool VkMesh::BindAndDrawGroup(VkCommandBuffer cmd, DWORD grpIdx, uint32_t frameIdx) const
{
	if (cmd == VK_NULL_HANDLE || grpIdx >= groups.size())
		return false;

	const GroupRec &g = groups[grpIdx];
	if (!g.geom || g.geom->vtx.empty() || g.geom->idx.empty())
		return false;

	const uint32_t slot = (frameIdx < VkSwapchain::kMaxFramesInFlight) ? frameIdx : 0u;
	const VkBuffer vb = g.geom->isDynamic ? g.geom->dynVb[slot].buffer : g.geom->staticVb.buffer;
	const VkBuffer ib = g.geom->staticIb.buffer;
	if (vb == VK_NULL_HANDLE || ib == VK_NULL_HANDLE)
		return false;

	const VkDeviceSize offset = 0;
	vkCmdBindVertexBuffers(cmd, 0, 1, &vb, &offset);
	vkCmdBindIndexBuffer(cmd, ib, 0, VK_INDEX_TYPE_UINT16);
	vkCmdDrawIndexed(cmd, uint32_t(g.geom->idx.size()), 1, 0, 0, 0);
	return true;
}

void VkMesh::UpdateMaterialsUBO()
{
	assert(materials.size() <= 64);

	uint32_t bytecount = sizeof(DX7MATERIAL) * std::max(1u, materials.size());

	if (!materialUBO) {
		//Allocate UBO if doesn't exist already
		materialUBO = new slmBuffer(VkSwapchain::kMaxFramesInFlight, bytecount, true, "materialUBO");
		bMaterialModified = true;
	}

	if (bMaterialModified) {
		bMaterialModified = false;

		// If no materials exists, create a default material. Shader slot must be filled with valid data
		if (materials.size() == 0) {
			DX7MATERIAL dx = {
				oapi::FVECTOR4(1.0f, 1.0f, 1.0f, 1.0f),	oapi::FVECTOR4(0.0f, 0.0f, 0.0f, 10.0f),
				oapi::FVECTOR3(1.0f, 1.0f, 1.0f), oapi::FVECTOR3(0.0f, 0.0f, 0.0f)};
			materialUBO->Update(&dx, sizeof(dx));
			return;
		}

		//TODO: Store DX7 and PBR materials in a different storage ?
		std::vector<DX7MATERIAL> dx(materials.size());
		for (uint32_t i = 0; i < materials.size(); i++)
			dx[i] = { materials[i].Diffuse, materials[i].Specular,
			          materials[i].Ambient, materials[i].Emissive };
		materialUBO->Update(dx.data(), bytecount);
	}
}


void VkMesh::UpdateTangentSpace(
	VkNMVERTEX *pVrt,
	const uint16_t *pIdx,
	uint32_t nVtx,
	uint32_t nFace,
	bool bTextured)
{
	if (!pVrt || nVtx == 0)
		return;

	if (bTextured && pIdx && nFace > 0) {
		std::vector<oapi::FVECTOR3> ta(nVtx, oapi::FVECTOR3(0.0f, 0.0f, 0.0f));
		std::vector<float> handiness(nVtx, 1.0f);

		for (uint32_t f = 0; f < nFace; ++f) {
			const uint16_t i0 = pIdx[f * 3 + 0];
			const uint16_t i1 = pIdx[f * 3 + 1];
			const uint16_t i2 = pIdx[f * 3 + 2];
			if (i0 >= nVtx || i1 >= nVtx || i2 >= nVtx)
				continue;

			const VkNMVERTEX &v0 = pVrt[i0];
			const VkNMVERTEX &v1 = pVrt[i1];
			const VkNMVERTEX &v2 = pVrt[i2];

			const float u0 = v1.tu - v0.tu;
			const float dv0 = v1.tv - v0.tv;
			const float u1 = v2.tu - v0.tu;
			const float dv1 = v2.tv - v0.tv;

			const float kx0 = v1.x - v0.x;
			const float ky0 = v1.y - v0.y;
			const float kz0 = v1.z - v0.z;
			const float kx1 = v2.x - v0.x;
			const float ky1 = v2.y - v0.y;
			const float kz1 = v2.z - v0.z;

			const float det = u0 * dv1 - u1 * dv0;
			const float q = (std::fabs(det) > 1e-12f) ? (1.0f / det) : 1.0f;

			const float tx = (kx0 * dv1 - kx1 * dv0) * q;
			const float ty = (ky0 * dv1 - ky1 * dv0) * q;
			const float tz = (kz0 * dv1 - kz1 * dv0) * q;

			ta[i0].x += tx; ta[i0].y += ty; ta[i0].z += tz;
			ta[i1].x += tx; ta[i1].y += ty; ta[i1].z += tz;
			ta[i2].x += tx; ta[i2].y += ty; ta[i2].z += tz;

			// Triangle winding handiness
			handiness[i0] = handiness[i1] = handiness[i2] = (det < 0.0f ? 1.0f : -1.0f);
		}

		for (uint32_t i = 0; i < nVtx; ++i) {
			const oapi::FVECTOR3 n = NormalizeSafe(oapi::FVECTOR3(pVrt[i].nx, pVrt[i].ny, pVrt[i].nz));
			const float ndott = ta[i].x * n.x + ta[i].y * n.y + ta[i].z * n.z;
			const oapi::FVECTOR3 ortho(ta[i].x - n.x * ndott, ta[i].y - n.y * ndott, ta[i].z - n.z * ndott);
			const float len2 = ortho.x * ortho.x + ortho.y * ortho.y + ortho.z * ortho.z;
			const oapi::FVECTOR3 t = (len2 > 1e-12f) ? NormalizeSafe(ortho) : PerpendicularVec(n);
			pVrt[i].tx = t.x;
			pVrt[i].ty = t.y;
			pVrt[i].tz = t.z;
			pVrt[i].h = handiness[i];
		}
	} else {
		for (uint32_t i = 0; i < nVtx; ++i) {
			const oapi::FVECTOR3 t = PerpendicularVec(oapi::FVECTOR3(pVrt[i].nx, pVrt[i].ny, pVrt[i].nz));
			pVrt[i].tx = t.x;
			pVrt[i].ty = t.y;
			pVrt[i].tz = t.z;
			pVrt[i].h = 1.0f;
		}
	}
}
