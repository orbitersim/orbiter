// ==============================================================
// VkVVessel.cpp
// Visual representation of a vessel object (meshes, animations, VC screens)
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkVVessel.h"
#include "VkMesh.h"
#include "VkMeshMgr.h"
#include "VkMeshRenderer.h"
#include "VkPad.h"
#include "VkSurface.h"
#include "VulkanClient.h"
#include "VkLog.h"
#include <algorithm>
#include <cmath>
#include <stdexcept>

extern slmBuffer* g_pSceneConstUBO; // Contains basic scene specific data for shaders
extern slmBuffer* g_pLightsUBO;

namespace {

inline void TransformPoint(VECTOR3 &p, const oapi::FMATRIX4 &T)
{
	const double x = p.x * T.m11 + p.y * T.m21 + p.z * T.m31 + T.m41;
	const double y = p.x * T.m12 + p.y * T.m22 + p.z * T.m32 + T.m42;
	const double z = p.x * T.m13 + p.y * T.m23 + p.z * T.m33 + T.m43;
	const double w = p.x * T.m14 + p.y * T.m24 + p.z * T.m34 + T.m44;
	const double invW = (std::fabs(w) > 1e-12) ? (1.0 / w) : 1.0;
	p.x = x * invW;
	p.y = y * invW;
	p.z = z * invW;
}

inline void TransformDirection(VECTOR3 &a, const oapi::FMATRIX4 &T, bool normalise)
{
	const double x = a.x * T.m11 + a.y * T.m21 + a.z * T.m31;
	const double y = a.x * T.m12 + a.y * T.m22 + a.z * T.m32;
	const double z = a.x * T.m13 + a.y * T.m23 + a.z * T.m33;
	a.x = x;
	a.y = y;
	a.z = z;
	if (normalise) {
		const double len2 = x * x + y * y + z * z;
		if (len2 > 1e-24) {
			const double inv = 1.0 / std::sqrt(len2);
			a.x *= inv;
			a.y *= inv;
			a.z *= inv;
		}
	}
}

inline oapi::FVECTOR3 UnitVec3(const VECTOR3 &v)
{
	const double len2 = v.x * v.x + v.y * v.y + v.z * v.z;
	if (len2 > 1e-24) {
		const double inv = 1.0 / std::sqrt(len2);
		return oapi::FVECTOR3(float(v.x * inv), float(v.y * inv), float(v.z * inv));
	}
	return oapi::FVECTOR3(0.0f, 1.0f, 0.0f);
}

inline void UpdateOffsetMatrix(oapi::FMATRIX4 *&trans, const VECTOR3 &ofs)
{
	if (length(ofs) > 0.0) {
		if (!trans)
			trans = new oapi::FMATRIX4;
		VkMatIdentity(trans);
		VkMatSetTranslation(trans, &ofs);
	} else {
		delete trans;
		trans = nullptr;
	}
}

} // namespace

VkVVessel::VkVVessel(OBJHANDLE _hObj, const VkScene *scene)
	: VkVObject(_hObj, scene)
{
	if (!_hObj)
		throw std::invalid_argument("VkVVessel: null object handle");

	vessel = oapiGetVesselInterface(_hObj);
	if (scene && scene->GetSunLight())
		sunLight = *scene->GetSunLight();

	bBSRecompute = true;
	LoadMeshes();

	const UINT na = vessel ? vessel->GetAnimPtr(&anim) : 0;
	for (UINT i = 0; i < na; ++i) {
		currentstate[i] = anim[i].defstate;
		for (UINT k = 0; k < anim[i].ncomp; ++k) {
			if (anim[i].comp && anim[i].comp[k])
				StoreDefaultState(anim[i].comp[k]);
		}
	}

	UpdateAnimationsForMesh(-1);
}

VkVVessel::~VkVVessel()
{
	DisposeAnimations();
	DisposeMeshes();
}

void VkVVessel::GlobalInit(oapi::VulkanClient *gc)
{
	(void)gc;
}

void VkVVessel::GlobalExit(oapi::VulkanClient *gc)
{
	(void)gc;
}

void VkVVessel::clbkEvent(DWORD evnt, DWORD_PTR _context)
{
	const UINT context = UINT(_context);

	switch (evnt) {
	case EVENT_VESSEL_INSMESH:
		bBSRecompute = true;
		InsertMesh(context);
		break;

	case EVENT_VESSEL_DELMESH:
		bBSRecompute = true;
		DelMesh(context);
		break;

	case EVENT_VESSEL_MESHVISMODE:
		bBSRecompute = true;
		if (vessel && context < meshlist.size())
			meshlist[context].vismode = vessel->GetMeshVisibilityMode(context);
		break;

	case EVENT_VESSEL_MESHOFS:
		bBSRecompute = true;
		if (vessel && context < meshlist.size()) {
			VECTOR3 ofs{};
			vessel->GetMeshOffset(context, ofs);
			UpdateOffsetMatrix(meshlist[context].trans, ofs);
		}
		break;

	case EVENT_VESSEL_MODMESHGROUP:
		ResetMesh(context);
		break;

	case EVENT_VESSEL_RESETANIM:
		ResetAnimations();
		break;

	case EVENT_VESSEL_CLEARANIM:
		ResetAnimations(context);
		break;

	case EVENT_VESSEL_DELANIM:
		DelAnimation(context);
		break;

	case EVENT_VESSEL_NEWANIM:
		animDirty = true;
		break;

	default:
		break;
	}
}

MESHHANDLE VkVVessel::GetMesh(UINT idx)
{
	return (idx < meshlist.size()) ? reinterpret_cast<MESHHANDLE>(meshlist[idx].mesh) : nullptr;
}

bool VkVVessel::Update(bool bMainScene)
{
	if (!active)
		return false;

	VkVObject::Update(bMainScene);
	if (scn && scn->GetSunLight())
		sunLight = *scn->GetSunLight();
	return true;
}

void VkVVessel::UpdateAnimations(bool bMainScene)
{
	(void)bMainScene;
	UpdateAnimationsForMesh(-1);
}

void VkVVessel::LoadMeshes()
{
	bBSRecompute = true;
	animDirty = true;
	DisposeMeshes();
	if (!vessel || !scn || !scn->GetClient())
		return;

	oapi::VulkanClient *gc = scn->GetClient();
	VkMeshMgr *mmgr = gc->GetMeshManager();
	const UINT nmesh = vessel->GetMeshCount();
	meshlist.resize(nmesh);

	for (UINT idx = 0; idx < nmesh; ++idx) {
		MESHHANDLE hMesh = vessel->GetMeshTemplate(idx);
		const VkMesh *tpl = (mmgr && hMesh) ? mmgr->GetMesh(hMesh) : nullptr;
		if (hMesh && tpl) {
			meshlist[idx].mesh = new VkMesh(gc, hMesh, *tpl);
		} else {
			hMesh = vessel->CopyMeshFromTemplate(idx);
			if (hMesh) {
				meshlist[idx].mesh = new VkMesh(gc, hMesh, false);
				oapiDeleteMesh(hMesh);
			}
		}

		if (meshlist[idx].mesh) {
			char mname[32]{};
			std::snprintf(mname, sizeof(mname), "%s#%u", vessel->GetClassNameA(), idx);
			meshlist[idx].mesh->SetName(mname);
			meshlist[idx].vismode = vessel->GetMeshVisibilityMode(idx);

			VECTOR3 ofs{};
			vessel->GetMeshOffset(idx, ofs);
			UpdateOffsetMatrix(meshlist[idx].trans, ofs);
		}
	}

	UpdateBoundingBox();
}

void VkVVessel::DisposeMeshes()
{
	for (MeshRec &rec : meshlist) {
		delete rec.mesh;
		rec.mesh = nullptr;
		delete rec.trans;
		rec.trans = nullptr;
	}
	meshlist.clear();
}

void VkVVessel::InsertMesh(UINT idx)
{
	if (!vessel || !scn || !scn->GetClient())
		return;

	if (idx >= meshlist.size()) {
		meshlist.resize(idx + 1);
	} else {
		delete meshlist[idx].mesh;
		meshlist[idx].mesh = nullptr;
		delete meshlist[idx].trans;
		meshlist[idx].trans = nullptr;
	}

	oapi::VulkanClient *gc = scn->GetClient();
	VkMeshMgr *mmgr = gc->GetMeshManager();
	MESHHANDLE hMesh = vessel->GetMeshTemplate(idx);
	const VkMesh *tpl = (mmgr && hMesh) ? mmgr->GetMesh(hMesh) : nullptr;

	if (hMesh && tpl) {
		meshlist[idx].mesh = new VkMesh(gc, hMesh, *tpl);
	} else {
		hMesh = vessel->CopyMeshFromTemplate(idx);
		if (hMesh) {
			meshlist[idx].mesh = new VkMesh(gc, hMesh, false);
			oapiDeleteMesh(hMesh);
		}
	}

	if (meshlist[idx].mesh) {
		char mname[32]{};
		std::snprintf(mname, sizeof(mname), "%s#%u", vessel->GetClassNameA(), idx);
		meshlist[idx].mesh->SetName(mname);
		meshlist[idx].vismode = vessel->GetMeshVisibilityMode(idx);

		VECTOR3 ofs{};
		vessel->GetMeshOffset(idx, ofs);
		UpdateOffsetMatrix(meshlist[idx].trans, ofs);
	}

	animDirty = true;
	UpdateAnimationsForMesh(-1);
	bBSRecompute = true;
}

void VkVVessel::DelMesh(UINT idx)
{
	animDirty = true;
	if (idx == 0xFFFFFFFFu) {
		DisposeMeshes();
		return;
	}
	if (idx >= meshlist.size())
		return;

	delete meshlist[idx].mesh;
	meshlist[idx].mesh = nullptr;
	delete meshlist[idx].trans;
	meshlist[idx].trans = nullptr;
}

void VkVVessel::ResetMesh(UINT idx)
{
	if (!vessel || idx >= meshlist.size() || !meshlist[idx].mesh)
		return;

	MESHHANDLE hMesh = vessel->GetMeshTemplate(idx);
	if (hMesh) {
		meshlist[idx].mesh->ReloadFromHandle(hMesh);
	} else {
		hMesh = vessel->CopyMeshFromTemplate(idx);
		if (hMesh) {
			meshlist[idx].mesh->ReloadFromHandle(hMesh);
			oapiDeleteMesh(hMesh);
		}
	}

	meshlist[idx].vismode = vessel->GetMeshVisibilityMode(idx);
	VECTOR3 ofs{};
	vessel->GetMeshOffset(idx, ofs);
	UpdateOffsetMatrix(meshlist[idx].trans, ofs);

	animDirty = true;
	UpdateAnimationsForMesh(-1);
	bBSRecompute = true;
}

void VkVVessel::DisposeAnimations()
{
	defstate.clear();
	applyanim.clear();
	currentstate.clear();
	lastAnimState.clear();
	animDirty = true;
}

void VkVVessel::ResetAnimations(UINT reset)
{
	(void)reset;
	animDirty = true;
	bBSRecompute = true;
}

void VkVVessel::DelAnimation(UINT idx)
{
	const UINT na = vessel ? vessel->GetAnimPtr(&anim) : 0;
	currentstate.erase(idx);
	applyanim.erase(idx);
	lastAnimState.clear();
	animDirty = true;
	bBSRecompute = true;
	if (anim && idx < na) {
		for (UINT k = 0; k < anim[idx].ncomp; ++k) {
			if (anim[idx].comp && anim[idx].comp[k])
				DeleteDefaultState(anim[idx].comp[k]);
		}
	}
}

void VkVVessel::DeleteDefaultState(ANIMATIONCOMP *ac)
{
	if (!ac)
		return;
	defstate.erase(ac->trans);
	for (UINT i = 0; i < ac->nchildren; ++i)
		DeleteDefaultState(ac->children[i]);
}

void VkVVessel::StoreDefaultState(ANIMATIONCOMP *ac)
{
	if (!ac || !ac->trans || defstate.count(ac->trans))
		return;

	MGROUP_TRANSFORM *trans = ac->trans;
	DefAnimState def{};

	switch (trans->Type()) {
	case MGROUP_TRANSFORM::NULLTRANSFORM:
		break;
	case MGROUP_TRANSFORM::ROTATE: {
		auto *rot = static_cast<MGROUP_ROTATE *>(trans);
		def.ref = rot->ref;
		def.vdata = unit(rot->axis);
		def.fdata = rot->angle;
	} break;
	case MGROUP_TRANSFORM::TRANSLATE: {
		auto *lin = static_cast<MGROUP_TRANSLATE *>(trans);
		def.vdata = lin->shift;
	} break;
	case MGROUP_TRANSFORM::SCALE: {
		auto *scl = static_cast<MGROUP_SCALE *>(trans);
		def.ref = scl->ref;
		def.vdata = scl->scale;
	} break;
	}

	if (trans->mesh == LOCALVERTEXLIST && trans->grp) {
		const auto *vtx = reinterpret_cast<const VECTOR3 *>(trans->grp);
		for (UINT j = 0; j < trans->ngrp; ++j)
			def.vtx.push_back(vtx[j]);
	}

	defstate[trans] = std::move(def);

	for (UINT i = 0; i < ac->nchildren; ++i)
		StoreDefaultState(ac->children[i]);
}

void VkVVessel::RestoreDefaultState(ANIMATIONCOMP *ac)
{
	if (!ac || !ac->trans)
		return;

	MGROUP_TRANSFORM *trans = ac->trans;
	const auto it = defstate.find(trans);
	if (it != defstate.end()) {
		const DefAnimState &def = it->second;
		if (trans->mesh == LOCALVERTEXLIST && trans->grp) {
			auto *vtx = reinterpret_cast<VECTOR3 *>(trans->grp);
			const UINT n = std::min<UINT>(trans->ngrp, UINT(def.vtx.size()));
			for (UINT i = 0; i < n; ++i)
				vtx[i] = def.vtx[i];
		}

		switch (trans->Type()) {
		case MGROUP_TRANSFORM::NULLTRANSFORM:
			break;
		case MGROUP_TRANSFORM::ROTATE: {
			auto *rot = static_cast<MGROUP_ROTATE *>(trans);
			rot->ref = def.ref;
			rot->axis = def.vdata;
			rot->angle = def.fdata;
		} break;
		case MGROUP_TRANSFORM::TRANSLATE: {
			auto *lin = static_cast<MGROUP_TRANSLATE *>(trans);
			lin->shift = def.vdata;
		} break;
		case MGROUP_TRANSFORM::SCALE: {
			auto *scl = static_cast<MGROUP_SCALE *>(trans);
			scl->ref = def.ref;
			scl->scale = def.vdata;
		} break;
		}
	}

	for (UINT i = 0; i < ac->nchildren; ++i)
		RestoreDefaultState(ac->children[i]);
}

void VkVVessel::UpdateAnimationsForMesh(int mshidx)
{
	if (!vessel)
		return;

	const UINT na = vessel->GetAnimPtr(&anim);
	bool needUpdate = animDirty || (mshidx >= 0) || (lastAnimState.size() != na);

	for (UINT i = 0; i < na; ++i) {
		if (currentstate.count(i) == 0) {
			currentstate[i] = anim[i].defstate;
			needUpdate = true;
		}
		for (UINT k = 0; k < anim[i].ncomp; ++k) {
			if (anim[i].comp && anim[i].comp[k] && defstate.count(anim[i].comp[k]->trans) == 0) {
				StoreDefaultState(anim[i].comp[k]);
				needUpdate = true;
			}
		}
		if (!needUpdate && std::fabs(anim[i].state - lastAnimState[i]) > 1e-12)
			needUpdate = true;
	}

	if (!needUpdate)
		return;

	// Absolute animation evaluation: reset mesh/animation defaults and replay active animations
	if (mshidx >= 0 && UINT(mshidx) < meshlist.size()) {
		if (meshlist[mshidx].mesh)
			meshlist[mshidx].mesh->ResetTransformations();
	} else {
		for (MeshRec &rec : meshlist) {
			if (rec.mesh)
				rec.mesh->ResetTransformations();
		}
	}

	applyanim.clear();
	if (mshidx < 0)
		lastAnimState.resize(na);

	for (UINT i = 0; i < na; ++i) {
		currentstate[i] = anim[i].defstate;
		if (mshidx < 0)
			lastAnimState[i] = anim[i].state;
		for (UINT k = 0; k < anim[i].ncomp; ++k) {
			if (anim[i].comp && anim[i].comp[k])
				RestoreDefaultState(anim[i].comp[k]);
		}
		if (anim[i].state != anim[i].defstate)
			applyanim.insert(i);
	}

	const UINT meshFilter = (mshidx < 0) ? LOCALVERTEXLIST : UINT(mshidx);
	for (UINT i = 0; i < na; ++i) {
		if (applyanim.count(i) != 0)
			Animate(i, meshFilter);
	}

	if (mshidx < 0)
		animDirty = false;
	bBSRecompute = true;
}

void VkVVessel::Animate(UINT an, UINT mshidx)
{
	if (!anim)
		return;

	const ANIMATION *A = anim + an;
	const double cur = currentstate[an];

	for (UINT ii = 0; ii < A->ncomp; ++ii) {
		const UINT i = (A->state > cur) ? ii : (A->ncomp - ii - 1);
		ANIMATIONCOMP *AC = A->comp[i];
		if (!AC || !AC->trans)
			continue;
		if (mshidx != LOCALVERTEXLIST && mshidx != AC->trans->mesh)
			continue;

		double s0 = std::clamp(cur, AC->state0, AC->state1);
		double s1 = std::clamp(A->state, AC->state0, AC->state1);
		double ds = s1 - s0;
		const double span = AC->state1 - AC->state0;
		if (ds == 0.0 || std::fabs(span) < 1e-12)
			continue;
		ds /= span;

		oapi::FMATRIX4 T = VkMatIdentity();
		switch (AC->trans->Type()) {
		case MGROUP_TRANSFORM::NULLTRANSFORM:
			AnimateComponent(AC, T);
			break;

		case MGROUP_TRANSFORM::ROTATE: {
			const auto *rot = static_cast<const MGROUP_ROTATE *>(AC->trans);
			const oapi::FVECTOR3 ax = UnitVec3(rot->axis);
			VkMatRotationFromAxis(ax, float(ds * rot->angle), &T);
			const float dx = float(rot->ref.x);
			const float dy = float(rot->ref.y);
			const float dz = float(rot->ref.z);
			T.m41 = dx - T.m11 * dx - T.m21 * dy - T.m31 * dz;
			T.m42 = dy - T.m12 * dx - T.m22 * dy - T.m32 * dz;
			T.m43 = dz - T.m13 * dx - T.m23 * dy - T.m33 * dz;
			AnimateComponent(AC, T);
		} break;

		case MGROUP_TRANSFORM::TRANSLATE: {
			const auto *lin = static_cast<const MGROUP_TRANSLATE *>(AC->trans);
			T.m41 = float(ds * lin->shift.x);
			T.m42 = float(ds * lin->shift.y);
			T.m43 = float(ds * lin->shift.z);
			AnimateComponent(AC, T);
		} break;

		case MGROUP_TRANSFORM::SCALE: {
			const auto *scl = static_cast<const MGROUP_SCALE *>(AC->trans);
			s0 = (s0 - AC->state0) / span;
			s1 = (s1 - AC->state0) / span;
			const float d0x = float(s0 * (scl->scale.x - 1.0) + 1.0);
			const float d0y = float(s0 * (scl->scale.y - 1.0) + 1.0);
			const float d0z = float(s0 * (scl->scale.z - 1.0) + 1.0);
			T.m11 = (std::fabs(d0x) > 1e-6f) ? float((s1 * (scl->scale.x - 1.0) + 1.0) / d0x) : 1.0f;
			T.m22 = (std::fabs(d0y) > 1e-6f) ? float((s1 * (scl->scale.y - 1.0) + 1.0) / d0y) : 1.0f;
			T.m33 = (std::fabs(d0z) > 1e-6f) ? float((s1 * (scl->scale.z - 1.0) + 1.0) / d0z) : 1.0f;
			T.m41 = float(scl->ref.x) * (1.0f - T.m11);
			T.m42 = float(scl->ref.y) * (1.0f - T.m22);
			T.m43 = float(scl->ref.z) * (1.0f - T.m33);
			AnimateComponent(AC, T);
		} break;
		}
	}
}

void VkVVessel::AnimateComponent(ANIMATIONCOMP *comp, const oapi::FMATRIX4 &T)
{
	if (!comp || !comp->trans)
		return;

	bBSRecompute = true;
	MGROUP_TRANSFORM *trans = comp->trans;

	if (trans->mesh == LOCALVERTEXLIST) {
		if (trans->grp) {
			auto *vtx = reinterpret_cast<VECTOR3 *>(trans->grp);
			for (UINT i = 0; i < trans->ngrp; ++i)
				TransformPoint(vtx[i], T);
		}
	} else if (trans->mesh < meshlist.size() && meshlist[trans->mesh].mesh) {
		VkMesh *mesh = meshlist[trans->mesh].mesh;
		if (trans->grp) {
			for (UINT i = 0; i < trans->ngrp; ++i)
				mesh->TransformGroup(trans->grp[i], &T);
		} else {
			mesh->Transform(&T);
		}
	}

	for (UINT i = 0; i < comp->nchildren; ++i) {
		ANIMATIONCOMP *child = comp->children[i];
		if (!child || !child->trans)
			continue;

		AnimateComponent(child, T);

		switch (child->trans->Type()) {
		case MGROUP_TRANSFORM::NULLTRANSFORM:
			break;
		case MGROUP_TRANSFORM::ROTATE: {
			auto *rot = static_cast<MGROUP_ROTATE *>(child->trans);
			TransformPoint(rot->ref, T);
			TransformDirection(rot->axis, T, true);
		} break;
		case MGROUP_TRANSFORM::TRANSLATE: {
			auto *lin = static_cast<MGROUP_TRANSLATE *>(child->trans);
			TransformDirection(lin->shift, T, false);
		} break;
		case MGROUP_TRANSFORM::SCALE: {
			auto *scl = static_cast<MGROUP_SCALE *>(child->trans);
			TransformPoint(scl->ref, T);
		} break;
		}
	}
}

void VkVVessel::UpdateBoundingBox()
{
	if (meshlist.empty() || !bBSRecompute)
		return;

	bBSRecompute = false;
	bool bFirst = true;
	const WORD vismask = MESHVIS_EXTERNAL | MESHVIS_EXTPASS;

	for (const MeshRec &rec : meshlist) {
		if (!rec.mesh)
			continue;

		rec.mesh->UpdateBoundingBox();

		if (rec.vismode & vismask) {
			const oapi::FMATRIX4 *pMeshTF = rec.mesh->GetTransformPtr();
			oapi::FMATRIX4 combined;
			const oapi::FMATRIX4 *pTF = nullptr;
			if (rec.trans) {
				if (pMeshTF) {
					combined = VkMatMul(*rec.trans, *pMeshTF);
					pTF = &combined;
				} else {
					pTF = rec.trans;
				}
			} else {
				pTF = pMeshTF;
			}

			VkAddAABB(&rec.mesh->GetBoundingBox(), pTF, &BBox, bFirst);
			bFirst = false;
		}
	}

	if (bFirst)
		VkZeroAABB(&BBox);
	else
		VkUpdateAABB(&BBox);
}

bool VkVVessel::GetMinMaxDistance(float *zmin, float *zmax, float *dmin)
{
	if (bBSRecompute)
		UpdateBoundingBox();
	if (!scn)
		return false;

	const WORD vismask = MESHVIS_EXTERNAL | MESHVIS_EXTPASS;
	const oapi::FMATRIX4 mWorldView = VkMatMul(mWorld, *scn->GetViewMatrix());
	const oapi::FVECTOR4 fov = VkLinearFieldOfView(scn->GetProjectionMatrix());

	for (const MeshRec &rec : meshlist) {
		if (!(rec.vismode & vismask) || !rec.mesh)
			continue;

		if (rec.trans) {
			const oapi::FMATRIX4 mWVT = VkMatMul(*rec.trans, mWorldView);
			VkComputeMinMaxDistance(&rec.mesh->GetBoundingBox(), &mWVT, &fov, zmin, zmax, dmin);
		} else {
			VkComputeMinMaxDistance(&rec.mesh->GetBoundingBox(), &mWorldView, &fov, zmin, zmax, dmin);
		}
	}
	return true;
}

bool VkVVessel::ShouldRenderMesh(const MeshRec &rec, bool bCockpit, bool bVC, bool internalPass) const
{
	const WORD vismode = rec.vismode;
	if (!rec.mesh || vismode == 0)
		return false;

	if (!internalPass) {
		if (vismode == MESHVIS_VC)
			return false;
		if ((vismode & MESHVIS_EXTPASS) == 0 && bCockpit)
			return false;
	}

	if (bCockpit) {
		if (internalPass && (vismode & MESHVIS_EXTPASS))
			return false;
		if (!(vismode & MESHVIS_COCKPIT)) {
			if (!bVC || !(vismode & MESHVIS_VC))
				return false;
		}
	} else {
		if (!(vismode & MESHVIS_EXTERNAL))
			return false;
	}

	return true;
}

void VkVVessel::BindVCScreenIds()
{
	if (!scn || !scn->GetClient())
		return;

	oapi::VulkanClient *gc = scn->GetClient();
	for (int mfd = 0; mfd < MAXMFD; ++mfd) {
		const VCMFDSPEC *mfdspec = nullptr;
		gc->GetVCMFDSurface(mfd, &mfdspec);
		if (mfdspec && mfdspec->nmesh < meshlist.size() && meshlist[mfdspec->nmesh].mesh)
			meshlist[mfdspec->nmesh].mesh->SetMFDScreenId(mfdspec->ngroup, WORD(1 + mfd));
	}

	const VCHUDSPEC *hudspec = nullptr;
	if (gc->GetVCHUDSurface(&hudspec) && hudspec && hudspec->nmesh < meshlist.size() && meshlist[hudspec->nmesh].mesh)
		meshlist[hudspec->nmesh].mesh->SetMFDScreenId(hudspec->ngroup, 0x100u);
}

void VkVVessel::PrepareRender(VkCommandBuffer cmd, uint32_t frameIdx, bool internalPass)
{
	if (!active || cmd == VK_NULL_HANDLE || !scn || !scn->GetClient())
		return;

	oapi::VulkanClient *gc = scn->GetClient();
	const bool bCockpit = (oapiCameraInternal() && (hObj == oapiGetFocusObject()));
	const bool bVC = (bCockpit && (oapiCockpitMode() == COCKPIT_VIRTUAL));

	if (bVC && internalPass)
		BindVCScreenIds();

	for (MeshRec &rec : meshlist) {
		if (!ShouldRenderMesh(rec, bCockpit, bVC, internalPass))
			continue;

		rec.mesh->SyncDynamicBuffers(frameIdx);
		rec.mesh->UpdateMaterialsUBO();

		const DWORD nGrp = rec.mesh->GetGroupCount();
		for (DWORD g = 0; g < nGrp; ++g) {
			const VkMesh::GroupRec *pGrp = rec.mesh->GetGroupRec(g);
			if (!pGrp)
				continue;
			const VkMesh::GroupRec &grp = *pGrp;
			if (grp.TexIdx != 0) {
				VkSurfNative *tex = rec.mesh->GetTexture(grp.TexIdx);
				if (tex && gc->IsValidSurface(tex) && tex->GetImageView() != VK_NULL_HANDLE)
					tex->TransitionToShaderRead(cmd);
			}
		}
	}

	if (bVC && internalPass) {
		for (int mfd = 0; mfd < MAXMFD; ++mfd) {
			SURFHANDLE hMfd = gc->GetMFDSurface(mfd);
			if (hMfd) {
				auto *surf = reinterpret_cast<VkSurfNative *>(hMfd);
				if (gc->IsValidSurface(surf) && surf->GetImageView() != VK_NULL_HANDLE)
					surf->TransitionToShaderRead(cmd);
				else assert(false);
			}
		}
		const VCHUDSPEC *hudspec = nullptr;
		if (SURFHANDLE hHud = gc->GetVCHUDSurface(&hudspec)) {
			auto *surf = reinterpret_cast<VkSurfNative *>(hHud);
			if (gc->IsValidSurface(surf) && surf->GetImageView() != VK_NULL_HANDLE)
				surf->TransitionToShaderRead(cmd);
			else assert(false);
		}
	}
}

bool VkVVessel::RenderStage(VkCommandBuffer cmd, bool internalPass, bool translucentStage)
{
	if (!active || cmd == VK_NULL_HANDLE || !scn || !scn->GetClient())
		return false;

	oapi::VulkanClient *gc = scn->GetClient();
	VkMeshRenderer *renderer = scn->GetMeshRenderer();
	if (!renderer || !renderer->IsInitialized())
		return false;

	if (!internalPass)
		UpdateBoundingBox();

	const bool bCockpit = (oapiCameraInternal() && (hObj == oapiGetFocusObject()));
	const bool bVC = (bCockpit && (oapiCockpitMode() == COCKPIT_VIRTUAL));

	if (bVC && internalPass)
		BindVCScreenIds();

	VkSun localSun = sunLight;
	if (bVC && internalPass) {
		localSun.Color.x *= 0.5f;
		localSun.Color.y *= 0.5f;
		localSun.Color.z *= 0.5f;
	}

	const uint32_t frameIdx = gc->GetSwapchain() ? gc->GetSwapchain()->CurrentFrameIndex() : 0u;
	const oapi::FVECTOR4 fov = VkLinearFieldOfView(scn->GetProjectionMatrix());
	const VCHUDSPEC *hudspec = nullptr;

	for (const MeshRec &rec : meshlist) {
		if (!ShouldRenderMesh(rec, bCockpit, bVC, internalPass))
			continue;

		const oapi::FMATRIX4 mWT = rec.trans ? VkMatMul(*rec.trans, mWorld) : mWorld;

		if (!internalPass) {
			const oapi::FMATRIX4 mWV = VkMatMul(mWT, *scn->GetViewMatrix());
			if (!VkIsAABBVisible(&rec.mesh->GetBoundingBox(), &mWV, &fov))
				continue;
		}

		// Select a renderer (pipeline) for a mesh
		//
		auto &pipe = g_VesselPipelines.Simplified;
		VkPipelineLayout layout = pipe.pipelineLayout;	// Pipeline layout

		//Bind scene constants
		VkDescriptorSet setScene = g_pSceneConstUBO->GetSet();
		vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, layout, VkMeshSets::Scene, 1, &setScene, 0, nullptr);

		//Bind mesh materials
		VkDescriptorSet setMat = rec.mesh->materialUBO->GetSet();
		vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, layout, VkMeshSets::Materials, 1, &setMat, 0, nullptr);

		//Bind local lights
		VkDescriptorSet setLoc = g_pLightsUBO->GetSet();
		vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, layout, VkMeshSets::Lights, 1, &setLoc, 0, nullptr);

		//Bind pipeline samplers
		VkDescriptorSet setSmp = pipe.setSampler;
		vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, layout, VkMeshSets::Samplers, 1, &setSmp, 0, nullptr);


		VkMeshPass cur_pass = VkMeshPass::None;
		const DWORD nGrp = rec.mesh->GetGroupCount();
		for (DWORD g = 0; g < nGrp; ++g) {
			const VkMesh::GroupRec *pGrp = rec.mesh->GetGroupRec(g);
			if (!pGrp)
				continue;
			const VkMesh::GroupRec &grp = *pGrp;
			if ((grp.UsrFlag & 0x2u) && (grp.MFDScreenId != 0x100u))
				continue;

			const bool bHUD = (grp.MFDScreenId == 0x100u);
			if (bHUD && !(bVC && internalPass))
				continue;

			VkSurfNative *tex = nullptr;
			bool bTextured = false;
			bool useWrap = true;
			
			if (grp.MFDScreenId != 0) {
				const SURFHANDLE hScreen = bHUD
					? gc->GetVCHUDSurface(&hudspec)
					: gc->GetMFDSurface(int(grp.MFDScreenId - 1));
				if (bHUD && !hScreen)
					continue;

				tex = hScreen ? reinterpret_cast<VkSurfNative *>(hScreen) : nullptr;
				bTextured = true;
				useWrap = false;
			}
			else {
				if (grp.TexIdx == 0 && grp.TexIdxEx[0] != 0)
					continue;
				tex = rec.mesh->GetTexture(grp.TexIdx);
				bTextured = (tex != nullptr && gc->IsValidSurface(tex) && tex->GetImageView() != VK_NULL_HANDLE);
				useWrap = true;
			}

			const bool bTranslucent = bHUD || rec.mesh->IsGroupTranslucent(g, bTextured ? tex : nullptr);
			if (bTranslucent != translucentStage)
				continue;

			VkMeshPass pass = VkMeshPass::Opaque;
			if (bHUD)
				pass = VkMeshPass::HudOverlay;
			else if (rec.mesh->IsGroupAdditive(g))
				pass = VkMeshPass::Additive;
			else if (bTranslucent)
				pass = VkMeshPass::Translucent;

			VkMatExt mat{};
			rec.mesh->GetGroupMaterial(g, mat);
			const float mtrlAlpha = (rec.mesh->IsMatAlphaEnabled() || !bTextured) ? mat.Diffuse.w : 1.0f;

			// Bind textures
			//
			if (!tex) tex = g_pDiff_Dummy;
			VkDescriptorSet texSet = tex->GetSet(pipe.loTexture);
			vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, layout, VkMeshSets::Textures, 1, &texSet, 0, nullptr);

			// Push constants
			//
			VkMeshDrawPC pc{};
			pc.mWorld = rec.mesh->GetGroupWorldMatrix(g, mWT);
			pc.matIdx = grp.MtrlIdx;
			pc.bTextured = bTextured;
			pc.fModMatAlpha = mtrlAlpha;
			pc.bFullyLit = (grp.UsrFlag & 0x04u) != 0;
			pc.bNoColor = (grp.UsrFlag & 0x10u) != 0;
			vkCmdPushConstants(cmd, layout, VK_SHADER_STAGE_FRAGMENT_BIT | VK_SHADER_STAGE_VERTEX_BIT, 0, sizeof(pc), &pc);

			// Bind pipeline
			//
			if (cur_pass != pass) {
				vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, pipe.variants[pass]);
				cur_pass = pass;
			}

			// Bind vertex/index buffers and Render...
			//
			rec.mesh->BindAndDrawGroup(cmd, g, frameIdx);
		}
	}

	return true;
}

bool VkVVessel::Render(VkCommandBuffer cmd)
{
	const bool op = RenderStage(cmd, false, false);
	const bool tr = RenderStage(cmd, false, true);
	return op || tr;
}

bool VkVVessel::RenderVC(VkCommandBuffer cmd)
{
	const bool op = RenderStage(cmd, true, false);
	const bool tr = RenderStage(cmd, true, true);
	return op || tr;
}
