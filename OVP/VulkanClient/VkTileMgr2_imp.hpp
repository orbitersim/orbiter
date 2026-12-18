// ==============================================================
// VkTileMgr2_imp.hpp
// Template quadtree traversal implementation for VkTileManager2<T>
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKTILEMGR2_IMP_HPP
#define __VKCLIENT_VKTILEMGR2_IMP_HPP

#include "VkTileMgr2.h"
#include "VkConfig.h"
#include "VkScene.h"
#include "VkSwapchain.h"
#include "VulkanClient.h"
#include <algorithm>
#include <cmath>

template <class TileType>
VkTileManager2<TileType>::VkTileManager2(
	oapi::VulkanClient *gclient,
	OBJHANDLE hPlanet,
	const VkScene *scene,
	double objSize,
	int maxres,
	int gridres,
	VkVPlanet *vp)
	: VkTileManager2Base(gclient, hPlanet, scene, objSize, maxres, gridres, vp)
{
}

template <class TileType>
VkTileManager2<TileType>::~VkTileManager2()
{
	ShutdownManager();
}

template <class TileType>
void VkTileManager2<TileType>::ShutdownManager()
{
	if (loader)
		loader->WaitUntilIdle(this);

	for (int i = 0; i < 2; ++i) {
		if (tiletree[i]) {
			delete tiletree[i];
			tiletree[i] = nullptr;
		}
	}
	for (int i = 0; i < 3; ++i) {
		if (globtile[i]) {
			delete globtile[i];
			globtile[i] = nullptr;
		}
	}
}

template <class TileType>
void VkTileManager2<TileType>::InitRootTiles()
{
	for (int i = 0; i < 3; ++i) {
		if (!globtile[i]) {
			globtile[i] = new TileType(this, i - 3, 0, 0);
			LoadTileSync(globtile[i]);
		}
	}
	for (int i = 0; i < 2; ++i) {
		if (!tiletree[i]) {
			auto *rootTile = new TileType(this, 0, 0, i);
			tiletree[i] = new QuadTreeNode<TileType>(nullptr, rootTile);
			LoadTileSync(rootTile);
		}
	}
}

template <class TileType>
void VkTileManager2<TileType>::Unload(int lvl)
{
	if (loader)
		loader->WaitUntilIdle(this);
	for (int i = 0; i < 2; ++i) {
		if (tiletree[i])
			tiletree[i]->DelAbove(lvl);
	}
}

template <class TileType>
TileType *VkTileManager2<TileType>::GlobalTile(int lvl) const
{
	const int idx = lvl + 3;
	return (idx >= 0 && idx < 3) ? globtile[idx] : nullptr;
}

template <class TileType>
VkTile *VkTileManager2<TileType>::SearchTile(double lng, double lat, int maxlvl_lim, bool bOwntex) const
{
	static constexpr double kPi = 3.14159265358979323846;
	static constexpr double kPi2 = kPi * 2.0;
	while (lng < -kPi) lng += kPi2;
	while (lng >= kPi) lng -= kPi2;
	QuadTreeNode<TileType> *root = (lng < 0.0) ? tiletree[0] : tiletree[1];
	return SearchTileSub(root, lng, lat, maxlvl_lim, bOwntex);
}

template <class TileType>
VkTile *VkTileManager2<TileType>::SearchTileSub(QuadTreeNode<TileType> *node, double lng, double lat, int maxlvl_lim, bool bOwntex) const
{
	if (!node || !node->Entry())
		return nullptr;

	TileType *tile = node->Entry();
	if (tile->lvl < maxlvl_lim) {
		const double midlat = 0.5 * (tile->bnd.minlat + tile->bnd.maxlat);
		const double midlng = 0.5 * (tile->bnd.minlng + tile->bnd.maxlng);
		const int cidx = (lat < midlat ? 2 : 0) + (lng >= midlng ? 1 : 0);
		QuadTreeNode<TileType> *child = node->Child(cidx);
		if (child && child->Entry() && (child->Entry()->state & TILE_VALID)) {
			if (!bOwntex || child->Entry()->owntex) {
				if (VkTile *sub = SearchTileSub(child, lng, lat, maxlvl_lim, bOwntex))
					return sub;
			}
		}
	}
	return (tile->state & TILE_VALID) ? tile : nullptr;
}

template <class TileType>
void VkTileManager2<TileType>::SetRenderPrm(MATRIX4 &dwmat, double prerot, bool use_zbuf, const VkPlanetRenderPrm &rprm)
{
	VkTileManager2Base::SetRenderPrm(dwmat, prerot, use_zbuf, rprm);
}

template <class TileType>
void VkTileManager2<TileType>::LoadTileSync(TileType *tile)
{
	if (!tile || !gc)
		return;
	tile->LoadCpu();
	VkCommandBuffer cmd = gc->GetSwapchain() ? gc->GetSwapchain()->ActiveCommandBuffer() : VK_NULL_HANDLE;
	tile->UploadGpu(*gc, cmd);
	tile->state = VkTile::Inactive;
}

template <class TileType>
QuadTreeNode<TileType> *VkTileManager2<TileType>::FindNode(int lvl, int ilat, int ilng) const
{
	if (lvl < 0)
		return nullptr;

	const int nlng = 2 << lvl;
	if (ilng < 0)
		ilng += nlng;
	else if (ilng >= nlng)
		ilng -= nlng;

	const int nlat = 1 << lvl;
	if (ilat < 0 || ilat >= nlat)
		return nullptr;

	QuadTreeNode<TileType> *node = tiletree[(ilng >> lvl) & 1];
	for (int i = lvl - 1; i >= 0 && node && node->Entry(); --i) {
		if (node->Entry()->state == VkTile::ForRender)
			return node;
		if (node->Entry()->state == VkTile::Invisible)
			return nullptr;
		const int sublat = (ilat >> i) & 1;
		const int sublng = (ilng >> i) & 1;
		const int subidx = (sublat << 1) + sublng;
		QuadTreeNode<TileType> *child = node->Child(subidx);
		if (child && child->Entry() && (child->Entry()->state & TILE_ACTIVE))
			node = child;
		else
			break;
	}
	return node;
}

template <class TileType>
QuadTreeNode<TileType> *VkTileManager2<TileType>::LoadChildNode(QuadTreeNode<TileType> *node, int idx)
{
	if (!node || !node->Entry())
		return nullptr;

	TileType *parentTile = node->Entry();
	const int lvl = parentTile->lvl + 1;
	const int ilat = (parentTile->ilat << 1) + (idx >> 1);
	const int ilng = (parentTile->ilng << 1) + (idx & 1);

	auto *childTile = new TileType(this, lvl, ilat, ilng);
	QuadTreeNode<TileType> *childNode = node->AddChild(idx, childTile);

	const bool preload = g_vkConfig && (g_vkConfig->PlanetPreloadMode != 0);
	if (preload || !loader)
		LoadTileSync(childTile);
	else
		loader->LoadTileAsync(childTile);

	return childNode;
}

template <class TileType>
void VkTileManager2<TileType>::ProcessNode(QuadTreeNode<TileType> *node)
{
	if (!node || !node->Entry() || !scn)
		return;

	static constexpr double kPi05 = 1.57079632679489661923;
	static constexpr double kResScale = 1.1;

	TileType *tile = node->Entry();
	const int lvl = tile->lvl;
	const int ilng = tile->ilng;
	const int ilat = tile->ilat;
	const int nlng = 2 << lvl;
	const int nlat = 1 << lvl;
	bool bStepDown = true;

	double bias = 4.0 + (g_vkConfig ? g_vkConfig->LODBias : 0.0);
	if (ilat < nlat / 6 || ilat >= nlat - nlat / 6) {
		bias -= 1.0;
		if (ilat < nlat / 12 || ilat >= nlat - nlat / 12)
			bias -= 1.0;
	}

	tile->dmWorld = WorldMatrix(ilng, nlng, ilat, nlat);
	tile->mWorld.m11 = float(tile->dmWorld.m11); tile->mWorld.m12 = float(tile->dmWorld.m12); tile->mWorld.m13 = float(tile->dmWorld.m13); tile->mWorld.m14 = float(tile->dmWorld.m14);
	tile->mWorld.m21 = float(tile->dmWorld.m21); tile->mWorld.m22 = float(tile->dmWorld.m22); tile->mWorld.m23 = float(tile->dmWorld.m23); tile->mWorld.m24 = float(tile->dmWorld.m24);
	tile->mWorld.m31 = float(tile->dmWorld.m31); tile->mWorld.m32 = float(tile->dmWorld.m32); tile->mWorld.m33 = float(tile->dmWorld.m33); tile->mWorld.m34 = float(tile->dmWorld.m34);
	tile->mWorld.m41 = float(tile->dmWorld.m41); tile->mWorld.m42 = float(tile->dmWorld.m42); tile->mWorld.m43 = float(tile->dmWorld.m43); tile->mWorld.m44 = float(tile->dmWorld.m44);

	if (bFreeze) {
		for (int i = 0; i < 4; ++i) {
			if (auto *child = node->Child(i))
				ProcessNode(child);
		}
		return;
	}

	tile->state = VkTile::ForRender;
	tile->edgeok = false;

	const double rad0 = std::sqrt(2.0) * kPi05;
	const double rad = rad0 / double(nlat);
	const double dp = (std::max)(-1.0, (std::min)(1.0, dotp(prm.cdir, tile->cnt)));
	const double alpha = std::acos(dp);
	const double adist = alpha - rad;
	if (adist >= prm.viewap) {
		if (lvl == 0) {
			bStepDown = false;
		} else {
			if (scn->GetRenderPass() == RENDERPASS_MAINSCENE)
				node->DelChildren();
			tile->state = VkTile::Invisible;
			return;
		}
	}

	const MATRIX4 transform = mul(tile->dmWorld, prm.dviewproj);
	if (!tile->InView(transform)) {
		if (lvl == 0)
			bStepDown = false;
		else
			tile->state = VkTile::Invisible;
	}

	if (bStepDown) {
		double tdist = 0.0;
		const double erad = 1.0 + tile->GetMaxElev() / (std::max)(1.0, obj_size);
		if (adist < 0.0) {
			tdist = (std::max)(0.0, prm.cdist - erad);
		} else {
			const double h = erad * std::sin(adist);
			const double a = prm.cdist - erad * std::cos(adist);
			const double x = a * a + h * h;
			tdist = (x > 0.0) ? std::sqrt(x) : 0.0;
		}

		bias -= 2.0 * std::sqrt((std::max)(0.0, adist) / (std::max)(1e-6, prm.viewap));
		const int maxlvlLim = prm.rprm ? (std::min)(maxlvl, prm.rprm->maxlvl) : maxlvl;

		double maxtiles = 1200.0;
		if (g_vkConfig) {
			if (g_vkConfig->MaxTiles == 0) maxtiles = 600.0;
			else if (g_vkConfig->MaxTiles == 2) maxtiles = 2400.0;
		}
		const double tc = double(tilesLoaded - int(maxtiles * 0.75)) / 500.0;
		const double fc = (tc < 0.0) ? 1.0 : (1.0 + tc * tc);

		const double apr = tdist * fc * (std::max)(0.12, scn->GetTanAp()) * resolutionScale;
		const int tgtres = (apr < 1e-6) ? maxlvlLim : (std::max)(0, (std::min)(maxlvlLim, int(bias - std::log(apr) * kResScale)));
		bStepDown = (lvl < tgtres);
		tile->tgtscale = std::pow(2.0f, float(tgtres - lvl));
	}

	if (scn->GetRenderPass() == RENDERPASS_MAINSCENE) {
		if (!bStepDown) {
			if (tile->IsElevated()) ++elvstat.Elev;
			else ++elvstat.Sphe;

			if (elevMode == eVkElevMode::ForcedElevated && !tile->IsElevated()) {
				if (elevModeLvl == 0)
					elevModeLvl = lvl + 1;
				bStepDown = (elevModeLvl >= lvl);
			}
		}
	}

	if (bStepDown) {
		bool subComplete = true;
		for (int idx = 0; idx < 4; ++idx) {
			QuadTreeNode<TileType> *child = node->Child(idx);
			if (!child)
				child = LoadChildNode(node, idx);
			else if (child->Entry()->state == VkTile::Invalid && loader)
				loader->LoadTileAsync(child->Entry());

			const VkTile::TileState st = child->Entry()->state;
			if (!(st & TILE_VALID))
				subComplete = false;
		}
		if (subComplete) {
			tile->state = VkTile::Active;
			for (int i = 0; i < 4; ++i)
				ProcessNode(node->Child(i));
			return;
		}
	} else {
		bool bDelete = true;
		const double now = oapiGetSysTime();
		for (int idx = 0; idx < 4; ++idx) {
			QuadTreeNode<TileType> *child = node->Child(idx);
			const double used = child ? child->Entry()->last_used : 0.0;
			if (child && ((used < 1.0) || ((used + 1.0) > now))) {
				bDelete = false;
				break;
			}
		}
		if (bDelete)
			node->DelChildren();
	}
}

template <class TileType>
void VkTileManager2<TileType>::MatchEdgesNode(QuadTreeNode<TileType> *node)
{
	if (!node || !node->Entry() || !scn)
		return;

	TileType *tile = node->Entry();
	if (tile->state == VkTile::ForRender) {
		if (scn->GetRenderPass() == RENDERPASS_MAINSCENE)
			tile->MatchEdges();
	} else if (tile->state == VkTile::Active) {
		for (int i = 0; i < 4; ++i) {
			if (QuadTreeNode<TileType> *child = node->Child(i)) {
				if (child->Entry() && (child->Entry()->state & TILE_ACTIVE))
					MatchEdgesNode(child);
			}
		}
	}
}

template <class TileType>
void VkTileManager2<TileType>::RenderNode(VkCommandBuffer cmd, QuadTreeNode<TileType> *node)
{
	if (!node || !node->Entry() || !scn)
		return;

	TileType *tile = node->Entry();
	if (bFreeze && bFreezeRenderAll && tile->lvl >= 4 && tile->state == VkTile::Invisible) {
		tile->StepIn();
		tile->Render(cmd);
		if (tile->mesh && gc)
			tile->mesh->lastDrawnFrame = gc->GetFrameCounter();
		return;
	}

	tile->last_used = oapiGetSysTime();

	if (tile->state == VkTile::ForRender) {
		tile->StepIn();
		tile->Render(cmd);
		if (tile->mesh && gc)
			tile->mesh->lastDrawnFrame = gc->GetFrameCounter();
	} else if (tile->state == VkTile::Active) {
		tile->StepIn();
		for (int i = 0; i < 4; ++i) {
			if (QuadTreeNode<TileType> *child = node->Child(i)) {
				if (child->Entry() && (child->Entry()->state & TILE_ACTIVE))
					RenderNode(cmd, child);
			}
		}
	}
}

template <class TileType>
void VkTileManager2<TileType>::Prepare(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm)
{
	FlushUploads(cmd, 8);
	SetRenderPrm(dwmat, GetPreRotation(rprm), use_zbuf, rprm);

	prevstat = elvstat;
	elvstat.Elev = 0;
	elvstat.Sphe = 0;

	if (scn && scn->GetRenderPass() == RENDERPASS_MAINSCENE) {
		elevModeLvl = 0;
		if (tiletree[0] && tiletree[0]->Entry() && tiletree[0]->Entry()->GetElevationMode() == eVkElevMode::ForcedElevated)
			elevMode = eVkElevMode::ForcedElevated;
	}

	for (int i = 0; i < 2; ++i) {
		if (tiletree[i]) {
			ProcessNode(tiletree[i]);
			MatchEdgesNode(tiletree[i]);
		}
	}
}

template <class TileType>
void VkTileManager2<TileType>::Render(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm)
{
	(void)dwmat;
	(void)use_zbuf;
	(void)rprm;

	for (int i = 0; i < 2; ++i) {
		if (tiletree[i])
			RenderNode(cmd, tiletree[i]);
	}
}

template <class TileType>
void VkTileManager2<TileType>::RenderNodeLabels(QuadTreeNode<TileType> *node, VkPad *skp, oapi::Font **labelfont, int *fontidx)
{
	if (!node || !node->Entry())
		return;
	TileType *tile = node->Entry();
	if (tile->state == VkTile::ForRender || tile->state == VkTile::Active) {
		tile->RenderLabels(skp, labelfont, fontidx);
		if (tile->state == VkTile::Active) {
			for (int i = 0; i < 4; ++i) {
				if (QuadTreeNode<TileType> *child = node->Child(i)) {
					if (child->Entry() && (child->Entry()->state & TILE_ACTIVE))
						RenderNodeLabels(child, skp, labelfont, fontidx);
				}
			}
		}
	}
}

template <class TileType>
void VkTileManager2<TileType>::RenderLabels(VkPad *skp, oapi::Font **labelfont, int *fontidx)
{
	for (int i = 0; i < 2; ++i) {
		if (tiletree[i])
			RenderNodeLabels(tiletree[i], skp, labelfont, fontidx);
	}
}

template <class TileType>
void VkTileManager2<TileType>::SetSubtreeLabels(QuadTreeNode<TileType> *node, bool activate)
{
	if (!node || !node->Entry())
		return;
	node->Entry()->EnableLabels(activate);
	if (activate) {
		for (int i = 0; i < 4; ++i) {
			if (node->Child(i))
				SetSubtreeLabels(node->Child(i), true);
		}
	}
}

template <class TileType>
void VkTileManager2<TileType>::CreateLabels()
{
	for (int i = 0; i < 2; ++i) {
		if (tiletree[i])
			SetSubtreeLabels(tiletree[i], true);
	}
}

template <class TileType>
void VkTileManager2<TileType>::DeleteLabels()
{
	for (int i = 0; i < 2; ++i) {
		if (tiletree[i])
			SetSubtreeLabels(tiletree[i], false);
	}
}

template <class TileType>
int VkTileManager2<TileType>::Coverage(
	double latmin,
	double latmax,
	double lngmin,
	double lngmax,
	int maxlvl_lim,
	const TileType **tbuf,
	int nt) const
{
	int nfound = 0;
	for (int i = 0; i < 2; ++i) {
		if (tiletree[i])
			CheckCoverage(tiletree[i], latmin, latmax, lngmin, lngmax, maxlvl_lim, tbuf, nt, &nfound);
	}
	return nfound;
}

template <class TileType>
void VkTileManager2<TileType>::CheckCoverage(
	const QuadTreeNode<TileType> *node,
	double latmin,
	double latmax,
	double lngmin,
	double lngmax,
	int maxlvl_lim,
	const TileType **tbuf,
	int nt,
	int *nfound) const
{
	if (*nfound >= nt || !node || !node->Entry())
		return;

	const TileType *tile = node->Entry();
	double tlatmin = 0.0, tlatmax = 0.0, tlngmin = 0.0, tlngmax = 0.0;
	tile->Extents(&tlatmin, &tlatmax, &tlngmin, &tlngmax);
	if (latmin >= tlatmax || latmax <= tlatmin || lngmin >= tlngmax || lngmax <= tlngmin)
		return;

	bool checkChildren = (tile->lvl < maxlvl_lim);
	if (checkChildren) {
		for (int i = 0; i < 4; ++i) {
			if (!node->Child(i) || !node->Child(i)->Entry() || !(node->Child(i)->Entry()->state & TILE_VALID)) {
				checkChildren = false;
				break;
			}
		}
	}

	if (checkChildren) {
		for (int i = 0; i < 4; ++i)
			CheckCoverage(node->Child(i), latmin, latmax, lngmin, lngmax, maxlvl_lim, tbuf, nt, nfound);
	} else {
		tbuf[(*nfound)++] = tile;
	}
}

#endif // !__VKCLIENT_VKTILEMGR2_IMP_HPP
