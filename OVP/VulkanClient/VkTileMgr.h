// ==============================================================
// VkTileMgr.h
// Legacy v1 (.tex archive) planetary surface & cloud tile manager
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKTILEMGR_H
#define __VKCLIENT_VKTILEMGR_H

#include "Orbitersdk.h"
#include "VkAPI.h"
#include "VkMath.h"
#include "VkPlanetRenderer.h"
#include "VkSpherePatch.h"
#include "VkTexArchive.h"
#include <array>
#include <cstdint>
#include <memory>
#include <string>
#include <vector>

class VkVPlanet;
class VkSurfNative;

namespace oapi {
class VulkanClient;
}

/**
 * \brief Manages legacy v1 `.tex` multi-resolution spherical patch archives
 * (`Saturn.tex`, `Venus.tex`, `Venus_cloud.tex`, outer gas giants & moons).
 */
class VkTileManager {
public:
	static void GlobalInit(oapi::VulkanClient *gc);
	static void GlobalExit(oapi::VulkanClient *gc);

	VkTileManager(VkVPlanet *vplanet, OBJHANDLE hPlanet, int maxLevel, bool isCloudMgr);
	virtual ~VkTileManager();

	VkTileManager(const VkTileManager &) = delete;
	VkTileManager &operator=(const VkTileManager &) = delete;

	bool IsLoaded() const { return loaded && !tiles.empty(); }
	int MaxLevel() const { return maxbaselvl; }

	void Prepare(VkCommandBuffer cmd, double radScale, int patchres, double preRotLng = 0.0);
	void Render(
		VkCommandBuffer cmd,
		double radScale,
		int patchres,
		VkPlanetPass pass,
		float cloudAlpha = 1.0f,
		float cloudMicroMix = 0.0f,
		double preRotLng = 0.0);

protected:
	struct PatchTemplate {
		std::unique_ptr<VkTileMesh> mesh;
		VECTOR3 refLocal{ 0.0, 0.0, 0.0 };
		double latMin = 0.0;
		double latMax = 0.0;
		double dPhi = 0.0;
	};

	struct LegacyTile {
		VkSurfNative *tex = nullptr;
		VkSurfNative *ltex = nullptr;
		bool texTried = false;
		bool ltexTried = false;
	};

	static bool EnsureTemplatesBuilt(oapi::VulkanClient *gc);
	static void UploadTemplates(VkContext &ctx, VkSwapchain &swap);

	int EffectiveLevel(int patchres) const;
	void GatherLevel5PlusTiles(
		int rlvl,
		double radScale,
		double preRotLng,
		bool createAndTransition,
		VkCommandBuffer cmd,
		std::vector<size_t> *outIndices,
		std::vector<oapi::FMATRIX4> *outWorlds,
		std::vector<const PatchTemplate *> *outTpls,
		std::vector<int> *outNLon,
		std::vector<int> *outNBand);

	oapi::FMATRIX4 ComputeTileWorld(const PatchTemplate &tpl, const oapi::FMATRIX4 &mPatch, double radScale) const;
	void EnsureTileSurface(size_t tileIdx, VkCommandBuffer cmd);

	static std::array<std::vector<PatchTemplate>, 9> s_templates;
	static bool s_templatesBuilt;

	VkVPlanet *vp = nullptr;
	OBJHANDLE hObj = nullptr;
	oapi::VulkanClient *gc = nullptr;
	std::string objName;
	bool bCloud = false;
	bool loaded = false;
	int maxbaselvl = 0;

	VkTexArchive texArchive;
	VkTexArchive lmaskArchive;
	bool hasLMask = false;
	std::vector<LegacyTile> tiles;
};

/**
 * \brief Legacy v1 `.tex` surface manager (`TileFormat = 1`).
 */
class VkSurfManager : public VkTileManager {
public:
	VkSurfManager(VkVPlanet *vplanet, OBJHANDLE hPlanet, int maxLevel)
		: VkTileManager(vplanet, hPlanet, maxLevel, false)
	{
	}
};

/**
 * \brief Legacy v1 `.tex` cloud layer manager (`CloudFormat = 1`, e.g. Venus/Titan/Triton).
 */
class VkCloudManager : public VkTileManager {
public:
	VkCloudManager(VkVPlanet *vplanet, OBJHANDLE hPlanet, int maxLevel)
		: VkTileManager(vplanet, hPlanet, maxLevel, true)
	{
	}

	void SetMicroLevel(double lvl) { microLevel = float(std::clamp(lvl, 0.0, 1.0)); }
	float MicroLevel() const { return microLevel; }

private:
	float microLevel = 0.0f;
};

#endif // !__VKCLIENT_VKTILEMGR_H
