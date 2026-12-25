// ==============================================================
// VkRingMgr.h
// Planetary ring system geometry & shader-driven renderer
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKRINGMGR_H
#define __VKCLIENT_VKRINGMGR_H

#include "Orbitersdk.h"
#include "VkAPI.h"
#include "VkMath.h"
#include "VkSpherePatch.h"
#include <array>
#include <memory>

class VkVPlanet;
class VkSurfNative;

namespace oapi {
class VulkanClient;
}

/**
 * \brief Manages geometry and textures for planetary ring systems
 * (`*_ring_<size>.dds` 1D LUT or legacy `*_ring.tex` multi-res DDS).
 */
class VkRingManager {
public:
	VkRingManager(VkVPlanet *vplanet, double innerRad, double outerRad);
	~VkRingManager();

	VkRingManager(const VkRingManager &) = delete;
	VkRingManager &operator=(const VkRingManager &) = delete;

	void SetMeshRes(uint32_t res) { rres = (res < kMaxMesh) ? res : (kMaxMesh - 1); }
	double InnerRad() const { return irad; }
	double OuterRad() const { return orad; }
	bool HasRing() const { return ringTech != 0; }

	void Prepare(VkCommandBuffer cmd);
	bool Render(VkCommandBuffer cmd, bool front);

private:
	static constexpr uint32_t kMaxMesh = 3;

	void LoadTextures();
	void BuildMeshes();

	VkVPlanet *vp = nullptr;
	double irad = 1.0;
	double orad = 2.0;
	uint32_t rres = kMaxMesh - 1;
	uint32_t ringTech = 0; // 0=none, 1=legacy *_ring.tex, 2=*_ring_<size>.dds

	std::array<std::unique_ptr<VkTileMesh>, kMaxMesh> meshes{};
	std::array<VkSurfNative *, kMaxMesh> tex1{};
	uint32_t nTex1 = 0;
	VkSurfNative *tex2 = nullptr;
	bool texturesLoaded = false;
	bool meshesBuilt = false;
};

#endif // !__VKCLIENT_VKRINGMGR_H
