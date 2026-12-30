// ==============================================================
// VkBeaconArray.h
// Terrain-conforming & animated point-sprite beacon arrays
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKBEACONARRAY_H
#define __VKCLIENT_VKBEACONARRAY_H

#include "VkAPI.h"
#include "VkMath.h"
#include "VkSpherePatch.h"
#include "VkSwapchain.h"
#include "VkVertex.h"
#include <array>
#include <cstdint>
#include <vector>

namespace oapi {
class VulkanClient;
}
class VkScene;
class VkVBase;
class VkVPlanet;
class VkSurfNative;

struct VkBeaconArrayEntry {
	VECTOR3 pos{ 0.0, 0.0, 0.0 };  ///< Local base coordinates [m]
	VECTOR3 dir{ 0.0, 1.0, 0.0 };  ///< Emission direction in local coordinates
	uint32_t col = 0xFFFFFFFFu;    ///< Packed ARGB color (0xAARRGGBB)
	float size = 4.0f;             ///< Apparent size scale
	float angle = 120.0f;          ///< Full cone visibility angle [deg]
	float lon = -1.0f;             ///< Strobe phase start [0..1] (<0 = continuous)
	float loff = 2.0f;             ///< Strobe phase end [0..1]
	float bright = 1.0f;           ///< Brightness multiplier
	float fall = 0.5f;             ///< Cone angular falloff exponent
};

/**
 * \brief Dynamic GPU point-sprite array used by runway lights, PAPI/VASI,
 * and base taxiway beacon arrays.
 */
class VkBeaconArray {
public:
	VkBeaconArray(
		oapi::VulkanClient *gclient,
		const VkBeaconArrayEntry *entries,
		uint32_t nEntries,
		const VkVBase *base = nullptr);
	~VkBeaconArray();

	VkBeaconArray(const VkBeaconArray &) = delete;
	VkBeaconArray &operator=(const VkBeaconArray &) = delete;

	static void GlobalInit(oapi::VulkanClient *gclient);
	static void GlobalExit(oapi::VulkanClient *gclient);
	static void EnsureShaderRead(VkCommandBuffer cmd, const oapi::VulkanClient *gclient);

	/**
	 * \brief Incrementally snap up to nCount beacons to planetary terrain elevation.
	 */
	void Update(uint32_t nCount, VkVPlanet *vP);

	/**
	 * \brief Mutable CPU access to the beacon vertex list (marks all frame buffers dirty).
	 */
	VkBAVertex *LockVertices();
	void UnlockVertices();

	uint32_t Count() const { return static_cast<uint32_t>(vertices.size()); }

	/**
	 * \brief Render the beacon array in local base coordinates.
	 */
	void Render(
		VkCommandBuffer cmd,
		const VkScene *scn,
		const oapi::FMATRIX4 &mWorld,
		float timePhase = 0.5f,
		const oapi::FVECTOR3 &transmission = oapi::FVECTOR3(1.0f, 1.0f, 1.0f));

private:
	struct BeaconPos {
		VECTOR3 vLoc{ 0.0, 0.0, 0.0 }; ///< Unit vector from planet center in planet local frame
		double lng = 0.0;
		double lat = 0.0;
	};

	oapi::VulkanClient *gc = nullptr;
	const VkVBase *vB = nullptr;
	std::vector<VkBAVertex> vertices;
	std::vector<BeaconPos> beaconPos;
	std::array<VkGpuBuffer, VkSwapchain::kMaxFramesInFlight> frameVbs{};
	uint32_t dirtyMask = 0;
	uint32_t cursorIdx = 0;

	static VkSurfNative *s_rwyLightTex;
};

#endif // !__VKCLIENT_VKBEACONARRAY_H
