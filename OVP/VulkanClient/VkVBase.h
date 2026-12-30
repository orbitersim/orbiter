// ==============================================================
// VkVBase.h
// Visual representation of a surface base
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKVBASE_H
#define __VKCLIENT_VKVBASE_H

#include "VkVObject.h"
#include "VkMesh.h"
#include "VkScene.h"
#include "VkVPlanet.h"
#include <memory>
#include <vector>

class VkRunwayLights;
class VkTaxiLights;

/**
 * \brief Visual representation of an Orbiter surface base (tiles, under-shadow
 * aprons/markings, above-shadow 3D structures, colliders, and runway/taxi lights).
 */
class VkVBase : public VkVObject {
	friend class VkVPlanet;

public:
	VkVBase(OBJHANDLE _hObj, const VkScene *scene, VkVPlanet *_vP = nullptr);
	~VkVBase() override;

	bool GetMinMaxDistance(float *zmin, float *zmax, float *dmin) override;
	void UpdateBoundingBox() override;
	DWORD GetMeshCount() override;
	bool Update(bool bMainScene) override;
	void PrepareRender(VkCommandBuffer cmd, uint32_t frameIdx, bool internalPass) override;

	double GetElevation() const;
	VkVPlanet *GetPlanet() const { return vP; }
	const SurftileSpec *GetTileDesc() const { return tspec; }

	/**
	 * \brief Convert from base-local coordinates to time-invariant planet-local coordinates.
	 */
	VECTOR3 ToLocal(const VECTOR3 &pos, double *lngOut = nullptr, double *latOut = nullptr) const;

	/**
	 * \brief Convert from planet-local coordinates to base-local coordinates.
	 */
	VECTOR3 FromLocal(const VECTOR3 &pos) const;

	void RenderRunwayLights(VkCommandBuffer cmd);
	bool RenderSurface(VkCommandBuffer cmd);
	bool RenderStructures(VkCommandBuffer cmd);
	void RenderColliders(VkCommandBuffer cmd);

private:
	void CreateRunwayLights();
	void CreateTaxiLights();
	void TransitionMeshTextures(VkCommandBuffer cmd, const VkMesh *mesh) const;

	double Tchk = 0.0;
	double csun_lights = 0.173648;
	DWORD ntile = 0;
	const SurftileSpec *tspec = nullptr;

	std::unique_ptr<VkMesh> tilemesh;
	std::vector<std::unique_ptr<VkMesh>> structure_bs;
	std::vector<std::unique_ptr<VkMesh>> structure_as;
	std::vector<std::unique_ptr<VkMesh>> structure_col;

	std::vector<std::unique_ptr<VkRunwayLights>> runwayLights;
	std::vector<std::unique_ptr<VkTaxiLights>> taxiLights;

	VkSun baseSun{};
	bool lights = false;
	bool lightsInitialized = false;
	VkVPlanet *vP = nullptr;
	VECTOR3 vLocalPos{ 0.0, 0.0, 0.0 };
	MATRIX3 mGlobalRot{};
};

#endif // !__VKCLIENT_VKVBASE_H
