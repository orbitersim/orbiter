// ==============================================================
// VkRunwayLights.h
// Runway approach/edge/centerline/PAPI/VASI & taxiway beacon arrays
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKRUNWAYLIGHTS_H
#define __VKCLIENT_VKRUNWAYLIGHTS_H

#include "VkAPI.h"
#include "VkBeaconArray.h"
#include "VkMath.h"
#include <array>
#include <cstdint>
#include <memory>
#include <vector>

namespace oapi {
class VulkanClient;
}
class VkScene;
class VkVBase;
class VkVPlanet;

/**
 * \brief Runway approach, threshold, edge, centerline, PAPI, and VASI light arrays.
 */
class VkRunwayLights {
public:
	VkRunwayLights(oapi::VulkanClient *gclient, const VkVBase *base, const VkScene *scn);
	~VkRunwayLights() = default;

	static void CreateRunwayLights(
		oapi::VulkanClient *gclient,
		const VkVBase *base,
		const VkScene *scn,
		const char *filename,
		std::vector<std::unique_ptr<VkRunwayLights>> &out);

	void SetCategory(int cat);
	void SetSingleEnded(bool singleEnded);
	void SetEnd1(const VECTOR3 &pos);
	void SetEnd2(const VECTOR3 &pos);
	void SetWidth(double w);
	void SetTouchZoneDisplacement(double disp);
	void SetTouchZoneDisplacement2(double disp);
	void SetTouchZoneLength(double len);
	void SetDecisionDist(double dist);
	void SetApproachStart(double dist);
	void AddPAPI(const VECTOR3 &pos, float disp, DWORD end);
	void AddVASI(const VECTOR3 &pos, DWORD end);

	void Init();
	void Update(VkVPlanet *vP);
	void Render(
		VkCommandBuffer cmd,
		const oapi::FMATRIX4 &mWorld,
		bool night,
		const oapi::FVECTOR3 &transmission);

private:
	std::unique_ptr<VkBeaconArray> BuildLights(const VECTOR3 &start, const VECTOR3 &end, double disp);
	std::unique_ptr<VkBeaconArray> BuildPAPI(const VECTOR3 &start, const VECTOR3 &end, DWORD idx);
	std::unique_ptr<VkBeaconArray> BuildVASI(const VECTOR3 &start, const VECTOR3 &end, DWORD idx);
	void SetPAPIColors(VkBeaconArray *pPAPI, const oapi::FMATRIX4 &mWorld, size_t idx);

	oapi::VulkanClient *gc = nullptr;
	const VkVBase *vB = nullptr;
	const VkScene *scene = nullptr;
	OBJHANDLE hObj = nullptr;

	VECTOR3 end1{ 0.0, 0.0, 0.0 };
	VECTOR3 end2{ 0.0, 0.0, 0.0 };
	double width = 50.0;
	double td_disp = 0.0;
	double td_disp2 = 0.0;
	double td_length = 600.0;
	double apr_start = 900.0;
	double apr_length = 257.0;
	int iCategory = 0;
	bool bSingleEnded = false;
	bool bDisp2 = false;

	struct PapiDesc {
		VECTOR3 pos{ 0.0, 0.0, 0.0 };
		float disp = 0.0f;
		DWORD end = 0;
		std::unique_ptr<VkBeaconArray> beacons;
	};
	struct VasiDesc {
		VECTOR3 pos{ 0.0, 0.0, 0.0 };
		DWORD end = 0;
		std::unique_ptr<VkBeaconArray> beacons;
	};

	std::array<PapiDesc, 12> papis{};
	DWORD nPAPI = 0;
	std::array<VasiDesc, 2> vasis{};
	DWORD nVASI = 0;

	std::unique_ptr<VkBeaconArray> beacons1;
	std::unique_ptr<VkBeaconArray> beacons2;
	float currentTime = 0.0f;
};

/**
 * \brief Omnidirectional BEACONARRAY taxiway/pad light strings defined in base configs.
 */
class VkTaxiLights {
public:
	VkTaxiLights(oapi::VulkanClient *gclient, OBJHANDLE handle, const VkScene *scn);
	~VkTaxiLights() = default;

	static void CreateTaxiLights(
		oapi::VulkanClient *gclient,
		OBJHANDLE base,
		const VkScene *scn,
		const char *filename,
		std::vector<std::unique_ptr<VkTaxiLights>> &out);

	void SetEnd1(const VECTOR3 &pos) { end1 = pos; }
	void SetEnd2(const VECTOR3 &pos) { end2 = pos; }
	void SetSize(double s) { size = s; }
	void SetCount(int c) { count = std::max(1, c); }
	void SetColor(const VECTOR3 &clr) { color = clr; }

	void Init();
	void Render(
		VkCommandBuffer cmd,
		const oapi::FMATRIX4 &mWorld,
		bool night,
		const oapi::FVECTOR3 &transmission);

private:
	oapi::VulkanClient *gc = nullptr;
	const VkScene *scene = nullptr;
	OBJHANDLE hObj = nullptr;
	VECTOR3 end1{ 0.0, 0.0, 0.0 };
	VECTOR3 end2{ 0.0, 0.0, 0.0 };
	VECTOR3 color{ 1.0, 1.0, 1.0 };
	double size = 1.0;
	int count = 10;
	std::unique_ptr<VkBeaconArray> beacons;
};

#endif // !__VKCLIENT_VKRUNWAYLIGHTS_H
