// ==============================================================
// VkVPlanet.h
// Visual representation of a planetary body in Vulkan 1.3
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKVPLANET_H
#define __VKCLIENT_VKVPLANET_H

#include "VkVObject.h"
#include "VkPlanetRenderer.h"
#include "VkTileMgr2.h"
#include "VkSpherePatch.h"
#include <array>
#include <cstdint>
#include <memory>
#include <vector>

class VkSurfManager2;
class VkCloudManager2;
class VkSurfManager;
class VkCloudManager;
class VkRingManager;
class VkVBase;
class VkSurfNative;
class VkPad;

/**
 * \brief Visual representation of a planet or moon supporting v2 quadtree and v1 .tex
 * surface/cloud engines, planetary rings, microtextures, surface bases, and distant billboard fallback.
 */
class VkVPlanet : public VkVObject {
	friend class VkVBase;

public:
	VkVPlanet(OBJHANDLE _hObj, const VkScene *scene);
	~VkVPlanet() override;

	static void GlobalInit(oapi::VulkanClient *gc);
	static void GlobalExit(oapi::VulkanClient *gc);

	void Activate(bool isactive) override;
	void ReOrigin(VECTOR3 global_pos) override;
	bool Update(bool bMainScene) override;
	void UpdateBoundingBox() override;
	void CheckResolution() override;
	bool GetMinMaxDistance(float *zmin, float *zmax, float *dmin) override;
	void PrepareRender(VkCommandBuffer cmd, uint32_t frameIdx, bool internalPass) override;
	bool Render(VkCommandBuffer cmd) override;
	void RenderDot(VkCommandBuffer cmd) override;

	DWORD GetBaseCount() const { return DWORD(vbase.size()); }
	VkVBase *GetBaseByIndex(DWORD idx) const { return (idx < vbase.size()) ? vbase[idx].get() : nullptr; }
	VkVBase *GetBaseByHandle(OBJHANDLE hBase) const;
	int GetTileVer() const { return tilever; }

	bool GetElevation(double lng, double lat, double *outElev) const;

	bool LabelsActive() const { return bLabelsActive; }
	void ActivateLabels(bool activate);
	void RenderLabels(VkPad *skp, oapi::Font **labelfont, int *fontidx);

	VkSurfManager2 *SurfMgr2() const { return surfmgr2.get(); }
	VkCloudManager2 *CloudMgr2() const { return cloudmgr2.get(); }
	VkSurfManager *SurfMgr() const { return surfmgr.get(); }
	VkCloudManager *CloudMgr() const { return cloudmgr.get(); }
	VkRingManager *RingMgr() const { return ringmgr.get(); }

	const VkPlanetDrawUBO &FrameUBO() const { return frameUBO; }
	bool HasTextures() const { return bHasTextures; }
	bool IsUseZBuf() const { return bUseZBuf; }
	bool IsSpherical() const { return bSpherical; }
	bool ShouldRenderDot() const { return renderpix; }
	double GetTileBBExcess() const { return rprm.horizon_minrad > 0.0 ? tilebbExcess : 0.0; }

	bool HasMicroTextures() const;
	bool HasMicroNormals() const { return microCfg.bNormals; }
	int MicroBlendMode() const;
	VkImageView MicroView(int lvl) const;
	double MicroRepeats(int lvl) const;

	static VkImageView CloudMicroView();
	static VkImageView CloudMicroNormView();

private:
	struct MicroTexLayer {
		VkSurfNative *tex = nullptr;
		uint32_t width = 0;
		double res = 1.0;
	};
	struct MicroTexConfig {
		std::array<MicroTexLayer, 3> levels{};
		bool bNormals = false;
		bool bEnabled = false;
	};

	static void ParseMicroTexturesFile(oapi::VulkanClient *gc);

	void ParsePlanetConfig(const char *fname);
	void LoadAtmoConfig();
	void LoadMicroTextures();
	void RenderBaseSurfaces(VkCommandBuffer cmd);
	void RenderBaseStructures(VkCommandBuffer cmd);

	static VkSurfNative *dotTex;
	static VkGpuBuffer dotVb;
	static VkGpuBuffer dotIb;
	static VkSurfNative *cloudMicroTex;
	static VkSurfNative *cloudMicroNorm;

	std::unique_ptr<VkSurfManager2> surfmgr2;
	std::unique_ptr<VkCloudManager2> cloudmgr2;
	std::unique_ptr<VkSurfManager> surfmgr;
	std::unique_ptr<VkCloudManager> cloudmgr;
	std::unique_ptr<VkRingManager> ringmgr;
	std::vector<std::unique_ptr<VkVBase>> vbase;

	MicroTexConfig microCfg{};
	double cloudMicroAlt0 = 0.0;
	double cloudMicroAlt1 = 0.0;

	VkPlanetRenderPrm rprm{};
	VkPlanetDrawUBO frameUBO{};

	double minelev = 0.0;
	double maxelev = 0.0;
	double tilebbExcess = 0.0;
	double threshold = 1e16;
	double atmoVisualAlt = 90e3;
	oapi::FVECTOR3 atmoTint{ 0.45f, 0.70f, 1.0f };
	oapi::FVECTOR3 horizonTint{ 0.85f, 0.48f, 0.25f };
	float trGamma = 1.0f;
	float trExpo = 1.0f;
	int tilever = 2;
	int patchres = 0;
	DWORD physicsPatchRes = 8;
	DWORD maxPatchRes = 12;

	bool bAtm = false;
	bool bHasTextures = true;
	bool renderpix = false;
	bool bUseZBuf = true;
	bool bSpherical = false;
	bool bLabelsActive = false;
};

#endif // !__VKCLIENT_VKVPLANET_H
