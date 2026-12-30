// ==============================================================
// VkVStar.h
// Visual representation of a central star rendered as a billboard quad
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKVSTAR_H
#define __VKCLIENT_VKVSTAR_H

#include "VkVObject.h"
#include "VkSpherePatch.h"

namespace oapi { class VulkanClient; }
class VkSurfNative;

/**
 * \brief Visual object for a star (Sun), rendered as a camera-facing textured billboard.
 */
class VkVStar : public VkVObject {
public:
	VkVStar(OBJHANDLE _hObj, const VkScene *scene);
	~VkVStar() override = default;

	static void GlobalInit(oapi::VulkanClient *gc);
	static void GlobalExit(oapi::VulkanClient *gc);

	bool IsVisible() override;
	bool Update(bool bMainScene) override;
	void PrepareRender(VkCommandBuffer cmd, uint32_t frameIdx, bool internalPass) override;
	bool Render(VkCommandBuffer cmd) override;

private:
	static VkSurfNative *deftex;
	static VkGpuBuffer billboardVb;
	static VkGpuBuffer billboardIb;
	double maxdist = 0.0;
};

#endif // !__VKCLIENT_VKVSTAR_H
