// ==============================================================
// VkMeshMgr.h
// Persistent device mesh template cache
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKMESHMGR_H
#define __VKCLIENT_VKMESHMGR_H

#include "VkMesh.h"
#include <memory>
#include <unordered_map>

namespace oapi {
class VulkanClient;
}

/**
 * \brief Manages persistent device-specific mesh templates keyed by Orbiter MESHHANDLE.
 */
class VkMeshMgr {
public:
	explicit VkMeshMgr(oapi::VulkanClient *gclient);
	~VkMeshMgr();

	VkMeshMgr(const VkMeshMgr &) = delete;
	VkMeshMgr &operator=(const VkMeshMgr &) = delete;

	void DeleteAll();

	/**
	 * \brief Compile and store a persistent mesh template for hMesh.
	 * \return Index of first oversized group (> 1000m) for diagnostic parity, or -1 otherwise.
	 */
	int StoreMesh(MESHHANDLE hMesh, const char *name);

	const VkMesh *GetMesh(MESHHANDLE hMesh) const;
	std::unique_ptr<VkMesh> CreateInstance(MESHHANDLE hMesh);

	size_t GetTemplateCount() const { return templates.size(); }

private:
	oapi::VulkanClient *gc = nullptr;
	std::unordered_map<MESHHANDLE, std::unique_ptr<VkMesh>> templates;
};

#endif // !__VKCLIENT_VKMESHMGR_H
