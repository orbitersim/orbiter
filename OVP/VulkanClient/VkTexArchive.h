// ==============================================================
// VkTexArchive.h
// Legacy Orbiter multi-DDS .tex archive reader
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKTEXARCHIVE_H
#define __VKCLIENT_VKTEXARCHIVE_H

#include "Orbitersdk.h"
#include <cstddef>
#include <cstdint>
#include <string>
#include <vector>

class VkContext;
class VkSwapchain;
class VkSurfNative;

namespace oapi {
class VulkanClient;
}

/**
 * \brief Parses concatenated DDS tiles stored in legacy Orbiter `.tex` archives
 * (such as `Star.tex`, `Saturn.tex`, `Saturn_ring.tex`, `Venus_cloud.tex`).
 */
class VkTexArchive {
public:
	struct DdsSpan {
		size_t offset = 0;
		size_t size = 0;
	};

	VkTexArchive() = default;
	~VkTexArchive() = default;

	bool LoadFromFile(const char *fullPath, const char *logTag = "VkTexArchive");
	void Clear();

	bool Empty() const { return spans.empty(); }
	size_t Count() const { return spans.size(); }
	const std::string &SourcePath() const { return sourcePath; }
	const DdsSpan *GetSpan(size_t idx) const;

	VkSurfNative *CreateSurface(
		VkContext &ctx,
		VkSwapchain &swap,
		size_t idx,
		const char *debugName,
		DWORD surfFlags = 0) const;

	VkSurfNative *CreateManagedSurface(
		oapi::VulkanClient &gc,
		size_t idx,
		const char *debugName,
		DWORD surfFlags = 0) const;

	static bool ResolveTexPath(
		oapi::VulkanClient &client,
		const char *relPath,
		bool planetSearch,
		std::string &outFullPath);

private:
	std::string sourcePath;
	std::vector<uint8_t> archive;
	std::vector<DdsSpan> spans;
};

#endif // !__VKCLIENT_VKTEXARCHIVE_H
