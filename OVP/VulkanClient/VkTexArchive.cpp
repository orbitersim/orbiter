// ==============================================================
// VkTexArchive.cpp
// Legacy Orbiter multi-DDS .tex archive reader
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkTexArchive.h"
#include "VkContext.h"
#include "VkSwapchain.h"
#include "VkSurface.h"
#include "VkLog.h"
#include "VulkanClient.h"
#include <cctype>
#include <fstream>

namespace {

bool EndsWithTexIgnoreCase(const std::string &s)
{
	if (s.size() < 4)
		return false;
	const size_t n = s.size();
	return std::tolower(static_cast<unsigned char>(s[n - 4])) == '.' &&
	       std::tolower(static_cast<unsigned char>(s[n - 3])) == 't' &&
	       std::tolower(static_cast<unsigned char>(s[n - 2])) == 'e' &&
	       std::tolower(static_cast<unsigned char>(s[n - 1])) == 'x';
}

bool TryResolvePath(
	oapi::VulkanClient &client,
	const char *candidate,
	bool planetSearch,
	std::string &outFullPath)
{
	char fullBuf[MAX_PATH]{};
	const bool found = planetSearch
		? client.PlanetTexturePath(candidate, fullBuf)
		: client.TexturePath(candidate, fullBuf);
	if (!found || !fullBuf[0])
		return false;

	std::ifstream probe(fullBuf, std::ios::binary);
	if (!probe.is_open())
		return false;

	outFullPath = fullBuf;
	return true;
}

} // namespace

void VkTexArchive::Clear()
{
	sourcePath.clear();
	std::vector<uint8_t>().swap(archive);
	std::vector<DdsSpan>().swap(spans);
}

bool VkTexArchive::ResolveTexPath(
	oapi::VulkanClient &client,
	const char *relPath,
	bool planetSearch,
	std::string &outFullPath)
{
	outFullPath.clear();
	if (!relPath || !relPath[0])
		return false;

	const std::string base(relPath);
	if (!EndsWithTexIgnoreCase(base)) {
		const std::string withTex = base + ".tex";
		if (TryResolvePath(client, withTex.c_str(), planetSearch, outFullPath))
			return true;
	}
	return TryResolvePath(client, base.c_str(), planetSearch, outFullPath);
}

bool VkTexArchive::LoadFromFile(const char *fullPath, const char *logTag)
{
	Clear();
	if (!fullPath || !fullPath[0])
		return false;

	const char *tag = (logTag && logTag[0]) ? logTag : "VkTexArchive";
	std::ifstream file(fullPath, std::ios::binary | std::ios::ate);
	if (!file.is_open()) {
		VkLogErr("%s: failed to open '%s'", tag, fullPath);
		return false;
	}

	const std::streamoff fileLen = file.tellg();
	if (fileLen <= 0) {
		VkLogWarn("%s: empty archive '%s'", tag, fullPath);
		return false;
	}

	archive.resize(static_cast<size_t>(fileLen));
	file.seekg(0, std::ios::beg);
	if (!file.read(reinterpret_cast<char *>(archive.data()), fileLen)) {
		VkLogErr("%s: failed to read '%s'", tag, fullPath);
		Clear();
		return false;
	}

	size_t cursor = 0;
	while (cursor + 128 <= archive.size()) {
		size_t ddsSize = 0;
		if (!VkSurfNative::ComputeDdsByteSize(archive.data() + cursor, archive.size() - cursor, ddsSize) || ddsSize == 0)
			break;
		spans.push_back({ cursor, ddsSize });
		cursor += ddsSize;
	}

	if (spans.empty()) {
		VkLogErr("%s: no valid DDS tiles inside '%s'", tag, fullPath);
		Clear();
		return false;
	}

	sourcePath = fullPath;
	return true;
}

const VkTexArchive::DdsSpan *VkTexArchive::GetSpan(size_t idx) const
{
	if (idx >= spans.size())
		return nullptr;
	return &spans[idx];
}

VkSurfNative *VkTexArchive::CreateSurface(
	VkContext &ctx,
	VkSwapchain &swap,
	size_t idx,
	const char *debugName,
	DWORD surfFlags) const
{
	if (idx >= spans.size())
		return nullptr;

	const DdsSpan &sp = spans[idx];
	VkSurfNative *surf = VkSurfNative::LoadFromDdsMemory(
		ctx,
		swap,
		archive.data() + sp.offset,
		sp.size,
		debugName,
		surfFlags,
		sourcePath.c_str());
	if (!surf || surf->GetImageView() == VK_NULL_HANDLE) {
		if (surf && surf->DecRef())
			delete surf;
		return nullptr;
	}
	return surf;
}

VkSurfNative *VkTexArchive::CreateManagedSurface(
	oapi::VulkanClient &gc,
	size_t idx,
	const char *debugName,
	DWORD surfFlags) const
{
	VkContext *ctx = gc.GetContext();
	VkSwapchain *swap = gc.GetSwapchain();
	if (!ctx || !ctx->IsValid() || !swap)
		return nullptr;

	VkSurfNative *surf = CreateSurface(*ctx, *swap, idx, debugName, surfFlags);
	if (surf)
		gc.RegisterSurface(surf);
	return surf;
}
