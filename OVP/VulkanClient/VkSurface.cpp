// ==============================================================
// VkSurface.cpp
// Native Vulkan surface wrapper (VkSurfNative) and DDS texture loader
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#define STRICT 1
#define STB_DXT_IMPLEMENTATION
#define STB_IMAGE_IMPLEMENTATION
#define STB_IMAGE_WRITE_IMPLEMENTATION

#include <algorithm>
#include <cstdio>
#include <cstring>

#include "stb_dxt.h"
#include "stb_image.h"
#include "stb_image_writer.h"

#include "VkMeshRenderer.h"
#include "VkAbstract.h"
#include "VkSurface.h"
#include "VkContext.h"
#include "VkSwapchain.h"
#include "VkConfig.h"
#include "VkLog.h"
#include "VulkanClient.h"
#include "imgui.h"
#include "imgui_impl_vulkan.h"

extern HDC g_gdiMemDC;
extern oapi::VulkanClient* g_vkClient;
extern std::map<VkFormat, ddsCode> g_VkDX;

// EXTERNAL LIBRARY FUNCTIONS
// -----------------------------------------------------------------------------------------
// stb_image/stb_image_writer input/output format is 0xAABBGGRR = VK_FORMAT_R8G8B8A8_UNORM (37)
// stb_dxt compressor input format is 0xAABBGGRR = VK_FORMAT_R8G8B8A8_UNORM (37)
// Format VK_FORMAT_R8G8B8A8_UNORM (37) not supported by DDS
// -----------------------------------------------------------------------------------------

VkSurfNative* g_pRoug_Dummy = nullptr;
VkSurfNative* g_pMetl_Dummy = nullptr;
VkSurfNative* g_pNorm_Dummy = nullptr;
VkSurfNative* g_pEmis_Dummy = nullptr;
VkSurfNative* g_pDiff_Dummy = nullptr;
VkDescriptorPool g_vkSurfNatDescPool = VK_NULL_HANDLE;


namespace {

constexpr uint32_t kDdsMagic      = 0x20534444u; // "DDS "
constexpr uint32_t kDdpfAlpha     = 0x00000001u;
constexpr uint32_t kDdpfAlphaOnly = 0x00000002u;
constexpr uint32_t kDdpfFourCC    = 0x00000004u;
constexpr uint32_t kDdpfRgb       = 0x00000040u;
constexpr uint32_t kDdpfLuminance = 0x00020000u;

constexpr uint32_t kFourCC_DXT1 = MakeFourCC('D', 'X', 'T', '1');
constexpr uint32_t kFourCC_DXT2 = MakeFourCC('D', 'X', 'T', '2');
constexpr uint32_t kFourCC_DXT3 = MakeFourCC('D', 'X', 'T', '3');
constexpr uint32_t kFourCC_DXT4 = MakeFourCC('D', 'X', 'T', '4');
constexpr uint32_t kFourCC_DXT5 = MakeFourCC('D', 'X', 'T', '5');

void DecodeRgb565(uint16_t c, uint8_t &r, uint8_t &g, uint8_t &b)
{
	r = (uint8_t)(((c >> 11) & 0x1Fu) * 255u / 31u);
	g = (uint8_t)(((c >> 5) & 0x3Fu) * 255u / 63u);
	b = (uint8_t)((c & 0x1Fu) * 255u / 31u);
}

void DecodeBc1ColorBlock(
	const uint8_t *block,
	bool forceFourColor,
	uint8_t outColors[4][4],
	bool &outHas1BitTransparency)
{
	const uint16_t c0 = (uint16_t)(block[0] | (block[1] << 8));
	const uint16_t c1 = (uint16_t)(block[2] | (block[3] << 8));

	DecodeRgb565(c0, outColors[0][2], outColors[0][1], outColors[0][0]);
	outColors[0][3] = 255;
	DecodeRgb565(c1, outColors[1][2], outColors[1][1], outColors[1][0]);
	outColors[1][3] = 255;

	if (forceFourColor || c0 > c1) {
		for (int ch = 0; ch < 3; ++ch) {
			outColors[2][ch] = (uint8_t)((2u * outColors[0][ch] + outColors[1][ch]) / 3u);
			outColors[3][ch] = (uint8_t)((outColors[0][ch] + 2u * outColors[1][ch]) / 3u);
		}
		outColors[2][3] = 255;
		outColors[3][3] = 255;
	} else {
		for (int ch = 0; ch < 3; ++ch)
			outColors[2][ch] = (uint8_t)((outColors[0][ch] + outColors[1][ch]) / 2u);
		outColors[2][3] = 255;
		outColors[3][0] = 0;
		outColors[3][1] = 0;
		outColors[3][2] = 0;
		outColors[3][3] = 0;
		outHas1BitTransparency = true;
	}
}

void DecompressBcImageToBgra(
	const uint8_t *blocks,
	uint32_t width,
	uint32_t height,
	VkFormat bcFormat,
	std::vector<uint8_t> &outBgra,
	bool &outHasAlpha)
{
	outBgra.assign((size_t)width * height * 4u, 0);
	outHasAlpha = (bcFormat == VK_FORMAT_BC2_UNORM_BLOCK || bcFormat == VK_FORMAT_BC3_UNORM_BLOCK);

	const uint32_t blocksX = std::max(1u, (width + 3u) / 4u);
	const uint32_t blocksY = std::max(1u, (height + 3u) / 4u);
	const size_t blockSize = (bcFormat == VK_FORMAT_BC1_RGBA_UNORM_BLOCK || bcFormat == VK_FORMAT_BC1_RGB_UNORM_BLOCK) ? 8u : 16u;
	const bool forceFourColor = (blockSize == 16u);

	for (uint32_t by = 0; by < blocksY; ++by) {
		for (uint32_t bx = 0; bx < blocksX; ++bx) {
			const uint8_t *blk = blocks + ((size_t)by * blocksX + bx) * blockSize;
			const uint8_t *colorBlk = (blockSize == 16u) ? (blk + 8) : blk;

			uint8_t colors[4][4];
			bool has1BitAlpha = false;
			DecodeBc1ColorBlock(colorBlk, forceFourColor, colors, has1BitAlpha);

			uint8_t alphaLut[8]{};
			uint64_t bc3Indices = 0;
			if (bcFormat == VK_FORMAT_BC3_UNORM_BLOCK) {
				const uint8_t a0 = blk[0];
				const uint8_t a1 = blk[1];
				alphaLut[0] = a0;
				alphaLut[1] = a1;
				if (a0 > a1) {
					for (uint32_t i = 1; i <= 6; ++i)
						alphaLut[i + 1] = (uint8_t)(((7u - i) * a0 + i * a1) / 7u);
				} else {
					for (uint32_t i = 1; i <= 4; ++i)
						alphaLut[i + 1] = (uint8_t)(((5u - i) * a0 + i * a1) / 5u);
					alphaLut[6] = 0;
					alphaLut[7] = 255;
				}
				for (int i = 0; i < 6; ++i)
					bc3Indices |= (uint64_t)blk[2 + i] << (8 * i);
			}

			const uint32_t colorBits = (uint32_t)colorBlk[4] |
				((uint32_t)colorBlk[5] << 8) |
				((uint32_t)colorBlk[6] << 16) |
				((uint32_t)colorBlk[7] << 24);

			for (uint32_t py = 0; py < 4; ++py) {
				const uint32_t dstY = by * 4u + py;
				if (dstY >= height)
					continue;
				for (uint32_t px = 0; px < 4; ++px) {
					const uint32_t dstX = bx * 4u + px;
					if (dstX >= width)
						continue;

					const uint32_t pixIdx = py * 4u + px;
					const uint32_t cIdx = (colorBits >> (2u * pixIdx)) & 0x3u;
					uint8_t *dst = outBgra.data() + ((size_t)dstY * width + dstX) * 4u;
					dst[0] = colors[cIdx][0];
					dst[1] = colors[cIdx][1];
					dst[2] = colors[cIdx][2];

					if (bcFormat == VK_FORMAT_BC2_UNORM_BLOCK) {
						const uint8_t aByte = blk[pixIdx >> 1];
						const uint8_t a4 = (pixIdx & 1u) ? (aByte >> 4) : (aByte & 0xFu);
						dst[3] = (uint8_t)(a4 * 17u);
					} else if (bcFormat == VK_FORMAT_BC3_UNORM_BLOCK) {
						const uint32_t aIdx = (uint32_t)((bc3Indices >> (3u * pixIdx)) & 0x7u);
						dst[3] = alphaLut[aIdx];
					} else {
						dst[3] = colors[cIdx][3];
						if (dst[3] < 255)
							outHasAlpha = true;
					}
				}
			}
		}
	}
}

bool ReadAllFileBytes(const char *path, std::vector<uint8_t> &outBytes)
{
	FILE *fp = std::fopen(path, "rb");
	if (!fp)
		return false;
	std::fseek(fp, 0, SEEK_END);
	const long len = std::ftell(fp);
	std::fseek(fp, 0, SEEK_SET);
	if (len <= 0) {
		std::fclose(fp);
		return false;
	}
	outBytes.resize((size_t)len);
	const size_t read = std::fread(outBytes.data(), 1, (size_t)len, fp);
	std::fclose(fp);
	return read == (size_t)len;
}

bool BuildAuxMapFilename(char *out, size_t maxLen, const char *fname, const char *suffix)
{
	if (!fname || !suffix)
		return false;
	char buf[MAX_PATH]{};
	strncpy_s(buf, sizeof(buf), fname, _TRUNCATE);
	char *dot = std::strrchr(buf, '.');
	if (!dot)
		return false;
	*dot = '\0';
	std::snprintf(out, maxLen, "%s_%s.%s", buf, suffix, dot + 1);
	return true;
}

bool CheckTextureSupport(VkFormat fmt, VkPhysicalDevice physDev)
{
	uint32_t bits = VK_FORMAT_FEATURE_SAMPLED_IMAGE_BIT | VK_FORMAT_FEATURE_BLIT_SRC_BIT |
		VK_FORMAT_FEATURE_TRANSFER_SRC_BIT | VK_FORMAT_FEATURE_TRANSFER_DST_BIT;
	VkFormatProperties props{};
	vkGetPhysicalDeviceFormatProperties(physDev, fmt, &props);
	if ((props.optimalTilingFeatures & bits) == bits) return true;
	return false;
}

VkFormat SelectSupportedDepthFormat(VkPhysicalDevice physDev)
{
	const VkFormat candidates[] = {
		VK_FORMAT_D24_UNORM_S8_UINT,
		VK_FORMAT_D32_SFLOAT_S8_UINT,
		VK_FORMAT_D32_SFLOAT
	};
	for (VkFormat fmt : candidates) {
		VkFormatProperties props{};
		vkGetPhysicalDeviceFormatProperties(physDev, fmt, &props);
		if (props.optimalTilingFeatures & VK_FORMAT_FEATURE_DEPTH_STENCIL_ATTACHMENT_BIT)
			return fmt;
	}
	return VK_FORMAT_D32_SFLOAT;
}

} // namespace

// ==============================================================
// VkSurfNative Implementation
// ==============================================================

VkSurfNative::VkSurfNative(VkContext &context, VkSwapchain &swap)
	: ctx(&context)
	, swapchain(&swap)
{
	std::strcpy(name, "unnamed");
}

VkSurfNative::VkSurfNative(VkSwapchain &swap)
	: swapchain(&swap)
{
	ctx = swap.Context();
	std::strcpy(name, "unnamed");
}

VkSurfNative::~VkSurfNative()
{
	for (uint32_t i = 0; i < MAP_MAX_COUNT; ++i) {
		delete pMap[i];
		pMap[i] = nullptr;
	}
	DestroyGpuResources();
}

void VkSurfNative::DestroyGdiResources()
{
	/*
	if (gdiMemDC) {
		if (gdiOldObj) {
			SelectObject(gdiMemDC, gdiOldObj);
			gdiOldObj = nullptr;
		}
		DeleteDC(gdiMemDC);
		gdiMemDC = nullptr;
	}
	if (gdiBitmap) {
		DeleteObject(gdiBitmap);
		gdiBitmap = nullptr;
	}
	gdiBits = nullptr;
	gdiOpen = false;
	gdiPreSnapshot.clear();
	*/
}

void VkSurfNative::DestroyGpuResources()
{
	DestroyGdiResources();
	ReleaseImGuiDescriptorSet();

	if (!ctx || !ctx->Device())
		return;

	if (tempBlitView != VK_NULL_HANDLE) {
		vkDestroyImageView(ctx->Device(), tempBlitView, nullptr);
		tempBlitView = VK_NULL_HANDLE;
	}
	if (tempBlitImage != VK_NULL_HANDLE) {
		vmaDestroyImage(ctx->Allocator(), tempBlitImage, tempBlitAlloc);
		tempBlitImage = VK_NULL_HANDLE;
		tempBlitAlloc = VK_NULL_HANDLE;
	}
	if (depthView != VK_NULL_HANDLE) {
		vkDestroyImageView(ctx->Device(), depthView, nullptr);
		depthView = VK_NULL_HANDLE;
	}
	if (depthImage != VK_NULL_HANDLE) {
		vmaDestroyImage(ctx->Allocator(), depthImage, depthAlloc);
		depthImage = VK_NULL_HANDLE;
		depthAlloc = VK_NULL_HANDLE;
	}
	if (rtMip0View != VK_NULL_HANDLE) {
		vkDestroyImageView(ctx->Device(), rtMip0View, nullptr);
		rtMip0View = VK_NULL_HANDLE;
	}
	if (imageView != VK_NULL_HANDLE) {
		vkDestroyImageView(ctx->Device(), imageView, nullptr);
		imageView = VK_NULL_HANDLE;
	}
	if (image != VK_NULL_HANDLE) {
		vmaDestroyImage(ctx->Allocator(), image, allocation);
		image = VK_NULL_HANDLE;
		allocation = VK_NULL_HANDLE;
	}
	currentLayout = VK_IMAGE_LAYOUT_UNDEFINED;
	mipsDirty = false;
}

void VkSurfNative::ReleaseImGuiDescriptorSet()
{
	if (imguiDescSet != VK_NULL_HANDLE) {
		if (ImGui::GetCurrentContext() && ImGui::GetIO().BackendRendererUserData != nullptr)
			ImGui_ImplVulkan_RemoveTexture(imguiDescSet);
		imguiDescSet = VK_NULL_HANDLE;
	}
}

void VkSurfNative::SetName(const char *surfName)
{
	if (!surfName || !surfName[0]) {
		std::strcpy(name, "unnamed");
		return;
	}
	strncpy_s(name, sizeof(name), surfName, _TRUNCATE);
	for (char *p = name; *p; ++p) {
		if (*p == '/')
			*p = '\\';
	}
}

bool VkSurfNative::IsCompressed() const
{
	return ddsIsCompressed(format);
}

void VkSurfNative::SetMap(uint32_t slot, VkSurfNative *mapSurf)
{
	if (slot >= MAP_MAX_COUNT)
		return;
	delete pMap[slot];
	pMap[slot] = mapSurf;
	if (mapSurf)
		flags |= OAPISURFACE_MAPS;
}

bool VkSurfNative::AllocateGpuImage(
	uint32_t w,
	uint32_t h,
	uint32_t mips,
	VkFormat fmt,
	VkImageUsageFlags usage,
	bool alpha,
	bool createDepth,
	bool host)
{
	DestroyGpuResources();

	pitch	   = 0;	// Row pitch in bytes, including padding. Valid for VK_IMAGE_TILING_LINEAR
	width      = std::max(1u, w);
	height     = std::max(1u, h);
	mipLevels  = std::max(1u, mips);
	format     = fmt;
	imageUsage = usage;
	hasAlpha   = alpha;
	hostVisible = host;
	
	VkImageViewType type = VK_IMAGE_VIEW_TYPE_2D;
	//if (viewType == 1) type = VK_IMAGE_VIEW_TYPE_CUBE;
	//if (viewType == 2) type = VK_IMAGE_VIEW_TYPE_2D_ARRAY;

	VkImageCreateInfo imgInfo{};
	imgInfo.sType         = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
	imgInfo.imageType     = VK_IMAGE_TYPE_2D;
	imgInfo.format        = format;
	imgInfo.extent.width  = width;
	imgInfo.extent.height = height;
	imgInfo.extent.depth  = 1;
	imgInfo.mipLevels     = mipLevels;
	imgInfo.arrayLayers   = 1;
	imgInfo.samples       = VK_SAMPLE_COUNT_1_BIT;
	imgInfo.tiling        = hostVisible ? VK_IMAGE_TILING_LINEAR : VK_IMAGE_TILING_OPTIMAL;
	imgInfo.usage         = imageUsage;
	imgInfo.sharingMode   = VK_SHARING_MODE_EXCLUSIVE;
	imgInfo.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;

	VmaAllocationCreateInfo allocInfo{};
	if (hostVisible) {
		allocInfo.usage = VMA_MEMORY_USAGE_AUTO_PREFER_DEVICE;
		allocInfo.flags = VMA_ALLOCATION_CREATE_HOST_ACCESS_RANDOM_BIT;
	} else allocInfo.usage = VMA_MEMORY_USAGE_AUTO_PREFER_DEVICE;

	VkResult vr = vmaCreateImage(ctx->Allocator(), &imgInfo, &allocInfo, &image, &allocation, nullptr);
	if (vr != VK_SUCCESS) {
		VkLogErr("vmaCreateImage (%ux%u, fmt=%d) failed (VkResult = %d)", width, height, (int)format, (int)vr);
		return false;
	}

	if (hostVisible) {
		VkImageSubresource sr = { VK_IMAGE_ASPECT_COLOR_BIT, 0, 0 };
		VkSubresourceLayout layout;
		vkGetImageSubresourceLayout(ctx->Device(), image, &sr, &layout);
		pitch = layout.rowPitch;
	}

	VkImageViewCreateInfo viewInfo{};
	viewInfo.sType    = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
	viewInfo.image    = image;
	viewInfo.viewType = type;
	viewInfo.format   = format;
	viewInfo.components.r = VK_COMPONENT_SWIZZLE_IDENTITY;
	viewInfo.components.g = VK_COMPONENT_SWIZZLE_IDENTITY;
	viewInfo.components.b = VK_COMPONENT_SWIZZLE_IDENTITY;
	viewInfo.components.a = hasAlpha ? VK_COMPONENT_SWIZZLE_IDENTITY : VK_COMPONENT_SWIZZLE_ONE;
	viewInfo.subresourceRange.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT;
	viewInfo.subresourceRange.baseMipLevel   = 0;
	viewInfo.subresourceRange.levelCount     = mipLevels;
	viewInfo.subresourceRange.baseArrayLayer = 0;
	viewInfo.subresourceRange.layerCount     = 1;

	vr = vkCreateImageView(ctx->Device(), &viewInfo, nullptr, &imageView);
	if (vr != VK_SUCCESS) {
		VkLogErr("vkCreateImageView failed (VkResult = %d)", (int)vr);
		DestroyGpuResources();
		return false;
	}

	if (createDepth) {
		depthFormat = SelectSupportedDepthFormat(ctx->PhysicalDevice());

		VkImageCreateInfo depInfo{};
		depInfo.sType         = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
		depInfo.imageType     = VK_IMAGE_TYPE_2D;
		depInfo.format        = depthFormat;
		depInfo.extent.width  = width;
		depInfo.extent.height = height;
		depInfo.extent.depth  = 1;
		depInfo.mipLevels     = 1;
		depInfo.arrayLayers   = 1;
		depInfo.samples       = VK_SAMPLE_COUNT_1_BIT;
		depInfo.tiling        = VK_IMAGE_TILING_OPTIMAL;
		depInfo.usage         = VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT;
		depInfo.sharingMode   = VK_SHARING_MODE_EXCLUSIVE;
		depInfo.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;

		vr = vmaCreateImage(ctx->Allocator(), &depInfo, &allocInfo, &depthImage, &depthAlloc, nullptr);
		if (vr != VK_SUCCESS) {
			VkLogErr("vmaCreateImage (depth %ux%u) failed (VkResult = %d)", width, height, (int)vr);
			DestroyGpuResources();
			return false;
		}

		VkImageViewCreateInfo depView{};
		depView.sType    = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
		depView.image    = depthImage;
		depView.viewType = VK_IMAGE_VIEW_TYPE_2D;
		depView.format   = depthFormat;
		depView.subresourceRange.aspectMask = VK_IMAGE_ASPECT_DEPTH_BIT;
		if (depthFormat == VK_FORMAT_D24_UNORM_S8_UINT || depthFormat == VK_FORMAT_D32_SFLOAT_S8_UINT)
			depView.subresourceRange.aspectMask |= VK_IMAGE_ASPECT_STENCIL_BIT;
		depView.subresourceRange.baseMipLevel   = 0;
		depView.subresourceRange.levelCount     = 1;
		depView.subresourceRange.baseArrayLayer = 0;
		depView.subresourceRange.layerCount     = 1;

		vr = vkCreateImageView(ctx->Device(), &depView, nullptr, &depthView);
		if (vr != VK_SUCCESS) {
			VkLogErr("vkCreateImageView (depth) failed (VkResult = %d)", (int)vr);
			DestroyGpuResources();
			return false;
		}
	}

	return true;
}

bool VkSurfNative::UploadMipChain(
	const uint8_t *data,
	size_t dataSize,
	const std::vector<size_t> &mipOffsets,
	const std::vector<size_t> &mipSizes)
{
	if (!ctx || !swapchain || !data || dataSize == 0 || mipOffsets.empty())
		return false;

	VkBufferCreateInfo bufInfo{};
	bufInfo.sType       = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bufInfo.size        = dataSize;
	bufInfo.usage       = VK_BUFFER_USAGE_TRANSFER_SRC_BIT;
	bufInfo.sharingMode = VK_SHARING_MODE_EXCLUSIVE;

	VmaAllocationCreateInfo stagingInfo{};
	stagingInfo.usage = VMA_MEMORY_USAGE_AUTO;
	stagingInfo.flags = VMA_ALLOCATION_CREATE_HOST_ACCESS_SEQUENTIAL_WRITE_BIT | VMA_ALLOCATION_CREATE_MAPPED_BIT;

	VkBuffer stagingBuf = VK_NULL_HANDLE;
	VmaAllocation stagingAlloc = VK_NULL_HANDLE;
	VmaAllocationInfo mapInfo{};
	VkResult vr = vmaCreateBuffer(ctx->Allocator(), &bufInfo, &stagingInfo, &stagingBuf, &stagingAlloc, &mapInfo);
	if (vr != VK_SUCCESS || !mapInfo.pMappedData) {
		VkLogErr("vmaCreateBuffer (surface upload staging) failed (VkResult = %d)", (int)vr);
		if (stagingBuf != VK_NULL_HANDLE)
			vmaDestroyBuffer(ctx->Allocator(), stagingBuf, stagingAlloc);
		return false;
	}

	std::memcpy(mapInfo.pMappedData, data, dataSize);
	vmaFlushAllocation(ctx->Allocator(), stagingAlloc, 0, dataSize);

	const bool recordingFrame = swapchain->IsFrameRecording();
	VkCommandBuffer cmd = recordingFrame ? swapchain->CurrentCommandBuffer() : swapchain->OffscreenCommandBuffer();
	if (cmd == VK_NULL_HANDLE) {
		vmaDestroyBuffer(ctx->Allocator(), stagingBuf, stagingAlloc);
		return false;
	}

	TransitionToTransferDst(cmd);

	std::vector<VkBufferImageCopy2> regions(mipOffsets.size());
	for (size_t m = 0; m < mipOffsets.size(); ++m) {
		(void)mipSizes;
		const uint32_t mipW = std::max(1u, width >> m);
		const uint32_t mipH = std::max(1u, height >> m);

		VkBufferImageCopy2 &r = regions[m];
		r = {};
		r.sType             = VK_STRUCTURE_TYPE_BUFFER_IMAGE_COPY_2;
		r.bufferOffset      = (VkDeviceSize)mipOffsets[m];
		r.bufferRowLength   = 0;
		r.bufferImageHeight = 0;
		r.imageSubresource.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT;
		r.imageSubresource.mipLevel       = (uint32_t)m;
		r.imageSubresource.baseArrayLayer = 0;
		r.imageSubresource.layerCount     = 1;
		r.imageOffset = { 0, 0, 0 };
		r.imageExtent = { mipW, mipH, 1 };
	}

	VkCopyBufferToImageInfo2 copyInfo{};
	copyInfo.sType          = VK_STRUCTURE_TYPE_COPY_BUFFER_TO_IMAGE_INFO_2;
	copyInfo.srcBuffer      = stagingBuf;
	copyInfo.dstImage       = image;
	copyInfo.dstImageLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
	copyInfo.regionCount    = (uint32_t)regions.size();
	copyInfo.pRegions       = regions.data();
	vkCmdCopyBufferToImage2(cmd, &copyInfo);

	if (mipOffsets.size() < mipLevels)
		RegenerateMipmaps(cmd);
	else
		TransitionToShaderRead(cmd);

	mipsDirty = false;

	if (recordingFrame) {
		swapchain->DeferStagingFree(stagingBuf, stagingAlloc);
		return true;
	}

	const bool ok = swapchain->FlushOffscreenCommands();
	vmaDestroyBuffer(ctx->Allocator(), stagingBuf, stagingAlloc);
	return ok;
}


bool VkSurfNative::UploadRaw(const uint8_t* data, uint32_t size, uint32_t mips)
{
	// mipLevels = mip levels allocated
	// mips = mip levels to upload

	if (!ctx || !swapchain) return false;
	if (mips == 0) mips = mipLevels;

	// Sanity check
	assert(size == ddsGetImageByteCount(width, height, format, mips));
	assert(mips <= mipLevels);

	VkBufferCreateInfo bufInfo{};
	bufInfo.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bufInfo.size = size;
	bufInfo.usage = VK_BUFFER_USAGE_TRANSFER_SRC_BIT;
	bufInfo.sharingMode = VK_SHARING_MODE_EXCLUSIVE;

	VmaAllocationCreateInfo stagingInfo{};
	stagingInfo.usage = VMA_MEMORY_USAGE_AUTO;
	stagingInfo.flags = VMA_ALLOCATION_CREATE_HOST_ACCESS_SEQUENTIAL_WRITE_BIT | VMA_ALLOCATION_CREATE_MAPPED_BIT;

	VkBuffer stagingBuf = VK_NULL_HANDLE;
	VmaAllocation stagingAlloc = VK_NULL_HANDLE;
	VmaAllocationInfo mapInfo{};
	VkResult vr = vmaCreateBuffer(ctx->Allocator(), &bufInfo, &stagingInfo, &stagingBuf, &stagingAlloc, &mapInfo);
	if (vr != VK_SUCCESS || !mapInfo.pMappedData) {
		VkLogErr("vmaCreateBuffer (surface upload staging) failed (VkResult = %d)", (int)vr);
		if (stagingBuf != VK_NULL_HANDLE)
			vmaDestroyBuffer(ctx->Allocator(), stagingBuf, stagingAlloc);
		return false;
	}

	std::memcpy(mapInfo.pMappedData, data, size);
	vmaFlushAllocation(ctx->Allocator(), stagingAlloc, 0, size);

	const bool recordingFrame = swapchain->IsFrameRecording();
	VkCommandBuffer cmd = recordingFrame ? swapchain->CurrentCommandBuffer() : swapchain->OffscreenCommandBuffer();
	if (cmd == VK_NULL_HANDLE) {
		vmaDestroyBuffer(ctx->Allocator(), stagingBuf, stagingAlloc);
		return false;
	}

	TransitionToTransferDst(cmd);

	std::vector<VkBufferImageCopy2> regions(mips);

	for (size_t m = 0; m < mips; ++m) {
		const uint32_t mipW = std::max(1u, width >> m);
		const uint32_t mipH = std::max(1u, height >> m);

		VkBufferImageCopy2 &r = regions[m];
		r = {};
		r.sType = VK_STRUCTURE_TYPE_BUFFER_IMAGE_COPY_2;
		r.bufferOffset = ddsGetImageByteCount(width, height, format, m);
		r.bufferRowLength = 0; //Auto calculated from imageExtent
		r.bufferImageHeight = 0; //-"-
		r.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		r.imageSubresource.mipLevel = (uint32_t)m;
		r.imageSubresource.baseArrayLayer = 0;
		r.imageSubresource.layerCount = 1;
		r.imageOffset = { 0, 0, 0 };
		r.imageExtent = { mipW, mipH, 1 };
	}

	VkCopyBufferToImageInfo2 copyInfo{};
	copyInfo.sType = VK_STRUCTURE_TYPE_COPY_BUFFER_TO_IMAGE_INFO_2;
	copyInfo.srcBuffer = stagingBuf;
	copyInfo.dstImage = image;
	copyInfo.dstImageLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
	copyInfo.regionCount = (uint32_t)regions.size();
	copyInfo.pRegions = regions.data();
	vkCmdCopyBufferToImage2(cmd, &copyInfo);
	
	TransitionToShaderRead(cmd);

	mipsDirty = false;

	if (recordingFrame) {
		swapchain->DeferStagingFree(stagingBuf, stagingAlloc);
		return true;
	}

	const bool ok = swapchain->FlushOffscreenCommands();
	vmaDestroyBuffer(ctx->Allocator(), stagingBuf, stagingAlloc);
	return ok;
}

void VkSurfNative::TransitionLayout(
	VkCommandBuffer cmd,
	VkImageLayout newLayout,
	VkPipelineStageFlags2 srcStage,
	VkAccessFlags2 srcAccess,
	VkPipelineStageFlags2 dstStage,
	VkAccessFlags2 dstAccess)
{
	if (image == VK_NULL_HANDLE)
		return;
	if (currentLayout == newLayout) {
		if (newLayout == VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL ||
			newLayout == VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL)
		{
			VkMemoryBarrier2 mb{};
			mb.sType         = VK_STRUCTURE_TYPE_MEMORY_BARRIER_2;
			mb.srcStageMask  = srcStage;
			mb.srcAccessMask = srcAccess;
			mb.dstStageMask  = dstStage;
			mb.dstAccessMask = dstAccess;

			VkDependencyInfo dep{};
			dep.sType              = VK_STRUCTURE_TYPE_DEPENDENCY_INFO;
			dep.memoryBarrierCount = 1;
			dep.pMemoryBarriers    = &mb;
			vkCmdPipelineBarrier2(cmd, &dep);
		}
		return;
	}

	VkImageMemoryBarrier2 barrier{};
	barrier.sType               = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER_2;
	barrier.srcStageMask        = srcStage;
	barrier.srcAccessMask       = srcAccess;
	barrier.dstStageMask        = dstStage;
	barrier.dstAccessMask       = dstAccess;
	barrier.oldLayout           = currentLayout;
	barrier.newLayout           = newLayout;
	barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	barrier.image               = image;
	barrier.subresourceRange.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT;
	barrier.subresourceRange.baseMipLevel   = 0;
	barrier.subresourceRange.levelCount     = mipLevels;
	barrier.subresourceRange.baseArrayLayer = 0;
	barrier.subresourceRange.layerCount     = 1;

	VkDependencyInfo dep{};
	dep.sType                   = VK_STRUCTURE_TYPE_DEPENDENCY_INFO;
	dep.imageMemoryBarrierCount = 1;
	dep.pImageMemoryBarriers    = &barrier;

	vkCmdPipelineBarrier2(cmd, &dep);
	currentLayout = newLayout;
}

void VkSurfNative::TransitionToShaderRead(VkCommandBuffer cmd)
{
	if (mipsDirty) {
		mipsDirty = false;
		if (mipLevels > 1 && !IsCompressed() && image != VK_NULL_HANDLE) {
			RegenerateMipmaps(cmd);
			return;
		}
	}
	const bool fromHost = (currentLayout == VK_IMAGE_LAYOUT_GENERAL);
	TransitionLayout(
		cmd,
		VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
		fromHost ? (VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT | VK_PIPELINE_STAGE_2_HOST_BIT)
		         : VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
		fromHost ? (VK_ACCESS_2_MEMORY_WRITE_BIT | VK_ACCESS_2_HOST_WRITE_BIT)
		         : VK_ACCESS_2_MEMORY_WRITE_BIT,
		VK_PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT | VK_PIPELINE_STAGE_2_VERTEX_SHADER_BIT,
		VK_ACCESS_2_SHADER_READ_BIT);
}

void VkSurfNative::TransitionToTransferDst(VkCommandBuffer cmd)
{
	TransitionLayout(
		cmd,
		VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
		VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
		VK_ACCESS_2_MEMORY_READ_BIT | VK_ACCESS_2_MEMORY_WRITE_BIT,
		VK_PIPELINE_STAGE_2_TRANSFER_BIT,
		VK_ACCESS_2_TRANSFER_WRITE_BIT);
}

void VkSurfNative::TransitionToTransferSrc(VkCommandBuffer cmd)
{
	TransitionLayout(
		cmd,
		VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
		VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
		VK_ACCESS_2_MEMORY_WRITE_BIT,
		VK_PIPELINE_STAGE_2_TRANSFER_BIT,
		VK_ACCESS_2_TRANSFER_READ_BIT);
}

void VkSurfNative::TransitionToColorAttachment(VkCommandBuffer cmd)
{
	TransitionLayout(
		cmd,
		VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
		VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
		VK_ACCESS_2_MEMORY_READ_BIT | VK_ACCESS_2_MEMORY_WRITE_BIT,
		VK_PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT,
		VK_ACCESS_2_COLOR_ATTACHMENT_READ_BIT | VK_ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT);
}

void VkSurfNative::TransitionToHostAccess(VkCommandBuffer cmd)
{
	TransitionLayout(
		cmd,
		VK_IMAGE_LAYOUT_GENERAL,
		VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
		VK_ACCESS_2_MEMORY_READ_BIT | VK_ACCESS_2_MEMORY_WRITE_BIT,
		VK_PIPELINE_STAGE_2_HOST_BIT,
		VK_ACCESS_2_HOST_READ_BIT | VK_ACCESS_2_HOST_WRITE_BIT);
}

VkDescriptorSet VkSurfNative::GetImGuiDescriptorSet(VkSampler sampler)
{
	if (!ctx || !swapchain || imageView == VK_NULL_HANDLE || sampler == VK_NULL_HANDLE)
		return VK_NULL_HANDLE;
	if (!ImGui::GetCurrentContext() || ImGui::GetIO().BackendRendererUserData == nullptr)
		return VK_NULL_HANDLE;

	if (mipsDirty || currentLayout != VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL) {
		if (swapchain->IsFrameRecording()) {
			TransitionToShaderRead(swapchain->CurrentCommandBuffer());
		} else {
			VkCommandBuffer cmd = swapchain->OffscreenCommandBuffer();
			if (cmd != VK_NULL_HANDLE) {
				TransitionToShaderRead(cmd);
				swapchain->FlushOffscreenCommands();
			}
		}
	}

	if (imguiDescSet == VK_NULL_HANDLE) {
		imguiDescSet = ImGui_ImplVulkan_AddTexture(
			sampler,
			imageView,
			VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL);
	}
	return imguiDescSet;
}

VkSurfNative *VkSurfNative::Create(
	VkContext &context,
	VkSwapchain &swap,
	uint32_t width,
	uint32_t height,
	DWORD flags)
{
	if (width == 0 || height == 0)
		return nullptr;

	if (flags & (OAPISURFACE_RENDER3D | OAPISURFACE_SKETCHPAD))
		flags |= OAPISURFACE_RENDERTARGET;

	const DWORD pf = flags & OAPISURFACE_PF_MASK;
	const bool alpha = ((flags & OAPISURFACE_ALPHA) != 0) || (pf == OAPISURFACE_PF_ARGB);
	const bool wantDepth = (flags & OAPISURFACE_RENDER3D) != 0;

	VkImageUsageFlags usage =
		VK_IMAGE_USAGE_SAMPLED_BIT |
		VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
		VK_IMAGE_USAGE_TRANSFER_DST_BIT |
		VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT;

	bool bHostVisible = (flags & (OAPISURFACE_GDI | OAPISURFACE_SYSMEM)) != 0;

	uint32_t createMips = 1;
	if (flags & OAPISURFACE_MIPMAPS) createMips = ddsGetLevelCount(width, height);

	auto *surf = new VkSurfNative(context, swap);
	surf->flags = flags;
	if (!surf->AllocateGpuImage(width, height, createMips, VK_FORMAT_B8G8R8A8_UNORM, usage, alpha, wantDepth, bHostVisible)) {
		delete surf;
		return nullptr;
	}

	VkCommandBuffer cmd = swap.OffscreenCommandBuffer();
	if (cmd != VK_NULL_HANDLE) {
		surf->TransitionToTransferDst(cmd);
		const VkClearColorValue clearVal = { { 0.0f, 0.0f, 0.0f, alpha ? 0.0f : 1.0f } };
		VkImageSubresourceRange range{};
		range.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT;
		range.baseMipLevel   = 0;
		range.levelCount     = createMips;
		range.baseArrayLayer = 0;
		range.layerCount     = 1;
		vkCmdClearColorImage(cmd, surf->image, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, &clearVal, 1, &range);
		surf->TransitionToShaderRead(cmd);
		swap.FlushOffscreenCommands();
	}

	return surf;
}

bool VkSurfNative::ComputeDdsByteSize(const uint8_t *bytes, size_t maxBytes, size_t &outDdsSize)
{
	outDdsSize = 0;
	if (!bytes || maxBytes < 4 + sizeof(DdsHeader))
		return false;

	uint32_t magic = 0;
	std::memcpy(&magic, bytes, sizeof(uint32_t));
	if (magic != kDdsMagic)
		return false;

	DdsHeader hdr{};
	std::memcpy(&hdr, bytes + 4, sizeof(DdsHeader));
	const uint32_t w = std::max(1u, hdr.width);
	const uint32_t h = std::max(1u, hdr.height);
	const uint32_t mips = std::max(1u, hdr.mipMapCount);

	const bool isFourCC = (hdr.ddspf.flags & kDdpfFourCC) != 0;
	const uint32_t fourCC = hdr.ddspf.fourCC;

	size_t total = 4 + sizeof(DdsHeader);
	if (isFourCC && (fourCC == kFourCC_DXT1 || fourCC == kFourCC_DXT2 || fourCC == kFourCC_DXT3 || fourCC == kFourCC_DXT4 || fourCC == kFourCC_DXT5)) {
		const size_t blockBytes = (fourCC == kFourCC_DXT1) ? 8u : 16u;
		for (uint32_t m = 0; m < mips; ++m) {
			const uint32_t mw = std::max(1u, w >> m);
			const uint32_t mh = std::max(1u, h >> m);
			total += (size_t)std::max(1u, (mw + 3u) / 4u) * std::max(1u, (mh + 3u) / 4u) * blockBytes;
		}
	} else {
		const uint32_t bpp = hdr.ddspf.rgbBitCount;
		const size_t bytesPerPix = bpp / 8u;
		if (bytesPerPix == 0 || bytesPerPix > 4u)
			return false;
		for (uint32_t m = 0; m < mips; ++m) {
			const uint32_t mw = std::max(1u, w >> m);
			const uint32_t mh = std::max(1u, h >> m);
			total += (size_t)mw * mh * bytesPerPix;
		}
	}

	if (total > maxBytes)
		return false;
	outDdsSize = total;
	return true;
}


VkSurfNative *VkSurfNative::CreateFilled(VkSwapchain &swap, uint32_t w, uint32_t h, uint32_t abgr, uint32_t nch)
{
	VkImageUsageFlags usage =
		VK_IMAGE_USAGE_SAMPLED_BIT |
		VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
		VK_IMAGE_USAGE_TRANSFER_DST_BIT;

	uint32_t size = w * h * nch;
	VkFormat fmt = VK_FORMAT_R8G8B8A8_UNORM;
	if (nch == 1) fmt = VK_FORMAT_R8_UNORM;
	if (nch == 2) fmt = VK_FORMAT_R8G8_UNORM;
	if (nch == 3) return nullptr;

	uint8_t r = (uint8_t)((abgr & 0x000000FF) >> 0);
	uint8_t g = (uint8_t)((abgr & 0x0000FF00) >> 8);
	uint8_t b = (uint8_t)((abgr & 0x00FF0000) >> 16);
	uint8_t a = (uint8_t)((abgr & 0xFF000000) >> 24);

	oapiWriteLogV("R=%u, G=%u, B=%u, A=%u", r, g, b, a);

	std::vector<uint8_t> bgra(size);
	for (uint32_t x = 0; x < size;) {
		bgra[x++] = r;
		if (nch > 1) bgra[x++] = g;
		if (nch > 2) { bgra[x++] = b; bgra[x++] = a; }
	}

	auto *surf = new VkSurfNative(swap);
	surf->flags = OAPISURFACE_TEXTURE;
	surf->sourcePath = "";
	surf->SetName("CreateFilled()");
	if (!surf->AllocateGpuImage(w, h, 1, fmt, usage, (nch == 4), false) ||
		!surf->UploadRaw(bgra.data(), bgra.size(), 1)) {
		delete surf;
		return nullptr;
	}
	return surf;
}


VkSurfNative *VkSurfNative::LoadFromDdsMemory(
	VkContext &context,
	VkSwapchain &swap,
	const uint8_t *bytes,
	size_t byteSize,
	const char *debugName,
	DWORD flags,
	const char *sourcePath)
{
	if (!bytes || byteSize < 4 + sizeof(DdsHeader))
		return nullptr;

	if (flags & (OAPISURFACE_RENDER3D | OAPISURFACE_SKETCHPAD))
		flags |= OAPISURFACE_RENDERTARGET;
	if (flags & (OAPISURFACE_RENDERTARGET | OAPISURFACE_GDI | OAPISURFACE_SYSMEM))
		flags |= OAPISURFACE_UNCOMPRESS;

	DdsHeader hdr{};
	std::memcpy(&hdr, bytes + 4, sizeof(DdsHeader));

	const uint32_t w = std::max(1u, hdr.width);
	const uint32_t h = std::max(1u, hdr.height);
	uint32_t fileMips = std::max(1u, hdr.mipMapCount);
	uint32_t createMips = fileMips; // Number of mipmaps to create
	uint32_t secfmt = 0; // Secondary format id, identifies formats not supported by vulkan  

	const bool isFourCC = (hdr.ddspf.flags & kDdpfFourCC) != 0;
	
	const uint8_t *payload = bytes + 4 + sizeof(DdsHeader);
	size_t payloadLen = byteSize - (4 + sizeof(DdsHeader));

	VkFormat fmt = ddsGetFormat(hdr);

	if (fmt == VK_FORMAT_UNDEFINED) {
		if (hdr.ddspf.aBitMask == 0x000000 &&
			hdr.ddspf.rBitMask == 0xFF0000 &&
			hdr.ddspf.gBitMask == 0x00FF00 &&
			hdr.ddspf.bBitMask == 0x0000FF) secfmt = 1;  // X8R8G8B8 not supported by vulkan
	}

	if ((fmt == VK_FORMAT_UNDEFINED) && (secfmt == 0)) {
		oapiWriteLogV("[VK][ERROR] Texture format unidentified for [%s]", debugName);
		return nullptr;
	}

	if (fmt != VK_FORMAT_UNDEFINED) if (!CheckTextureSupport(fmt, context.PhysicalDevice())) {
		oapiWriteLogV("[VK][ERROR] No hardware support for [%s] Format=0x%X", debugName, fmt);
		oapiWriteLogV("R=0x%X, G=0x%X, B=0x%X, A=0x%X", hdr.ddspf.rBitMask, hdr.ddspf.gBitMask, hdr.ddspf.bBitMask, hdr.ddspf.aBitMask);
		fmt = VK_FORMAT_UNDEFINED;
	}

	createMips = ddsGetLevelCount(w, h);

	if (flags & (OAPISURFACE_NOMIPMAPS | OAPISURFACE_SYSMEM | OAPISURFACE_GDI)) // Render target can have mipmaps
		createMips = 1;
	if ((flags & OAPISURFACE_TEXTURE) == 0)	// Not a texture, no mips then
		createMips = 1;
	//if (flags & OAPISURFACE_MIPMAPS)
		//createMips = ddsGetLevelCount(w, h);
		

	// If the file doen't contain all required levels just load the main level
	fileMips = (fileMips < createMips) ? 1 : fileMips;

	const char *safeName = (debugName && debugName[0]) ? debugName : "MemDDS";
	const std::string srcStr = sourcePath ? sourcePath : "";

	VkImageUsageFlags usage =
		VK_IMAGE_USAGE_SAMPLED_BIT |
		VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
		VK_IMAGE_USAGE_TRANSFER_DST_BIT;

	if (isFourCC && ddsIsCompressed(fmt)) {

		size_t blockBytes = ddsGetFormatSize(fmt) << 1;
	
		// Uncompress texture to BGRA, RG or R -----------------------------
		//
		if (flags & OAPISURFACE_UNCOMPRESS) {
			const size_t mip0Size = (size_t)std::max(1u, (w + 3u) / 4u) * std::max(1u, (h + 3u) / 4u) * blockBytes;
			if (payloadLen < mip0Size)
				return nullptr;

			VkFormat ucfmt = VK_FORMAT_R8G8B8A8_UNORM;
			uint32_t nChOut;
			std::vector<uint8_t> bgra;
			bool decodedAlpha = false; // No alpha for OAPISURFACE_UNCOMPRESS unless OAPISURFACE_ALPHA specified.

			//DecompressBcImageToBgra(payload, w, h, fmt, bgra, decodedAlpha);
			// Get decompressed data 'bgra' and format 'ucfmt'
			ddsDecompressLevel(w, h, fmt, ucfmt, nChOut, payload, bgra);
			
			if (flags & OAPISURFACE_ALPHA) decodedAlpha = true;
			if (flags & OAPISURFACE_RENDERTARGET) usage |= VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT;

			auto *surf = new VkSurfNative(context, swap);
			surf->flags      = flags;
			surf->sourcePath = srcStr;
			surf->SetName(safeName);
			if (!surf->AllocateGpuImage(w, h, createMips, ucfmt, usage, decodedAlpha, (flags & OAPISURFACE_RENDER3D) != 0) ||
				!surf->UploadMipChain(bgra.data(), bgra.size(), { 0 }, { bgra.size() })) {
				delete surf;
				return nullptr;
			}
			if (createMips > 1) surf->RegenerateMipmaps();

			VkLogInfo("Compressed texture [%s] loaded with uncompressor", debugName);
			return surf;
		}


		// Create and compress missing mipmaps for compressed texture -----------------------------
		//
		if ((createMips > fileMips) && (fmt != VK_FORMAT_UNDEFINED))
		{
			if (!ddsIsPowerOfTwo(w, h)) { VkLogWarn("Non-power of 2 texture in mipmap compressor"); }

			VkFormat ucfmt;
			std::vector<uint8_t> uncompressed;
			// Get decompressed data 'uncompressed', format 'ucfmt' and channel count 'nCh' 
			uint32_t nch = 4;
			ddsDecompressLevel(w, h, fmt, ucfmt, nch, payload, uncompressed);

			 bool alpha = true;
			if (ucfmt == VK_FORMAT_R8_UNORM) alpha = false;
			if (ucfmt == VK_FORMAT_R8G8_UNORM) alpha = false;
			
			
			// Resize to hold a full mipmap chain
			uncompressed.resize(ddsGetImageByteCount(w, h, ucfmt, createMips));
				
			// Create a mipmap chain
			uint32_t dw = w, dh = h;
			uint32_t src = 0;
			uint32_t tgt = ddsGetImageByteCount(w, h, ucfmt, 1);

			for (uint32_t m = 1; m < createMips; m++) {
				ddsGenerateMipSublevel(dw, dh, nch, uncompressed.data() + src, uncompressed.data() + tgt);
				dw = std::max(1u, dw >> 1);
				dh = std::max(1u, dh >> 1);
				src = tgt;
				tgt += ddsGetImageByteCount(dw, dh, ucfmt, 1);
			}

			// Copy already compressed main level
			std::vector<uint8_t> compressed; // Output for final compressed texture
			compressed.resize(ddsGetImageByteCount(w, h, fmt, createMips));
			memcpy(compressed.data(), payload, ddsGetImageByteCount(w, h, fmt, 1));

			// Compress mipmaps
			src = 0; tgt = 0; dw = w; dh = h;
			for (uint32_t m = 1; m < createMips; m++) {
				src += ddsGetImageByteCount(dw, dh, ucfmt, 1);
				tgt += ddsGetImageByteCount(dw, dh, fmt, 1);
				dw = std::max(1u, dw >> 1);
				dh = std::max(1u, dh >> 1);
				ddsCompressLevel(dw, dh, fmt, uncompressed.data() + src, compressed.data() + tgt);			
			}

			auto *surf = new VkSurfNative(context, swap);
			surf->flags = flags;
			surf->sourcePath = srcStr;
			surf->SetName(safeName);

			// Store Mip0 level for later use
			surf->compressedMip0.assign(payload, payload + ddsGetImageByteCount(w, h, fmt, 1));

			if (!surf->AllocateGpuImage(w, h, createMips, fmt, usage, alpha, false) ||
				!surf->UploadRaw(compressed.data(), compressed.size(), createMips)) {
				delete surf;
				return nullptr;
			}
			VkLogInfo("Compressed texture [%s] loaded with mipmap generator/compressor", debugName);
			return surf;
		}


		// Basic loader for compressed texture
		// Load the file 'as is' without format/mipmap change
		//
		assert(createMips <= fileMips);

		bool alpha = (flags & OAPISURFACE_NOALPHA) == 0;
		auto *surf = new VkSurfNative(context, swap);
		surf->flags      = flags;
		surf->sourcePath = srcStr;
		surf->SetName(safeName);

		// Store Mip0 level for later use
		surf->compressedMip0.assign(payload, payload + ddsGetImageByteCount(w, h, fmt, 1));

		if (!surf->AllocateGpuImage(w, h, createMips, fmt, usage, alpha, false) ||
			!surf->UploadRaw(payload, ddsGetImageByteCount(w, h, fmt, createMips), createMips)) {
			delete surf;
			return nullptr;
		}
		VkLogInfo("Compressed texture [%s] loaded with basic loader", debugName);
		return surf;
	}


	// Load uncompressed file with format conversion to BGRA or decode unsupported format
	//
	if ((fmt == VK_FORMAT_UNDEFINED) || secfmt || (flags & (OAPISURFACE_UNCOMPRESS | OAPISURFACE_GDI)))
	{
		const uint32_t bpp = hdr.ddspf.rgbBitCount;
		const size_t bytesPerPix = bpp / 8u;
		if (bytesPerPix == 0 || bytesPerPix > 4)
			return nullptr;

		std::vector<uint8_t> bgraAll;
		std::vector<size_t> mipOffsets;
		std::vector<size_t> mipSizes;
		size_t srcCursor = 0;
		bool alpha = ((hdr.ddspf.flags & (kDdpfAlpha | kDdpfAlphaOnly)) != 0) || (hdr.ddspf.aBitMask != 0);

		for (uint32_t m = 0; m < fileMips; ++m) {
			const uint32_t mw = std::max(1u, w >> m);
			const uint32_t mh = std::max(1u, h >> m);
			const size_t srcMipBytes = (size_t)mw * mh * bytesPerPix;
			if (srcCursor + srcMipBytes > payloadLen)
				break;

			const size_t dstOffset = bgraAll.size();
			const size_t dstMipBytes = (size_t)mw * mh * 4u;
			bgraAll.resize(dstOffset + dstMipBytes);

			const uint8_t *src = payload + srcCursor;
			uint8_t *dst = bgraAll.data() + dstOffset;
			const size_t numPix = (size_t)mw * mh;

			if (bpp == 32) {
				const bool swapRB = (hdr.ddspf.rBitMask == 0x000000FFu);
				const bool hasAMask = (hdr.ddspf.aBitMask != 0);
				for (size_t i = 0; i < numPix; ++i) {
					dst[i * 4 + 0] = swapRB ? src[i * 4 + 2] : src[i * 4 + 0];
					dst[i * 4 + 1] = src[i * 4 + 1];
					dst[i * 4 + 2] = swapRB ? src[i * 4 + 0] : src[i * 4 + 2];
					dst[i * 4 + 3] = hasAMask ? src[i * 4 + 3] : 255;
				}
			} else if (bpp == 24) {
				for (size_t i = 0; i < numPix; ++i) {
					dst[i * 4 + 0] = src[i * 3 + 0];
					dst[i * 4 + 1] = src[i * 3 + 1];
					dst[i * 4 + 2] = src[i * 3 + 2];
					dst[i * 4 + 3] = 255;
				}
			} else if (bpp == 16) {
				if (hdr.ddspf.rBitMask == 0x0F00u) {
					const bool hasA4 = (hdr.ddspf.aBitMask == 0xF000u);
					for (size_t i = 0; i < numPix; ++i) {
						const uint16_t v = (uint16_t)(src[i * 2 + 0] | (src[i * 2 + 1] << 8));
						dst[i * 4 + 0] = (uint8_t)((v & 0xFu) * 17u);
						dst[i * 4 + 1] = (uint8_t)(((v >> 4) & 0xFu) * 17u);
						dst[i * 4 + 2] = (uint8_t)(((v >> 8) & 0xFu) * 17u);
						dst[i * 4 + 3] = hasA4 ? (uint8_t)(((v >> 12) & 0xFu) * 17u) : 255;
					}
				} else {
					const bool is5551 = (hdr.ddspf.gBitMask == 0x03E0u);
					for (size_t i = 0; i < numPix; ++i) {
						const uint16_t v = (uint16_t)(src[i * 2 + 0] | (src[i * 2 + 1] << 8));
						if (is5551) {
							dst[i * 4 + 0] = (uint8_t)((v & 0x1Fu) * 255u / 31u);
							dst[i * 4 + 1] = (uint8_t)(((v >> 5) & 0x1Fu) * 255u / 31u);
							dst[i * 4 + 2] = (uint8_t)(((v >> 10) & 0x1Fu) * 255u / 31u);
							dst[i * 4 + 3] = (hdr.ddspf.aBitMask ? ((v & 0x8000u) ? 255 : 0) : 255);
						} else {
							DecodeRgb565(v, dst[i * 4 + 2], dst[i * 4 + 1], dst[i * 4 + 0]);
							dst[i * 4 + 3] = 255;
						}
					}
				}
			} else if (bpp == 8) {
				const bool isAlphaOnly = (hdr.ddspf.flags & kDdpfAlphaOnly) != 0 || (hdr.ddspf.aBitMask == 0xFFu && hdr.ddspf.rBitMask == 0);
				for (size_t i = 0; i < numPix; ++i) {
					const uint8_t v = src[i];
					if (isAlphaOnly) {
						dst[i * 4 + 0] = 255;
						dst[i * 4 + 1] = 255;
						dst[i * 4 + 2] = 255;
						dst[i * 4 + 3] = v;
					} else {
						dst[i * 4 + 0] = v;
						dst[i * 4 + 1] = v;
						dst[i * 4 + 2] = v;
						dst[i * 4 + 3] = 255;
					}
				}
			}

			mipOffsets.push_back(dstOffset);
			mipSizes.push_back(dstMipBytes);
			srcCursor += srcMipBytes;
		}

		if (mipOffsets.empty())
			return nullptr;

		if (flags & OAPISURFACE_NOALPHA)
			alpha = false;
		else if (flags & OAPISURFACE_ALPHA)
			alpha = true;
		if (flags & OAPISURFACE_RENDERTARGET)
			usage |= VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT;

		auto *surf = new VkSurfNative(context, swap);
		surf->flags = flags;
		surf->sourcePath = srcStr;
		surf->SetName(safeName);
		if (!surf->AllocateGpuImage(w, h, createMips, VK_FORMAT_B8G8R8A8_UNORM, usage, alpha, (flags & OAPISURFACE_RENDER3D) != 0) ||
			!surf->UploadMipChain(bgraAll.data(), bgraAll.size(), mipOffsets, mipSizes)) {
			delete surf;
			return nullptr;
		}
		if (createMips > mipOffsets.size()) surf->RegenerateMipmaps();

		VkLogInfo("Uncompressed texture [%s] loaded with B8G8R8A8 converter", debugName);
		return surf;
	}


	// Basic loader for uncompressed files ------------------------------------------------
	// Load the file 'as is' without format change
	//
	uint32_t mips_upload = ((fileMips == createMips) ? createMips : 1);
	uint32_t size = ddsGetImageByteCount(hdr.width, hdr.height, fmt, mips_upload);

	bool alpha = false;
	if (g_VkDX.find(fmt) != g_VkDX.end()) alpha = g_VkDX[fmt].alpha; 

	if (flags & OAPISURFACE_NOALPHA) alpha = false; // Disrecard alpha informatio
	if (flags & OAPISURFACE_RENDERTARGET) usage |= VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT;

	auto *surf = new VkSurfNative(context, swap);
	surf->flags = flags;
	surf->sourcePath = srcStr;
	surf->SetName(safeName);
	if (!surf->AllocateGpuImage(w, h, createMips, fmt, usage, alpha, (flags & OAPISURFACE_RENDER3D) != 0) ||
		!surf->UploadRaw(payload, size, mips_upload)) {
		delete surf;
		return nullptr;
	}
	if (createMips > mips_upload) surf->RegenerateMipmaps();

	VkLogInfo("Uncompressed texture [%s] loaded with basic loader", debugName);
	return surf;
}


VkSurfNative *VkSurfNative::LoadFromFile(
	VkSwapchain *swap, const char *fname, DWORD flags, bool bPath, bool loadAuxMaps)
{
	return LoadFromFile(*g_vkClient, *(swap->Context()), *swap, fname, flags, bPath, loadAuxMaps);
}


VkSurfNative *VkSurfNative::LoadFromFile(
	oapi::VulkanClient &client,
	VkContext &context,
	VkSwapchain &swap,
	const char *fname,
	DWORD flags,
	bool bPath,
	bool loadAuxMaps)
{
	if (!fname || !fname[0])
		return nullptr;

	if (flags & (OAPISURFACE_RENDER3D | OAPISURFACE_SKETCHPAD))
		flags |= OAPISURFACE_RENDERTARGET;
	if (flags & (OAPISURFACE_RENDERTARGET | OAPISURFACE_GDI | OAPISURFACE_SYSMEM))
		flags |= OAPISURFACE_UNCOMPRESS;

	char fullPath[MAX_PATH]{};
	if (bPath) {
		strncpy_s(fullPath, sizeof(fullPath), fname, _TRUNCATE);
	} else {
		if (!client.TexturePath(fname, fullPath)) {
			if (!(flags & OAPISURFACE_OPT)) oapiWriteLogV("[VK] File not found [%s]", fullPath);
			return nullptr;
		}
	}

	std::vector<uint8_t> fileBytes;
	if (!ReadAllFileBytes(fullPath, fileBytes) || fileBytes.size() < 4) {
		if (!(flags & OAPISURFACE_OPT)) oapiWriteLogV("Failed to load file [%s]", fullPath);
		return nullptr;
	}

	uint32_t magic = 0;
	std::memcpy(&magic, fileBytes.data(), sizeof(uint32_t));
	VkSurfNative *surf = nullptr;

	if (magic == kDdsMagic) {
		if (fileBytes.size() < 4 + sizeof(DdsHeader)) {
			oapiWriteLogV("[VK][ERR] Truncated DDS header [%s]", fname);
			return nullptr;
		}

		DdsHeader hdr{};
		std::memcpy(&hdr, fileBytes.data() + 4, sizeof(DdsHeader));

		surf = LoadFromDdsMemory(context, swap, fileBytes.data(), fileBytes.size(), fname, flags, fullPath);

		if (!surf) {
			oapiWriteLogV("[VK][ERR] Failed to load DDS file [%s]  Width=%u, Height=%u, Mips=%u", fname, hdr.width, hdr.height, hdr.mipMapCount);
			oapiWriteLogV("FourCC=0x%X, R=0x%X, G=0x%X, B=0x%X, A=0x%X",
				hdr.ddspf.fourCC, hdr.ddspf.rBitMask, hdr.ddspf.gBitMask, hdr.ddspf.bBitMask, hdr.ddspf.aBitMask);
			return nullptr;
		}
	} else {
		// Non-DDS image (PNG, JPG, BMP, TGA, or BMP/PNG with a .dds extension like Textures\adi.dds)
		int w = 0, h = 0, comp = 0;
		unsigned char* image_data = stbi_load_from_memory(fileBytes.data(), (int)fileBytes.size(), &w, &h, &comp, 4);
		if (image_data == nullptr || w <= 0 || h <= 0) {
			if (image_data) stbi_image_free(image_data);
			oapiWriteLogV("[VK] Failed to load image [%s]", fullPath);
			return nullptr;
		}

		VkImageUsageFlags usage =
			VK_IMAGE_USAGE_SAMPLED_BIT |
			VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
			VK_IMAGE_USAGE_TRANSFER_DST_BIT |
			VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT;

		surf = new VkSurfNative(context, swap);
		surf->flags = flags;
		surf->sourcePath = fullPath;
		surf->SetName(fname);
		if (!surf->AllocateGpuImage((uint32_t)w, (uint32_t)h, 1, VK_FORMAT_R8G8B8A8_UNORM, usage, false, (flags & OAPISURFACE_RENDER3D) != 0) ||
			!surf->UploadRaw(image_data, (uint32_t)(w * h * 4), 1)) {
			delete surf;
			stbi_image_free(image_data);
			oapiWriteLogV("Unknown error in file loading [%s]", fullPath);
			return nullptr;
		}
		stbi_image_free(image_data);
	}

	if (surf && loadAuxMaps && !bPath && ((flags & ~(OAPISURFACE_TEXTURE | OAPISURFACE_SHARED)) == 0)) {
		struct AuxEntry { uint32_t slot; const char *suffix; };
		static const AuxEntry kAuxTable[] = {
			{ MAP_HEAT,          "heat"   },
			{ MAP_NORMAL,        "norm"   },
			{ MAP_SPECULAR,      "spec"   },
			{ MAP_EMISSION,      "emis"   },
			{ MAP_ROUGHNESS,     "rghn"   },
			{ MAP_METALNESS,     "metal"  },
			{ MAP_REFLECTION,    "refl"   },
			{ MAP_TRANSLUCENCE,  "transl" },
			{ MAP_TRANSMITTANCE, "transm" }
		};
		for (const AuxEntry &e : kAuxTable) {
			char auxName[MAX_PATH]{};
			if (BuildAuxMapFilename(auxName, sizeof(auxName), fname, e.suffix)) {
				VkSurfNative *auxSurf = LoadFromFile(client, context, swap, auxName, OAPISURFACE_TEXTURE | OAPISURFACE_OPT, false, false);
				if (auxSurf)
					surf->SetMap(e.slot, auxSurf);
			}
		}
	}
	return surf;
}


bool VkSurfNative::WriteImage(const char* path, oapi::ImageFileFormat fmt, VkFormat filefmt)
{
	VkLogInfo("VkSurfNative::WriteImage(%s, 0x%X, 0x%X)", path, fmt, filefmt);
	VkLogDbg("Initial Format=0x%X Mips=%u Size=(%u, %u)", format, mipLevels, width, height);

	if (fmt == oapi::ImageFileFormat::IMAGE_DDS){
		if (ddsIsCompressed(filefmt)) {
			if ((width & 0x3) || (height & 0x3)) {
				VkLogWarn("VkSurfNative::WriteImage(%s) Image size not multiple of 4", path);
			}
		}
		// VK_FORMAT_R8G8B8A8_UNORM not supported by DDS.
		// VK_FORMAT_R8G8B8A8_UNORM is used by stb_x image library
		if ((filefmt == VK_FORMAT_UNDEFINED) && (format == VK_FORMAT_R8G8B8A8_UNORM)) filefmt = VK_FORMAT_B8G8R8A8_UNORM;
		if (filefmt == VK_FORMAT_R8G8B8A8_UNORM) filefmt = VK_FORMAT_B8G8R8A8_UNORM;
	}
	else {
		// format for .jpg, .png, .bmp
		filefmt = VK_FORMAT_R8G8B8A8_UNORM;
	}

	if (filefmt == VK_FORMAT_UNDEFINED) filefmt = format; // Save DDS 'as it'

	uint32_t w = 0, h = 0;
	std::vector<uint8_t> raw_image;
	std::vector<uint8_t> temp;
	std::vector<uint8_t> uncompressed;

	if (!ReadbackRaw(raw_image, w, h, mipLevels)) {
		VkLogErr("VkSurfNative::WriteImage(%s) write as (%s) ReadbackRaw Failed", name, path);
		return false;
	}

	// Data source reference
	std::vector<uint8_t> &srcref = raw_image;	//srcref to original data
	VkFormat srcFmt = format;
	VkFormat outFmt = filefmt;

	// Number of mipmaps needed
	uint32_t createMips = ddsGetLevelCount(width, height);
	bool bConverted = false;

	// Image format conversion is required, only convert main level
	//
	if (outFmt != srcFmt)
	{
		// If source is compressed, decompress first into one of following formats dependion on format
		// ucFmt = VK_FORMAT_R8G8B8A8_UNORM, VK_FORMAT_R8_UNORM or VK_FORMAT_R8G8_UNORM
		//
		if (ddsIsCompressed(format)) {
			bConverted = true;
			uint32_t nCh = 0;
			// Get decompressed data 'uncompressed' and format 'srcFmt'
			ddsDecompressLevel(w, h, format, srcFmt, nCh, raw_image.data(), uncompressed);
			srcref = uncompressed;		//srcref to decompressed data
			VkLogDbg("Decompressed to 0x%X", srcFmt);
		}

		// What is suited data format for uncompressed output
		if (ddsIsCompressed(filefmt)) outFmt = ddsDecompressFormat(filefmt);

		// Convert from srcFmt to outFmt -------------------------------------
		//
		if (outFmt != srcFmt)
		{
			bConverted = true;
			// Allocate storage for converted data
			temp.resize(ddsGetImageByteCount(w, h, outFmt, 1));

			uint16_t r = 0, g = 0, b = 0, a = 0;
			uint32_t i = 0, k = 0;
			uint32_t pixels = width * height;
			uint16_t *p16 = (uint16_t *)srcref.data();
			uint8_t  *p8 = (uint8_t *)srcref.data();

			for (uint32_t px = 0; px < pixels; px++) {
				// Source
				if (srcFmt == VK_FORMAT_R8G8B8A8_UNORM) r = p8[i++], g = p8[i++], b = p8[i++], a = p8[i++];
				if (srcFmt == VK_FORMAT_B8G8R8A8_UNORM) b = p8[i++], g = p8[i++], r = p8[i++], a = p8[i++];
				if (srcFmt == VK_FORMAT_R8_UNORM) r = g = b = p8[i++], a = 255;
				if (srcFmt == VK_FORMAT_R8G8_UNORM) r = p8[i++], g = p8[i++], b = 0, a = 255;
				if (srcFmt == VK_FORMAT_R5G6B5_UNORM_PACK16) ddsGetRGB565(p16[i++], r, g, b), a = 255;
				if (srcFmt == VK_FORMAT_A4R4G4B4_UNORM_PACK16) ddsGetARGB4444(p16[i++], r, g, b, a);
				// Target
				if (outFmt == VK_FORMAT_R8_UNORM) temp[k++] = r;
				if (outFmt == VK_FORMAT_R8G8_UNORM) temp[k++] = r, temp[k++] = g;
				if (outFmt == VK_FORMAT_B8G8R8A8_UNORM) temp[k++] = b, temp[k++] = g, temp[k++] = r, temp[k++] = a;
				if (outFmt == VK_FORMAT_R8G8B8A8_UNORM) temp[k++] = r, temp[k++] = g, temp[k++] = b, temp[k++] = a;
			}
			srcFmt = outFmt;	//New source format
			srcref = temp;		//srcref to converted data 'temp'
			VkLogDbg("WriteImage() Format change 0x%X to 0x%X", srcFmt, outFmt);
		}
	}

	if (fmt == oapi::ImageFileFormat::IMAGE_DDS)
	{
		//Are mipmaps missing ?
		//
		if (bConverted || (createMips > mipLevels))
		{
			bConverted = true;

			// Allocate space for full mipmap chain
			srcref.resize(ddsGetImageByteCount(w, h, srcFmt, createMips));

			// Create a full mipmap chain
			uint32_t dw = w, dh = h, nCh = 4;
			uint32_t src = 0;
			uint32_t tgt = ddsGetImageByteCount(w, h, srcFmt, 1);
			if (srcFmt == VK_FORMAT_R8_UNORM) nCh = 1;
			if (srcFmt == VK_FORMAT_R8G8_UNORM) nCh = 2;

			for (uint32_t m = 1; m < createMips; m++) {
				ddsGenerateMipSublevel(dw, dh, nCh, srcref.data() + src, srcref.data() + tgt);
				dw = std::max(1u, dw >> 1);
				dh = std::max(1u, dh >> 1);
				src = tgt;
				tgt += ddsGetImageByteCount(dw, dh, srcFmt, 1);
			}
			VkLogDbg("%u Mipmaps generated", createMips);
		}

		// Do we need to re-compress the data to a new format ?
		//
		if (ddsIsCompressed(filefmt) && (bConverted || (filefmt != format)))
		{
			std::vector<uint8_t> recompressed;
			recompressed.resize(ddsGetImageByteCount(w, h, filefmt, createMips));

			// Compress mipmaps
			uint32_t dw = w, dh = h;
			uint32_t src = 0;
			uint32_t tgt = 0;
			for (uint32_t m = 0; m < createMips; m++) {
				ddsCompressLevel(dw, dh, filefmt, srcref.data() + src, recompressed.data() + tgt);
				src += ddsGetImageByteCount(dw, dh, srcFmt, 1);
				tgt += ddsGetImageByteCount(dw, dh, filefmt, 1);
				dw = std::max(1u, dw >> 1);
				dh = std::max(1u, dh >> 1);
			}
			srcFmt = filefmt;
			srcref = recompressed;	//srcref to converted data 'recompressed'

			VkLogDbg("Compressed to 0x%X", filefmt);
		}

		// Data is now in wanted output file format, save the file
		//
		DdsHeader hdr = {};
		hdr.size = sizeof(DdsHeader);
		hdr.depth = 1;
		hdr.mipMapCount = bConverted ? createMips : mipLevels;
		hdr.width = width;
		hdr.height = height;
		hdr.ddspf.size = sizeof(DdsPixelFormat);
		hdr.flags = 0xF | 0x1000;

		if (hdr.mipMapCount > 1) hdr.flags |= 0x2000;

		if (ddsIsCompressed(srcFmt)) {
			auto y = g_VkDX.find(srcFmt);
			if (y != g_VkDX.end()) {
				hdr.ddspf.fourCC = y->second.fourCC;
				hdr.ddspf.flags = 0x4;
				hdr.pitchOrLinearSize = ddsGetImageByteCount(width, height, srcFmt, 1);
			}
		} else {
			auto y = g_VkDX.find(srcFmt);
			if (y != g_VkDX.end())
			{
				hdr.ddspf.fourCC = y->second.fourCC;
				hdr.ddspf.aBitMask = y->second.am;
				hdr.ddspf.rBitMask = y->second.rm;
				hdr.ddspf.gBitMask = y->second.gm;
				hdr.ddspf.bBitMask = y->second.bm;
				hdr.ddspf.rgbBitCount = ddsGetFormatSize(srcFmt);
				hdr.ddspf.flags = 0x40;
				hdr.pitchOrLinearSize = width * hdr.ddspf.rgbBitCount / 8;

				if (hdr.ddspf.aBitMask) hdr.ddspf.flags |= 0x1;
				if (hdr.ddspf.fourCC) hdr.ddspf.flags |= 0x4;

				if (srcFmt == VK_FORMAT_R8_UNORM) hdr.ddspf.flags = 0x20000;
				if (srcFmt == VK_FORMAT_R8G8_UNORM) hdr.ddspf.flags = 0x20001;
			}
		}

		if (hdr.pitchOrLinearSize == 0) {
			oapiWriteLogV("[VK][ERR] WriteImage() Unable to write file [%s] format 0x%X not supported", path, srcFmt);
			return false;
		}

		FILE* fp = fopen(path, "wb");
		if (!fp) { VkLogErr("[VK][ERR] WriteImage() Failed to create file [%s]", path); return false; }

		uint32_t magic = ' SDD';
		fwrite(&magic, 1, sizeof(magic), fp);
		fwrite(&hdr, 1, sizeof(hdr), fp);
		fwrite(srcref.data(), 1, srcref.size(), fp);
		fclose(fp);

		oapiWriteLogV("[VK] WriteImage() Image [%s] saved in Format=0x%X", path, srcFmt);
		return true;	
	}


	if (fmt == oapi::ImageFileFormat::IMAGE_JPG) {
		int rv = stbi_write_jpg(path, width, height, 4, srcref.data(), 75);
		if (rv == 0) {
			VkLogErr("[VK][ERR] Failed to write image [%s]  Format = JPG", path);
			return false;
		}
	}

	if (fmt == oapi::ImageFileFormat::IMAGE_PNG) {
		int rv = stbi_write_png(path, width, height, 4, srcref.data(), w * 4);
		if (rv == 0) {
			VkLogErr("[VK][ERR] Failed to write image [%s]  Format = PNG", path);
			return false;
		}
	}

	if (fmt == oapi::ImageFileFormat::IMAGE_BMP) {
		int rv = stbi_write_bmp(path, width, height, 4, srcref.data());
		if (rv == 0) {
			VkLogErr("[VK][ERR] Failed to write image [%s]  Format = BMP", path);
			return false;
		}
	}

	oapiWriteLogV("[VK] Image saved [%s]", path);
	return true;
}

bool VkSurfNative::CopyFromHBITMAP(HBITMAP hbm, int srcX, int srcY, int srcW, int srcH)
{
	if (!hbm || !ctx || !swapchain || width == 0 || height == 0)
		return false;

	if (IsCompressed() && !Decompress())
		return false;

	BITMAP bm{};
	if (GetObject(hbm, sizeof(bm), &bm) == 0)
		return false;
	if (srcW <= 0) srcW = bm.bmWidth;
	if (srcH <= 0) srcH = bm.bmHeight;

	HDC hdcSrc = CreateCompatibleDC(nullptr);
	HDC hdcDst = CreateCompatibleDC(nullptr);
	if (!hdcSrc || !hdcDst) {
		if (hdcSrc) DeleteDC(hdcSrc);
		if (hdcDst) DeleteDC(hdcDst);
		return false;
	}

	BITMAPINFO bmi{};
	bmi.bmiHeader.biSize        = sizeof(BITMAPINFOHEADER);
	bmi.bmiHeader.biWidth       = (LONG)width;
	bmi.bmiHeader.biHeight      = -(LONG)height;
	bmi.bmiHeader.biPlanes      = 1;
	bmi.bmiHeader.biBitCount    = 32;
	bmi.bmiHeader.biCompression = BI_RGB;

	void *dibBits = nullptr;
	HBITMAP hDib = CreateDIBSection(hdcDst, &bmi, DIB_RGB_COLORS, &dibBits, nullptr, 0);
	if (!hDib || !dibBits) {
		if (hDib) DeleteObject(hDib);
		DeleteDC(hdcDst);
		DeleteDC(hdcSrc);
		return false;
	}

	HGDIOBJ oldSrc = SelectObject(hdcSrc, hbm);
	HGDIOBJ oldDst = SelectObject(hdcDst, hDib);
	SetStretchBltMode(hdcDst, HALFTONE);
	StretchBlt(hdcDst, 0, 0, (int)width, (int)height, hdcSrc, srcX, srcY, srcW, srcH, SRCCOPY);
	GdiFlush();

	const size_t byteSize = (size_t)width * height * 4u;
	std::vector<uint8_t> bgra(byteSize);
	std::memcpy(bgra.data(), dibBits, byteSize);

	SelectObject(hdcDst, oldDst);
	SelectObject(hdcSrc, oldSrc);
	DeleteObject(hDib);
	DeleteDC(hdcDst);
	DeleteDC(hdcSrc);

	if (!hasAlpha) {
		for (size_t i = 3; i < byteSize; i += 4)
			bgra[i] = 255;
	}

	return UploadMipChain(bgra.data(), bgra.size(), { 0 }, { bgra.size() });
}

bool VkSurfNative::UploadBgra(const uint8_t *bgra, size_t byteSize)
{
	if (!bgra || IsCompressed() || format != VK_FORMAT_B8G8R8A8_UNORM)
		return false;
	if (byteSize != (size_t)width * height * 4u)
		return false;
	return UploadMipChain(bgra, byteSize, { 0 }, { byteSize });
}

bool VkSurfNative::Decompress()
{
	if (!IsCompressed())
		return true;
	if (compressedMip0.empty() || !ctx || !swapchain)
		return false;

	std::vector<uint8_t> bgra;
	bool decodedAlpha = false;
	DecompressBcImageToBgra(compressedMip0.data(), width, height, format, bgra, decodedAlpha);

	const uint32_t w = width;
	const uint32_t h = height;
	flags |= OAPISURFACE_RENDERTARGET | OAPISURFACE_TEXTURE | OAPISURFACE_UNCOMPRESS;

	VkImageUsageFlags usage =
		VK_IMAGE_USAGE_SAMPLED_BIT |
		VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
		VK_IMAGE_USAGE_TRANSFER_DST_BIT |
		VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT;

	if (!AllocateGpuImage(w, h, 1, VK_FORMAT_B8G8R8A8_UNORM, usage, decodedAlpha, (flags & OAPISURFACE_RENDER3D) != 0))
		return false;

	compressedMip0.clear();
	return UploadMipChain(bgra.data(), bgra.size(), { 0 }, { bgra.size() });
}


bool VkSurfNative::ReadbackRaw(std::vector<uint8_t> &outRaw, uint32_t &outWidth, uint32_t &outHeight, uint32_t mipLvl)
{
	if (!ctx || !swapchain || image == VK_NULL_HANDLE || width == 0 || height == 0)	return false;

	outWidth  = width;
	outHeight = height;

	if (!swapchain->FlushOffscreenCommands()) {	assert(false); return false; }

	const VkDeviceSize byteSize = (VkDeviceSize)ddsGetImageByteCount(width, height, format, mipLvl);

	VkBufferCreateInfo bufInfo{};
	bufInfo.sType       = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bufInfo.size        = byteSize;
	bufInfo.usage       = VK_BUFFER_USAGE_TRANSFER_DST_BIT;
	bufInfo.sharingMode = VK_SHARING_MODE_EXCLUSIVE;

	VmaAllocationCreateInfo allocInfo{};
	allocInfo.usage = VMA_MEMORY_USAGE_AUTO;
	allocInfo.flags = VMA_ALLOCATION_CREATE_HOST_ACCESS_RANDOM_BIT | VMA_ALLOCATION_CREATE_MAPPED_BIT;

	VkBuffer stagingBuf = VK_NULL_HANDLE;
	VmaAllocation stagingAlloc = VK_NULL_HANDLE;
	VmaAllocationInfo mapInfo{};
	VkResult vr = vmaCreateBuffer(ctx->Allocator(), &bufInfo, &allocInfo, &stagingBuf, &stagingAlloc, &mapInfo);
	if (vr != VK_SUCCESS || !mapInfo.pMappedData) {
		if (stagingBuf != VK_NULL_HANDLE)
			vmaDestroyBuffer(ctx->Allocator(), stagingBuf, stagingAlloc);
		return false;
	}

	VkCommandBuffer cmd = swapchain->OffscreenCommandBuffer();
	if (cmd == VK_NULL_HANDLE) {
		vmaDestroyBuffer(ctx->Allocator(), stagingBuf, stagingAlloc);
		return false;
	}

	if (mipLvl > 1 && mipsDirty)
		RegenerateMipmaps(cmd);

	const VkImageLayout prevLayout = currentLayout;
	TransitionToTransferSrc(cmd);

	std::vector<VkBufferImageCopy2> rgn(mipLvl);
	for (uint32_t m = 0; m < mipLvl; m++)
	{
		rgn[m] = {};
		rgn[m].sType = VK_STRUCTURE_TYPE_BUFFER_IMAGE_COPY_2;
		rgn[m].bufferOffset = ddsGetImageByteCount(width, height, format, m);
		rgn[m].bufferRowLength = 0; // Auto-calculated from imageExtent
		rgn[m].bufferImageHeight = 0; // -"-
		rgn[m].imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		rgn[m].imageSubresource.mipLevel = m;
		rgn[m].imageSubresource.baseArrayLayer = 0;
		rgn[m].imageSubresource.layerCount = 1;
		rgn[m].imageOffset = { 0, 0, 0 };
		rgn[m].imageExtent = { std::max(1u, width >> m), std::max(1u, height >> m), 1 };
	}

	VkCopyImageToBufferInfo2 copyInfo{};
	copyInfo.sType = VK_STRUCTURE_TYPE_COPY_IMAGE_TO_BUFFER_INFO_2;
	copyInfo.srcImage = image;
	copyInfo.srcImageLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
	copyInfo.dstBuffer = stagingBuf;
	copyInfo.regionCount = rgn.size();
	copyInfo.pRegions = rgn.data();

	vkCmdCopyImageToBuffer2(cmd, &copyInfo);
	
	// Push / Pop Layout ??
	if (prevLayout == VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
		TransitionToShaderRead(cmd);
	else if (prevLayout == VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL)
		TransitionToColorAttachment(cmd);
	else if (prevLayout == VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL)
		TransitionToTransferDst(cmd);
	else if (prevLayout == VK_IMAGE_LAYOUT_GENERAL)
		TransitionToHostAccess(cmd);

	const bool ok = swapchain->FlushOffscreenCommands();

	if (ok) {
		vmaInvalidateAllocation(ctx->Allocator(), stagingAlloc, 0, byteSize);
		outRaw.resize((size_t)byteSize);
		std::memcpy(outRaw.data(), mapInfo.pMappedData, (size_t)byteSize);
	}
	vmaDestroyBuffer(ctx->Allocator(), stagingBuf, stagingAlloc);

	return ok;
}


bool VkSurfNative::ReadbackBgra(std::vector<uint8_t> &outBgra, uint32_t &outWidth, uint32_t &outHeight)
{
	if (!ctx || !swapchain || image == VK_NULL_HANDLE || width == 0 || height == 0)
		return false;

	outWidth = width;
	outHeight = height;

	if (IsCompressed()) {
		if (compressedMip0.empty())
			return false;
		bool dummyAlpha = false;
		DecompressBcImageToBgra(compressedMip0.data(), width, height, format, outBgra, dummyAlpha);
		return true;
	}

	return ReadbackRaw(outBgra, outWidth, outHeight);
}


VkImageView VkSurfNative::GetRenderTargetView()
{
	if (mipLevels <= 1 && hasAlpha)
		return imageView;
	if (rtMip0View != VK_NULL_HANDLE)
		return rtMip0View;
	if (!ctx || image == VK_NULL_HANDLE)
		return VK_NULL_HANDLE;

	VkImageViewCreateInfo viewInfo{};
	viewInfo.sType    = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
	viewInfo.image    = image;
	viewInfo.viewType = VK_IMAGE_VIEW_TYPE_2D;
	viewInfo.format   = format;
	viewInfo.components.r = VK_COMPONENT_SWIZZLE_IDENTITY;
	viewInfo.components.g = VK_COMPONENT_SWIZZLE_IDENTITY;
	viewInfo.components.b = VK_COMPONENT_SWIZZLE_IDENTITY;
	viewInfo.components.a = VK_COMPONENT_SWIZZLE_IDENTITY;
	viewInfo.subresourceRange.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT;
	viewInfo.subresourceRange.baseMipLevel   = 0;
	viewInfo.subresourceRange.levelCount     = 1;
	viewInfo.subresourceRange.baseArrayLayer = 0;
	viewInfo.subresourceRange.layerCount     = 1;

	if (vkCreateImageView(ctx->Device(), &viewInfo, nullptr, &rtMip0View) != VK_SUCCESS)
		return VK_NULL_HANDLE;
	return rtMip0View;
}

bool VkSurfNative::EnsureTempBlitImage()
{
	if (tempBlitImage != VK_NULL_HANDLE && tempBlitView != VK_NULL_HANDLE)
		return true;
	if (!ctx || width == 0 || height == 0)
		return false;

	VkImageCreateInfo ici{};
	ici.sType         = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
	ici.imageType     = VK_IMAGE_TYPE_2D;
	ici.format        = format;
	ici.extent        = { width, height, 1 };
	ici.mipLevels     = 1;
	ici.arrayLayers   = 1;
	ici.samples       = VK_SAMPLE_COUNT_1_BIT;
	ici.tiling        = VK_IMAGE_TILING_OPTIMAL;
	ici.usage         = VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
	ici.sharingMode   = VK_SHARING_MODE_EXCLUSIVE;
	ici.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;

	VmaAllocationCreateInfo aci{};
	aci.usage = VMA_MEMORY_USAGE_AUTO_PREFER_DEVICE;

	if (vmaCreateImage(ctx->Allocator(), &ici, &aci, &tempBlitImage, &tempBlitAlloc, nullptr) != VK_SUCCESS) {
		tempBlitImage = VK_NULL_HANDLE;
		tempBlitAlloc = VK_NULL_HANDLE;
		return false;
	}

	VkImageViewCreateInfo ivci{};
	ivci.sType    = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
	ivci.image    = tempBlitImage;
	ivci.viewType = VK_IMAGE_VIEW_TYPE_2D;
	ivci.format   = format;
	ivci.components.r = VK_COMPONENT_SWIZZLE_IDENTITY;
	ivci.components.g = VK_COMPONENT_SWIZZLE_IDENTITY;
	ivci.components.b = VK_COMPONENT_SWIZZLE_IDENTITY;
	ivci.components.a = hasAlpha ? VK_COMPONENT_SWIZZLE_IDENTITY : VK_COMPONENT_SWIZZLE_ONE;
	ivci.subresourceRange.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT;
	ivci.subresourceRange.baseMipLevel   = 0;
	ivci.subresourceRange.levelCount     = 1;
	ivci.subresourceRange.baseArrayLayer = 0;
	ivci.subresourceRange.layerCount     = 1;

	if (vkCreateImageView(ctx->Device(), &ivci, nullptr, &tempBlitView) != VK_SUCCESS) {
		vmaDestroyImage(ctx->Allocator(), tempBlitImage, tempBlitAlloc);
		tempBlitImage = VK_NULL_HANDLE;
		tempBlitAlloc = VK_NULL_HANDLE;
		return false;
	}
	return true;
}


// -----------------------------------------------------------------------------------------------
//
const VkDescriptorSet VkSurfNative::GetSet(const VkDescriptorSetLayout lo)
{
	// See if a set is already allocated and bind
	if (Sets.find(lo) != Sets.end()) return Sets[lo];

	const VkDevice vkDevice = ctx->Device();

	auto pNorm = GetMap(MAP_NORMAL);
	auto pEmis = GetMap(MAP_EMISSION);
	auto pRoug = GetMap(MAP_ROUGHNESS);
	auto pMetl = GetMap(MAP_METALNESS);
	auto pSpec = GetMap(MAP_SPECULAR);
	auto pTrlu = GetMap(MAP_TRANSLUCENCE);
	auto pTrtm = GetMap(MAP_TRANSMITTANCE);
	auto pHeat = GetMap(MAP_HEAT);
	auto pRefl = GetMap(MAP_REFLECTION);	// Old PBR shader (obsolete)

	// Record map availability information to a constant buffer
	// This is constant data, does not change during existance of the surface.
	if (uboMaps == VK_NULL_HANDLE) {
		bMaps.bNorm = (pNorm != nullptr);
		bMaps.bEmis = (pEmis != nullptr);
		bMaps.bRoug = (pRoug != nullptr);
		bMaps.bMetl = (pMetl != nullptr);
		bMaps.bSpec = (pSpec != nullptr);
		bMaps.bTrlu = (pTrlu != nullptr);
		bMaps.bTrtm = (pTrtm != nullptr);
		bMaps.bHeat = (pHeat != nullptr);
		bMaps.bRefl = (pRefl != nullptr);
		uboMaps = new slmBuffer(VkSwapchain::kMaxFramesInFlight, sizeof(ubMaps), false, "uboMaps");
		uboMaps->Update(&bMaps);
	}

	// Create global Pool for descriptor sets
	//
	if (g_vkSurfNatDescPool == VK_NULL_HANDLE) {
		VkDescriptorPoolSize poolSize[2];
		poolSize[0].type = VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE;
		poolSize[0].descriptorCount = 4095;
		poolSize[1].type = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
		poolSize[1].descriptorCount = 1023;

		VkDescriptorPoolCreateInfo dpcInfo = {};
		dpcInfo.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
		dpcInfo.maxSets = 4095;
		dpcInfo.poolSizeCount = 2;
		dpcInfo.pPoolSizes = poolSize;
		if (vkCreateDescriptorPool(vkDevice, &dpcInfo, nullptr, &g_vkSurfNatDescPool) != VK_SUCCESS) {
			VkLogErr("VkSurfNative::GetDescriptorSet() vkCreateDescriptorPool Failed.");
			return VK_NULL_HANDLE;
		}
	}


	// Create a Set and bind textures to the Set
	//
	VkDescriptorSet set = VK_NULL_HANDLE;
	VkDescriptorSetAllocateInfo ai = {};
	ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
	ai.pNext = nullptr;
	ai.descriptorPool = g_vkSurfNatDescPool;
	ai.descriptorSetCount = 1;
	ai.pSetLayouts = &lo;

	if (vkAllocateDescriptorSets(vkDevice, &ai, &set) != VK_SUCCESS) {
		VkLogErr("vkAllocateDescriptorSets() Failed in VkSurfNative::GetDescriptorSet()");
		return VK_NULL_HANDLE;
	}

	if (lo == g_DescLo.Diffuse)
	{
		if (imageView)	slmBindImageToSet(vkDevice, set, 0, this);
		else			slmBindImageToSet(vkDevice, set, 0, g_pDiff_Dummy);
	}
	else
	if (lo == g_DescLo.Simplified)
	{
		if (imageView)	slmBindImageToSet(vkDevice, set, 0, this);
		else			slmBindImageToSet(vkDevice, set, 0, g_pDiff_Dummy);
		if (pNorm)		slmBindImageToSet(vkDevice, set, 1, pNorm);
		else			slmBindImageToSet(vkDevice, set, 1, g_pNorm_Dummy);
		if (pEmis)		slmBindImageToSet(vkDevice, set, 2, pEmis);
		else			slmBindImageToSet(vkDevice, set, 2, g_pEmis_Dummy);
						slmBindUniformToSet(vkDevice, set, 3, uboMaps->GetBuffer());
	} else
	if (lo == g_DescLo.Metalness)
	{
		if (imageView)	slmBindImageToSet(vkDevice, set, 0, this);
		else			slmBindImageToSet(vkDevice, set, 0, g_pDiff_Dummy);
		if (pRoug)		slmBindImageToSet(vkDevice, set, 1, pRoug);
		else			slmBindImageToSet(vkDevice, set, 1, g_pRoug_Dummy);
		if (pMetl)		slmBindImageToSet(vkDevice, set, 2, pMetl);
		else			slmBindImageToSet(vkDevice, set, 2, g_pMetl_Dummy);
		if (pNorm)		slmBindImageToSet(vkDevice, set, 3, pNorm);
		else			slmBindImageToSet(vkDevice, set, 3, g_pNorm_Dummy);
		if (pEmis)		slmBindImageToSet(vkDevice, set, 4, pEmis);
		else			slmBindImageToSet(vkDevice, set, 4, g_pEmis_Dummy);
						slmBindUniformToSet(vkDevice, set, 5, uboMaps->GetBuffer());
	} 
	else assert(false);	// Unknown, not yet implemented

	// Record sets for faster access, later..
	Sets[lo] = set;
	return set;
}


void VkSurfNative::RegenerateMipmaps()
{
	if (!swapchain) return;
	const bool recordingFrame = swapchain->IsFrameRecording();
	VkCommandBuffer cmd = recordingFrame ? swapchain->CurrentCommandBuffer() : swapchain->OffscreenCommandBuffer();
	if (cmd == VK_NULL_HANDLE) return;
	RegenerateMipmaps(cmd);
	if (!recordingFrame)
		swapchain->FlushOffscreenCommands();
}

void VkSurfNative::RegenerateMipmaps(VkCommandBuffer cmd)
{
	mipsDirty = false;
	if (mipLevels <= 1 || IsCompressed() || image == VK_NULL_HANDLE) {
		TransitionToShaderRead(cmd);
		return;
	}

	const bool fromHost = (currentLayout == VK_IMAGE_LAYOUT_GENERAL);

	// Transition mip 0 to TRANSFER_SRC and mips 1..N-1 to TRANSFER_DST
	VkImageMemoryBarrier2 initBarriers[2]{};
	initBarriers[0].sType               = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER_2;
	initBarriers[0].srcStageMask        = fromHost ? (VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT | VK_PIPELINE_STAGE_2_HOST_BIT)
	                                               : VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT;
	initBarriers[0].srcAccessMask       = fromHost ? (VK_ACCESS_2_MEMORY_WRITE_BIT | VK_ACCESS_2_HOST_WRITE_BIT)
	                                               : VK_ACCESS_2_MEMORY_WRITE_BIT;
	initBarriers[0].dstStageMask        = VK_PIPELINE_STAGE_2_TRANSFER_BIT;
	initBarriers[0].dstAccessMask       = VK_ACCESS_2_TRANSFER_READ_BIT;
	initBarriers[0].oldLayout           = currentLayout;
	initBarriers[0].newLayout           = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
	initBarriers[0].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	initBarriers[0].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	initBarriers[0].image               = image;
	initBarriers[0].subresourceRange    = { VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1 };

	initBarriers[1]                     = initBarriers[0];
	initBarriers[1].dstAccessMask       = VK_ACCESS_2_TRANSFER_WRITE_BIT;
	initBarriers[1].oldLayout           = VK_IMAGE_LAYOUT_UNDEFINED;
	initBarriers[1].newLayout           = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
	initBarriers[1].subresourceRange    = { VK_IMAGE_ASPECT_COLOR_BIT, 1, mipLevels - 1, 0, 1 };

	VkDependencyInfo dep{};
	dep.sType                   = VK_STRUCTURE_TYPE_DEPENDENCY_INFO;
	dep.imageMemoryBarrierCount = 2;
	dep.pImageMemoryBarriers    = initBarriers;
	vkCmdPipelineBarrier2(cmd, &dep);

	int32_t mipW = (int32_t)width;
	int32_t mipH = (int32_t)height;
	for (uint32_t m = 1; m < mipLevels; ++m) {
		const int32_t nextW = std::max(1, mipW >> 1);
		const int32_t nextH = std::max(1, mipH >> 1);

		VkImageBlit2 region{};
		region.sType             = VK_STRUCTURE_TYPE_IMAGE_BLIT_2;
		region.srcSubresource    = { VK_IMAGE_ASPECT_COLOR_BIT, m - 1, 0, 1 };
		region.srcOffsets[0]     = { 0, 0, 0 };
		region.srcOffsets[1]     = { mipW, mipH, 1 };
		region.dstSubresource    = { VK_IMAGE_ASPECT_COLOR_BIT, m, 0, 1 };
		region.dstOffsets[0]     = { 0, 0, 0 };
		region.dstOffsets[1]     = { nextW, nextH, 1 };

		VkBlitImageInfo2 blitInfo{};
		blitInfo.sType          = VK_STRUCTURE_TYPE_BLIT_IMAGE_INFO_2;
		blitInfo.srcImage       = image;
		blitInfo.srcImageLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
		blitInfo.dstImage       = image;
		blitInfo.dstImageLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
		blitInfo.regionCount    = 1;
		blitInfo.pRegions       = &region;
		blitInfo.filter         = VK_FILTER_LINEAR;
		vkCmdBlitImage2(cmd, &blitInfo);

		VkImageMemoryBarrier2 mipToSrc{};
		mipToSrc.sType               = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER_2;
		mipToSrc.srcStageMask        = VK_PIPELINE_STAGE_2_TRANSFER_BIT;
		mipToSrc.srcAccessMask       = VK_ACCESS_2_TRANSFER_WRITE_BIT;
		mipToSrc.dstStageMask        = VK_PIPELINE_STAGE_2_TRANSFER_BIT;
		mipToSrc.dstAccessMask       = VK_ACCESS_2_TRANSFER_READ_BIT;
		mipToSrc.oldLayout           = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
		mipToSrc.newLayout           = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
		mipToSrc.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		mipToSrc.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		mipToSrc.image               = image;
		mipToSrc.subresourceRange    = { VK_IMAGE_ASPECT_COLOR_BIT, m, 1, 0, 1 };

		dep.imageMemoryBarrierCount = 1;
		dep.pImageMemoryBarriers    = &mipToSrc;
		vkCmdPipelineBarrier2(cmd, &dep);

		mipW = nextW;
		mipH = nextH;
	}

	VkImageMemoryBarrier2 allToShader{};
	allToShader.sType               = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER_2;
	allToShader.srcStageMask        = VK_PIPELINE_STAGE_2_TRANSFER_BIT;
	allToShader.srcAccessMask       = VK_ACCESS_2_TRANSFER_READ_BIT | VK_ACCESS_2_TRANSFER_WRITE_BIT;
	allToShader.dstStageMask        = VK_PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT | VK_PIPELINE_STAGE_2_VERTEX_SHADER_BIT;
	allToShader.dstAccessMask       = VK_ACCESS_2_SHADER_READ_BIT;
	allToShader.oldLayout           = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
	allToShader.newLayout           = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
	allToShader.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	allToShader.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	allToShader.image               = image;
	allToShader.subresourceRange    = { VK_IMAGE_ASPECT_COLOR_BIT, 0, mipLevels, 0, 1 };

	dep.imageMemoryBarrierCount = 1;
	dep.pImageMemoryBarriers    = &allToShader;
	vkCmdPipelineBarrier2(cmd, &dep);
	currentLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
}

bool VkSurfNative::Fill(const RECT *rect, DWORD col)
{
	if (!ctx || !swapchain || width == 0 || height == 0)
		return false;
	if (IsCompressed() && !Decompress())
		return false;
	if (image == VK_NULL_HANDLE)
		return false;

	VkCommandBuffer cmd = swapchain->ActiveCommandBuffer();
	if (cmd == VK_NULL_HANDLE)
		return false;

	VkClearColorValue clearVal{};
	clearVal.float32[0] = (float)((col >> 16) & 0xFFu) / 255.0f;
	clearVal.float32[1] = (float)((col >> 8) & 0xFFu) / 255.0f;
	clearVal.float32[2] = (float)(col & 0xFFu) / 255.0f;
	clearVal.float32[3] = hasAlpha ? ((float)((col >> 24) & 0xFFu) / 255.0f) : 1.0f;

	const bool fullClear = (!rect) ||
		(rect->left <= 0 && rect->top <= 0 &&
		 rect->right >= (LONG)width &&
		 rect->bottom >= (LONG)height);

	if (fullClear) {
		TransitionToTransferDst(cmd);
		VkImageSubresourceRange range{};
		range.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT;
		range.baseMipLevel   = 0;
		range.levelCount     = mipLevels;
		range.baseArrayLayer = 0;
		range.layerCount     = 1;
		vkCmdClearColorImage(cmd, image, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, &clearVal, 1, &range);
		mipsDirty = false;
		return true;
	}

	const int32_t x0 = std::max<int32_t>(0, rect->left);
	const int32_t y0 = std::max<int32_t>(0, rect->top);
	const int32_t x1 = std::min<int32_t>((int32_t)width, rect->right);
	const int32_t y1 = std::min<int32_t>((int32_t)height, rect->bottom);
	if (x1 <= x0 || y1 <= y0)
		return true;

	VkImageView rtView = GetRenderTargetView();
	if (rtView == VK_NULL_HANDLE)
		return false;

	TransitionToColorAttachment(cmd);

	VkRenderingAttachmentInfo colorAtt{};
	colorAtt.sType       = VK_STRUCTURE_TYPE_RENDERING_ATTACHMENT_INFO;
	colorAtt.imageView   = rtView;
	colorAtt.imageLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
	colorAtt.loadOp      = VK_ATTACHMENT_LOAD_OP_LOAD;
	colorAtt.storeOp     = VK_ATTACHMENT_STORE_OP_STORE;

	VkRenderingInfo ri{};
	ri.sType                = VK_STRUCTURE_TYPE_RENDERING_INFO;
	ri.renderArea.offset    = { 0, 0 };
	ri.renderArea.extent    = { width, height };
	ri.layerCount           = 1;
	ri.colorAttachmentCount = 1;
	ri.pColorAttachments    = &colorAtt;

	vkCmdBeginRendering(cmd, &ri);

	VkClearAttachment ca{};
	ca.aspectMask       = VK_IMAGE_ASPECT_COLOR_BIT;
	ca.colorAttachment  = 0;
	ca.clearValue.color = clearVal;

	VkClearRect cr{};
	cr.rect.offset    = { x0, y0 };
	cr.rect.extent    = { (uint32_t)(x1 - x0), (uint32_t)(y1 - y0) };
	cr.baseArrayLayer = 0;
	cr.layerCount     = 1;
	vkCmdClearAttachments(cmd, 1, &ca, 1, &cr);

	vkCmdEndRendering(cmd);

	MarkMipsDirty();
	return true;
}

/*
HDC VkSurfNative::GetDC()
{
	if (!ctx || !swapchain || width == 0 || height == 0)
		return nullptr;
	if (gdiOpen) {
		VkLogWarn("VkSurfNative::GetDC called while DC is already open on '%s'", name);
		return nullptr;
	}
	if (IsCompressed() && !Decompress())
		return nullptr;

	const size_t byteSize = (size_t)width * height * 4u;

	if (!gdiMemDC) {
		gdiMemDC = CreateCompatibleDC(nullptr);
		if (!gdiMemDC)
			return nullptr;

		BITMAPINFO bmi{};
		bmi.bmiHeader.biSize        = sizeof(BITMAPINFOHEADER);
		bmi.bmiHeader.biWidth       = (LONG)width;
		bmi.bmiHeader.biHeight      = -(LONG)height; // top-down DIB
		bmi.bmiHeader.biPlanes      = 1;
		bmi.bmiHeader.biBitCount    = 32;
		bmi.bmiHeader.biCompression = BI_RGB;

		void *bits = nullptr;
		gdiBitmap = CreateDIBSection(gdiMemDC, &bmi, DIB_RGB_COLORS, &bits, nullptr, 0);
		if (!gdiBitmap || !bits) {
			DestroyGdiResources();
			return nullptr;
		}
		gdiBits = static_cast<uint8_t *>(bits);
		gdiOldObj = SelectObject(gdiMemDC, gdiBitmap);

		if (!hasAlpha) {
			for (size_t i = 3; i < byteSize; i += 4)
				gdiBits[i] = 255;
		}
	}

	if (gpuDirty && currentLayout != VK_IMAGE_LAYOUT_UNDEFINED && !swapchain->IsFrameRecording()) {
		std::vector<uint8_t> readback;
		uint32_t rw = 0, rh = 0;
		if (ReadbackBgra(readback, rw, rh) && readback.size() == byteSize) {
			std::memcpy(gdiBits, readback.data(), byteSize);
			gpuDirty = false;
		}
	}

	if (hasAlpha) {
		gdiPreSnapshot.resize(byteSize);
		std::memcpy(gdiPreSnapshot.data(), gdiBits, byteSize);
	}

	gdiOpen = true;
	return gdiMemDC;
}

void VkSurfNative::ReleaseDC(HDC hDC)
{
	if (!gdiOpen || !hDC || hDC != gdiMemDC || !gdiBits)
		return;

	GdiFlush();
	gdiOpen = false;

	const size_t byteSize = (size_t)width * height * 4u;
	if (!hasAlpha) {
		for (size_t i = 3; i < byteSize; i += 4)
			gdiBits[i] = 255;
	} else if (gdiPreSnapshot.size() == byteSize) {
		const auto *beforePx = reinterpret_cast<const uint32_t *>(gdiPreSnapshot.data());
		auto *afterPx = reinterpret_cast<uint32_t *>(gdiBits);
		const size_t numPix = (size_t)width * height;
		for (size_t i = 0; i < numPix; ++i) {
			if (afterPx[i] != beforePx[i] && (afterPx[i] & 0xFF000000u) == 0)
				afterPx[i] |= 0xFF000000u;
		}
	}

	if (UploadMipChain(gdiBits, byteSize, { 0 }, { byteSize }))
		gpuDirty = false;
}
*/

#ifdef _WIN32
HDC VkSurfNative::GetDC()
{
	if (!ctx || !swapchain || width == 0 || height == 0) 
		return nullptr;

	if (!hostVisible || pitch == 0) { oapiWriteLog("[VK][ERR] GetDC() Host not visible"); return nullptr; }

	if (gdiOpen) {
		VkLogWarn("VkSurfNative::GetDC called while DC is already open on '%s'", name);
		return nullptr;
	}
	if (IsCompressed() && !Decompress()) {
		oapiWriteLog("[VK][ERR] GetDC() Decompression failed");
		return nullptr;
	}

	// Flush all pending GPU instructions before mapping a surface
	const bool recordingFrame = swapchain->IsFrameRecording();
	VkCommandBuffer cmd = recordingFrame ? swapchain->CurrentCommandBuffer() : swapchain->OffscreenCommandBuffer();
	TransitionToHostAccess(cmd);
	swapchain->FlushOffscreenCommands();

	if (vmaMapMemory(ctx->Allocator(), allocation, (void**)&MemoryDC.pMemory) == VK_SUCCESS)
	{
		MemoryDC.Format = D3DDDIFMT_A8R8G8B8; // D3DDDIFMT_R5G6B5; 
		MemoryDC.Width = width;
		MemoryDC.Height = height;
		MemoryDC.Pitch = pitch;
		MemoryDC.hDeviceDc = g_gdiMemDC;
		MemoryDC.pColorTable = nullptr;

		if (D3DKMTCreateDCFromMemory(&MemoryDC)) {
			oapiWriteLog("[VK][ERR] D3DKMTCreateDCFromMemory() Failed.");
			vmaUnmapMemory(ctx->Allocator(), allocation);
			return nullptr;
		}
		gdiOpen = true;
		return MemoryDC.hDc;
	}
	else oapiWriteLog("[VK][ERR] vmaMapMemory Failed.");
	return nullptr;
}

void VkSurfNative::ReleaseDC(HDC hDC)
{
	if (!gdiOpen || !hDC || hDC != MemoryDC.hDc) { oapiWriteLog("[VK][ERR] ReleaseDC() Failed."); return; }

	GdiFlush();
	gdiOpen = false;
	MarkMipsDirty();

	_D3DKMT_DESTROYDCFROMMEMORY dc_rel;
	dc_rel.hBitmap = MemoryDC.hBitmap;
	dc_rel.hDc = MemoryDC.hDc;
	D3DKMTDestroyDCFromMemory(&dc_rel);

	MemoryDC = {};
	vmaUnmapMemory(ctx->Allocator(), allocation);
	vmaFlushAllocation(ctx->Allocator(), allocation, 0, VK_WHOLE_SIZE);
}

#else
HDC VkSurfNative::GetDC() {	return nullptr; }
void VkSurfNative::ReleaseDC(HDC hDC) { }
#endif

