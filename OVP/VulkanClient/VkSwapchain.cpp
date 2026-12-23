// ==============================================================
// VkSwapchain.cpp
// Swapchain, persistent scene target and 2-frames-in-flight loop
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkAbstract.h"
#include "VkSwapchain.h"
#include "VkContext.h"
#include "VkLog.h"
#include <algorithm>
#include <cstring>

namespace {

const char *PresentModeName(VkPresentModeKHR mode)
{
	switch (mode) {
	case VK_PRESENT_MODE_IMMEDIATE_KHR:    return "IMMEDIATE";
	case VK_PRESENT_MODE_MAILBOX_KHR:      return "MAILBOX";
	case VK_PRESENT_MODE_FIFO_KHR:         return "FIFO";
	case VK_PRESENT_MODE_FIFO_RELAXED_KHR: return "FIFO_RELAXED";
	default:                               return "OTHER";
	}
}

VkFormat SelectSceneDepthFormat(VkPhysicalDevice physDev)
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

void RecordImageBarrier(
	VkCommandBuffer cmd,
	VkImage image,
	VkImageLayout oldLayout,
	VkImageLayout newLayout,
	VkPipelineStageFlags2 srcStage,
	VkAccessFlags2 srcAccess,
	VkPipelineStageFlags2 dstStage,
	VkAccessFlags2 dstAccess,
	VkImageAspectFlags aspectMask = VK_IMAGE_ASPECT_COLOR_BIT)
{
	VkImageMemoryBarrier2 barrier{};
	barrier.sType               = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER_2;
	barrier.srcStageMask        = srcStage;
	barrier.srcAccessMask       = srcAccess;
	barrier.dstStageMask        = dstStage;
	barrier.dstAccessMask       = dstAccess;
	barrier.oldLayout           = oldLayout;
	barrier.newLayout           = newLayout;
	barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	barrier.image               = image;
	barrier.subresourceRange.aspectMask     = aspectMask;
	barrier.subresourceRange.baseMipLevel   = 0;
	barrier.subresourceRange.levelCount     = 1;
	barrier.subresourceRange.baseArrayLayer = 0;
	barrier.subresourceRange.layerCount     = 1;

	VkDependencyInfo dep{};
	dep.sType                   = VK_STRUCTURE_TYPE_DEPENDENCY_INFO;
	dep.imageMemoryBarrierCount = 1;
	dep.pImageMemoryBarriers    = &barrier;
	vkCmdPipelineBarrier2(cmd, &dep);
}

} // namespace

VkSwapchain::~VkSwapchain()
{
	Destroy();
}

bool VkSwapchain::Create(VkContext &context, uint32_t width, uint32_t height, bool disableVSync)
{
	Destroy();

	ctx = &context;
	noVSync = disableVSync;

	if (CreateFrameResources() &&
		CreateSwapchainInternal(width, height) &&
		CreateSceneTarget(swapchain.extent.width, swapchain.extent.height))
	{
		return true;
	}

	Destroy();
	return false;
}

void VkSwapchain::Destroy()
{
	if (ctx && ctx->Device() != VK_NULL_HANDLE)
		vkDeviceWaitIdle(ctx->Device());

	DestroySceneTarget();
	DestroySwapchainInternal();
	DestroyFrameResources();

	ctx = nullptr;
	currentFrame = 0;
	currentImageIndex = 0;
	frameRecording = false;
	frameReadyToPresent = false;
	needsRecreate = false;
}

bool VkSwapchain::Recreate(uint32_t width, uint32_t height)
{
	if (!ctx || width == 0 || height == 0)
		return false;

	vkDeviceWaitIdle(ctx->Device());
	needsRecreate = false;

	if (!CreateSwapchainInternal(width, height))
		return false;

	if (sceneImage == VK_NULL_HANDLE ||
		sceneExtent.width != swapchain.extent.width ||
		sceneExtent.height != swapchain.extent.height)
	{
		if (!CreateSceneTarget(swapchain.extent.width, swapchain.extent.height))
			return false;
	}

	return true;
}

bool VkSwapchain::CreateSwapchainInternal(uint32_t width, uint32_t height)
{
	vkb::SwapchainBuilder builder(ctx->VkbDevice());
	builder.set_desired_extent(width, height)
		.set_desired_min_image_count(kMaxFramesInFlight + 1)
		.set_desired_format({ VK_FORMAT_B8G8R8A8_UNORM, VK_COLOR_SPACE_SRGB_NONLINEAR_KHR })
		.add_fallback_format({ VK_FORMAT_R8G8B8A8_UNORM, VK_COLOR_SPACE_SRGB_NONLINEAR_KHR })
		.set_image_usage_flags(VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT);

	if (noVSync) {
		builder.set_desired_present_mode(VK_PRESENT_MODE_IMMEDIATE_KHR)
			.add_fallback_present_mode(VK_PRESENT_MODE_MAILBOX_KHR)
			.add_fallback_present_mode(VK_PRESENT_MODE_FIFO_KHR);
	} else {
		builder.set_desired_present_mode(VK_PRESENT_MODE_FIFO_KHR);
	}

	if (swapchain.swapchain != VK_NULL_HANDLE)
		builder.set_old_swapchain(swapchain);

	auto scRet = builder.build();
	if (!scRet) {
		VkLogErr("Swapchain creation failed: %s (VkResult=%d)",
			scRet.error().message().c_str(), (int)scRet.vk_result());
		return false;
	}

	DestroySwapchainInternal();
	swapchain = scRet.value();

	auto imgRet = swapchain.get_images();
	auto viewRet = swapchain.get_image_views();
	if (!imgRet || !viewRet) {
		VkLogErr("Failed to retrieve swapchain images/views");
		return false;
	}
	images = imgRet.value();
	imageViews = viewRet.value();

	VkSemaphoreCreateInfo sci{};
	sci.sType = VK_STRUCTURE_TYPE_SEMAPHORE_CREATE_INFO;
	renderFinishedSemaphores.resize(images.size(), VK_NULL_HANDLE);
	for (size_t i = 0; i < images.size(); ++i) {
		VkResult res = vkCreateSemaphore(ctx->Device(), &sci, nullptr, &renderFinishedSemaphores[i]);
		if (res != VK_SUCCESS) {
			VkLogErr("vkCreateSemaphore (renderFinished[%zu]) failed (VkResult=%d)", i, (int)res);
			return false;
		}
	}

	VkLogInfo("Swapchain %ux%u (%u images, format %d, present %s)",
		swapchain.extent.width, swapchain.extent.height,
		swapchain.image_count, (int)swapchain.image_format,
		PresentModeName(swapchain.present_mode));
	return true;
}

void VkSwapchain::DestroySwapchainInternal()
{
	if (!ctx || ctx->Device() == VK_NULL_HANDLE)
		return;

	for (VkSemaphore sem : renderFinishedSemaphores) {
		if (sem != VK_NULL_HANDLE)
			vkDestroySemaphore(ctx->Device(), sem, nullptr);
	}
	renderFinishedSemaphores.clear();

	if (!imageViews.empty()) {
		swapchain.destroy_image_views(imageViews);
		imageViews.clear();
	}
	images.clear();

	if (swapchain.swapchain != VK_NULL_HANDLE) {
		vkb::destroy_swapchain(swapchain);
		swapchain = vkb::Swapchain{};
	}
}

bool VkSwapchain::CreateSceneTarget(uint32_t width, uint32_t height)
{
	DestroySceneTarget();

	VkImageCreateInfo ici{};
	ici.sType         = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
	ici.imageType     = VK_IMAGE_TYPE_2D;
	ici.format        = sceneFormat;
	ici.extent        = { width, height, 1 };
	ici.mipLevels     = 1;
	ici.arrayLayers   = 1;
	ici.samples       = VK_SAMPLE_COUNT_1_BIT;
	ici.tiling        = VK_IMAGE_TILING_OPTIMAL;
	ici.usage         = VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT |
		VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
		VK_IMAGE_USAGE_TRANSFER_DST_BIT |
		VK_IMAGE_USAGE_SAMPLED_BIT;
	ici.sharingMode   = VK_SHARING_MODE_EXCLUSIVE;
	ici.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;

	VmaAllocationCreateInfo aci{};
	aci.usage = VMA_MEMORY_USAGE_AUTO_PREFER_DEVICE;

	VkResult res = vmaCreateImage(ctx->Allocator(), &ici, &aci, &sceneImage, &sceneAlloc, nullptr);
	if (res != VK_SUCCESS) {
		VkLogErr("vmaCreateImage (sceneTarget %ux%u) failed (VkResult=%d)", width, height, (int)res);
		sceneImage = VK_NULL_HANDLE;
		sceneAlloc = VK_NULL_HANDLE;
		return false;
	}

	VkImageViewCreateInfo ivci{};
	ivci.sType    = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
	ivci.image    = sceneImage;
	ivci.viewType = VK_IMAGE_VIEW_TYPE_2D;
	ivci.format   = sceneFormat;
	ivci.subresourceRange.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT;
	ivci.subresourceRange.baseMipLevel   = 0;
	ivci.subresourceRange.levelCount     = 1;
	ivci.subresourceRange.baseArrayLayer = 0;
	ivci.subresourceRange.layerCount     = 1;

	res = vkCreateImageView(ctx->Device(), &ivci, nullptr, &sceneView);
	if (res != VK_SUCCESS) {
		VkLogErr("vkCreateImageView (sceneTarget) failed (VkResult=%d)", (int)res);
		DestroySceneTarget();
		return false;
	}

	depthFormat = SelectSceneDepthFormat(ctx->PhysicalDevice());

	VkImageCreateInfo dci{};
	dci.sType         = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
	dci.imageType     = VK_IMAGE_TYPE_2D;
	dci.format        = depthFormat;
	dci.extent        = { width, height, 1 };
	dci.mipLevels     = 1;
	dci.arrayLayers   = 1;
	dci.samples       = VK_SAMPLE_COUNT_1_BIT;
	dci.tiling        = VK_IMAGE_TILING_OPTIMAL;
	dci.usage         = VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT;
	dci.sharingMode   = VK_SHARING_MODE_EXCLUSIVE;
	dci.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;

	res = vmaCreateImage(ctx->Allocator(), &dci, &aci, &depthImage, &depthAlloc, nullptr);
	if (res != VK_SUCCESS) {
		VkLogErr("vmaCreateImage (sceneDepth %ux%u) failed (VkResult=%d)", width, height, (int)res);
		depthImage = VK_NULL_HANDLE;
		depthAlloc = VK_NULL_HANDLE;
		DestroySceneTarget();
		return false;
	}

	VkImageViewCreateInfo divci{};
	divci.sType    = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
	divci.image    = depthImage;
	divci.viewType = VK_IMAGE_VIEW_TYPE_2D;
	divci.format   = depthFormat;
	divci.subresourceRange.aspectMask = VK_IMAGE_ASPECT_DEPTH_BIT;
	if (DepthHasStencil())
		divci.subresourceRange.aspectMask |= VK_IMAGE_ASPECT_STENCIL_BIT;
	divci.subresourceRange.baseMipLevel   = 0;
	divci.subresourceRange.levelCount     = 1;
	divci.subresourceRange.baseArrayLayer = 0;
	divci.subresourceRange.layerCount     = 1;

	res = vkCreateImageView(ctx->Device(), &divci, nullptr, &depthView);
	if (res != VK_SUCCESS) {
		VkLogErr("vkCreateImageView (sceneDepth) failed (VkResult=%d)", (int)res);
		DestroySceneTarget();
		return false;
	}

	sceneExtent = { width, height };
	sceneLayout = VK_IMAGE_LAYOUT_UNDEFINED;
	depthLayout = VK_IMAGE_LAYOUT_UNDEFINED;
	return true;
}

void VkSwapchain::DestroySceneTarget()
{
	if (!ctx || ctx->Device() == VK_NULL_HANDLE)
		return;

	if (depthView != VK_NULL_HANDLE) {
		vkDestroyImageView(ctx->Device(), depthView, nullptr);
		depthView = VK_NULL_HANDLE;
	}
	if (depthImage != VK_NULL_HANDLE && ctx->Allocator() != VK_NULL_HANDLE) {
		vmaDestroyImage(ctx->Allocator(), depthImage, depthAlloc);
		depthImage = VK_NULL_HANDLE;
		depthAlloc = VK_NULL_HANDLE;
	}
	depthLayout = VK_IMAGE_LAYOUT_UNDEFINED;

	if (sceneView != VK_NULL_HANDLE) {
		vkDestroyImageView(ctx->Device(), sceneView, nullptr);
		sceneView = VK_NULL_HANDLE;
	}
	if (sceneImage != VK_NULL_HANDLE && ctx->Allocator() != VK_NULL_HANDLE) {
		vmaDestroyImage(ctx->Allocator(), sceneImage, sceneAlloc);
		sceneImage = VK_NULL_HANDLE;
		sceneAlloc = VK_NULL_HANDLE;
	}
	sceneExtent = { 0, 0 };
	sceneLayout = VK_IMAGE_LAYOUT_UNDEFINED;
}

bool VkSwapchain::CreateFrameResources()
{
	VkCommandPoolCreateInfo cpci{};
	cpci.sType            = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
	cpci.flags            = VK_COMMAND_POOL_CREATE_TRANSIENT_BIT;
	cpci.queueFamilyIndex = ctx->GraphicsQueueFamily();

	VkSemaphoreCreateInfo sci{};
	sci.sType = VK_STRUCTURE_TYPE_SEMAPHORE_CREATE_INFO;

	VkFenceCreateInfo fci{};
	fci.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
	fci.flags = VK_FENCE_CREATE_SIGNALED_BIT;

	for (uint32_t i = 0; i < kMaxFramesInFlight; ++i) {
		if (vkCreateCommandPool(ctx->Device(), &cpci, nullptr, &frames[i].cmdPool) != VK_SUCCESS) {
			VkLogErr("vkCreateCommandPool (frame %u) failed", i);
			return false;
		}

		VkCommandBufferAllocateInfo cbai{};
		cbai.sType              = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
		cbai.commandPool        = frames[i].cmdPool;
		cbai.level              = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
		cbai.commandBufferCount = 1;
		if (vkAllocateCommandBuffers(ctx->Device(), &cbai, &frames[i].cmd) != VK_SUCCESS) {
			VkLogErr("vkAllocateCommandBuffers (frame %u) failed", i);
			return false;
		}

		if (vkCreateSemaphore(ctx->Device(), &sci, nullptr, &frames[i].imageAvailable) != VK_SUCCESS ||
			vkCreateFence(ctx->Device(), &fci, nullptr, &frames[i].inFlight) != VK_SUCCESS)
		{
			VkLogErr("Frame sync creation (frame %u) failed", i);
			return false;
		}

		if (vkCreateCommandPool(ctx->Device(), &cpci, nullptr, &frames[i].offscreenPool) != VK_SUCCESS) {
			VkLogErr("vkCreateCommandPool (offscreen %u) failed", i);
			return false;
		}

		cbai.commandPool = frames[i].offscreenPool;
		if (vkAllocateCommandBuffers(ctx->Device(), &cbai, &frames[i].cmdOffscreen) != VK_SUCCESS) {
			VkLogErr("vkAllocateCommandBuffers (offscreen %u) failed", i);
			return false;
		}
	}

	if (vkCreateFence(ctx->Device(), &fci, nullptr, &offscreenFence) != VK_SUCCESS) {
		VkLogErr("Offscreen sync fence creation failed");
		return false;
	}

	return true;
}

void VkSwapchain::DrainDeferredStaging(std::vector<DeferredBuffer> &buffers)
{
	if (ctx && ctx->Allocator() != VK_NULL_HANDLE) {
		for (const DeferredBuffer &db : buffers) {
			if (db.buf != VK_NULL_HANDLE)
				vmaDestroyBuffer(ctx->Allocator(), db.buf, db.alloc);
		}
	}
	buffers.clear();
}

void VkSwapchain::DestroyFrameResources()
{
	if (!ctx || ctx->Device() == VK_NULL_HANDLE)
		return;

	if (offscreenFence != VK_NULL_HANDLE) {
		vkDestroyFence(ctx->Device(), offscreenFence, nullptr);
		offscreenFence = VK_NULL_HANDLE;
	}

	for (uint32_t i = 0; i < kMaxFramesInFlight; ++i) {
		DrainDeferredStaging(frames[i].offscreenDeferredStaging);
		if (frames[i].offscreenPool != VK_NULL_HANDLE) {
			vkDestroyCommandPool(ctx->Device(), frames[i].offscreenPool, nullptr);
			frames[i].offscreenPool = VK_NULL_HANDLE;
			frames[i].cmdOffscreen = VK_NULL_HANDLE;
		}
		frames[i].offscreenRecording = false;
		frames[i].offscreenHasWork = false;

		DrainDeferredStaging(frames[i].deferredStaging);
		if (frames[i].inFlight != VK_NULL_HANDLE) {
			vkDestroyFence(ctx->Device(), frames[i].inFlight, nullptr);
			frames[i].inFlight = VK_NULL_HANDLE;
		}
		if (frames[i].imageAvailable != VK_NULL_HANDLE) {
			vkDestroySemaphore(ctx->Device(), frames[i].imageAvailable, nullptr);
			frames[i].imageAvailable = VK_NULL_HANDLE;
		}
		if (frames[i].cmdPool != VK_NULL_HANDLE) {
			vkDestroyCommandPool(ctx->Device(), frames[i].cmdPool, nullptr);
			frames[i].cmdPool = VK_NULL_HANDLE;
			frames[i].cmd = VK_NULL_HANDLE;
		}
	}
}

void VkSwapchain::TransitionSceneLayout(
	VkCommandBuffer cmd,
	VkImageLayout newLayout,
	VkPipelineStageFlags2 srcStage,
	VkAccessFlags2 srcAccess,
	VkPipelineStageFlags2 dstStage,
	VkAccessFlags2 dstAccess)
{
	if (sceneLayout == newLayout) {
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

	RecordImageBarrier(cmd, sceneImage, sceneLayout, newLayout,
		srcStage, srcAccess, dstStage, dstAccess);
	sceneLayout = newLayout;
}

void VkSwapchain::TransitionDepthLayout(
	VkCommandBuffer cmd,
	VkImageLayout newLayout,
	VkPipelineStageFlags2 srcStage,
	VkAccessFlags2 srcAccess,
	VkPipelineStageFlags2 dstStage,
	VkAccessFlags2 dstAccess)
{
	if (depthImage == VK_NULL_HANDLE)
		return;

	if (depthLayout == newLayout) {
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
		return;
	}

	VkImageAspectFlags aspect = VK_IMAGE_ASPECT_DEPTH_BIT;
	if (DepthHasStencil())
		aspect |= VK_IMAGE_ASPECT_STENCIL_BIT;

	RecordImageBarrier(cmd, depthImage, depthLayout, newLayout,
		srcStage, srcAccess, dstStage, dstAccess, aspect);
	depthLayout = newLayout;
}

VkCommandBuffer VkSwapchain::OffscreenCommandBuffer()
{
	if (!ctx)
		return VK_NULL_HANDLE;

	FrameSync &f = frames[currentFrame];
	if (f.cmdOffscreen == VK_NULL_HANDLE)
		return VK_NULL_HANDLE;

	if (!f.offscreenRecording) {
		// Wait on f.inFlight before reusing this slot's offscreen pool / Pad+Blit arenas,
		// unless BeginFrame() already waited and reset f.inFlight for the active frame.
		if (!frameRecording &&
			vkWaitForFences(ctx->Device(), 1, &f.inFlight, VK_TRUE, UINT64_MAX) != VK_SUCCESS)
		{
			return VK_NULL_HANDLE;
		}

		DrainDeferredStaging(f.offscreenDeferredStaging);
		vkResetCommandPool(ctx->Device(), f.offscreenPool, 0);
		++f.offscreenGeneration;

		VkCommandBufferBeginInfo cbbi{};
		cbbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
		cbbi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
		if (vkBeginCommandBuffer(f.cmdOffscreen, &cbbi) != VK_SUCCESS)
			return VK_NULL_HANDLE;

		f.offscreenRecording = true;
	}

	f.offscreenHasWork = true;
	return f.cmdOffscreen;
}

void VkSwapchain::DeferStagingFree(VkBuffer buf, VmaAllocation alloc)
{
	if (buf == VK_NULL_HANDLE)
		return;
	if (frameRecording)
		frames[currentFrame].deferredStaging.push_back({ buf, alloc });
	else
		frames[currentFrame].offscreenDeferredStaging.push_back({ buf, alloc });
}

bool VkSwapchain::FlushOffscreenCommands()
{
	if (!ctx)
		return true;

	FrameSync &f = frames[currentFrame];
	if (!f.offscreenRecording)
		return true;

	f.offscreenRecording = false;
	if (!f.offscreenHasWork) {
		vkEndCommandBuffer(f.cmdOffscreen);
		DrainDeferredStaging(f.offscreenDeferredStaging);
		return true;
	}
	f.offscreenHasWork = false;

	if (vkEndCommandBuffer(f.cmdOffscreen) != VK_SUCCESS)
		return false;

	vkResetFences(ctx->Device(), 1, &offscreenFence);

	VkCommandBufferSubmitInfo cmdInfo{};
	cmdInfo.sType         = VK_STRUCTURE_TYPE_COMMAND_BUFFER_SUBMIT_INFO;
	cmdInfo.commandBuffer = f.cmdOffscreen;

	VkSubmitInfo2 submit{};
	submit.sType                  = VK_STRUCTURE_TYPE_SUBMIT_INFO_2;
	submit.commandBufferInfoCount = 1;
	submit.pCommandBufferInfos    = &cmdInfo;

	if (vkQueueSubmit2(ctx->GraphicsQueue(), 1, &submit, offscreenFence) != VK_SUCCESS) {
		VkLogErr("vkQueueSubmit2 (cmdOffscreen) failed");
		return false;
	}

	const bool ok = vkWaitForFences(ctx->Device(), 1, &offscreenFence, VK_TRUE, UINT64_MAX) == VK_SUCCESS;
	if (ok)
		DrainDeferredStaging(f.offscreenDeferredStaging);
	return ok;
}

bool VkSwapchain::ReadbackSceneTarget(std::vector<uint8_t> &outBgra, uint32_t &outWidth, uint32_t &outHeight)
{
	if (!ctx || !IsValid() || sceneImage == VK_NULL_HANDLE ||
		sceneExtent.width == 0 || sceneExtent.height == 0 ||
		sceneLayout == VK_IMAGE_LAYOUT_UNDEFINED)
	{
		return false;
	}

	FlushOffscreenCommands();
	vkQueueWaitIdle(ctx->GraphicsQueue());

	const uint32_t w = sceneExtent.width;
	const uint32_t h = sceneExtent.height;
	const VkDeviceSize byteSize = (VkDeviceSize)w * h * 4;

	VkBufferCreateInfo bci{};
	bci.sType       = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bci.size        = byteSize;
	bci.usage       = VK_BUFFER_USAGE_TRANSFER_DST_BIT;
	bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;

	VmaAllocationCreateInfo aci{};
	aci.usage = VMA_MEMORY_USAGE_AUTO;
	aci.flags = VMA_ALLOCATION_CREATE_HOST_ACCESS_RANDOM_BIT | VMA_ALLOCATION_CREATE_MAPPED_BIT;

	VkBuffer stagingBuf = VK_NULL_HANDLE;
	VmaAllocation stagingAlloc = VK_NULL_HANDLE;
	VmaAllocationInfo allocInfo{};
	if (vmaCreateBuffer(ctx->Allocator(), &bci, &aci, &stagingBuf, &stagingAlloc, &allocInfo) != VK_SUCCESS) {
		VkLogErr("ReadbackSceneTarget: vmaCreateBuffer failed");
		return false;
	}

	VkCommandBuffer cmd = OffscreenCommandBuffer();
	if (cmd == VK_NULL_HANDLE) {
		vmaDestroyBuffer(ctx->Allocator(), stagingBuf, stagingAlloc);
		return false;
	}

	TransitionSceneLayout(
		cmd,
		VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
		VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
		VK_ACCESS_2_MEMORY_WRITE_BIT,
		VK_PIPELINE_STAGE_2_TRANSFER_BIT,
		VK_ACCESS_2_TRANSFER_READ_BIT);

	VkBufferImageCopy2 region{};
	region.sType = VK_STRUCTURE_TYPE_BUFFER_IMAGE_COPY_2;
	region.imageSubresource.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT;
	region.imageSubresource.mipLevel       = 0;
	region.imageSubresource.baseArrayLayer = 0;
	region.imageSubresource.layerCount     = 1;
	region.imageOffset = { 0, 0, 0 };
	region.imageExtent = { w, h, 1 };

	VkCopyImageToBufferInfo2 copyInfo{};
	copyInfo.sType          = VK_STRUCTURE_TYPE_COPY_IMAGE_TO_BUFFER_INFO_2;
	copyInfo.srcImage       = sceneImage;
	copyInfo.srcImageLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
	copyInfo.dstBuffer      = stagingBuf;
	copyInfo.regionCount    = 1;
	copyInfo.pRegions       = &region;
	vkCmdCopyImageToBuffer2(cmd, &copyInfo);

	const bool ok = FlushOffscreenCommands() && allocInfo.pMappedData != nullptr;
	if (ok) {
		vmaInvalidateAllocation(ctx->Allocator(), stagingAlloc, 0, VK_WHOLE_SIZE);
		outBgra.resize((size_t)byteSize);
		std::memcpy(outBgra.data(), allocInfo.pMappedData, (size_t)byteSize);
		outWidth  = w;
		outHeight = h;
	}

	vmaDestroyBuffer(ctx->Allocator(), stagingBuf, stagingAlloc);
	return ok;
}

bool VkSwapchain::BeginFrame(HWND hWnd)
{
	if (!ctx || !IsValid())
		return false;
	if (frameRecording)
		return true;

	if (hWnd && IsIconic(hWnd)) {
		FlushOffscreenCommands();
		return false;
	}

	RECT rc{};
	if (hWnd && GetClientRect(hWnd, &rc)) {
		const uint32_t clientW = (rc.right > rc.left) ? (uint32_t)(rc.right - rc.left) : 0;
		const uint32_t clientH = (rc.bottom > rc.top) ? (uint32_t)(rc.bottom - rc.top) : 0;
		if (clientW == 0 || clientH == 0) {
			FlushOffscreenCommands();
			return false;
		}
		if (needsRecreate || clientW != swapchain.extent.width || clientH != swapchain.extent.height) {
			if (!Recreate(clientW, clientH))
				return false;
		}
	}

	FrameSync &f = frames[currentFrame];
	if (vkWaitForFences(ctx->Device(), 1, &f.inFlight, VK_TRUE, UINT64_MAX) != VK_SUCCESS)
		return false;

	DrainDeferredStaging(f.deferredStaging);
	if (!f.offscreenRecording)
		DrainDeferredStaging(f.offscreenDeferredStaging);

	VkResult acqRes = vkAcquireNextImageKHR(
		ctx->Device(), swapchain.swapchain, UINT64_MAX,
		f.imageAvailable, VK_NULL_HANDLE, &currentImageIndex);

	if (acqRes == VK_ERROR_OUT_OF_DATE_KHR) {
		if (rc.right > rc.left && rc.bottom > rc.top)
			Recreate((uint32_t)(rc.right - rc.left), (uint32_t)(rc.bottom - rc.top));
		return false;
	}
	if (acqRes == VK_SUBOPTIMAL_KHR) {
		needsRecreate = true;
	} else if (acqRes != VK_SUCCESS) {
		VkLogErr("vkAcquireNextImageKHR failed (VkResult=%d)", (int)acqRes);
		return false;
	}

	vkResetFences(ctx->Device(), 1, &f.inFlight);
	vkResetCommandPool(ctx->Device(), f.cmdPool, 0);
	++f.generation;

	VkCommandBufferBeginInfo cbbi{};
	cbbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	cbbi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
	if (vkBeginCommandBuffer(f.cmd, &cbbi) != VK_SUCCESS)
		return false;

	frameRecording = true;
	frameReadyToPresent = false;

	const bool firstTouch = (sceneLayout == VK_IMAGE_LAYOUT_UNDEFINED);
	TransitionSceneLayout(
		f.cmd,
		VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
		firstTouch ? VK_PIPELINE_STAGE_2_TOP_OF_PIPE_BIT : VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
		firstTouch ? 0 : (VK_ACCESS_2_MEMORY_WRITE_BIT | VK_ACCESS_2_MEMORY_READ_BIT),
		VK_PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT,
		VK_ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT | VK_ACCESS_2_COLOR_ATTACHMENT_READ_BIT);

	if (firstTouch) {
		const VkClearColorValue initColor = { { 1.0f, 0.0f, 1.0f, 1.0f } };
		ClearScene(initColor);
	}

	return true;
}

void VkSwapchain::ClearScene(const VkClearColorValue &clearColor)
{
	if (!frameRecording || sceneView == VK_NULL_HANDLE)
		return;

	VkCommandBuffer cmd = frames[currentFrame].cmd;
	TransitionSceneLayout(
		cmd,
		VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
		VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
		VK_ACCESS_2_MEMORY_WRITE_BIT | VK_ACCESS_2_MEMORY_READ_BIT,
		VK_PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT,
		VK_ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT);

	VkRenderingAttachmentInfo colorAtt{};
	colorAtt.sType       = VK_STRUCTURE_TYPE_RENDERING_ATTACHMENT_INFO;
	colorAtt.imageView   = sceneView;
	colorAtt.imageLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
	colorAtt.loadOp      = VK_ATTACHMENT_LOAD_OP_CLEAR;
	colorAtt.storeOp     = VK_ATTACHMENT_STORE_OP_STORE;
	colorAtt.clearValue.color = clearColor;

	VkRenderingInfo ri{};
	ri.sType                = VK_STRUCTURE_TYPE_RENDERING_INFO;
	ri.renderArea.offset    = { 0, 0 };
	ri.renderArea.extent    = sceneExtent;
	ri.layerCount           = 1;
	ri.colorAttachmentCount = 1;
	ri.pColorAttachments    = &colorAtt;

	vkCmdBeginRendering(cmd, &ri);

	// Negative viewport height preserves Orbiter/D3D9 left-handed clip space and winding order
	VkViewport vp{};
	vp.x        = 0.0f;
	vp.y        = (float)sceneExtent.height;
	vp.width    = (float)sceneExtent.width;
	vp.height   = -(float)sceneExtent.height;
	vp.minDepth = 0.0f;
	vp.maxDepth = 1.0f;
	vkCmdSetViewport(cmd, 0, 1, &vp);

	VkRect2D scissor{ { 0, 0 }, sceneExtent };
	vkCmdSetScissor(cmd, 0, 1, &scissor);

	vkCmdEndRendering(cmd);
}

bool VkSwapchain::FillScene(const RECT *rect, DWORD col)
{
	if (!ctx || sceneImage == VK_NULL_HANDLE || sceneView == VK_NULL_HANDLE ||
		sceneExtent.width == 0 || sceneExtent.height == 0)
	{
		return false;
	}

	VkCommandBuffer cmd = ActiveCommandBuffer();
	if (cmd == VK_NULL_HANDLE)
		return false;

	VkClearColorValue clearVal{};
	clearVal.float32[0] = (float)((col >> 16) & 0xFFu) / 255.0f;
	clearVal.float32[1] = (float)((col >> 8) & 0xFFu) / 255.0f;
	clearVal.float32[2] = (float)(col & 0xFFu) / 255.0f;
	clearVal.float32[3] = 1.0f;

	const bool fullClear = (!rect) ||
		(rect->left <= 0 && rect->top <= 0 &&
		 rect->right >= (LONG)sceneExtent.width &&
		 rect->bottom >= (LONG)sceneExtent.height);

	if (fullClear) {
		TransitionSceneLayout(
			cmd,
			VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
			VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
			VK_ACCESS_2_MEMORY_READ_BIT | VK_ACCESS_2_MEMORY_WRITE_BIT,
			VK_PIPELINE_STAGE_2_CLEAR_BIT,
			VK_ACCESS_2_TRANSFER_WRITE_BIT);

		VkImageSubresourceRange range{};
		range.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT;
		range.baseMipLevel   = 0;
		range.levelCount     = 1;
		range.baseArrayLayer = 0;
		range.layerCount     = 1;
		vkCmdClearColorImage(cmd, sceneImage, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, &clearVal, 1, &range);
		return true;
	}

	const int32_t x0 = std::max<int32_t>(0, rect->left);
	const int32_t y0 = std::max<int32_t>(0, rect->top);
	const int32_t x1 = std::min<int32_t>((int32_t)sceneExtent.width, rect->right);
	const int32_t y1 = std::min<int32_t>((int32_t)sceneExtent.height, rect->bottom);
	if (x1 <= x0 || y1 <= y0)
		return true;

	if (sceneLayout == VK_IMAGE_LAYOUT_UNDEFINED) {
		TransitionSceneLayout(
			cmd,
			VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
			VK_PIPELINE_STAGE_2_TOP_OF_PIPE_BIT,
			0,
			VK_PIPELINE_STAGE_2_CLEAR_BIT,
			VK_ACCESS_2_TRANSFER_WRITE_BIT);
		const VkClearColorValue initBlack = { { 0.0f, 0.0f, 0.0f, 1.0f } };
		VkImageSubresourceRange range{ VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1 };
		vkCmdClearColorImage(cmd, sceneImage, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, &initBlack, 1, &range);
	}

	TransitionSceneLayout(
		cmd,
		VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
		VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
		VK_ACCESS_2_MEMORY_READ_BIT | VK_ACCESS_2_MEMORY_WRITE_BIT,
		VK_PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT,
		VK_ACCESS_2_COLOR_ATTACHMENT_READ_BIT | VK_ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT);

	VkRenderingAttachmentInfo colorAtt{};
	colorAtt.sType       = VK_STRUCTURE_TYPE_RENDERING_ATTACHMENT_INFO;
	colorAtt.imageView   = sceneView;
	colorAtt.imageLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
	colorAtt.loadOp      = VK_ATTACHMENT_LOAD_OP_LOAD;
	colorAtt.storeOp     = VK_ATTACHMENT_STORE_OP_STORE;

	VkRenderingInfo ri{};
	ri.sType                = VK_STRUCTURE_TYPE_RENDERING_INFO;
	ri.renderArea.offset    = { 0, 0 };
	ri.renderArea.extent    = sceneExtent;
	ri.layerCount           = 1;
	ri.colorAttachmentCount = 1;
	ri.pColorAttachments    = &colorAtt;

	vkCmdBeginRendering(cmd, &ri);

	VkClearAttachment ca{};
	ca.aspectMask      = VK_IMAGE_ASPECT_COLOR_BIT;
	ca.colorAttachment = 0;
	ca.clearValue.color = clearVal;

	VkClearRect cr{};
	cr.rect.offset      = { x0, y0 };
	cr.rect.extent      = { (uint32_t)(x1 - x0), (uint32_t)(y1 - y0) };
	cr.baseArrayLayer   = 0;
	cr.layerCount       = 1;
	vkCmdClearAttachments(cmd, 1, &ca, 1, &cr);

	vkCmdEndRendering(cmd);
	return true;
}


// Debug blitter can blit from compressed source and do format conversion
// Does not alpha-blend
//
void VkSwapchain::Blit(VkSurfNative* src, VkRect2D* rsrc, VkRect2D* rdst, uint32_t smip)
{
	if (!src) return;
	//assert(smip < src->GetMipMaps());
	if (smip >= src->GetMipMaps()) return;

	if (!ctx || sceneImage == VK_NULL_HANDLE || sceneView == VK_NULL_HANDLE || sceneExtent.width == 0 || sceneExtent.height == 0)
		return;

	VkCommandBuffer cmd = ActiveCommandBuffer();
	if (cmd == VK_NULL_HANDLE) return;

	src->TransitionToTransferSrc(cmd);
	TransitionSceneLayout(
		cmd,
		VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,	//DstLayout
		VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,	//SrcStage
		VK_ACCESS_2_TRANSFER_WRITE_BIT,			//SrcAccess
		VK_PIPELINE_STAGE_2_TRANSFER_BIT,		//DstStage
		VK_ACCESS_2_TRANSFER_WRITE_BIT);		//DstAccess

	VkImageBlit imgBlit;
	imgBlit.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	imgBlit.srcSubresource.layerCount = 1;
	imgBlit.srcSubresource.baseArrayLayer = 0;
	imgBlit.srcSubresource.mipLevel = smip;

	if (rsrc) {
		imgBlit.srcOffsets[0] = { rsrc->offset.x, rsrc->offset.y, 0 };
		imgBlit.srcOffsets[1] = { int32_t(rsrc->offset.x + rsrc->extent.width), int32_t(rsrc->offset.y + rsrc->extent.height), 1 };
	} else {
		VkExtent2D size = { src->GetWidth(), src->GetHeight() };
		if (smip && rsrc == nullptr) size = ddsGetMipmapSize(size, smip);
		imgBlit.srcOffsets[0] = { 0, 0, 0 };
		imgBlit.srcOffsets[1] = { (int32_t)size.width, (int32_t)size.height, 1 };
	}

	imgBlit.dstSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	imgBlit.dstSubresource.layerCount = 1;
	imgBlit.dstSubresource.baseArrayLayer = 0;
	imgBlit.dstSubresource.mipLevel = 0;

	if (rdst) {
		imgBlit.dstOffsets[0] = { rdst->offset.x, rdst->offset.y, 0 };
		imgBlit.dstOffsets[1] = { int32_t(rdst->offset.x + rdst->extent.width), int32_t(rdst->offset.y + rdst->extent.height), 1 };
	} else {
		imgBlit.dstOffsets[0] = { 0, 0, 0 };
		imgBlit.dstOffsets[1] = { int32_t(sceneExtent.width), int32_t(sceneExtent.height), 1 };
	}
	vkCmdBlitImage(cmd, src->GetImage(), VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
		sceneImage, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &imgBlit, VK_FILTER_LINEAR);

	//TODO: Mipmap update resolution
}


// Debug blitter can blit from compressed source and do format conversion
// Does not alpha-blend
//
void VkSwapchain::Blit(VkSurfNative* src, VkRect2D* rsrc, int x, int y, uint32_t smip)
{
	if (!src) return;
	//assert(smip < src->GetMipMaps());
	if (smip >= src->GetMipMaps()) return;

	VkExtent2D size = { src->GetWidth() , src->GetHeight() };
	VkOffset2D offs = { 0, 0 };
	if (smip && (rsrc == nullptr)) size = ddsGetMipmapSize(size, smip);
	if (rsrc) {
		size = rsrc->extent;
		offs = rsrc->offset;
	}
	if ((size.width + x) > sceneExtent.width) size.width = sceneExtent.width - x;
	if ((size.height + y) > sceneExtent.height) size.height = sceneExtent.height - y;
	VkRect2D d = { {x, y}, size };
	VkRect2D s = { offs, size };
	Blit(src, &s, &d, smip);
}



bool VkSwapchain::BeginScenePass(
	bool clearColor,
	const VkClearColorValue &clearColorVal,
	bool clearDepth,
	float depthClearVal,
	bool withDepthAttachment,
	bool clearStencil,
	uint32_t stencilClearVal)
{
	if (!frameRecording || sceneView == VK_NULL_HANDLE)
		return false;
	if (withDepthAttachment && depthView == VK_NULL_HANDLE)
		return false;

	VkCommandBuffer cmd = frames[currentFrame].cmd;
	const bool colorFirstTouch = (sceneLayout == VK_IMAGE_LAYOUT_UNDEFINED);
	TransitionSceneLayout(
		cmd,
		VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
		colorFirstTouch ? VK_PIPELINE_STAGE_2_TOP_OF_PIPE_BIT : VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
		colorFirstTouch ? 0 : (VK_ACCESS_2_MEMORY_READ_BIT | VK_ACCESS_2_MEMORY_WRITE_BIT),
		VK_PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT,
		VK_ACCESS_2_COLOR_ATTACHMENT_READ_BIT | VK_ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT);

	if (withDepthAttachment) {
		const bool depthFirstTouch = (depthLayout == VK_IMAGE_LAYOUT_UNDEFINED);
		TransitionDepthLayout(
			cmd,
			VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL,
			depthFirstTouch
				? VK_PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
				: (VK_PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT),
			depthFirstTouch
				? 0
				: (VK_ACCESS_2_DEPTH_STENCIL_ATTACHMENT_READ_BIT | VK_ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT),
			VK_PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT,
			VK_ACCESS_2_DEPTH_STENCIL_ATTACHMENT_READ_BIT | VK_ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT);
	}

	VkRenderingAttachmentInfo colorAtt{};
	colorAtt.sType            = VK_STRUCTURE_TYPE_RENDERING_ATTACHMENT_INFO;
	colorAtt.imageView        = sceneView;
	colorAtt.imageLayout      = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
	colorAtt.loadOp           = clearColor ? VK_ATTACHMENT_LOAD_OP_CLEAR : VK_ATTACHMENT_LOAD_OP_LOAD;
	colorAtt.storeOp          = VK_ATTACHMENT_STORE_OP_STORE;
	colorAtt.clearValue.color = clearColorVal;

	VkRenderingAttachmentInfo depthAtt{};
	VkRenderingAttachmentInfo stencilAtt{};
	if (withDepthAttachment) {
		depthAtt.sType                         = VK_STRUCTURE_TYPE_RENDERING_ATTACHMENT_INFO;
		depthAtt.imageView                     = depthView;
		depthAtt.imageLayout                   = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;
		depthAtt.loadOp                        = clearDepth ? VK_ATTACHMENT_LOAD_OP_CLEAR : VK_ATTACHMENT_LOAD_OP_LOAD;
		depthAtt.storeOp                       = VK_ATTACHMENT_STORE_OP_STORE;
		depthAtt.clearValue.depthStencil.depth = depthClearVal;
		depthAtt.clearValue.depthStencil.stencil = stencilClearVal;

		if (DepthHasStencil()) {
			stencilAtt             = depthAtt;
			stencilAtt.loadOp      = (clearStencil || clearDepth) ? VK_ATTACHMENT_LOAD_OP_CLEAR : VK_ATTACHMENT_LOAD_OP_LOAD;
		}
	}

	VkRenderingInfo ri{};
	ri.sType                = VK_STRUCTURE_TYPE_RENDERING_INFO;
	ri.renderArea.offset    = { 0, 0 };
	ri.renderArea.extent    = sceneExtent;
	ri.layerCount           = 1;
	ri.colorAttachmentCount = 1;
	ri.pColorAttachments    = &colorAtt;
	ri.pDepthAttachment     = withDepthAttachment ? &depthAtt : nullptr;
	ri.pStencilAttachment   = (withDepthAttachment && DepthHasStencil()) ? &stencilAtt : nullptr;

	vkCmdBeginRendering(cmd, &ri);

	VkViewport vp{};
	vp.x        = 0.0f;
	vp.y        = (float)sceneExtent.height;
	vp.width    = (float)sceneExtent.width;
	vp.height   = -(float)sceneExtent.height;
	vp.minDepth = 0.0f;
	vp.maxDepth = 1.0f;
	vkCmdSetViewport(cmd, 0, 1, &vp);

	VkRect2D scissor{ { 0, 0 }, sceneExtent };
	vkCmdSetScissor(cmd, 0, 1, &scissor);
	return true;
}

void VkSwapchain::EndScenePass()
{
	if (frameRecording)
		vkCmdEndRendering(frames[currentFrame].cmd);
}

void VkSwapchain::ClearSceneDepth(float depth)
{
	if (!frameRecording || depthView == VK_NULL_HANDLE)
		return;

	VkClearAttachment att{};
	att.aspectMask                  = VK_IMAGE_ASPECT_DEPTH_BIT;
	att.clearValue.depthStencil.depth   = depth;
	att.clearValue.depthStencil.stencil = 0;

	VkClearRect rect{};
	rect.rect.offset    = { 0, 0 };
	rect.rect.extent    = sceneExtent;
	rect.baseArrayLayer = 0;
	rect.layerCount     = 1;

	vkCmdClearAttachments(frames[currentFrame].cmd, 1, &att, 1, &rect);
}

bool VkSwapchain::BeginSceneOverlayPass()
{
	if (!frameRecording || sceneView == VK_NULL_HANDLE)
		return false;

	VkCommandBuffer cmd = frames[currentFrame].cmd;
	TransitionSceneLayout(
		cmd,
		VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
		VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
		VK_ACCESS_2_MEMORY_READ_BIT | VK_ACCESS_2_MEMORY_WRITE_BIT,
		VK_PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT,
		VK_ACCESS_2_COLOR_ATTACHMENT_READ_BIT | VK_ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT);

	VkRenderingAttachmentInfo colorAtt{};
	colorAtt.sType       = VK_STRUCTURE_TYPE_RENDERING_ATTACHMENT_INFO;
	colorAtt.imageView   = sceneView;
	colorAtt.imageLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
	colorAtt.loadOp      = VK_ATTACHMENT_LOAD_OP_LOAD;
	colorAtt.storeOp     = VK_ATTACHMENT_STORE_OP_STORE;

	VkRenderingInfo ri{};
	ri.sType                = VK_STRUCTURE_TYPE_RENDERING_INFO;
	ri.renderArea.offset    = { 0, 0 };
	ri.renderArea.extent    = sceneExtent;
	ri.layerCount           = 1;
	ri.colorAttachmentCount = 1;
	ri.pColorAttachments    = &colorAtt;

	vkCmdBeginRendering(cmd, &ri);
	return true;
}

void VkSwapchain::EndSceneOverlayPass()
{
	if (frameRecording)
		vkCmdEndRendering(frames[currentFrame].cmd);
}

void VkSwapchain::EndFrame()
{
	if (!frameRecording)
		return;

	VkCommandBuffer cmd = frames[currentFrame].cmd;

	TransitionSceneLayout(
		cmd,
		VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
		VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT,
		VK_ACCESS_2_MEMORY_WRITE_BIT,
		VK_PIPELINE_STAGE_2_TRANSFER_BIT,
		VK_ACCESS_2_TRANSFER_READ_BIT);

	VkImage dstImg = images[currentImageIndex];
	RecordImageBarrier(
		cmd,
		dstImg,
		VK_IMAGE_LAYOUT_UNDEFINED,
		VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
		VK_PIPELINE_STAGE_2_TRANSFER_BIT,
		0,
		VK_PIPELINE_STAGE_2_TRANSFER_BIT,
		VK_ACCESS_2_TRANSFER_WRITE_BIT);

	VkImageBlit2 region{};
	region.sType = VK_STRUCTURE_TYPE_IMAGE_BLIT_2;
	region.srcSubresource.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT;
	region.srcSubresource.mipLevel       = 0;
	region.srcSubresource.baseArrayLayer = 0;
	region.srcSubresource.layerCount     = 1;
	region.srcOffsets[0] = { 0, 0, 0 };
	region.srcOffsets[1] = { (int32_t)sceneExtent.width, (int32_t)sceneExtent.height, 1 };
	region.dstSubresource.aspectMask     = VK_IMAGE_ASPECT_COLOR_BIT;
	region.dstSubresource.mipLevel       = 0;
	region.dstSubresource.baseArrayLayer = 0;
	region.dstSubresource.layerCount     = 1;
	region.dstOffsets[0] = { 0, 0, 0 };
	region.dstOffsets[1] = { (int32_t)swapchain.extent.width, (int32_t)swapchain.extent.height, 1 };

	VkBlitImageInfo2 blitInfo{};
	blitInfo.sType          = VK_STRUCTURE_TYPE_BLIT_IMAGE_INFO_2;
	blitInfo.srcImage       = sceneImage;
	blitInfo.srcImageLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
	blitInfo.dstImage       = dstImg;
	blitInfo.dstImageLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
	blitInfo.regionCount    = 1;
	blitInfo.pRegions       = &region;
	blitInfo.filter         = VK_FILTER_LINEAR;
	vkCmdBlitImage2(cmd, &blitInfo);

	RecordImageBarrier(
		cmd,
		dstImg,
		VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
		VK_IMAGE_LAYOUT_PRESENT_SRC_KHR,
		VK_PIPELINE_STAGE_2_TRANSFER_BIT,
		VK_ACCESS_2_TRANSFER_WRITE_BIT,
		VK_PIPELINE_STAGE_2_BOTTOM_OF_PIPE_BIT,
		0);

	vkEndCommandBuffer(cmd);
	frameRecording = false;
	frameReadyToPresent = true;
}

bool VkSwapchain::Present(HWND hWnd)
{
	if (!ctx || !IsValid())
		return false;

	// Tolerate un-bracketed clbkDisplayFrame() calls (e.g. splash screen or initial window clear)
	if (!frameReadyToPresent) {
		if (!frameRecording && !BeginFrame(hWnd))
			return false;
		EndFrame();
	}
	frameReadyToPresent = false;

	FrameSync &f = frames[currentFrame];
	VkSemaphore renderDone = renderFinishedSemaphores[currentImageIndex];

	VkSemaphoreSubmitInfo waitSem{};
	waitSem.sType     = VK_STRUCTURE_TYPE_SEMAPHORE_SUBMIT_INFO;
	waitSem.semaphore = f.imageAvailable;
	waitSem.stageMask = VK_PIPELINE_STAGE_2_TRANSFER_BIT;

	VkCommandBufferSubmitInfo cmdInfos[2]{};
	uint32_t cmdCount = 0;
	if (f.offscreenRecording) {
		f.offscreenRecording = false;
		if (vkEndCommandBuffer(f.cmdOffscreen) != VK_SUCCESS) {
			VkLogErr("vkEndCommandBuffer (cmdOffscreen) failed");
			f.offscreenHasWork = false;
			return false;
		}
		if (f.offscreenHasWork) {
			cmdInfos[cmdCount].sType         = VK_STRUCTURE_TYPE_COMMAND_BUFFER_SUBMIT_INFO;
			cmdInfos[cmdCount].commandBuffer = f.cmdOffscreen;
			++cmdCount;
		}
	}
	f.offscreenHasWork = false;

	cmdInfos[cmdCount].sType         = VK_STRUCTURE_TYPE_COMMAND_BUFFER_SUBMIT_INFO;
	cmdInfos[cmdCount].commandBuffer = f.cmd;
	++cmdCount;

	VkSemaphoreSubmitInfo sigSem{};
	sigSem.sType     = VK_STRUCTURE_TYPE_SEMAPHORE_SUBMIT_INFO;
	sigSem.semaphore = renderDone;
	sigSem.stageMask = VK_PIPELINE_STAGE_2_ALL_COMMANDS_BIT;

	VkSubmitInfo2 submit{};
	submit.sType                    = VK_STRUCTURE_TYPE_SUBMIT_INFO_2;
	submit.waitSemaphoreInfoCount   = 1;
	submit.pWaitSemaphoreInfos      = &waitSem;
	submit.commandBufferInfoCount   = cmdCount;
	submit.pCommandBufferInfos      = cmdInfos;
	submit.signalSemaphoreInfoCount = 1;
	submit.pSignalSemaphoreInfos    = &sigSem;

	VkResult subRes = vkQueueSubmit2(ctx->GraphicsQueue(), 1, &submit, f.inFlight);
	if (subRes != VK_SUCCESS) {
		VkLogErr("vkQueueSubmit2 failed (VkResult=%d)", (int)subRes);
		return false;
	}

	VkSwapchainKHR sc = swapchain.swapchain;
	VkPresentInfoKHR pi{};
	pi.sType              = VK_STRUCTURE_TYPE_PRESENT_INFO_KHR;
	pi.waitSemaphoreCount = 1;
	pi.pWaitSemaphores    = &renderDone;
	pi.swapchainCount     = 1;
	pi.pSwapchains        = &sc;
	pi.pImageIndices      = &currentImageIndex;

	VkResult presRes = vkQueuePresentKHR(ctx->PresentQueue(), &pi);
	currentFrame = (currentFrame + 1) % kMaxFramesInFlight;

	if (presRes == VK_ERROR_OUT_OF_DATE_KHR || presRes == VK_SUBOPTIMAL_KHR || needsRecreate) {
		RECT rc{};
		if (hWnd && !IsIconic(hWnd) && GetClientRect(hWnd, &rc) &&
			rc.right > rc.left && rc.bottom > rc.top)
		{
			Recreate((uint32_t)(rc.right - rc.left), (uint32_t)(rc.bottom - rc.top));
		}
	} else if (presRes != VK_SUCCESS) {
		VkLogErr("vkQueuePresentKHR failed (VkResult=%d)", (int)presRes);
		return false;
	}

	return true;
}
