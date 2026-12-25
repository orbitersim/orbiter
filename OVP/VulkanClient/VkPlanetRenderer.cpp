// ==============================================================
// VkPlanetRenderer.cpp
// Planetary tile pipeline, dynamic UBO ring & texture descriptor cache
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkPlanetRenderer.h"
#include "VkConfig.h"
#include "VkLog.h"
#include "VkPad.h"
#include "VulkanClient.h"
#include "Shaders/NewPlanetBasicVertSpv.h"
#include "Shaders/NewPlanetBasicFragSpv.h"
#include "Shaders/PlanetRingVertSpv.h"
#include "Shaders/PlanetRingFragSpv.h"
#include <algorithm>
#include <cstddef>
#include <cstring>

namespace {

VkShaderModule CreatePlanetShaderModule(VkDevice dev, const uint32_t *code, size_t byteSize)
{
	VkShaderModuleCreateInfo ci{};
	ci.sType    = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO;
	ci.codeSize = byteSize;
	ci.pCode    = code;

	VkShaderModule mod = VK_NULL_HANDLE;
	if (vkCreateShaderModule(dev, &ci, nullptr, &mod) != VK_SUCCESS)
		return VK_NULL_HANDLE;
	return mod;
}

} // namespace

VkPlanetRenderer::~VkPlanetRenderer()
{
	Destroy();
}

bool VkPlanetRenderer::Init(oapi::VulkanClient &gc, VkSwapchain &swap)
{
	Destroy();

	client    = &gc;
	ctx       = gc.GetContext();
	swapchain = &swap;
	if (!ctx || !ctx->IsValid())
		return false;

	const VkDeviceSize align = (std::max)(VkDeviceSize(16), ctx->Properties().limits.minUniformBufferOffsetAlignment);
	const VkDeviceSize rawSize = sizeof(VkPlanetDrawUBO);
	uboStride = ((rawSize + align - 1) / align) * align;

	if (!CreateSamplersAndLayouts() || !EnsurePipelines()) {
		Destroy();
		return false;
	}
	return true;
}

void VkPlanetRenderer::Destroy()
{
	if (!ctx || ctx->Device() == VK_NULL_HANDLE) {
		for (auto &fr : frames) {
			fr.uboChunks.clear();
			fr.texPools.clear();
			fr.texCache.clear();
			fr.activeChunk = 0;
			fr.activeTexPool = 0;
		}
		pipeLayout = VK_NULL_HANDLE;
		uboSetLayout = VK_NULL_HANDLE;
		texSetLayout = VK_NULL_HANDLE;
		uboDescPool = VK_NULL_HANDLE;
		samplerClamp = VK_NULL_HANDLE;
		samplerWrap = VK_NULL_HANDLE;
		client = nullptr;
		ctx = nullptr;
		swapchain = nullptr;
		return;
	}

	const VkDevice dev = ctx->Device();
	DestroyPipelines();

	for (auto &fr : frames) {
		for (auto &chunk : fr.uboChunks)
			chunk.buf.Destroy(*ctx);
		fr.uboChunks.clear();
		for (VkDescriptorPool p : fr.texPools) {
			if (p != VK_NULL_HANDLE)
				vkDestroyDescriptorPool(dev, p, nullptr);
		}
		fr.texPools.clear();
		fr.texCache.clear();
		fr.activeChunk = 0;
		fr.activeTexPool = 0;
	}

	if (pipeLayout != VK_NULL_HANDLE) {
		vkDestroyPipelineLayout(dev, pipeLayout, nullptr);
		pipeLayout = VK_NULL_HANDLE;
	}
	if (uboDescPool != VK_NULL_HANDLE) {
		vkDestroyDescriptorPool(dev, uboDescPool, nullptr);
		uboDescPool = VK_NULL_HANDLE;
	}
	if (texSetLayout != VK_NULL_HANDLE) {
		vkDestroyDescriptorSetLayout(dev, texSetLayout, nullptr);
		texSetLayout = VK_NULL_HANDLE;
	}
	if (uboSetLayout != VK_NULL_HANDLE) {
		vkDestroyDescriptorSetLayout(dev, uboSetLayout, nullptr);
		uboSetLayout = VK_NULL_HANDLE;
	}
	if (samplerWrap != VK_NULL_HANDLE) {
		vkDestroySampler(dev, samplerWrap, nullptr);
		samplerWrap = VK_NULL_HANDLE;
	}
	if (samplerClamp != VK_NULL_HANDLE) {
		vkDestroySampler(dev, samplerClamp, nullptr);
		samplerClamp = VK_NULL_HANDLE;
	}

	client    = nullptr;
	ctx       = nullptr;
	swapchain = nullptr;
}

void VkPlanetRenderer::BeginFrame(uint32_t frameIdx)
{
	if (!ctx || frameIdx >= VkSwapchain::kMaxFramesInFlight)
		return;

	EnsurePipelines();

	FrameResources &fr = frames[frameIdx];
	fr.activeChunk = 0;
	for (auto &chunk : fr.uboChunks)
		chunk.used = 0;

	const VkDevice dev = ctx->Device();
	for (VkDescriptorPool p : fr.texPools) {
		if (p != VK_NULL_HANDLE)
			vkResetDescriptorPool(dev, p, 0);
	}
	fr.activeTexPool = 0;
	fr.texCache.clear();
}

bool VkPlanetRenderer::CreateSamplersAndLayouts()
{
	const VkDevice dev = ctx->Device();
	const float reqAniso = g_vkConfig ? float((std::clamp)(g_vkConfig->Anisotropy, 1, 16)) : 8.0f;
	const float maxAniso = (std::min)(reqAniso, ctx->Properties().limits.maxSamplerAnisotropy);

	VkSamplerCreateInfo sci{};
	sci.sType            = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
	sci.magFilter        = VK_FILTER_LINEAR;
	sci.minFilter        = VK_FILTER_LINEAR;
	sci.mipmapMode       = VK_SAMPLER_MIPMAP_MODE_LINEAR;
	sci.addressModeU     = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
	sci.addressModeV     = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
	sci.addressModeW     = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
	sci.anisotropyEnable = (maxAniso > 1.0f) ? VK_TRUE : VK_FALSE;
	sci.maxAnisotropy    = sci.anisotropyEnable ? maxAniso : 1.0f;
	sci.minLod           = 0.0f;
	sci.maxLod           = VK_LOD_CLAMP_NONE;
	sci.borderColor      = VK_BORDER_COLOR_INT_OPAQUE_BLACK;

	if (vkCreateSampler(dev, &sci, nullptr, &samplerClamp) != VK_SUCCESS) {
		VkLogErr("VkPlanetRenderer: vkCreateSampler(clamp) failed");
		return false;
	}

	VkSamplerCreateInfo wsci = sci;
	wsci.addressModeU = VK_SAMPLER_ADDRESS_MODE_REPEAT;
	wsci.addressModeV = VK_SAMPLER_ADDRESS_MODE_REPEAT;
	wsci.addressModeW = VK_SAMPLER_ADDRESS_MODE_REPEAT;
	const int microFilter = g_vkConfig ? g_vkConfig->MicroFilter : 2;
	if (microFilter <= 0) {
		wsci.magFilter        = VK_FILTER_NEAREST;
		wsci.minFilter        = VK_FILTER_NEAREST;
		wsci.mipmapMode       = VK_SAMPLER_MIPMAP_MODE_NEAREST;
		wsci.anisotropyEnable = VK_FALSE;
		wsci.maxAnisotropy    = 1.0f;
	} else if (microFilter == 1) {
		wsci.anisotropyEnable = VK_FALSE;
		wsci.maxAnisotropy    = 1.0f;
	}
	if (vkCreateSampler(dev, &wsci, nullptr, &samplerWrap) != VK_SUCCESS) {
		VkLogErr("VkPlanetRenderer: vkCreateSampler(wrap) failed");
		return false;
	}

	VkDescriptorSetLayoutBinding uboBinding{};
	uboBinding.binding         = 0;
	uboBinding.descriptorType  = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC;
	uboBinding.descriptorCount = 1;
	uboBinding.stageFlags      = VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT;

	VkDescriptorSetLayoutCreateInfo uboLci{};
	uboLci.sType        = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
	uboLci.bindingCount = 1;
	uboLci.pBindings    = &uboBinding;
	if (vkCreateDescriptorSetLayout(dev, &uboLci, nullptr, &uboSetLayout) != VK_SUCCESS) {
		VkLogErr("VkPlanetRenderer: vkCreateDescriptorSetLayout(ubo) failed");
		return false;
	}

	VkDescriptorSetLayoutBinding texBindings[5]{};
	for (int b = 0; b < 5; ++b) {
		texBindings[b].binding         = uint32_t(b);
		texBindings[b].descriptorType  = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
		texBindings[b].descriptorCount = 1;
		texBindings[b].stageFlags      = VK_SHADER_STAGE_FRAGMENT_BIT;
	}

	VkDescriptorSetLayoutCreateInfo texLci{};
	texLci.sType        = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
	texLci.bindingCount = 5;
	texLci.pBindings    = texBindings;
	if (vkCreateDescriptorSetLayout(dev, &texLci, nullptr, &texSetLayout) != VK_SUCCESS) {
		VkLogErr("VkPlanetRenderer: vkCreateDescriptorSetLayout(tex) failed");
		return false;
	}

	VkDescriptorPoolSize uboPoolSize{};
	uboPoolSize.type            = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC;
	uboPoolSize.descriptorCount = 64;

	VkDescriptorPoolCreateInfo uboPci{};
	uboPci.sType         = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
	uboPci.maxSets       = 64;
	uboPci.poolSizeCount = 1;
	uboPci.pPoolSizes    = &uboPoolSize;
	if (vkCreateDescriptorPool(dev, &uboPci, nullptr, &uboDescPool) != VK_SUCCESS) {
		VkLogErr("VkPlanetRenderer: vkCreateDescriptorPool(ubo) failed");
		return false;
	}

	const VkDescriptorSetLayout sets[2] = { uboSetLayout, texSetLayout };
	VkPipelineLayoutCreateInfo plci{};
	plci.sType          = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
	plci.setLayoutCount = 2;
	plci.pSetLayouts    = sets;
	if (vkCreatePipelineLayout(dev, &plci, nullptr, &pipeLayout) != VK_SUCCESS) {
		VkLogErr("VkPlanetRenderer: vkCreatePipelineLayout failed");
		return false;
	}

	return true;
}

bool VkPlanetRenderer::EnsurePipelines()
{
	if (!ctx || !ctx->IsValid() || !swapchain)
		return false;

	const VkFormat colorFmt   = swapchain->SceneFormat();
	const VkFormat depthFmt   = swapchain->DepthFormat();
	const VkFormat stencilFmt = swapchain->SceneStencilFormat();

	if (pipeSurfaceZ != VK_NULL_HANDLE &&
	    cachedColorFmt == colorFmt &&
	    cachedDepthFmt == depthFmt &&
	    cachedStencilFmt == stencilFmt)
	{
		return true;
	}

	DestroyPipelines();

	const VkDevice dev = ctx->Device();
	VkShaderModule vs = CreatePlanetShaderModule(dev, g_NewPlanetBasicVertSpv, sizeof(g_NewPlanetBasicVertSpv));
	VkShaderModule fs = CreatePlanetShaderModule(dev, g_NewPlanetBasicFragSpv, sizeof(g_NewPlanetBasicFragSpv));
	VkShaderModule rvs = CreatePlanetShaderModule(dev, g_PlanetRingVertSpv, sizeof(g_PlanetRingVertSpv));
	VkShaderModule rfs = CreatePlanetShaderModule(dev, g_PlanetRingFragSpv, sizeof(g_PlanetRingFragSpv));
	if (vs == VK_NULL_HANDLE || fs == VK_NULL_HANDLE || rvs == VK_NULL_HANDLE || rfs == VK_NULL_HANDLE) {
		if (vs != VK_NULL_HANDLE) vkDestroyShaderModule(dev, vs, nullptr);
		if (fs != VK_NULL_HANDLE) vkDestroyShaderModule(dev, fs, nullptr);
		if (rvs != VK_NULL_HANDLE) vkDestroyShaderModule(dev, rvs, nullptr);
		if (rfs != VK_NULL_HANDLE) vkDestroyShaderModule(dev, rfs, nullptr);
		VkLogErr("VkPlanetRenderer: failed to create shader modules");
		return false;
	}

	auto buildPipe = [&](
		VkShaderModule useVs,
		VkShaderModule useFs,
		bool depthTest,
		bool depthWrite,
		bool cullBack,
		bool alphaBlend,
		VkPipeline &outPipe) -> bool
	{
		VkPipelineShaderStageCreateInfo stages[2]{};
		stages[0].sType  = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
		stages[0].stage  = VK_SHADER_STAGE_VERTEX_BIT;
		stages[0].module = useVs;
		stages[0].pName  = "main";
		stages[1].sType  = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
		stages[1].stage  = VK_SHADER_STAGE_FRAGMENT_BIT;
		stages[1].module = useFs;
		stages[1].pName  = "main";

		VkVertexInputBindingDescription binding{};
		binding.binding   = 0;
		binding.stride    = sizeof(VkVertexTile);
		binding.inputRate = VK_VERTEX_INPUT_RATE_VERTEX;

		const VkVertexInputAttributeDescription attrs[4] = {
			{ 0, 0, VK_FORMAT_R32G32B32_SFLOAT, offsetof(VkVertexTile, x) },
			{ 1, 0, VK_FORMAT_R32G32B32_SFLOAT, offsetof(VkVertexTile, nx) },
			{ 2, 0, VK_FORMAT_R32G32_SFLOAT,    offsetof(VkVertexTile, tu0) },
			{ 3, 0, VK_FORMAT_R32_SFLOAT,       offsetof(VkVertexTile, elev) }
		};

		VkPipelineVertexInputStateCreateInfo vi{};
		vi.sType                           = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;
		vi.vertexBindingDescriptionCount   = 1;
		vi.pVertexBindingDescriptions      = &binding;
		vi.vertexAttributeDescriptionCount = 4;
		vi.pVertexAttributeDescriptions    = attrs;

		VkPipelineInputAssemblyStateCreateInfo ia{};
		ia.sType    = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
		ia.topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;

		VkPipelineViewportStateCreateInfo vp{};
		vp.sType         = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
		vp.viewportCount = 1;
		vp.scissorCount  = 1;

		VkPipelineRasterizationStateCreateInfo rs{};
		rs.sType       = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
		rs.polygonMode = VK_POLYGON_MODE_FILL;
		rs.cullMode    = cullBack ? VK_CULL_MODE_BACK_BIT : VK_CULL_MODE_NONE;
		rs.frontFace   = VK_FRONT_FACE_CLOCKWISE;
		rs.lineWidth   = 1.0f;

		VkPipelineMultisampleStateCreateInfo ms{};
		ms.sType                = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
		ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

		VkPipelineDepthStencilStateCreateInfo ds{};
		ds.sType            = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
		ds.depthTestEnable  = depthTest ? VK_TRUE : VK_FALSE;
		ds.depthWriteEnable = depthWrite ? VK_TRUE : VK_FALSE;
		ds.depthCompareOp   = VK_COMPARE_OP_LESS_OR_EQUAL;

		VkPipelineColorBlendAttachmentState cbAtt{};
		cbAtt.blendEnable         = alphaBlend ? VK_TRUE : VK_FALSE;
		cbAtt.srcColorBlendFactor = VK_BLEND_FACTOR_SRC_ALPHA;
		cbAtt.dstColorBlendFactor = VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA;
		cbAtt.colorBlendOp        = VK_BLEND_OP_ADD;
		cbAtt.srcAlphaBlendFactor = VK_BLEND_FACTOR_ONE;
		cbAtt.dstAlphaBlendFactor = VK_BLEND_FACTOR_ZERO;
		cbAtt.alphaBlendOp        = VK_BLEND_OP_ADD;
		cbAtt.colorWriteMask      =
			VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
			VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;

		VkPipelineColorBlendStateCreateInfo cb{};
		cb.sType           = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
		cb.attachmentCount = 1;
		cb.pAttachments    = &cbAtt;

		const VkDynamicState dynStates[2] = { VK_DYNAMIC_STATE_VIEWPORT, VK_DYNAMIC_STATE_SCISSOR };
		VkPipelineDynamicStateCreateInfo dyn{};
		dyn.sType             = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
		dyn.dynamicStateCount = 2;
		dyn.pDynamicStates    = dynStates;

		VkPipelineRenderingCreateInfo rci{};
		rci.sType                   = VK_STRUCTURE_TYPE_PIPELINE_RENDERING_CREATE_INFO;
		rci.colorAttachmentCount    = 1;
		rci.pColorAttachmentFormats = &colorFmt;
		rci.depthAttachmentFormat   = depthFmt;
		rci.stencilAttachmentFormat = stencilFmt;

		VkGraphicsPipelineCreateInfo pci{};
		pci.sType               = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
		pci.pNext               = &rci;
		pci.stageCount          = 2;
		pci.pStages             = stages;
		pci.pVertexInputState   = &vi;
		pci.pInputAssemblyState = &ia;
		pci.pViewportState      = &vp;
		pci.pRasterizationState = &rs;
		pci.pMultisampleState   = &ms;
		pci.pDepthStencilState  = &ds;
		pci.pColorBlendState    = &cb;
		pci.pDynamicState       = &dyn;
		pci.layout              = pipeLayout;

		return vkCreateGraphicsPipelines(dev, VK_NULL_HANDLE, 1, &pci, nullptr, &outPipe) == VK_SUCCESS;
	};

	const bool ok =
		buildPipe(vs,  fs,  true,  true,  true,  false, pipeSurfaceZ) &&
		buildPipe(vs,  fs,  false, false, true,  false, pipeSurfaceNoZ) &&
		buildPipe(vs,  fs,  true,  false, true,  true,  pipeCloudsAboveZ) &&
		buildPipe(vs,  fs,  false, false, true,  true,  pipeCloudsAboveNoZ) &&
		buildPipe(vs,  fs,  false, false, false, true,  pipeCloudsBelow) &&
		buildPipe(rvs, rfs, false, false, false, true,  pipeRingNoZ) &&
		buildPipe(rvs, rfs, true,  false, false, true,  pipeRingZ);

	vkDestroyShaderModule(dev, vs, nullptr);
	vkDestroyShaderModule(dev, fs, nullptr);
	vkDestroyShaderModule(dev, rvs, nullptr);
	vkDestroyShaderModule(dev, rfs, nullptr);

	if (!ok) {
		DestroyPipelines();
		VkLogErr("VkPlanetRenderer: vkCreateGraphicsPipelines failed");
		return false;
	}

	cachedColorFmt   = colorFmt;
	cachedDepthFmt   = depthFmt;
	cachedStencilFmt = stencilFmt;
	return true;
}

void VkPlanetRenderer::DestroyPipelines()
{
	if (!ctx || ctx->Device() == VK_NULL_HANDLE)
		return;

	const VkDevice dev = ctx->Device();
	auto killPipe = [dev](VkPipeline &p) {
		if (p != VK_NULL_HANDLE) {
			vkDestroyPipeline(dev, p, nullptr);
			p = VK_NULL_HANDLE;
		}
	};
	killPipe(pipeSurfaceZ);
	killPipe(pipeSurfaceNoZ);
	killPipe(pipeCloudsAboveZ);
	killPipe(pipeCloudsAboveNoZ);
	killPipe(pipeCloudsBelow);
	killPipe(pipeRingNoZ);
	killPipe(pipeRingZ);
	cachedColorFmt   = VK_FORMAT_UNDEFINED;
	cachedDepthFmt   = VK_FORMAT_UNDEFINED;
	cachedStencilFmt = VK_FORMAT_UNDEFINED;
}

bool VkPlanetRenderer::AddUboChunk(uint32_t frameIdx, uint32_t slotCapacity)
{
	FrameResources &fr = frames[frameIdx];
	UboChunk chunk{};
	chunk.capacity = slotCapacity;
	chunk.used     = 0;

	const VkDeviceSize byteSize = VkDeviceSize(slotCapacity) * uboStride;
	std::vector<uint8_t> zeros(size_t(byteSize), 0);
	if (!chunk.buf.UploadDynamic(*ctx, zeros.data(), byteSize, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT)) {
		VkLogErr("VkPlanetRenderer: failed to allocate UBO chunk (%llu B)", (unsigned long long)byteSize);
		return false;
	}

	VkDescriptorSetAllocateInfo dsai{};
	dsai.sType              = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
	dsai.descriptorPool     = uboDescPool;
	dsai.descriptorSetCount = 1;
	dsai.pSetLayouts        = &uboSetLayout;
	if (vkAllocateDescriptorSets(ctx->Device(), &dsai, &chunk.uboSet) != VK_SUCCESS) {
		chunk.buf.Destroy(*ctx);
		VkLogErr("VkPlanetRenderer: vkAllocateDescriptorSets(ubo) failed");
		return false;
	}

	VkDescriptorBufferInfo bi{};
	bi.buffer = chunk.buf.buffer;
	bi.offset = 0;
	bi.range  = sizeof(VkPlanetDrawUBO);

	VkWriteDescriptorSet wds{};
	wds.sType           = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
	wds.dstSet          = chunk.uboSet;
	wds.dstBinding      = 0;
	wds.descriptorCount = 1;
	wds.descriptorType  = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC;
	wds.pBufferInfo     = &bi;
	vkUpdateDescriptorSets(ctx->Device(), 1, &wds, 0, nullptr);

	fr.uboChunks.push_back(std::move(chunk));
	return true;
}

bool VkPlanetRenderer::AllocateUboSlot(
	uint32_t frameIdx,
	const VkPlanetDrawUBO &ubo,
	VkDescriptorSet &outUboSet,
	uint32_t &outDynamicOffset)
{
	FrameResources &fr = frames[frameIdx];
	while (fr.activeChunk < fr.uboChunks.size() &&
	       fr.uboChunks[fr.activeChunk].used >= fr.uboChunks[fr.activeChunk].capacity)
	{
		++fr.activeChunk;
	}
	if (fr.activeChunk >= fr.uboChunks.size()) {
		if (!AddUboChunk(frameIdx, kInitialUboSlotsPerChunk))
			return false;
	}

	UboChunk &chunk = fr.uboChunks[fr.activeChunk];
	const uint32_t slot = chunk.used++;
	const VkDeviceSize byteOffset = VkDeviceSize(slot) * uboStride;
	if (!chunk.buf.mapped)
		return false;

	std::memcpy(static_cast<uint8_t *>(chunk.buf.mapped) + byteOffset, &ubo, sizeof(VkPlanetDrawUBO));
	vmaFlushAllocation(ctx->Allocator(), chunk.buf.alloc, byteOffset, uboStride);

	outUboSet        = chunk.uboSet;
	outDynamicOffset = uint32_t(byteOffset);
	return true;
}

VkDescriptorPool VkPlanetRenderer::CreateTexDescriptorPool(uint32_t maxSets) const
{
	VkDescriptorPoolSize ps{};
	ps.type            = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
	ps.descriptorCount = maxSets * 5;

	VkDescriptorPoolCreateInfo pci{};
	pci.sType         = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
	pci.maxSets       = maxSets;
	pci.poolSizeCount = 1;
	pci.pPoolSizes    = &ps;

	VkDescriptorPool pool = VK_NULL_HANDLE;
	if (vkCreateDescriptorPool(ctx->Device(), &pci, nullptr, &pool) != VK_SUCCESS)
		return VK_NULL_HANDLE;
	return pool;
}

VkDescriptorSet VkPlanetRenderer::GetOrCreateTexDescriptorSet(
	uint32_t frameIdx,
	VkImageView diffView,
	VkImageView maskView,
	const VkImageView *microViews)
{
	VkImageView fallback = VK_NULL_HANDLE;
	if (client && client->GetPadPipeline())
		fallback = client->GetPadPipeline()->BlackView();

	VkImageView views[5]{
		(diffView != VK_NULL_HANDLE) ? diffView : fallback,
		(maskView != VK_NULL_HANDLE) ? maskView : fallback,
		(microViews && microViews[0] != VK_NULL_HANDLE) ? microViews[0] : fallback,
		(microViews && microViews[1] != VK_NULL_HANDLE) ? microViews[1] : fallback,
		(microViews && microViews[2] != VK_NULL_HANDLE) ? microViews[2] : fallback
	};
	for (int i = 0; i < 5; ++i) {
		if (views[i] == VK_NULL_HANDLE)
			return VK_NULL_HANDLE;
	}

	FrameResources &fr = frames[frameIdx];
	TexKey key{};
	for (int i = 0; i < 5; ++i)
		key.handles[i] = uint64_t(views[i]);
	const auto it = fr.texCache.find(key);
	if (it != fr.texCache.end())
		return it->second;

	VkDescriptorSet ds = VK_NULL_HANDLE;
	while (ds == VK_NULL_HANDLE) {
		if (fr.activeTexPool >= fr.texPools.size()) {
			VkDescriptorPool np = CreateTexDescriptorPool(kTexSetsPerPool);
			if (np == VK_NULL_HANDLE) {
				VkLogErr("VkPlanetRenderer: failed to create texture descriptor pool");
				return VK_NULL_HANDLE;
			}
			fr.texPools.push_back(np);
		}

		VkDescriptorSetAllocateInfo ai{};
		ai.sType              = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
		ai.descriptorPool     = fr.texPools[fr.activeTexPool];
		ai.descriptorSetCount = 1;
		ai.pSetLayouts        = &texSetLayout;

		const VkResult vr = vkAllocateDescriptorSets(ctx->Device(), &ai, &ds);
		if (vr == VK_SUCCESS)
			break;
		if (vr == VK_ERROR_OUT_OF_POOL_MEMORY || vr == VK_ERROR_FRAGMENTED_POOL) {
			++fr.activeTexPool;
			continue;
		}
		VkLogErr("VkPlanetRenderer: vkAllocateDescriptorSets(tex) failed (%d)", (int)vr);
		return VK_NULL_HANDLE;
	}

	VkDescriptorImageInfo ii[5]{};
	VkWriteDescriptorSet wds[5]{};
	for (int b = 0; b < 5; ++b) {
		ii[b].sampler          = (b < 2) ? samplerClamp : samplerWrap;
		ii[b].imageView        = views[b];
		ii[b].imageLayout      = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
		wds[b].sType           = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
		wds[b].dstSet          = ds;
		wds[b].dstBinding      = uint32_t(b);
		wds[b].descriptorCount = 1;
		wds[b].descriptorType  = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
		wds[b].pImageInfo      = &ii[b];
	}
	vkUpdateDescriptorSets(ctx->Device(), 5, wds, 0, nullptr);

	fr.texCache.emplace(key, ds);
	return ds;
}

VkPipeline VkPlanetRenderer::PipelineForPass(VkPlanetPass pass) const
{
	switch (pass) {
	case VkPlanetPass::SurfaceZ:       return pipeSurfaceZ;
	case VkPlanetPass::SurfaceNoZ:     return pipeSurfaceNoZ;
	case VkPlanetPass::CloudsAboveZ:   return pipeCloudsAboveZ;
	case VkPlanetPass::CloudsAboveNoZ: return pipeCloudsAboveNoZ;
	case VkPlanetPass::CloudsBelow:    return pipeCloudsBelow;
	case VkPlanetPass::RingNoZ:        return pipeRingNoZ;
	case VkPlanetPass::RingZ:          return pipeRingZ;
	default:                           return pipeSurfaceZ;
	}
}

bool VkPlanetRenderer::DrawTile(
	VkCommandBuffer cmd,
	uint32_t frameIdx,
	VkPlanetPass pass,
	const VkPlanetDrawUBO &ubo,
	VkImageView diffView,
	VkImageView maskView,
	const VkTileMesh &tileMesh,
	const VkImageView *microViews)
{
	const VkPipeline pipe = PipelineForPass(pass);
	if (cmd == VK_NULL_HANDLE || pipe == VK_NULL_HANDLE ||
	    tileMesh.vb.buffer == VK_NULL_HANDLE || tileMesh.ib.buffer == VK_NULL_HANDLE ||
	    tileMesh.nf == 0 || frameIdx >= VkSwapchain::kMaxFramesInFlight)
	{
		return false;
	}

	VkDescriptorSet uboSet = VK_NULL_HANDLE;
	uint32_t dynOffset = 0;
	if (!AllocateUboSlot(frameIdx, ubo, uboSet, dynOffset))
		return false;

	VkDescriptorSet texSet = GetOrCreateTexDescriptorSet(frameIdx, diffView, maskView, microViews);
	if (texSet == VK_NULL_HANDLE)
		return false;

	vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, pipe);
	vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, pipeLayout, 0, 1, &uboSet, 1, &dynOffset);
	vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, pipeLayout, 1, 1, &texSet, 0, nullptr);

	const VkDeviceSize offset = 0;
	vkCmdBindVertexBuffers(cmd, 0, 1, &tileMesh.vb.buffer, &offset);
	vkCmdBindIndexBuffer(cmd, tileMesh.ib.buffer, 0, VK_INDEX_TYPE_UINT16);
	vkCmdDrawIndexed(cmd, tileMesh.nf * 3, 1, 0, 0, 0);
	return true;
}
