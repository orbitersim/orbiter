// ==============================================================
// VkMeshRenderer.cpp
// Scene 3D mesh and billboard pipeline / dynamic UBO / descriptor manager
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkMeshRenderer.h"
#include "VkMesh.h"
#include "VkPad.h"
#include "VkVertex.h"
#include "VulkanClient.h"
#include "VkLog.h"
#include "VkAbstract.h"
#include "Shaders/BillboardVertSpv.h"
#include "Shaders/BillboardFragSpv.h"
#include "Shaders/BaseTileVertSpv.h"
#include "Shaders/BaseTileFragSpv.h"
#include "Shaders/BeaconArrayVertSpv.h"
#include "Shaders/BeaconArrayFragSpv.h"
#include "Shaders/SceneLineVertSpv.h"
#include "Shaders/SceneLineFragSpv.h"
#include "Shaders/MeshBasicVertSpv.h"
#include "Shaders/MeshBasicFragSpv.h"
#include <algorithm>
#include <cstddef>
#include <cstring>

extern slmBuffer* g_pSceneConstUBO;

g_sPipelines g_Pipelines = {};
g_sDescLo g_DescLo = {};

namespace {

struct BillboardPC {
	oapi::FMATRIX4 mWVP;
	oapi::FVECTOR4 vColor;
};
static_assert(sizeof(BillboardPC) == 80, "BillboardPC must be 80 bytes");

struct WireframePC {
	oapi::FMATRIX4 mWVP;
	oapi::FVECTOR4 vColor;
	oapi::FVECTOR4 vParams;
};
static_assert(sizeof(WireframePC) == 96, "WireframePC must be 96 bytes");

inline VkDeviceSize AlignUp(VkDeviceSize val, VkDeviceSize align)
{
	if (align <= 1)
		return val;
	return ((val + align - 1) / align) * align;
}

} // namespace

VkMeshRenderer::~VkMeshRenderer()
{
	Destroy();
}

bool VkMeshRenderer::Init(oapi::VulkanClient &gc, VkSwapchain &swap)
{
	Destroy();

	client = &gc;
	ctx = gc.GetContext();
	swapchain = &swap;

	if (!ctx || !ctx->IsValid()) {
		VkLogErr("VkMeshRenderer::Init: invalid VkContext");
		Destroy();
		return false;
	}

	VkPhysicalDeviceProperties props{};
	vkGetPhysicalDeviceProperties(ctx->PhysicalDevice(), &props);
	const VkDeviceSize minAlign = std::max<VkDeviceSize>(256, props.limits.minUniformBufferOffsetAlignment);
	uboStride = AlignUp(sizeof(VkMeshDrawUBO), minAlign);

	if (!CreateSamplersAndLayouts() || !EnsurePipelines()) {
		Destroy();
		return false;
	}

	VkLogInfo("VkMeshRenderer initialized (uboStride=%llu)", (unsigned long long)uboStride);
	return true;
}

void VkMeshRenderer::Destroy()
{
	if (ctx && ctx->IsValid()) {
		const VkDevice dev = ctx->Device();
		DestroyPipelines();

		for (auto &x : g_Layouts) vkDestroyDescriptorSetLayout(dev, x, nullptr);
		g_Layouts.clear();

		for (FrameResources &fr : frames) {
			for (UboChunk &c : fr.uboChunks)
				c.buf.Destroy(*ctx);
			fr.uboChunks.clear();
			fr.activeChunk = 0;

			for (VkDescriptorPool p : fr.texPools) {
				if (p != VK_NULL_HANDLE)
					vkDestroyDescriptorPool(dev, p, nullptr);
			}
			fr.texPools.clear();
			fr.activeTexPool = 0;
			fr.texCache.clear();
			fr.baseTileTexCache.clear();
		}

		if (wireframePipeLayout != VK_NULL_HANDLE) {
			vkDestroyPipelineLayout(dev, wireframePipeLayout, nullptr);
			wireframePipeLayout = VK_NULL_HANDLE;
		}
		if (billboardPipeLayout != VK_NULL_HANDLE) {
			vkDestroyPipelineLayout(dev, billboardPipeLayout, nullptr);
			billboardPipeLayout = VK_NULL_HANDLE;
		}
		if (baseTilePipeLayout != VK_NULL_HANDLE) {
			vkDestroyPipelineLayout(dev, baseTilePipeLayout, nullptr);
			baseTilePipeLayout = VK_NULL_HANDLE;
		}
		if (meshPipeLayout != VK_NULL_HANDLE) {
			vkDestroyPipelineLayout(dev, meshPipeLayout, nullptr);
			meshPipeLayout = VK_NULL_HANDLE;
		}
		if (uboDescPool != VK_NULL_HANDLE) {
			vkDestroyDescriptorPool(dev, uboDescPool, nullptr);
			uboDescPool = VK_NULL_HANDLE;
		}
		if (baseTileTexSetLayout != VK_NULL_HANDLE) {
			vkDestroyDescriptorSetLayout(dev, baseTileTexSetLayout, nullptr);
			baseTileTexSetLayout = VK_NULL_HANDLE;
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
		if (samplerPoint != VK_NULL_HANDLE) {
			vkDestroySampler(dev, samplerPoint, nullptr);
			samplerPoint = VK_NULL_HANDLE;
		}
	}

	cachedColorFmt = VK_FORMAT_UNDEFINED;
	cachedDepthFmt = VK_FORMAT_UNDEFINED;
	cachedStencilFmt = VK_FORMAT_UNDEFINED;
	swapchain = nullptr;
	ctx = nullptr;
	client = nullptr;
}

bool VkMeshRenderer::CreateSamplersAndLayouts()
{
	const VkDevice dev = ctx->Device();

	VkPhysicalDeviceProperties props{};
	vkGetPhysicalDeviceProperties(ctx->PhysicalDevice(), &props);
	const bool hasAniso = (props.limits.maxSamplerAnisotropy >= 1.0f);
	const float anisoLevel = hasAniso ? std::min(8.0f, props.limits.maxSamplerAnisotropy) : 1.0f;


	VkDescriptorPoolSize uboPoolSize[3];
	uboPoolSize[0].type = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC;
	uboPoolSize[0].descriptorCount = 128;
	uboPoolSize[1].type = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
	uboPoolSize[1].descriptorCount = 128;
	uboPoolSize[2].type = VK_DESCRIPTOR_TYPE_SAMPLER;
	uboPoolSize[2].descriptorCount = 128;

	VkDescriptorPoolCreateInfo uboPci{};
	uboPci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
	uboPci.maxSets = 128;
	uboPci.poolSizeCount = std::size(uboPoolSize);
	uboPci.pPoolSizes = uboPoolSize;
	if (vkCreateDescriptorPool(dev, &uboPci, nullptr, &uboDescPool) != VK_SUCCESS) {
		VkLogErr("VkMeshRenderer: vkCreateDescriptorPool(ubo) failed");
		return false;
	}


	auto makeSampler = [&](VkSamplerAddressMode addr, VkFilter flt, bool bAniso, VkSampler &out) -> bool {
		VkSamplerCreateInfo sci{};
		sci.sType            = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
		sci.magFilter        = flt;
		sci.minFilter        = flt;
		sci.mipmapMode       = VK_SAMPLER_MIPMAP_MODE_LINEAR;
		sci.addressModeU     = addr;
		sci.addressModeV     = addr;
		sci.addressModeW     = addr;
		sci.anisotropyEnable = (bAniso && hasAniso) ? VK_TRUE : VK_FALSE;
		sci.maxAnisotropy    = anisoLevel;
		sci.minLod           = 0.0f;
		sci.maxLod           = VK_LOD_CLAMP_NONE;
		sci.borderColor      = VK_BORDER_COLOR_INT_OPAQUE_BLACK;
		return vkCreateSampler(dev, &sci, nullptr, &out) == VK_SUCCESS;
	};

	if (!makeSampler(VK_SAMPLER_ADDRESS_MODE_REPEAT, VK_FILTER_LINEAR, true, samplerWrap) ||
	    !makeSampler(VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE, VK_FILTER_LINEAR, true, samplerClamp) ||
		!makeSampler(VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE, VK_FILTER_NEAREST, false, samplerPoint))
	{
		VkLogErr("VkMeshRenderer: failed to create samplers");
		return false;
	}

	//
	// Create sampler layouts for vessel pipelines --------------------------------------------------------------------
	//
	std::vector<gcSmpDesc> sampler;
	sampler.push_back({ 0, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Diffuse map
	sampler.push_back({ 1, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Normal map
	sampler.push_back({ 2, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Emission map
	g_Pipelines.Simplified.loSampler = slmCreateSamplerLayout(dev, sampler);
	g_Pipelines.Simplified.setSampler = slmCreateDescriptorSet(dev, g_Pipelines.Simplified.loSampler, uboDescPool);
	

	sampler.clear();
	sampler.push_back({ 0, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Diffuse map
	sampler.push_back({ 1, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Smoothness map
	sampler.push_back({ 2, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Metalness map
	sampler.push_back({ 3, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Normal map
	sampler.push_back({ 4, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Emission map
	sampler.push_back({ 5, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Heat map
	g_Pipelines.Metalness.loSampler = slmCreateSamplerLayout(dev, sampler);
	g_Pipelines.Metalness.setSampler = slmCreateDescriptorSet(dev, g_Pipelines.Metalness.loSampler, uboDescPool);

	
	sampler.clear();
	sampler.push_back({ 0, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Diffuse map
	sampler.push_back({ 1, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Smoothness map
	sampler.push_back({ 2, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Metalness map
	sampler.push_back({ 3, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Normal map
	sampler.push_back({ 4, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Emission map
	sampler.push_back({ 5, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Heat map
	sampler.push_back({ 6, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Specular map
	sampler.push_back({ 7, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Translucence map
	sampler.push_back({ 8, VK_SHADER_STAGE_FRAGMENT_BIT, samplerWrap });	// Transmittance map
	g_Pipelines.Metalness2.loSampler = slmCreateSamplerLayout(dev, sampler);
	g_Pipelines.Metalness2.setSampler = slmCreateDescriptorSet(dev, g_Pipelines.Metalness2.loSampler, uboDescPool);

	
	//
	// Create texture layouts for vessel pipelines --------------------------------------------------------------------
	//
	std::vector<gcLayoutDesc> texLo;
	texLo.push_back({ 0, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Diffuse
	texLo.push_back({ 1, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Normal
	texLo.push_back({ 2, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Emission
	texLo.push_back({ 3, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT }); //Texture toggles
	g_DescLo.Simplified = slmCreateLayout(dev, texLo); // DirectX 7 compatibility shader
	g_Pipelines.Simplified.loTexture = g_DescLo.Simplified;

	texLo.clear();
	texLo.push_back({ 0, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Diffuse
	texLo.push_back({ 1, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Smoothness
	texLo.push_back({ 2, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Metalness
	texLo.push_back({ 3, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Normal
	texLo.push_back({ 4, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Emission
	texLo.push_back({ 5, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Heat map
	texLo.push_back({ 6, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT }); //Texture toggles
	g_DescLo.Metalness = slmCreateLayout(dev, texLo);
	g_Pipelines.Metalness.loTexture = g_DescLo.Metalness;

	texLo.clear();
	texLo.push_back({ 0, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Diffuse
	texLo.push_back({ 1, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Smoothness
	texLo.push_back({ 2, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Metalness
	texLo.push_back({ 3, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Normal
	texLo.push_back({ 4, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Emission
	texLo.push_back({ 5, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Heat map
	texLo.push_back({ 6, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Specular map
	texLo.push_back({ 7, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Translucence map
	texLo.push_back({ 8, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE, VK_SHADER_STAGE_FRAGMENT_BIT }); // Transmittance map
	texLo.push_back({ 9, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT }); //Texture toggles
	g_DescLo.Metalness2 = slmCreateLayout(dev, texLo);
	g_Pipelines.Metalness2.loTexture = g_DescLo.Metalness2;


	// ShadowMap and shadow data
	//
	texLo.clear();
	texLo.push_back({ 0, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, VK_SHADER_STAGE_FRAGMENT_BIT }); // Shadow Map
	texLo.push_back({ 1, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT }); //Shadow data
	g_DescLo.Shadow = slmCreateLayout(dev, texLo);


	/*
	std::vector<gcLayoutDesc> perMesh;
	//SceneData
	perMesh.push_back({ 0, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT });
	//MeshMaterials
	perMesh.push_back({ 1, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT });
	//LocalLights
	perMesh.push_back({ 2, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT });
	g_Pipelines.MainUBOLayout = slmCreateLayout(dev, perMesh);
	*/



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
		VkLogErr("VkMeshRenderer: vkCreateDescriptorSetLayout(ubo) failed");
		return false;
	}

	VkDescriptorSetLayoutBinding texBinding{};
	texBinding.binding         = 0;
	texBinding.descriptorType  = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
	texBinding.descriptorCount = 1;
	texBinding.stageFlags      = VK_SHADER_STAGE_FRAGMENT_BIT;

	VkDescriptorSetLayoutCreateInfo texLci{};
	texLci.sType        = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
	texLci.bindingCount = 1;
	texLci.pBindings    = &texBinding;
	if (vkCreateDescriptorSetLayout(dev, &texLci, nullptr, &texSetLayout) != VK_SUCCESS) {
		VkLogErr("VkMeshRenderer: vkCreateDescriptorSetLayout(tex) failed");
		return false;
	}

	VkDescriptorSetLayoutBinding btBindings[2]{};
	btBindings[0].binding         = 0;
	btBindings[0].descriptorType  = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
	btBindings[0].descriptorCount = 1;
	btBindings[0].stageFlags      = VK_SHADER_STAGE_FRAGMENT_BIT;
	btBindings[1].binding         = 1;
	btBindings[1].descriptorType  = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
	btBindings[1].descriptorCount = 1;
	btBindings[1].stageFlags      = VK_SHADER_STAGE_FRAGMENT_BIT;

	VkDescriptorSetLayoutCreateInfo btLci{};
	btLci.sType        = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
	btLci.bindingCount = 2;
	btLci.pBindings    = btBindings;
	if (vkCreateDescriptorSetLayout(dev, &btLci, nullptr, &baseTileTexSetLayout) != VK_SUCCESS) {
		VkLogErr("VkMeshRenderer: vkCreateDescriptorSetLayout(baseTileTex) failed");
		return false;
	}

	VkDescriptorPoolSize uboPoolSize{};
	uboPoolSize.type            = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC;
	uboPoolSize.descriptorCount = 128;

	VkDescriptorPoolCreateInfo uboPci{};
	uboPci.sType         = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
	uboPci.maxSets       = 128;
	uboPci.poolSizeCount = 1;
	uboPci.pPoolSizes    = &uboPoolSize;
	if (vkCreateDescriptorPool(dev, &uboPci, nullptr, &uboDescPool) != VK_SUCCESS) {
		VkLogErr("VkMeshRenderer: vkCreateDescriptorPool(ubo) failed");
		return false;
	}

	const VkDescriptorSetLayout meshSets[2] = { uboSetLayout, texSetLayout };
	VkPipelineLayoutCreateInfo meshPlci{};
	meshPlci.sType          = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
	meshPlci.setLayoutCount = 2;
	meshPlci.pSetLayouts    = meshSets;
	if (vkCreatePipelineLayout(dev, &meshPlci, nullptr, &meshPipeLayout) != VK_SUCCESS) {
		VkLogErr("VkMeshRenderer: vkCreatePipelineLayout(mesh) failed");
		return false;
	}

	const VkDescriptorSetLayout btSets[2] = { uboSetLayout, baseTileTexSetLayout };
	VkPipelineLayoutCreateInfo btPlci{};
	btPlci.sType          = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
	btPlci.setLayoutCount = 2;
	btPlci.pSetLayouts    = btSets;
	if (vkCreatePipelineLayout(dev, &btPlci, nullptr, &baseTilePipeLayout) != VK_SUCCESS) {
		VkLogErr("VkMeshRenderer: vkCreatePipelineLayout(baseTile) failed");
		return false;
	}

	VkPushConstantRange bbRange{};
	bbRange.stageFlags = VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT;
	bbRange.offset     = 0;
	bbRange.size       = sizeof(BillboardPC);

	VkPipelineLayoutCreateInfo bbPlci{};
	bbPlci.sType                  = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
	bbPlci.setLayoutCount         = 1;
	bbPlci.pSetLayouts            = &texSetLayout;
	bbPlci.pushConstantRangeCount = 1;
	bbPlci.pPushConstantRanges    = &bbRange;
	if (vkCreatePipelineLayout(dev, &bbPlci, nullptr, &billboardPipeLayout) != VK_SUCCESS) {
		VkLogErr("VkMeshRenderer: vkCreatePipelineLayout(billboard) failed");
		return false;
	}


	//
	// Simplified vessel pipeline ----------------------------------------------------
	//
	auto &pipe = g_Pipelines.Simplified;

	VkDescriptorSetLayout vesselSets[5];
	vesselSets[VkMeshSets::Scene] = slmBuffer::layout;
	vesselSets[VkMeshSets::Materials] = slmBuffer::layout;
	vesselSets[VkMeshSets::Textures] = pipe.loTexture;
	vesselSets[VkMeshSets::Samplers] = pipe.loSampler;
	vesselSets[VkMeshSets::Lights] = slmBuffer::layout;

	VkPushConstantRange vesselPush = {};
	vesselPush.stageFlags = VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT;
	vesselPush.offset = 0;
	vesselPush.size = sizeof(VkMeshDrawPC);

	VkPipelineLayoutCreateInfo vesselPlci{};
	vesselPlci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
	vesselPlci.setLayoutCount = std::size(vesselSets);
	vesselPlci.pSetLayouts = vesselSets;
	vesselPlci.pPushConstantRanges = &vesselPush;
	vesselPlci.pushConstantRangeCount = 1;

	if (vkCreatePipelineLayout(dev, &vesselPlci, nullptr, &pipe.pipelineLayout) != VK_SUCCESS) {
		VkLogErr("VkMeshRenderer: vkCreatePipelineLayout(mesh) failed");
	VkPushConstantRange wfRange{};
	wfRange.stageFlags = VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT;
	wfRange.offset     = 0;
	wfRange.size       = sizeof(WireframePC);

	VkPipelineLayoutCreateInfo wfPlci{};
	wfPlci.sType                  = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
	wfPlci.setLayoutCount         = 0;
	wfPlci.pSetLayouts            = nullptr;
	wfPlci.pushConstantRangeCount = 1;
	wfPlci.pPushConstantRanges    = &wfRange;
	if (vkCreatePipelineLayout(dev, &wfPlci, nullptr, &wireframePipeLayout) != VK_SUCCESS) {
		VkLogErr("VkMeshRenderer: vkCreatePipelineLayout(wireframe) failed");
		return false;
	}

	return true;
}

bool VkMeshRenderer::EnsurePipelines()
{
	if (!ctx || !ctx->IsValid() || !swapchain)
		return false;

	const VkFormat colorFmt   = swapchain->SceneFormat();
	const VkFormat depthFmt   = swapchain->DepthFormat();
	const VkFormat stencilFmt = swapchain->SceneStencilFormat();

	if (pipeOpaque != VK_NULL_HANDLE &&
	    cachedColorFmt == colorFmt &&
	    cachedDepthFmt == depthFmt &&
	    cachedStencilFmt == stencilFmt)
	{
		return true;
	}

	DestroyPipelines();

	const VkDevice dev = ctx->Device();
	VkShaderModule meshVs = VkCreateShaderModuleFromBytes(dev, g_MeshBasicVertSpv, sizeof(g_MeshBasicVertSpv));
	VkShaderModule meshFs = VkCreateShaderModuleFromBytes(dev, g_MeshBasicFragSpv, sizeof(g_MeshBasicFragSpv));
	VkShaderModule bbVs   = VkCreateShaderModuleFromBytes(dev, g_BillboardVertSpv, sizeof(g_BillboardVertSpv));
	VkShaderModule bbFs   = VkCreateShaderModuleFromBytes(dev, g_BillboardFragSpv, sizeof(g_BillboardFragSpv));
	VkShaderModule tileVs = VkCreateShaderModuleFromBytes(dev, g_BaseTileVertSpv, sizeof(g_BaseTileVertSpv));
	VkShaderModule tileFs = VkCreateShaderModuleFromBytes(dev, g_BaseTileFragSpv, sizeof(g_BaseTileFragSpv));
	VkShaderModule baVs   = VkCreateShaderModuleFromBytes(dev, g_BeaconArrayVertSpv, sizeof(g_BeaconArrayVertSpv));
	VkShaderModule baFs   = VkCreateShaderModuleFromBytes(dev, g_BeaconArrayFragSpv, sizeof(g_BeaconArrayFragSpv));
	VkShaderModule wfVs   = VkCreateShaderModuleFromBytes(dev, g_SceneLineVertSpv, sizeof(g_SceneLineVertSpv));
	VkShaderModule wfFs   = VkCreateShaderModuleFromBytes(dev, g_SceneLineFragSpv, sizeof(g_SceneLineFragSpv));

	auto destroyModules = [&]() {
		if (meshVs != VK_NULL_HANDLE) vkDestroyShaderModule(dev, meshVs, nullptr);
		if (meshFs != VK_NULL_HANDLE) vkDestroyShaderModule(dev, meshFs, nullptr);
		if (bbVs != VK_NULL_HANDLE)   vkDestroyShaderModule(dev, bbVs, nullptr);
		if (bbFs != VK_NULL_HANDLE)   vkDestroyShaderModule(dev, bbFs, nullptr);
		if (tileVs != VK_NULL_HANDLE) vkDestroyShaderModule(dev, tileVs, nullptr);
		if (tileFs != VK_NULL_HANDLE) vkDestroyShaderModule(dev, tileFs, nullptr);
		if (baVs != VK_NULL_HANDLE)   vkDestroyShaderModule(dev, baVs, nullptr);
		if (baFs != VK_NULL_HANDLE)   vkDestroyShaderModule(dev, baFs, nullptr);
		if (wfVs != VK_NULL_HANDLE)   vkDestroyShaderModule(dev, wfVs, nullptr);
		if (wfFs != VK_NULL_HANDLE)   vkDestroyShaderModule(dev, wfFs, nullptr);
	};

	if (meshVs == VK_NULL_HANDLE || meshFs == VK_NULL_HANDLE ||
	    bbVs == VK_NULL_HANDLE || bbFs == VK_NULL_HANDLE ||
	    tileVs == VK_NULL_HANDLE || tileFs == VK_NULL_HANDLE ||
	    baVs == VK_NULL_HANDLE || baFs == VK_NULL_HANDLE ||
	    wfVs == VK_NULL_HANDLE || wfFs == VK_NULL_HANDLE)
	{
		destroyModules();
		VkLogErr("VkMeshRenderer: failed to create shader modules");
		return false;
	}

	auto buildPipe = [&](
		VkShaderModule vs,
		VkShaderModule fs,
		VkPipelineLayout layout,
		uint32_t vertexStride,
		VkPrimitiveTopology topology,
		VkCullModeFlags cullMode,
		uint32_t attrCount,
		const VkVertexInputAttributeDescription *attrs,
		bool depthTest,
		bool depthWrite,
		VkBlendFactor srcColorBlend,
		VkBlendFactor dstColorBlend,
		VkPipeline &outPipe) -> bool
	{
		VkPipelineShaderStageCreateInfo stages[2]{};
		stages[0].sType  = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
		stages[0].stage  = VK_SHADER_STAGE_VERTEX_BIT;
		stages[0].module = vs;
		stages[0].pName  = "main";
		stages[1].sType  = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
		stages[1].stage  = VK_SHADER_STAGE_FRAGMENT_BIT;
		stages[1].module = fs;
		stages[1].pName  = "main";

		VkVertexInputBindingDescription binding{};
		binding.binding   = 0;
		binding.stride    = vertexStride;
		binding.inputRate = VK_VERTEX_INPUT_RATE_VERTEX;

		VkPipelineVertexInputStateCreateInfo vi{};
		vi.sType                           = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;
		vi.vertexBindingDescriptionCount   = 1;
		vi.pVertexBindingDescriptions      = &binding;
		vi.vertexAttributeDescriptionCount = attrCount;
		vi.pVertexAttributeDescriptions    = attrs;

		VkPipelineInputAssemblyStateCreateInfo ia{};
		ia.sType    = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
		ia.topology = topology;

		VkPipelineViewportStateCreateInfo vp{};
		vp.sType         = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
		vp.viewportCount = 1;
		vp.scissorCount  = 1;

		VkPipelineRasterizationStateCreateInfo rs{};
		rs.sType       = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
		rs.polygonMode = VK_POLYGON_MODE_FILL;
		rs.cullMode    = cullMode;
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
		cbAtt.blendEnable         = VK_TRUE;
		cbAtt.srcColorBlendFactor = srcColorBlend;
		cbAtt.dstColorBlendFactor = dstColorBlend;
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
		pci.layout              = layout;

		return vkCreateGraphicsPipelines(dev, VK_NULL_HANDLE, 1, &pci, nullptr, &outPipe) == VK_SUCCESS;
	};

	const VkVertexInputAttributeDescription meshAttrs[4] = {
		{ 0, 0, VK_FORMAT_R32G32B32_SFLOAT, offsetof(VkNMVERTEX, x) },
		{ 1, 0, VK_FORMAT_R32G32B32_SFLOAT, offsetof(VkNMVERTEX, nx) },
		{ 2, 0, VK_FORMAT_R32G32B32_SFLOAT, offsetof(VkNMVERTEX, tx) },
		{ 3, 0, VK_FORMAT_R32G32_SFLOAT,    offsetof(VkNMVERTEX, tu) }
	};
	const VkVertexInputAttributeDescription bbAttrs[2] = {
		{ 0, 0, VK_FORMAT_R32G32B32_SFLOAT, offsetof(VkNMVERTEX, x) },
		{ 1, 0, VK_FORMAT_R32G32_SFLOAT,    offsetof(VkNMVERTEX, tu) }
	};
	const VkVertexInputAttributeDescription baAttrs[5] = {
		{ 0, 0, VK_FORMAT_R32G32B32_SFLOAT,    offsetof(VkBAVertex, x) },
		{ 1, 0, VK_FORMAT_R32G32B32_SFLOAT,    offsetof(VkBAVertex, dx) },
		{ 2, 0, VK_FORMAT_R32G32B32A32_SFLOAT, offsetof(VkBAVertex, size) },
		{ 3, 0, VK_FORMAT_R32G32_SFLOAT,       offsetof(VkBAVertex, bright) },
		{ 4, 0, VK_FORMAT_B8G8R8A8_UNORM,      offsetof(VkBAVertex, col) }
	};
	const VkVertexInputAttributeDescription wfAttrs[1] = {
		{ 0, 0, VK_FORMAT_R32G32B32_SFLOAT, offsetof(VkVertexXYZ, x) }
	};

	const bool ok =
		buildPipe(meshVs, meshFs, meshPipeLayout, sizeof(VkNMVERTEX), VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST, VK_CULL_MODE_BACK_BIT, 4, meshAttrs, true,  true,  VK_BLEND_FACTOR_SRC_ALPHA, VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA, pipeOpaque) &&
		buildPipe(meshVs, meshFs, meshPipeLayout, sizeof(VkNMVERTEX), VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST, VK_CULL_MODE_BACK_BIT, 4, meshAttrs, true,  false, VK_BLEND_FACTOR_SRC_ALPHA, VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA, pipeTranslucent) &&
		buildPipe(meshVs, meshFs, meshPipeLayout, sizeof(VkNMVERTEX), VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST, VK_CULL_MODE_BACK_BIT, 4, meshAttrs, true,  false, VK_BLEND_FACTOR_SRC_ALPHA, VK_BLEND_FACTOR_ONE,                 pipeAdditive) &&
		buildPipe(meshVs, meshFs, meshPipeLayout, sizeof(VkNMVERTEX), VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST, VK_CULL_MODE_BACK_BIT, 4, meshAttrs, false, false, VK_BLEND_FACTOR_SRC_ALPHA, VK_BLEND_FACTOR_ONE,                 pipeHud) &&
		buildPipe(meshVs, meshFs, meshPipeLayout, sizeof(VkNMVERTEX), VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST, VK_CULL_MODE_BACK_BIT, 4, meshAttrs, false, false, VK_BLEND_FACTOR_SRC_ALPHA, VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA, pipeBaseUnderShadow) &&
		buildPipe(bbVs,   bbFs,   billboardPipeLayout, sizeof(VkNMVERTEX), VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST, VK_CULL_MODE_BACK_BIT, 2, bbAttrs, false, false, VK_BLEND_FACTOR_SRC_ALPHA, VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA, pipeBillboard) &&
		buildPipe(tileVs, tileFs, baseTilePipeLayout,  sizeof(VkNMVERTEX), VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST, VK_CULL_MODE_BACK_BIT, 4, meshAttrs, false, false, VK_BLEND_FACTOR_SRC_ALPHA, VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA, pipeBaseTile) &&
		buildPipe(baVs,   baFs,   meshPipeLayout,      sizeof(VkBAVertex), VK_PRIMITIVE_TOPOLOGY_POINT_LIST,    VK_CULL_MODE_NONE,     5, baAttrs,   false, false, VK_BLEND_FACTOR_ONE,       VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA, pipeBeaconArray) &&
		buildPipe(wfVs,   wfFs,   wireframePipeLayout, sizeof(VkVertexXYZ), VK_PRIMITIVE_TOPOLOGY_LINE_LIST,    VK_CULL_MODE_NONE,     1, wfAttrs,   true,  false, VK_BLEND_FACTOR_SRC_ALPHA, VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA, pipeWireframe);


	VkShaderModule simpleVs = VkLoadShader(dev, "Modules/glsl/MeshVessel.vert.spv");
	VkShaderModule simpleFs = VkLoadShader(dev, "Modules/glsl/MeshVessel.frag.spv");

	std::vector<VkPipeline> sV(4);
	auto &vpl = g_Pipelines.Simplified.pipelineLayout;

	ok &= buildPipe(simpleVs, simpleFs, vpl, 4, meshAttrs, true, true, VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA, sV[0]);
	ok &= buildPipe(simpleVs, simpleFs, vpl, 4, meshAttrs, true, false, VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA, sV[1]);
	ok &= buildPipe(simpleVs, simpleFs, vpl, 4, meshAttrs, true, false, VK_BLEND_FACTOR_ONE, sV[2]);
	ok &= buildPipe(simpleVs, simpleFs, vpl, 4, meshAttrs, false, false, VK_BLEND_FACTOR_ONE, sV[3]);

	g_Pipelines.Simplified.variants[VkMeshPass::Opaque] = sV[0];
	g_Pipelines.Simplified.variants[VkMeshPass::Translucent] = sV[1];
	g_Pipelines.Simplified.variants[VkMeshPass::Additive] = sV[2];
	g_Pipelines.Simplified.variants[VkMeshPass::HudOverlay] = sV[3];

	vkDestroyShaderModule(dev, simpleVs, nullptr);
	vkDestroyShaderModule(dev, simpleFs, nullptr);
	vkDestroyShaderModule(dev, meshVs, nullptr);
	vkDestroyShaderModule(dev, meshFs, nullptr);
	vkDestroyShaderModule(dev, bbVs, nullptr);
	vkDestroyShaderModule(dev, bbFs, nullptr);
	
	destroyModules();

	if (!ok) {
		VkLogErr("VkMeshRenderer: graphics pipeline creation failed");
		assert(false);
		DestroyPipelines();
		return false;
	}

	cachedColorFmt   = colorFmt;
	cachedDepthFmt   = depthFmt;
	cachedStencilFmt = stencilFmt;
	return true;
}

void VkMeshRenderer::DestroyPipelines()
{
	if (!ctx || !ctx->IsValid())
		return;
	const VkDevice dev = ctx->Device();
	auto killPipe = [&](VkPipeline &p) {
		if (p != VK_NULL_HANDLE) {
			vkDestroyPipeline(dev, p, nullptr);
			p = VK_NULL_HANDLE;
		}
	};
	killPipe(pipeOpaque);
	killPipe(pipeTranslucent);
	killPipe(pipeAdditive);
	killPipe(pipeHud);
	killPipe(pipeBaseUnderShadow);
	killPipe(pipeBillboard);
  killPipe(pipeBaseTile);
	killPipe(pipeBeaconArray);
	killPipe(pipeWireframe);

	for (auto &x : g_Pipelines.Simplified.variants) if (x.second) vkDestroyPipeline(dev, x.second, nullptr);
	for (auto &x : g_Pipelines.Metalness.variants) if (x.second) vkDestroyPipeline(dev, x.second, nullptr);
	for (auto &x : g_Pipelines.Metalness2.variants) if (x.second) vkDestroyPipeline(dev, x.second, nullptr);

	g_Pipelines.Simplified.variants.clear();
	g_Pipelines.Metalness.variants.clear();
	g_Pipelines.Metalness2.variants.clear();
}

void VkMeshRenderer::BeginFrame(uint32_t frameIdx)
{
	if (!ctx || !ctx->IsValid() || frameIdx >= VkSwapchain::kMaxFramesInFlight)
		return;

	EnsurePipelines();

	FrameResources &fr = frames[frameIdx];
	fr.activeChunk = 0;
	for (UboChunk &c : fr.uboChunks)
		c.used = 0;

	const VkDevice dev = ctx->Device();
	for (VkDescriptorPool p : fr.texPools) {
		if (p != VK_NULL_HANDLE)
			vkResetDescriptorPool(dev, p, 0);
	}
	fr.activeTexPool = 0;
	fr.texCache.clear();
	fr.baseTileTexCache.clear();
}

bool VkMeshRenderer::AddUboChunk(uint32_t frameIdx, uint32_t slotCapacity)
{
	FrameResources &fr = frames[frameIdx];
	UboChunk chunk{};
	chunk.capacity = slotCapacity;
	chunk.used     = 0;

	const VkDeviceSize byteSize = VkDeviceSize(slotCapacity) * uboStride;
	std::vector<uint8_t> zeros(size_t(byteSize), 0);
	if (!chunk.buf.UploadDynamic(*ctx, zeros.data(), byteSize, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT)) {
		VkLogErr("VkMeshRenderer: failed to allocate UBO chunk (%llu B)", (unsigned long long)byteSize);
		return false;
	}

	VkDescriptorSetAllocateInfo dsai{};
	dsai.sType              = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
	dsai.descriptorPool     = uboDescPool;
	dsai.descriptorSetCount = 1;
	dsai.pSetLayouts        = &uboSetLayout;
	if (vkAllocateDescriptorSets(ctx->Device(), &dsai, &chunk.uboSet) != VK_SUCCESS) {
		chunk.buf.Destroy(*ctx);
		VkLogErr("VkMeshRenderer: vkAllocateDescriptorSets(ubo) failed");
		return false;
	}

	VkDescriptorBufferInfo bi{};
	bi.buffer = chunk.buf.buffer;
	bi.offset = 0;
	bi.range  = sizeof(VkMeshDrawUBO);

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

bool VkMeshRenderer::AllocateUboSlot(
	uint32_t frameIdx,
	const VkMeshDrawUBO &ubo,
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

	std::memcpy(static_cast<uint8_t *>(chunk.buf.mapped) + byteOffset, &ubo, sizeof(VkMeshDrawUBO));
	vmaFlushAllocation(ctx->Allocator(), chunk.buf.alloc, byteOffset, uboStride);

	outUboSet        = chunk.uboSet;
	outDynamicOffset = uint32_t(byteOffset);
	return true;
}

VkDescriptorPool VkMeshRenderer::CreateTexDescriptorPool(uint32_t maxSets) const
{
	VkDescriptorPoolSize ps{};
	ps.type            = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
	ps.descriptorCount = maxSets * 2;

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

VkDescriptorSet VkMeshRenderer::GetOrCreateTexDescriptorSet(uint32_t frameIdx, VkImageView view, bool wrap)
{
	VkImageView resolved = view;
	if (resolved == VK_NULL_HANDLE && client && client->GetPadPipeline())
		resolved = client->GetPadPipeline()->BlackView();
	if (resolved == VK_NULL_HANDLE)
		return VK_NULL_HANDLE;

	FrameResources &fr = frames[frameIdx];
	const TexKey key{ uint64_t(resolved), wrap };
	const auto it = fr.texCache.find(key);
	if (it != fr.texCache.end())
		return it->second;

	VkDescriptorSet ds = VK_NULL_HANDLE;
	while (ds == VK_NULL_HANDLE) {
		if (fr.activeTexPool >= fr.texPools.size()) {
			VkDescriptorPool np = CreateTexDescriptorPool(kTexSetsPerPool);
			if (np == VK_NULL_HANDLE) {
				VkLogErr("VkMeshRenderer: failed to create texture descriptor pool");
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
		VkLogErr("VkMeshRenderer: vkAllocateDescriptorSets(tex) failed (%d)", (int)vr);
		return VK_NULL_HANDLE;
	}

	VkDescriptorImageInfo ii{};
	ii.sampler     = wrap ? samplerWrap : samplerClamp;
	ii.imageView   = resolved;
	ii.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;

	VkWriteDescriptorSet wds{};
	wds.sType           = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
	wds.dstSet          = ds;
	wds.dstBinding      = 0;
	wds.descriptorCount = 1;
	wds.descriptorType  = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
	wds.pImageInfo      = &ii;
	vkUpdateDescriptorSets(ctx->Device(), 1, &wds, 0, nullptr);

	fr.texCache.emplace(key, ds);
	return ds;
}

VkDescriptorSet VkMeshRenderer::GetOrCreateBaseTileTexDescriptorSet(uint32_t frameIdx, VkImageView diffView, VkImageView emisView)
{
	VkImageView resolvedDiff = diffView;
	VkImageView resolvedEmis = emisView;
	if (client && client->GetPadPipeline()) {
		if (resolvedDiff == VK_NULL_HANDLE)
			resolvedDiff = client->GetPadPipeline()->WhiteView();
		if (resolvedEmis == VK_NULL_HANDLE)
			resolvedEmis = client->GetPadPipeline()->BlackView();
	}
	if (resolvedDiff == VK_NULL_HANDLE || resolvedEmis == VK_NULL_HANDLE)
		return VK_NULL_HANDLE;

	FrameResources &fr = frames[frameIdx];
	const BaseTileTexKey key{ uint64_t(resolvedDiff), uint64_t(resolvedEmis) };
	const auto it = fr.baseTileTexCache.find(key);
	if (it != fr.baseTileTexCache.end())
		return it->second;

	VkDescriptorSet ds = VK_NULL_HANDLE;
	while (ds == VK_NULL_HANDLE) {
		if (fr.activeTexPool >= fr.texPools.size()) {
			VkDescriptorPool np = CreateTexDescriptorPool(kTexSetsPerPool);
			if (np == VK_NULL_HANDLE) {
				VkLogErr("VkMeshRenderer: failed to create texture descriptor pool");
				return VK_NULL_HANDLE;
			}
			fr.texPools.push_back(np);
		}

		VkDescriptorSetAllocateInfo ai{};
		ai.sType              = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
		ai.descriptorPool     = fr.texPools[fr.activeTexPool];
		ai.descriptorSetCount = 1;
		ai.pSetLayouts        = &baseTileTexSetLayout;

		const VkResult vr = vkAllocateDescriptorSets(ctx->Device(), &ai, &ds);
		if (vr == VK_SUCCESS)
			break;
		if (vr == VK_ERROR_OUT_OF_POOL_MEMORY || vr == VK_ERROR_FRAGMENTED_POOL) {
			++fr.activeTexPool;
			continue;
		}
		VkLogErr("VkMeshRenderer: vkAllocateDescriptorSets(baseTileTex) failed (%d)", (int)vr);
		return VK_NULL_HANDLE;
	}

	VkDescriptorImageInfo ii[2]{};
	ii[0].sampler     = samplerClamp;
	ii[0].imageView   = resolvedDiff;
	ii[0].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
	ii[1].sampler     = samplerClamp;
	ii[1].imageView   = resolvedEmis;
	ii[1].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;

	VkWriteDescriptorSet wds[2]{};
	wds[0].sType           = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
	wds[0].dstSet          = ds;
	wds[0].dstBinding      = 0;
	wds[0].descriptorCount = 1;
	wds[0].descriptorType  = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
	wds[0].pImageInfo      = &ii[0];
	wds[1].sType           = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
	wds[1].dstSet          = ds;
	wds[1].dstBinding      = 1;
	wds[1].descriptorCount = 1;
	wds[1].descriptorType  = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
	wds[1].pImageInfo      = &ii[1];
	vkUpdateDescriptorSets(ctx->Device(), 2, wds, 0, nullptr);

	fr.baseTileTexCache.emplace(key, ds);
	return ds;
}

VkPipeline VkMeshRenderer::PipelineForPass(VkMeshPass pass) const
{
	switch (pass) {
	case VkMeshPass::Opaque:          return pipeOpaque;
	case VkMeshPass::Translucent:     return pipeTranslucent;
	case VkMeshPass::Additive:        return pipeAdditive;
	case VkMeshPass::HudOverlay:      return pipeHud;
	case VkMeshPass::BaseUnderShadow: return pipeBaseUnderShadow;
	default:                          return pipeOpaque;
	}
}

bool VkMeshRenderer::DrawMeshGroup(
	VkCommandBuffer cmd,
	uint32_t frameIdx,
	VkMeshPass pass,
	const VkMeshDrawUBO &ubo,
	VkImageView texView,
	bool useWrapSampler,
	const VkMesh &mesh,
	DWORD grpIdx)
{
	const VkPipeline pipe = PipelineForPass(pass);
	if (cmd == VK_NULL_HANDLE || pipe == VK_NULL_HANDLE || frameIdx >= VkSwapchain::kMaxFramesInFlight)
		return false;

	VkDescriptorSet uboSet = VK_NULL_HANDLE;
	uint32_t dynOffset = 0;
	if (!AllocateUboSlot(frameIdx, ubo, uboSet, dynOffset))
		return false;

	//jarmonik:  As fas as I can tell, Orbiter never uses CLAMP sampler. Always WRAP
	VkDescriptorSet texSet = GetOrCreateTexDescriptorSet(frameIdx, texView, useWrapSampler);
	if (texSet == VK_NULL_HANDLE)
		return false;

	vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, pipe);
	vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, meshPipeLayout, 0, 1, &uboSet, 1, &dynOffset);
	vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, meshPipeLayout, 1, 1, &texSet, 0, nullptr);
	return mesh.BindAndDrawGroup(cmd, grpIdx, frameIdx);
}

bool VkMeshRenderer::DrawBillboard(
	VkCommandBuffer cmd,
	uint32_t frameIdx,
	VkImageView texView,
	const oapi::FMATRIX4 &mWVP,
	const oapi::FVECTOR4 &colorMix,
	const VkGpuBuffer &vb,
	const VkGpuBuffer &ib,
	uint32_t idxCount)
{
	if (cmd == VK_NULL_HANDLE || pipeBillboard == VK_NULL_HANDLE ||
	    vb.buffer == VK_NULL_HANDLE || ib.buffer == VK_NULL_HANDLE || idxCount == 0 ||
	    frameIdx >= VkSwapchain::kMaxFramesInFlight)
	{
		return false;
	}

	VkDescriptorSet texSet = GetOrCreateTexDescriptorSet(frameIdx, texView, false);
	if (texSet == VK_NULL_HANDLE)
		return false;

	vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, pipeBillboard);
	vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, billboardPipeLayout, 0, 1, &texSet, 0, nullptr);

	BillboardPC pc{};
	pc.mWVP   = mWVP;
	pc.vColor = colorMix;
	vkCmdPushConstants(
		cmd,
		billboardPipeLayout,
		VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT,
		0,
		sizeof(BillboardPC),
		&pc);

	const VkDeviceSize offset = 0;
	vkCmdBindVertexBuffers(cmd, 0, 1, &vb.buffer, &offset);
	vkCmdBindIndexBuffer(cmd, ib.buffer, 0, VK_INDEX_TYPE_UINT16);
	vkCmdDrawIndexed(cmd, idxCount, 1, 0, 0, 0);
	return true;
}

bool VkMeshRenderer::DrawBaseTileGroup(
	VkCommandBuffer cmd,
	uint32_t frameIdx,
	const VkMeshDrawUBO &ubo,
	VkImageView diffView,
	VkImageView emisView,
	const VkMesh &mesh,
	DWORD grpIdx)
{
	if (cmd == VK_NULL_HANDLE || pipeBaseTile == VK_NULL_HANDLE || frameIdx >= VkSwapchain::kMaxFramesInFlight)
		return false;

	VkDescriptorSet uboSet = VK_NULL_HANDLE;
	uint32_t dynOffset = 0;
	if (!AllocateUboSlot(frameIdx, ubo, uboSet, dynOffset))
		return false;

	VkDescriptorSet texSet = GetOrCreateBaseTileTexDescriptorSet(frameIdx, diffView, emisView);
	if (texSet == VK_NULL_HANDLE)
		return false;

	vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, pipeBaseTile);
	vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, baseTilePipeLayout, 0, 1, &uboSet, 1, &dynOffset);
	vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, baseTilePipeLayout, 1, 1, &texSet, 0, nullptr);
	return mesh.BindAndDrawGroup(cmd, grpIdx, frameIdx);
}

bool VkMeshRenderer::DrawBeaconArray(
	VkCommandBuffer cmd,
	uint32_t frameIdx,
	const VkMeshDrawUBO &ubo,
	VkImageView texView,
	const VkGpuBuffer &vb,
	uint32_t vtxCount)
{
	if (cmd == VK_NULL_HANDLE || pipeBeaconArray == VK_NULL_HANDLE ||
	    vb.buffer == VK_NULL_HANDLE || vtxCount == 0 ||
	    frameIdx >= VkSwapchain::kMaxFramesInFlight)
	{
		return false;
	}

	VkDescriptorSet uboSet = VK_NULL_HANDLE;
	uint32_t dynOffset = 0;
	if (!AllocateUboSlot(frameIdx, ubo, uboSet, dynOffset))
		return false;

	VkDescriptorSet texSet = GetOrCreateTexDescriptorSet(frameIdx, texView, false);
	if (texSet == VK_NULL_HANDLE)
		return false;

	vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, pipeBeaconArray);
	vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, meshPipeLayout, 0, 1, &uboSet, 1, &dynOffset);
	vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, meshPipeLayout, 1, 1, &texSet, 0, nullptr);

	const VkDeviceSize offset = 0;
	vkCmdBindVertexBuffers(cmd, 0, 1, &vb.buffer, &offset);
	vkCmdDraw(cmd, vtxCount, 1, 0, 0);
	return true;
}

bool VkMeshRenderer::DrawWireframeLines(
	VkCommandBuffer cmd,
	const oapi::FMATRIX4 &mWVP,
	const oapi::FVECTOR4 &color,
	const VkGpuBuffer &vb,
	const VkGpuBuffer &ib,
	uint32_t idxCount)
{
	if (cmd == VK_NULL_HANDLE || pipeWireframe == VK_NULL_HANDLE ||
	    vb.buffer == VK_NULL_HANDLE || ib.buffer == VK_NULL_HANDLE || idxCount == 0)
	{
		return false;
	}

	vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, pipeWireframe);

	WireframePC pc{};
	pc.mWVP    = mWVP;
	pc.vColor  = color;
	pc.vParams = oapi::FVECTOR4(1.0f, 0.0f, 0.0f, 0.0f);
	vkCmdPushConstants(
		cmd,
		wireframePipeLayout,
		VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT,
		0,
		sizeof(pc),
		&pc);

	const VkDeviceSize offset = 0;
	vkCmdBindVertexBuffers(cmd, 0, 1, &vb.buffer, &offset);
	vkCmdBindIndexBuffer(cmd, ib.buffer, 0, VK_INDEX_TYPE_UINT32);
	vkCmdDrawIndexed(cmd, idxCount, 1, 0, 0, 0);
	return true;
}
