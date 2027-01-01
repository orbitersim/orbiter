// ==============================================================
// VkMeshRenderer.h
// Scene 3D mesh and billboard pipeline / dynamic UBO / descriptor manager
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKMESHRENDERER_H
#define __VKCLIENT_VKMESHRENDERER_H

#include "VkAPI.h"
#include "VkContext.h"
#include "VkSwapchain.h"
#include "VkSpherePatch.h"
#include "VkMath.h"
#include <array>
#include <cstdint>
#include <unordered_map>
#include <vector>

namespace oapi { class VulkanClient; }
class VkMesh;

/**
 * \brief Render pass / pipeline state selection for MeshBasic draws.
 */
enum class VkMeshPass : uint8_t {
	Opaque = 0,      ///< Depth test on, depth write on, alpha blend (SRC_ALPHA, ONE_MINUS_SRC_ALPHA)
	Translucent = 1, ///< Depth test on, depth write off, alpha blend (SRC_ALPHA, ONE_MINUS_SRC_ALPHA)
	Additive = 2,    ///< Depth test on, depth write off, additive blend (SRC_ALPHA, ONE)
	HudOverlay = 3,  ///< Depth test off, depth write off, additive blend (SRC_ALPHA, ONE)
	BaseUnderShadow = 4, ///< Depth test off, depth write off, alpha blend (SRC_ALPHA, ONE_MINUS_SRC_ALPHA)
	None = 255
};

struct VkMeshSets {
	static const uint32_t Scene = 0;
	static const uint32_t Textures = 1;
	static const uint32_t Samplers = 2;
	static const uint32_t Materials = 3;
	static const uint32_t Lights = 4;
	static const uint32_t Shadow = 5;
};

/**
 * \brief Per-draw std140 uniform block matching MeshBasic.vert / MeshBasic.frag.
 */
struct VkMeshDrawUBO {
	oapi::FMATRIX4 mViewProj;
	oapi::FMATRIX4 mWorld;
	oapi::FVECTOR4 sunDir;      ///< xyz = sun->scene direction, w = sun.Ambient
	oapi::FVECTOR4 sunColor;    ///< rgb = sun color, w = sun.Transmission
	oapi::FVECTOR4 matDiffuse;  ///< rgba
	oapi::FVECTOR4 matAmbient;  ///< rgba
	oapi::FVECTOR4 matSpecular; ///< rgb, a = specular power
	oapi::FVECTOR4 matEmissive; ///< rgba
	oapi::FVECTOR4 flags;       ///< x = mtrlAlpha, y = textured, z = fullyLit, w = noColor
};
static_assert(sizeof(VkMeshDrawUBO) == 240, "VkMeshDrawUBO must match std140 layout");


struct VkMeshDrawPC {
	oapi::FMATRIX4 mWorld;
	float fModMatAlpha;
	uint32_t matIdx;
	VkBool32 bTextured;
	VkBool32 bNoColor;
	VkBool32 bFullyLit;
	uint32_t _badding[3];
};
static_assert(sizeof(VkMeshDrawPC) == 96, "VkMeshDrawPC must match std140 layout");


struct _sDescLo
{
	VkPipelineLayout pipelineLayout;
	VkDescriptorSetLayout loSampler;
	VkDescriptorSetLayout loTexture;	
	VkDescriptorSet setSampler;
	std::map<VkMeshPass, VkPipeline> variants;
};

struct g_sPipelines
{
	_sDescLo Metalness = {};	//Metalness shader
	_sDescLo Metalness2 = {};	//Extended metalness shader
	_sDescLo Simplified = {};	//Basic DX7 combatibility shader
};


// Texture layouts. TODO: Remove shadow
//
struct g_sDescLo
{
	VkDescriptorSetLayout Shadow;
	VkDescriptorSetLayout Diffuse;		//Diffuse only
	VkDescriptorSetLayout Metalness;	//Metalness shader
	VkDescriptorSetLayout Metalness2;	//Extended metalness shader
	VkDescriptorSetLayout Simplified;	//DX7 combatibility shader
};

/**
 * \brief Manages MeshBasic and Billboard Vulkan pipelines, dynamic UBO ring buffers,
 * and per-frame sampled texture descriptor caches for Phase 2 scene rendering.
 */
class VkMeshRenderer {
public:
	VkMeshRenderer() = default;
	~VkMeshRenderer();

	VkMeshRenderer(const VkMeshRenderer &) = delete;
	VkMeshRenderer &operator=(const VkMeshRenderer &) = delete;

	bool Init(oapi::VulkanClient &gc, VkSwapchain &swap);
	void Destroy();

	bool IsInitialized() const { return ctx != nullptr && meshPipeLayout != VK_NULL_HANDLE; }

	/**
	 * \brief Reset per-frame UBO cursors and texture descriptor pools after fence wait.
	 */
	void BeginFrame(uint32_t frameIdx);

	/**
	 * \brief Draw one mesh group using MeshBasic shader and per-draw dynamic UBO.
	 */
	bool DrawMeshGroup(
		VkCommandBuffer cmd,
		uint32_t frameIdx,
		VkMeshPass pass,
		const VkMeshDrawUBO &ubo,
		VkImageView texView,
		bool useWrapSampler,
		const VkMesh &mesh,
		DWORD grpIdx);

	/**
	 * \brief Draw a camera-facing textured billboard quad (used by VkVStar solar disc).
	 */
	bool DrawBillboard(
		VkCommandBuffer cmd,
		uint32_t frameIdx,
		VkImageView texView,
		const oapi::FMATRIX4 &mWVP,
		const oapi::FVECTOR4 &colorMix,
		const VkGpuBuffer &vb,
		const VkGpuBuffer &ib,
		uint32_t idxCount);

	bool DrawBaseTileGroup(
		VkCommandBuffer cmd,
		uint32_t frameIdx,
		const VkMeshDrawUBO &ubo,
		VkImageView diffView,
		VkImageView emisView,
		const VkMesh &mesh,
		DWORD grpIdx);

	bool DrawBeaconArray(
		VkCommandBuffer cmd,
		uint32_t frameIdx,
		const VkMeshDrawUBO &ubo,
		VkImageView texView,
		const VkGpuBuffer &vb,
		uint32_t vtxCount);

	bool DrawWireframeLines(
		VkCommandBuffer cmd,
		const oapi::FMATRIX4 &mWVP,
		const oapi::FVECTOR4 &color,
		const VkGpuBuffer &vb,
		const VkGpuBuffer &ib,
		uint32_t idxCount);

private:
	struct TexKey {
		uint64_t viewHandle = 0;
		bool wrap = false;
		bool operator==(const TexKey &o) const
		{
			return viewHandle == o.viewHandle && wrap == o.wrap;
		}
	};

	struct TexKeyHash {
		size_t operator()(const TexKey &k) const noexcept
		{
			const size_t h1 = std::hash<uint64_t>{}(k.viewHandle);
			const size_t h2 = std::hash<bool>{}(k.wrap);
			return h1 ^ (h2 + 0x9e3779b9u + (h1 << 6) + (h1 >> 2));
		}
	};

	struct BaseTileTexKey {
		uint64_t diffHandle = 0;
		uint64_t emisHandle = 0;
		bool operator==(const BaseTileTexKey &o) const
		{
			return diffHandle == o.diffHandle && emisHandle == o.emisHandle;
		}
	};

	struct BaseTileTexKeyHash {
		size_t operator()(const BaseTileTexKey &k) const noexcept
		{
			const size_t h1 = std::hash<uint64_t>{}(k.diffHandle);
			const size_t h2 = std::hash<uint64_t>{}(k.emisHandle);
			return h1 ^ (h2 + 0x9e3779b9u + (h1 << 6) + (h1 >> 2));
		}
	};

	struct UboChunk {
		VkGpuBuffer buf{};
		VkDescriptorSet uboSet = VK_NULL_HANDLE;
		uint32_t capacity = 0;
		uint32_t used = 0;
	};

	struct FrameResources {
		std::vector<UboChunk> uboChunks;
		uint32_t activeChunk = 0;
		std::vector<VkDescriptorPool> texPools;
		uint32_t activeTexPool = 0;
		std::unordered_map<TexKey, VkDescriptorSet, TexKeyHash> texCache;
		std::unordered_map<BaseTileTexKey, VkDescriptorSet, BaseTileTexKeyHash> baseTileTexCache;
	};

	bool CreateSamplersAndLayouts();
	bool EnsurePipelines();
	void DestroyPipelines();
	bool AllocateUboSlot(
		uint32_t frameIdx,
		const VkMeshDrawUBO &ubo,
		VkDescriptorSet &outUboSet,
		uint32_t &outDynamicOffset);
	bool AddUboChunk(uint32_t frameIdx, uint32_t slotCapacity);
	VkDescriptorSet GetOrCreateTexDescriptorSet(uint32_t frameIdx, VkImageView view, bool wrap);
	VkDescriptorSet GetOrCreateBaseTileTexDescriptorSet(uint32_t frameIdx, VkImageView diffView, VkImageView emisView);
	VkDescriptorPool CreateTexDescriptorPool(uint32_t maxSets) const;
	VkPipeline PipelineForPass(VkMeshPass pass) const;

	static constexpr uint32_t kInitialUboSlotsPerChunk = 2048;
	static constexpr uint32_t kTexSetsPerPool = 1024;

	oapi::VulkanClient *client = nullptr;
	VkContext *ctx = nullptr;
	VkSwapchain *swapchain = nullptr;

	VkDeviceSize uboStride = 256;
	VkSampler samplerWrap = VK_NULL_HANDLE;
	VkSampler samplerClamp = VK_NULL_HANDLE;
	VkSampler samplerPoint = VK_NULL_HANDLE;

	VkDescriptorSetLayout uboSetLayout = VK_NULL_HANDLE;
	VkDescriptorSetLayout texSetLayout = VK_NULL_HANDLE;
	VkDescriptorSetLayout baseTileTexSetLayout = VK_NULL_HANDLE;
	VkDescriptorPool uboDescPool = VK_NULL_HANDLE;

	VkPipelineLayout meshPipeLayout = VK_NULL_HANDLE;
	VkPipelineLayout baseTilePipeLayout = VK_NULL_HANDLE;
	VkPipelineLayout billboardPipeLayout = VK_NULL_HANDLE;
	VkPipelineLayout wireframePipeLayout = VK_NULL_HANDLE;

	VkPipeline pipeOpaque = VK_NULL_HANDLE;
	VkPipeline pipeTranslucent = VK_NULL_HANDLE;
	VkPipeline pipeAdditive = VK_NULL_HANDLE;
	VkPipeline pipeHud = VK_NULL_HANDLE;
	VkPipeline pipeBaseUnderShadow = VK_NULL_HANDLE;
	VkPipeline pipeBillboard = VK_NULL_HANDLE;
	VkPipeline pipeBaseTile = VK_NULL_HANDLE;
	VkPipeline pipeBeaconArray = VK_NULL_HANDLE;
	VkPipeline pipeWireframe = VK_NULL_HANDLE;

	VkFormat cachedColorFmt = VK_FORMAT_UNDEFINED;
	VkFormat cachedDepthFmt = VK_FORMAT_UNDEFINED;
	VkFormat cachedStencilFmt = VK_FORMAT_UNDEFINED;

	std::array<FrameResources, VkSwapchain::kMaxFramesInFlight> frames{};
};

extern g_sPipelines g_VesselPipelines;
extern g_sDescLo g_DescLo;

#endif // !__VKCLIENT_VKMESHRENDERER_H
