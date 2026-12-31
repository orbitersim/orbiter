// ==============================================================
// VkSpherePatch.h
// Tessellated spherical patch geometry & static GPU buffer helpers
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKSPHEREPATCH_H
#define __VKCLIENT_VKSPHEREPATCH_H

#include "VkAPI.h"
#include "VkVertex.h"
#include "DrawAPI.h"
#include "Orbitersdk.h"
#include "VkLog.h"
#include <cstdint>
#include <vector>
#include <sstream>

class VkContext;
class VkSwapchain;
namespace oapi {
class VulkanClient;
}

using namespace oapi;

/**
 * \brief Static/dynamic GPU vertex and index buffer helper.
 */
struct VkGpuBuffer {
	VkBuffer buffer = VK_NULL_HANDLE;
	VmaAllocation alloc = VK_NULL_HANDLE;
	VkDeviceSize size = 0;
	void *mapped = nullptr;
	VkBufferUsageFlags usageFlags = 0;

	bool UploadStatic(VkContext &ctx, const void *data, VkDeviceSize byteSize, VkBufferUsageFlags usage);
	bool UploadStaticOnCmd(VkContext &ctx, VkSwapchain &swapchain, const void *data, VkDeviceSize byteSize, VkBufferUsageFlags usage);
	bool UploadDynamic(VkContext &ctx, const void *data, VkDeviceSize byteSize, VkBufferUsageFlags usage);
	bool UpdateDynamic(VkContext &ctx, const void *data, VkDeviceSize byteSize, VkBufferUsageFlags usage);
	void Detach(VkBuffer &outBuffer, VmaAllocation &outAlloc);
	void Destroy(VkContext &ctx);
};

/**
 * \brief Create a VkShaderModule from precompiled SPIR-V bytecode words.
 */
VkShaderModule VkCreateShaderModuleFromBytes(VkDevice device, const void *spvBytes, size_t byteSize);

/**
 * \brief Vertex + index mesh patch on the unit (or scaled) sphere.
 */
struct VBMESH {
	std::vector<VkVertex2Tex> vtx;
	std::vector<uint16_t> idx;
	uint32_t nv = 0;
	uint32_t ni = 0;
	VkGpuBuffer vb;
	VkGpuBuffer ib;
	oapi::FVECTOR4 bnd{ 0.0f, 0.0f, 0.0f, 1.0f }; ///< Bounding sphere (center xyz, radius w)

	bool Upload(VkContext &ctx);
	void Destroy(VkContext &ctx);
	void ClearCpu();
};

/**
 * \brief Planetary quadtree surface/cloud tile mesh with OBB corners and frame-safe seam updates.
 */
struct VkTileMesh {
	std::vector<VkVertexTile> vtx; ///< CPU vertices (nvtxbuf entries when adaptable seam edges follow nv)
	std::vector<uint16_t> idx;     ///< Triangle indices (nf * 3)
	uint32_t nv = 0;               ///< Renderable vertex count uploaded to GPU
	uint32_t nf = 0;               ///< Triangle count
	VECTOR3 Box[8]{};              ///< Patch local bounding box corners for frustum culling
	oapi::FVECTOR3 bsCnt{ 0.0f, 0.0f, 0.0f }; ///< Bounding sphere center
	float bsRad = 0.0f;            ///< Bounding sphere radius
	VkGpuBuffer vb;
	VkGpuBuffer ib;
	uint64_t lastDrawnFrame = 0;   ///< Most recent swapchain frame referencing vb
	bool bHasBox = false;
	bool bDynamicVb = true;

	bool Upload(VkContext &ctx, VkSwapchain &swapchain, bool dynamicVb = true);
	bool UpdateVertices(oapi::VulkanClient &gc, VkContext &ctx);
	void ComputeSphere();
	void ComputeSphereFromVertices();
	void Destroy(oapi::VulkanClient *gc, VkContext *ctx);
	void ClearCpu();
};

/**
 * \brief Create a full latitude-longitude sphere covering [-Pi, +Pi] x [-Pi/2, +Pi/2].
 * \param inwardWinding true when viewed from inside (skybox/celestial sphere)
 */
VBMESH VkCreateSphere(
	VkContext &ctx,
	uint32_t segLon,
	uint32_t segLat,
	double radius = 1.0,
	bool inwardWinding = true);

/**
 * \brief Create a single latitude-longitude sphere patch centered around phi = 0 ([-dPhi/2, +dPhi/2]).
 * \param latMin southern latitude bound [rad]
 * \param latMax northern latitude bound [rad]
 * \param dPhi longitudinal width [rad]
 * \param segLon longitudinal subdivisions
 * \param segLat latitudinal subdivisions
 * \param radius sphere radius
 * \param inwardWinding true when viewed from inside (skybox/celestial sphere)
 */
VBMESH VkCreateSpherePatch(
	VkContext &ctx,
	double latMin,
	double latMax,
	double dPhi,
	uint32_t segLon,
	uint32_t segLat,
	double radius = 1.0,
	bool inwardWinding = true);


struct structLight
{
	FVECTOR4 param = {};				// -unused-, -unused-, theta, phi
	FVECTOR3 diffuse = {};				// Color of light
	FVECTOR3 position = {};				// position in world space
	FVECTOR3 direction = {1, 0, 0};		// direction in world space
	FVECTOR3 attenuation = {1, 1, 1};	// Attenuation
	//float	_pading;					// !! NOT ON C++ SIDE !! (32bit data following vec3 requires a padding)
	uint32_t type = 0;					// Is it spotlight (0 = point, 1 = spot)
};

static_assert(sizeof(structLight) == 96, "VkMeshDrawUBO must match std140 layout");

inline void dump_structLight()
{
	std::stringstream ss;
	ss << "structLight:\n";
	ss << "offset of param: " << offsetof(structLight, param) << "\n";
	ss << "offset of diffuse: " << offsetof(structLight, diffuse) << "\n";
	ss << "offset of position: " << offsetof(structLight, position) << "\n";
	ss << "offset of direction: " << offsetof(structLight, direction) << "\n";
	ss << "offset of attenuation: " << offsetof(structLight, attenuation) << "\n";
	ss << "offset of type: " << offsetof(structLight, type) << "\n";
	VkLogInfo(ss.str().c_str());
}


class VkLight : public structLight
{
public:
	VkLight();
	~VkLight();
	void	UpdateLight(const LightEmitter *le, const FVECTOR3 &pos, const FVECTOR3 &dir);
	void	Reset();
};

#endif // !__VKCLIENT_VKSPHEREPATCH_H
