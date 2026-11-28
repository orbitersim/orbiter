// ==============================================================
// VkMesh.h
// Device-specific Vulkan 3D mesh, Copy-on-Write groups & materials
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKMESH_H
#define __VKCLIENT_VKMESH_H

#include "GraphicsAPI.h"
#include "VkAABBUtil.h"
#include "VkMath.h"
#include "VkSpherePatch.h"
#include "VkSwapchain.h"
#include "VkVertex.h"
#include <array>
#include <cstdint>
#include <memory>
#include <string>
#include <vector>

namespace oapi {
class VulkanClient;
}
class VkContext;
class VkSurfNative;

constexpr DWORD VK_SPEC_DEFAULT = static_cast<DWORD>(-1);
constexpr DWORD VK_SPEC_INHERIT = static_cast<DWORD>(-2);

constexpr uint32_t VK_MATEX_DIFFUSE   = 0x001;
constexpr uint32_t VK_MATEX_AMBIENT   = 0x002;
constexpr uint32_t VK_MATEX_SPECULAR  = 0x004;
constexpr uint32_t VK_MATEX_EMISSIVE  = 0x008;
constexpr uint32_t VK_MATEX_REFLECT   = 0x010;
constexpr uint32_t VK_MATEX_FRESNEL   = 0x040;
constexpr uint32_t VK_MATEX_ROUGHNESS = 0x080;
constexpr uint32_t VK_MATEX_EMISSION2 = 0x100;
constexpr uint32_t VK_MATEX_METALNESS = 0x200;
constexpr uint32_t VK_MATEX_SPECIALFX = 0x400;

/**
 * \brief Extended material properties matching Orbiter MATERIAL + MatProp extensions.
 */
struct VkMatExt {
	oapi::FVECTOR4 Diffuse{ 1.0f, 1.0f, 1.0f, 1.0f };
	oapi::FVECTOR4 Specular{ 0.2f, 0.2f, 0.2f, 50.0f }; ///< xyz = color, w = power
	oapi::FVECTOR3 Ambient{ 0.0f, 0.0f, 0.0f };
	oapi::FVECTOR3 Emissive{ 0.0f, 0.0f, 0.0f };
	oapi::FVECTOR3 Reflect{ 0.0f, 0.0f, 0.0f };
	oapi::FVECTOR3 Emission2{ 1.0f, 1.0f, 1.0f };
	oapi::FVECTOR3 Fresnel{ 1.0f, 0.0f, 1024.0f };
	float Roughness = 1.0f;
	float Smoothness = 1.0f;
	oapi::FVECTOR4 SpecialFX{ 0.0f, 0.0f, 0.0f, 0.0f };
	float Metalness = 0.0f;
	uint32_t ModFlags = 0;
};

void VkCreateMatExt(const MATERIAL *in, VkMatExt *out);
void VkGetMatExt(const VkMatExt *in, MATERIAL *out);
void VkCreateDefaultMat(VkMatExt *out);

/**
 * \brief Vulkan device-specific mesh holding Copy-on-Write GPU vertex/index groups,
 * material overrides, and texture slots.
 */
class VkMesh {
public:
	struct GroupGeom {
		oapi::VulkanClient *gc = nullptr;
		VkContext *ctx = nullptr;
		std::vector<VkNMVERTEX> vtx;
		std::vector<uint16_t> idx;
		VkGpuBuffer staticVb;
		VkGpuBuffer staticIb;
		std::array<VkGpuBuffer, VkSwapchain::kMaxFramesInFlight> dynVb{};
		uint32_t dynDirtyMask = 0;
		bool isDynamic = false;
		VkBBox bbox{};

		~GroupGeom();
	};

	struct GroupRec {
		std::shared_ptr<GroupGeom> geom;
		DWORD MtrlIdx = VK_SPEC_DEFAULT;
		DWORD TexIdx = 0;
		DWORD TexIdxEx[MAXTEX]{};
		float TexMixEx[MAXTEX]{};
		DWORD UsrFlag = 0;
		WORD zBias = 0;
		WORD Flags = 0;
		WORD MFDScreenId = 0xFFFF;
	};

	VkMesh(oapi::VulkanClient *gclient, MESHHANDLE hMesh, bool asTemplate = false);
	VkMesh(oapi::VulkanClient *gclient, MESHHANDLE hMesh, const VkMesh &tpl);
	~VkMesh();

	VkMesh(const VkMesh &) = delete;
	VkMesh &operator=(const VkMesh &) = delete;

	bool IsOK() const { return ok; }
	void SetName(const char *meshName);
	const char *GetName() const { return name.c_str(); }

	DWORD GetGroupCount() const { return static_cast<DWORD>(groups.size()); }
	DWORD GetMaterialCount() const { return static_cast<DWORD>(materials.size()); }
	DWORD GetTextureCount() const { return static_cast<DWORD>(textures.size()); }
	DWORD GetFlags() const { return meshFlags; }

	const GroupRec *GetGroupRec(DWORD idx) const;
	VkSurfNative *GetTexture(DWORD idx) const;
	const VkMatExt *GetMaterial(DWORD idx) const;
	const VkBBox &GetBoundingBox() const { return meshBBox; }
	oapi::FVECTOR3 GetGroupSize(DWORD idx) const;

	void GetGroupMaterial(DWORD grpIdx, VkMatExt &out) const;
	bool IsGroupTranslucent(DWORD grpIdx, VkSurfNative *texOverride = nullptr) const;
	bool IsGroupAdditive(DWORD grpIdx) const;

	bool SetTexture(DWORD texidx, SURFHANDLE surf);
	void SetMFDScreenId(DWORD grpIdx, WORD id);

	int SetMaterial(const MATERIAL *mat, DWORD matidx, bool updateStatus = true);
	int SetMaterial(const VkMatExt *mat, DWORD matidx, bool updateStatus = true);
	int GetMaterial(DWORD matidx, MATERIAL *mat) const;
	int SetMaterialEx(DWORD matidx, MatProp prop, const oapi::FVECTOR4 *in);
	int GetMaterialEx(DWORD matidx, MatProp prop, oapi::FVECTOR4 *out) const;

	void EnableMatAlpha(bool enable) { modulateMatAlpha = enable; }
	bool IsMatAlphaEnabled() const { return modulateMatAlpha; }

	int EditGroup(DWORD grpidx, GROUPEDITSPEC *ges);
	int GetGroup(DWORD grpidx, GROUPREQUESTSPEC *grs) const;

	void UpdateBoundingBox(const oapi::FMATRIX4 *m = nullptr);

	/**
	 * \brief Upload any CPU-modified dynamic group vertex buffers for the current frame-in-flight slot.
	 */
	void SyncDynamicBuffers(uint32_t frameIdx);

	/**
	 * \brief Bind vertex & index buffers for a group and issue vkCmdDrawIndexed.
	 */
	bool BindAndDrawGroup(VkCommandBuffer cmd, DWORD grpIdx, uint32_t frameIdx) const;

	static void UpdateTangentSpace(
		VkNMVERTEX *pVrt,
		const uint16_t *pIdx,
		uint32_t nVtx,
		uint32_t nFace,
		bool bTextured);

private:
	void BuildGroupFromSpec(DWORD idx, const MESHGROUPEX *mg);
	void RecomputeMeshBBox();
	void UpdateFlags();
	void RetireGroupBuffer(VkGpuBuffer &buf) const;

	oapi::VulkanClient *gc = nullptr;
	std::vector<GroupRec> groups;
	std::vector<VkMatExt> materials;
	std::vector<VkSurfNative *> textures; ///< Index 0 is nullptr ("no texture"); 1..N mirror .msh TEXTURES
	VkMatExt defaultMat{};
	VkBBox meshBBox{};
	DWORD meshFlags = 0;
	bool modulateMatAlpha = false;
	bool isTemplate = false;
	bool ok = false;
	std::string name;
};

#endif // !__VKCLIENT_VKMESH_H
