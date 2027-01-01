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
#include "VkAbstract.h"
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

struct DX7MATERIAL {
	oapi::FVECTOR4 Diffuse;
	oapi::FVECTOR4 Specular;
	oapi::FVECTOR3 Ambient;		//includes baddin to 16bytes
	oapi::FVECTOR3 Emissive;	//includes baddin to 16bytes
};
static_assert(sizeof(DX7MATERIAL) == 64, "DX7MATERIAL must match std140 layout");



/**
 * \brief Extended material properties matching Orbiter MATERIAL + MatProp extensions.
 */
struct VkMatExt {
	oapi::FVECTOR4 Diffuse{ 1.0f, 1.0f, 1.0f, 1.0f };
	oapi::FVECTOR4 Specular{ 0.0f, 0.0f, 0.0f, 10.0f }; ///< xyz = color, w = power
	oapi::FVECTOR3 Ambient{ 1.0f, 1.0f, 1.0f };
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
void VkCreateMfdMat(VkMatExt *out);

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
		WORD MFDScreenId = 0;
	};

	slmBuffer *materialUBO = nullptr;

	VkMesh(oapi::VulkanClient *gclient, MESHHANDLE hMesh, bool asTemplate = false);
	VkMesh(oapi::VulkanClient *gclient, MESHHANDLE hMesh, const VkMesh &tpl);
	VkMesh(oapi::VulkanClient *gclient, DWORD nGroups, const MESHGROUPEX **hGroup, const SURFHANDLE *hSurf);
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
	void SetTexMixture(DWORD ntex, float mix);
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

	VkBuffer GetMaterialUBO() const { return materialUBO ? materialUBO->GetBuffer() : VK_NULL_HANDLE;	}
	VkDescriptorSet GetSet() const { return materialUBO ? materialUBO->GetSet() : VK_NULL_HANDLE; }

	/**
	 * \brief Reset all per-mesh and per-group animation transforms to identity.
	 */
	void ResetTransformations();

	/**
	 * \brief Post-multiply a single group's local transform matrix by m.
	 */
	void TransformGroup(DWORD n, const oapi::FMATRIX4 *m);

	/**
	 * \brief Post-multiply the mesh-wide animation transform by m.
	 */
	void Transform(const oapi::FMATRIX4 *m);

	/**
	 * \brief Reload mesh geometry, materials, and textures in-place from an Orbiter MESHHANDLE.
	 */
	bool ReloadFromHandle(MESHHANDLE hMesh);

	const oapi::FMATRIX4 *GetTransformPtr() const { return bGlobalTF ? &mTransform : nullptr; }
	bool HasGroupTransform(DWORD grpIdx) const;
	oapi::FMATRIX4 GetGroupWorldMatrix(DWORD grpIdx, const oapi::FMATRIX4 &mVesselWorld) const;

	/**
	 * \brief Upload any CPU-modified dynamic group vertex buffers for the current frame-in-flight slot.
	 */
	void SyncDynamicBuffers(uint32_t frameIdx);

	void RenderBase(
		VkCommandBuffer cmd,
		uint32_t frameIdx,
		class VkMeshRenderer *renderer,
		const struct VkMeshDrawUBO &templateUbo,
		bool underShadow) const;

	void RenderBaseTile(
		VkCommandBuffer cmd,
		uint32_t frameIdx,
		class VkMeshRenderer *renderer,
		const struct VkMeshDrawUBO &templateUbo,
		bool nightLights) const;

	void RenderWireframe(
		VkCommandBuffer cmd,
		class VkMeshRenderer *renderer,
		const oapi::FMATRIX4 &mWVP,
		const oapi::FVECTOR4 &color) const;

	void ComputeMinMaxDistance(
		const oapi::FMATRIX4 &mWV,
		const oapi::FVECTOR4 *fov,
		float *zmin,
		float *zmax,
		float *dmin) const;

	/**
	 * \brief Bind vertex & index buffers for a group and issue vkCmdDrawIndexed.
	 */
	bool BindAndDrawGroup(VkCommandBuffer cmd, DWORD grpIdx, uint32_t frameIdx) const;

	// Called before rendering to ensure up-to-date material UBO
	void UpdateMaterialsUBO();

	static void UpdateTangentSpace(
		VkNMVERTEX *pVrt,
		const uint16_t *pIdx,
		uint32_t nVtx,
		uint32_t nFace,
		bool bTextured);

private:
	bool LoadFromHandle(MESHHANDLE hMesh);
	void BuildGroupFromSpec(DWORD idx, const MESHGROUPEX *mg);
	void RecomputeMeshBBox();
	void UpdateFlags();
	void RetireGroupBuffer(VkGpuBuffer &buf) const;
	void InvalidateWireframeCache() const;

	mutable VkGpuBuffer wireVb{};
	mutable VkGpuBuffer wireIb{};
	mutable uint32_t wireIdxCount = 0;
	mutable bool wireReady = false;

	oapi::VulkanClient *gc = nullptr;
	std::vector<GroupRec> groups;
	std::vector<oapi::FMATRIX4> grpTransforms;
	std::vector<oapi::FMATRIX4> grpCombinedTF;
	std::vector<uint8_t> grpTransformed;
	oapi::FMATRIX4 mTransform = VkMatIdentity();
	std::vector<VkMatExt> materials;
	std::vector<VkSurfNative *> textures; ///< Index 0 is nullptr ("no texture"); 1..N mirror .msh TEXTURES
	VkMatExt defaultMat{};
	VkMatExt mfdMat{};
	VkBBox meshBBox{};
	DWORD meshFlags = 0;
	bool modulateMatAlpha = false;
	bool bGlobalTF = false;
	bool bMaterialModified = true;
	bool isTemplate = false;
	bool ok = false;
	std::string name;
};

#endif // !__VKCLIENT_VKMESH_H
