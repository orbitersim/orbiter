// ==============================================================
// VkVVessel.h
// Visual representation of a vessel object (meshes, animations, VC screens)
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKVVESSEL_H
#define __VKCLIENT_VKVVESSEL_H

#include "VkVObject.h"
#include "VkScene.h"
#include <map>
#include <unordered_map>
#include <unordered_set>
#include <vector>

class VkMesh;
class VkSurfNative;

/**
 * \brief Visual representation of an Orbiter VESSEL in a Vulkan scene.
 */
class VkVVessel : public VkVObject {
public:
	VkVVessel(OBJHANDLE _hObj, const VkScene *scene);
	~VkVVessel() override;

	static void GlobalInit(oapi::VulkanClient *gc);
	static void GlobalExit(oapi::VulkanClient *gc);

	void clbkEvent(DWORD evnt, DWORD_PTR context) override;

	MESHHANDLE GetMesh(UINT idx) override;
	DWORD GetMeshCount() override { return DWORD(meshlist.size()); }
	bool GetMinMaxDistance(float *zmin, float *zmax, float *dmin) override;
	void UpdateBoundingBox() override;

	bool Update(bool bMainScene) override;
	void UpdateAnimations(bool bMainScene = true) override;

	void PrepareRender(VkCommandBuffer cmd, uint32_t frameIdx, bool internalPass) override;
	bool Render(VkCommandBuffer cmd) override;
	bool RenderVC(VkCommandBuffer cmd) override;

	/**
	 * \brief Render either the opaque stage or translucent/additive/HUD stage
	 * so VkScene can sort opaque geometry ahead of translucent geometry across vessels.
	 */
	bool RenderStage(VkCommandBuffer cmd, bool internalPass, bool translucentStage);

	VESSEL *GetInterface() const { return vessel; }

private:
	struct MeshRec {
		VkMesh *mesh = nullptr;
		oapi::FMATRIX4 *trans = nullptr;
		WORD vismode = 0;
	};

	struct DefAnimState {
		float fdata = 0.0f;
		VECTOR3 ref{};
		VECTOR3 vdata{};
		std::vector<VECTOR3> vtx;
	};

	void LoadMeshes();
	void DisposeMeshes();
	void InsertMesh(UINT idx);
	void DelMesh(UINT idx);
	void ResetMesh(UINT idx);

	void UpdateAnimationsForMesh(int mshidx);
	void DisposeAnimations();
	void ResetAnimations(UINT reset = 1);
	void DelAnimation(UINT idx);
	void Animate(UINT an, UINT mshidx);
	void AnimateComponent(ANIMATIONCOMP *comp, const oapi::FMATRIX4 &T);
	void StoreDefaultState(ANIMATIONCOMP *ac);
	void RestoreDefaultState(ANIMATIONCOMP *ac);
	void DeleteDefaultState(ANIMATIONCOMP *ac);

	void BindVCScreenIds();
	bool ShouldRenderMesh(const MeshRec &rec, bool bCockpit, bool bVC, bool internalPass) const;

	VESSEL *vessel = nullptr;
	std::vector<MeshRec> meshlist;
	ANIMATION *anim = nullptr;
	VkSun sunLight{};

	std::map<UINT, double> currentstate;
	std::unordered_map<MGROUP_TRANSFORM *, DefAnimState> defstate;
	std::unordered_set<UINT> applyanim;
	std::vector<double> lastAnimState;
	bool animDirty = true;
};

#endif // !__VKCLIENT_VKVVESSEL_H
