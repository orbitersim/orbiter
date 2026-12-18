// ==============================================================
// VkCloudMgr2.h
// Quadtree planetary cloud layer manager v2 (Vulkan 1.3)
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKCLOUDMGR2_H
#define __VKCLIENT_VKCLOUDMGR2_H

#include "VkTileMgr2.h"
#include <cstdint>
#include <memory>
#include <vector>

class VkCloudManager2;

/**
 * \brief Quadtree planetary cloud tile with spherical-shell mesh and diffuse cloud texture.
 */
class VkCloudTile : public VkTile {
	friend class VkTileManager2Base;
	template <class TileType> friend class VkTileManager2;
	friend class VkCloudManager2;

public:
	VkCloudTile(VkTileManager2Base *_mgr, int _lvl, int _ilat, int _ilng);
	~VkCloudTile() override = default;

	QuadTreeNode<VkCloudTile> *GetNode() const { return node; }
	void SetNode(QuadTreeNode<VkCloudTile> *_node) { node = _node; }

	double GetMinElev() const { return cloudalt; }
	double GetMaxElev() const override { return cloudalt; }
	double GetMeanElev() const { return cloudalt; }

	void Render(VkCommandBuffer cmd) override;
	void EnsureShaderRead(VkCommandBuffer cmd) const;

protected:
	VkTile *GetParent() const override;
	void LoadCpu() override;
	void UploadGpu(oapi::VulkanClient &gc, VkCommandBuffer cmd) override;

private:
	VkCloudManager2 *cloudMgr = nullptr;
	QuadTreeNode<VkCloudTile> *node = nullptr;
	double cloudalt = 0.0;
	VECTOR3 vtxshift{ 0.0, 0.0, 0.0 };

	std::vector<uint8_t> stagedDiffDds;
	std::unique_ptr<VkTileMesh> stagedMesh;
};

/**
 * \brief Quadtree manager for planetary cloud tiles (`Cloud` layer with time-varying rotation).
 */
class VkCloudManager2 : public VkTileManager2<VkCloudTile> {
public:
	VkCloudManager2(
		oapi::VulkanClient *gclient,
		OBJHANDLE hPlanet,
		const VkScene *scene,
		double objSize,
		int maxres,
		int gridres,
		VkVPlanet *vp = nullptr);
	~VkCloudManager2() override;

	double GetPreRotation(const VkPlanetRenderPrm &rprm) const override { return rprm.cloudrot; }
	double CloudAlt() const { return cloudAlt; }
	bool HasLooseDir() const { return hasLooseDir; }

	void SetRenderMode(bool below, bool useZBuf)
	{
		renderingBelow = below;
		renderingWithZBuf = useZBuf;
	}
	bool IsRenderingBelow() const { return renderingBelow; }
	bool IsRenderingWithZBuf() const { return renderingWithZBuf; }

	void Prepare(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm) override;
	void Render(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm) override;

private:
	void EnsureTreeShaderRead(VkCommandBuffer cmd, QuadTreeNode<VkCloudTile> *node) const;

	double cloudAlt = 0.0;
	bool hasLooseDir = false;
	bool renderingBelow = false;
	bool renderingWithZBuf = false;
};

#endif // !__VKCLIENT_VKCLOUDMGR2_H
