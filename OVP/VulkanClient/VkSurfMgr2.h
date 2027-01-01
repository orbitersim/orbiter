// ==============================================================
// VkSurfMgr2.h
// Quadtree planetary surface manager v2 (Vulkan 1.3)
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKSURFMGR2_H
#define __VKCLIENT_VKSURFMGR2_H

#include "VkTileMgr2.h"
#include <cstdint>
#include <memory>
#include <mutex>
#include <vector>

class VkSurfManager2;

/**
 * \brief Planetary surface quadtree tile with CPU-staged elevation/textures and Vulkan GPU buffers.
 */
class VkTileLabel;

class VkSurfTile : public VkTile {
	friend class VkTileManager2Base;
	template <class TileType> friend class VkTileManager2;
	friend class VkSurfManager2;

public:
	VkSurfTile(VkTileManager2Base *_mgr, int _lvl, int _ilat, int _ilng);
	~VkSurfTile() override;

	QuadTreeNode<VkSurfTile> *GetNode() const { return node; }
	void SetNode(QuadTreeNode<VkSurfTile> *_node) { node = _node; }

	bool HasOwnMask() const { return ownmask; }
	VkSurfNative *Ltex() const { return ltex; }

	double GetMinElev() const { return ehdr.emin; }
	double GetMaxElev() const override { return ehdr.emax; }
	double GetMeanElev() const { return ehdr.emean; }

	int GetElevation(
		double lng,
		double lat,
		double *outElev,
		oapi::FVECTOR3 *nrm = nullptr,
		VkSurfTile **cache = nullptr,
		bool bFilter = true,
		bool bGet = false) const;

	bool IsElevated() const override { return ggelev != nullptr; }
	void MatchEdges() override;
	void Render(VkCommandBuffer cmd) override;
	void RenderLabels(VkPad *skp, oapi::Font **labelfont, int *fontidx) override;
	void EnableLabels(bool enable) override;
	void EnsureShaderRead(VkCommandBuffer cmd) const;

	VkSurfManager2 *SurfMgr() const { return surfMgr; }
	const VkTileLabel *Label() const { return label.get(); }
	bool LabelsChecked() const { return labelsChecked; }

protected:
	VkTile *GetParent() const override;
	void StepIn() override;
	void LoadCpu() override;
	void UploadGpu(oapi::VulkanClient &gc, VkCommandBuffer cmd) override;
	int GetElevationMode() const override { return 1; }

private:
	bool ReadElevationFile(int elvl, int eilat, int eilng, std::vector<INT16> &outInt, std::vector<float> &outFloat);
	bool LoadElevationData();
	float *ElevationData() const;
	void ComputeElevationData(const float *eptr) const;
	bool InterpolateElevationGrid(const float *in, float *out) const;

	void FixCorner(const VkSurfTile *nbr);
	void FixLongitudeBoundary(const VkSurfTile *nbr, bool keepCorner = false);
	void FixLatitudeBoundary(const VkSurfTile *nbr, bool keepCorner = false);

	VkSurfManager2 *surfMgr = nullptr;
	QuadTreeNode<VkSurfTile> *node = nullptr;

	mutable ELEVFILEHEADER ehdr{};
	mutable std::vector<INT16> elevFile;
	mutable std::vector<float> elev;
	mutable float *ggelev = nullptr;
	mutable bool hasElevFile = false;

	VECTOR3 vtxshift{ 0.0, 0.0, 0.0 };

	VkSurfNative *ltex = nullptr;
	bool ownmask = false;

	std::vector<uint8_t> stagedDiffDds;
	std::vector<uint8_t> stagedMaskDds;
	std::unique_ptr<VkTileMesh> stagedMesh;
	std::unique_ptr<VkTileLabel> label;
	bool labelsChecked = false;
};

/**
 * \brief Quadtree manager for planetary surface tiles (`Surf`, `Mask`, `Elev`, `Elev_mod`, `Label`).
 */
class VkSurfManager2 : public VkTileManager2<VkSurfTile> {
public:
	VkSurfManager2(
		oapi::VulkanClient *gclient,
		OBJHANDLE hPlanet,
		const VkScene *scene,
		double objSize,
		int maxres,
		int gridres,
		VkVPlanet *vp = nullptr);
	~VkSurfManager2() override;

	ELEVHANDLE ElevMgr() const { return emgr; }
	double ElevResolution() const { return elevRes; }
	bool HasLooseDir(int layer) const { return (layer >= 0 && layer < 6) ? hasLooseDir[layer] : false; }
	bool ReadLabelBytes(int alvl, int ilat, int ilng, std::vector<uint8_t> &outBytes) const;
	std::recursive_mutex &ElevMutex() const { return elevMutex; }
	QuadTreeNode<VkSurfTile> *FindTileNode(int lvl, int ilat, int ilng) const { return FindNode(lvl, ilat, ilng); }

	void Prepare(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm) override;
	void Render(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm) override;
	void CreateLabels() override;
	void DeleteLabels() override;

	int GetElevation(
		double lng,
		double lat,
		double *outElev,
		oapi::FVECTOR3 *nrm = nullptr,
		VkSurfTile **cache = nullptr) const;

private:
	void EnsureTreeShaderRead(VkCommandBuffer cmd, QuadTreeNode<VkSurfTile> *node) const;

	ELEVHANDLE emgr = nullptr;
	double elevRes = 1.0;
	bool hasLooseDir[6]{};
	mutable std::recursive_mutex elevMutex;
};

#endif // !__VKCLIENT_VKSURFMGR2_H
