// ==============================================================
// VkZTreeMgr.h
// Compressed and packed .tree archive reader for planetary tiles
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKZTREEMGR_H
#define __VKCLIENT_VKZTREEMGR_H

#include "Orbitersdk.h"
#include <cstdint>
#include <cstdio>
#include <memory>
#include <mutex>
#include <string>
#include <vector>

/**
 * \brief Binary TOC node entry inside an Orbiter .tree archive.
 */
struct VkTreeNode {
	int64_t pos = 0;      ///< Compressed data byte offset relative to data block start
	uint32_t size = 0;    ///< Uncompressed payload size [bytes]
	uint32_t child[4] = { UINT32_MAX, UINT32_MAX, UINT32_MAX, UINT32_MAX }; ///< Child TOC indices
};
static_assert(sizeof(VkTreeNode) == 32, "VkTreeNode must match Orbiter .tree TOC layout");

/**
 * \brief Binary header of an Orbiter TX10 .tree archive.
 */
class VkTreeFileHeader {
	friend class VkZTreeMgr;

public:
	VkTreeFileHeader();
	bool fread(std::FILE *f);

private:
	uint32_t magic;       ///< 'T','X',1,0 FourCC
	uint32_t size;        ///< Header size [bytes]
	uint32_t flags;       ///< Bit flags
	uint32_t dataOfs;     ///< Start offset of compressed data block (header + TOC)
	int64_t  dataLength;  ///< Compressed data block length [bytes]
	uint32_t nodeCount;   ///< Number of TOC entries
	uint32_t rootPos1;    ///< Level-1 tile index (UINT32_MAX if absent)
	uint32_t rootPos2;    ///< Level-2 tile index (UINT32_MAX if absent)
	uint32_t rootPos3;    ///< Level-3 tile index (UINT32_MAX if absent)
	uint32_t rootPos4[2]; ///< Level-4 quadtree root indices (UINT32_MAX if absent)
};
static_assert(sizeof(VkTreeFileHeader) == 48, "VkTreeFileHeader must match Orbiter TX10 header layout");

/**
 * \brief Table of contents for a single compressed .tree layer archive.
 */
class VkTreeTOC {
	friend class VkZTreeMgr;

public:
	bool fread(uint32_t count, std::FILE *f);
	uint32_t size() const { return uint32_t(tree.size()); }
	const VkTreeNode &operator[](uint32_t idx) const { return tree[idx]; }

	uint32_t NodeSizeDeflated(uint32_t idx) const
	{
		const int64_t nextPos = (idx + 1u < uint32_t(tree.size())) ? tree[idx + 1u].pos : totlength;
		return (nextPos > tree[idx].pos) ? uint32_t(nextPos - tree[idx].pos) : 0u;
	}

	uint32_t NodeSizeInflated(uint32_t idx) const { return tree[idx].size; }

private:
	std::vector<VkTreeNode> tree;
	int64_t totlength = 0;
};

/**
 * \brief Thread-safe reader for a single planetary Archive\<Layer>.tree file.
 */
class VkZTreeMgr {
public:
	enum Layer {
		LAYER_SURF = 0,
		LAYER_MASK = 1,
		LAYER_ELEV = 2,
		LAYER_ELEVMOD = 3,
		LAYER_LABEL = 4,
		LAYER_CLOUD = 5
	};

	static std::unique_ptr<VkZTreeMgr> CreateFromFile(const char *planetPath, Layer layer);

	VkZTreeMgr(const char *planetPath, Layer layer);
	~VkZTreeMgr();

	VkZTreeMgr(const VkZTreeMgr &) = delete;
	VkZTreeMgr &operator=(const VkZTreeMgr &) = delete;

	const VkTreeTOC &TOC() const { return toc; }
	uint32_t Idx(int lvl, int ilat, int ilng) const;

	bool ReadData(uint32_t idx, std::vector<uint8_t> &outData);
	bool ReadData(int lvl, int ilat, int ilng, std::vector<uint8_t> &outData)
	{
		return ReadData(Idx(lvl, ilat, ilng), outData);
	}

	uint32_t ReadData(uint32_t idx, BYTE **outp);
	uint32_t ReadData(int lvl, int ilat, int ilng, BYTE **outp)
	{
		return ReadData(Idx(lvl, ilat, ilng), outp);
	}
	void ReleaseData(BYTE *data) const { delete[] data; }

	uint32_t NodeSizeDeflated(uint32_t idx) const { return toc.NodeSizeDeflated(idx); }
	uint32_t NodeSizeInflated(uint32_t idx) const { return toc.NodeSizeInflated(idx); }

private:
	bool OpenArchive();

	std::string path;
	Layer layer = LAYER_SURF;
	std::FILE *treef = nullptr;
	VkTreeTOC toc;
	uint32_t rootPos1 = UINT32_MAX;
	uint32_t rootPos2 = UINT32_MAX;
	uint32_t rootPos3 = UINT32_MAX;
	uint32_t rootPos4[2] = { UINT32_MAX, UINT32_MAX };
	int64_t dofs = 0;
	mutable std::mutex ioMutex;
};

#endif // !__VKCLIENT_VKZTREEMGR_H
