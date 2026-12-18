// ==============================================================
// VkZTreeMgr.cpp
// Compressed and packed .tree archive reader for planetary tiles
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkZTreeMgr.h"
#include <cstring>

namespace {
constexpr uint32_t MakeFourCC(char a, char b, char c, char d)
{
	return uint32_t(uint8_t(a)) |
	       (uint32_t(uint8_t(b)) << 8) |
	       (uint32_t(uint8_t(c)) << 16) |
	       (uint32_t(uint8_t(d)) << 24);
}
} // namespace

VkTreeFileHeader::VkTreeFileHeader()
	: magic(MakeFourCC('T', 'X', 1, 0))
	, size(sizeof(VkTreeFileHeader))
	, flags(0)
	, dataOfs(sizeof(VkTreeFileHeader))
	, dataLength(0)
	, nodeCount(0)
	, rootPos1(UINT32_MAX)
	, rootPos2(UINT32_MAX)
	, rootPos3(UINT32_MAX)
{
	rootPos4[0] = UINT32_MAX;
	rootPos4[1] = UINT32_MAX;
}

bool VkTreeFileHeader::fread(std::FILE *f)
{
	if (!f)
		return false;

	uint32_t mg = 0, sz = 0;
	if (std::fread(&mg, sizeof(uint32_t), 1, f) != 1 || mg != magic)
		return false;
	if (std::fread(&sz, sizeof(uint32_t), 1, f) != 1 || sz != size)
		return false;
	if (std::fread(&flags, sizeof(uint32_t), 1, f) != 1)
		return false;
	if (std::fread(&dataOfs, sizeof(uint32_t), 1, f) != 1)
		return false;
	if (std::fread(&dataLength, sizeof(int64_t), 1, f) != 1)
		return false;
	if (std::fread(&nodeCount, sizeof(uint32_t), 1, f) != 1)
		return false;
	if (std::fread(&rootPos1, sizeof(uint32_t), 1, f) != 1)
		return false;
	if (std::fread(&rootPos2, sizeof(uint32_t), 1, f) != 1)
		return false;
	if (std::fread(&rootPos3, sizeof(uint32_t), 1, f) != 1)
		return false;
	if (std::fread(rootPos4, sizeof(uint32_t), 2, f) != 2)
		return false;
	return true;
}

bool VkTreeTOC::fread(uint32_t count, std::FILE *f)
{
	if (!f || count == 0) {
		tree.clear();
		return false;
	}
	tree.resize(count);
	return std::fread(tree.data(), sizeof(VkTreeNode), count, f) == count;
}

std::unique_ptr<VkZTreeMgr> VkZTreeMgr::CreateFromFile(const char *planetPath, Layer layer)
{
	if (!planetPath || !planetPath[0])
		return nullptr;
	auto mgr = std::make_unique<VkZTreeMgr>(planetPath, layer);
	if (mgr->TOC().size() == 0)
		return nullptr;
	return mgr;
}

VkZTreeMgr::VkZTreeMgr(const char *planetPath, Layer layer_)
	: path(planetPath ? planetPath : "")
	, layer(layer_)
{
	OpenArchive();
}

VkZTreeMgr::~VkZTreeMgr()
{
	std::lock_guard<std::mutex> lock(ioMutex);
	if (treef) {
		std::fclose(treef);
		treef = nullptr;
	}
}

bool VkZTreeMgr::OpenArchive()
{
	static const char *const kLayerNames[6] = {
		"Surf", "Mask", "Elev", "Elev_mod", "Label", "Cloud"
	};
	if (int(layer) < 0 || int(layer) >= 6 || path.empty())
		return false;

	const std::string fname = path + "\\Archive\\" + kLayerNames[layer] + ".tree";
	if (fopen_s(&treef, fname.c_str(), "rb") != 0 || !treef) {
		treef = nullptr;
		return false;
	}

	VkTreeFileHeader tfh;
	if (!tfh.fread(treef)) {
		std::fclose(treef);
		treef = nullptr;
		return false;
	}

	rootPos1 = tfh.rootPos1;
	rootPos2 = tfh.rootPos2;
	rootPos3 = tfh.rootPos3;
	rootPos4[0] = tfh.rootPos4[0];
	rootPos4[1] = tfh.rootPos4[1];
	dofs = int64_t(tfh.dataOfs);

	if (!toc.fread(tfh.nodeCount, treef)) {
		std::fclose(treef);
		treef = nullptr;
		return false;
	}
	toc.totlength = tfh.dataLength;
	return true;
}

uint32_t VkZTreeMgr::Idx(int lvl, int ilat, int ilng) const
{
	if (lvl <= 0 || ilat < 0 || ilng < 0)
		return UINT32_MAX;

	if (lvl <= 4) {
		if (lvl == 4)
			return (ilng < 2) ? rootPos4[ilng] : UINT32_MAX;
		return (lvl == 1) ? rootPos1 : (lvl == 2 ? rootPos2 : rootPos3);
	}

	const uint32_t pidx = Idx(lvl - 1, ilat / 2, ilng / 2);
	if (pidx == UINT32_MAX || pidx >= toc.size())
		return UINT32_MAX;
	const int cidx = ((ilat & 1) << 1) + (ilng & 1);
	return toc[pidx].child[cidx];
}

bool VkZTreeMgr::ReadData(uint32_t idx, std::vector<uint8_t> &outData)
{
	outData.clear();
	std::lock_guard<std::mutex> lock(ioMutex);

	if (!treef || idx == UINT32_MAX || idx >= toc.size())
		return false;

	const uint32_t esize = NodeSizeInflated(idx);
	if (esize == 0)
		return false;

	if (_fseeki64(treef, toc[idx].pos + dofs, SEEK_SET) != 0)
		return false;

	const uint32_t zsize = NodeSizeDeflated(idx);
	if (zsize == 0)
		return false;

	std::vector<uint8_t> zbuf(zsize);
	if (std::fread(zbuf.data(), 1, zsize, treef) != zsize)
		return false;

	outData.resize(esize);
	const DWORD ndata = oapiInflate(zbuf.data(), zsize, outData.data(), esize);
	if (ndata == 0) {
		outData.clear();
		return false;
	}
	outData.resize(ndata);
	return true;
}

uint32_t VkZTreeMgr::ReadData(uint32_t idx, BYTE **outp)
{
	if (!outp)
		return 0;
	*outp = nullptr;

	std::vector<uint8_t> buf;
	if (!ReadData(idx, buf) || buf.empty())
		return 0;

	BYTE *raw = new BYTE[buf.size()];
	std::memcpy(raw, buf.data(), buf.size());
	*outp = raw;
	return uint32_t(buf.size());
}
