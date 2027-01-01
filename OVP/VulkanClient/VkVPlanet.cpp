// ==============================================================
// VkVPlanet.cpp
// Visual representation of a planetary body in Vulkan 1.3
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkVPlanet.h"
#include "VkBeaconArray.h"
#include "VkVBase.h"
#include "VkSurfMgr2.h"
#include "VkCloudMgr2.h"
#include "VkTileMgr.h"
#include "VkRingMgr.h"
#include "VkScene.h"
#include "VkMeshRenderer.h"
#include "VkPlanetRenderer.h"
#include "VkSurface.h"
#include "VkSwapchain.h"
#include "VkConfig.h"
#include "VulkanClient.h"
#include "VkLog.h"
#include <algorithm>
#include <cctype>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <fstream>
#include <sstream>
#include <string>
#include <unordered_map>
#include <vector>

namespace {

constexpr double kPi = 3.14159265358979323846;
constexpr double kPi2 = kPi * 2.0;

struct MicroTexFileRecord {
	std::string body;
	bool bNormals = false;
	std::string texName[3];
	double res[3] = { 1.0, 1.0, 1.0 };
};

struct MicroTexCacheItem {
	VkSurfNative *tex = nullptr;
	uint32_t width = 0;
};

std::vector<MicroTexFileRecord> s_microRecords;
bool s_microFileParsed = false;
std::unordered_map<std::string, MicroTexCacheItem> s_microTexCache;

std::string ToLowerStr(const std::string &s)
{
	std::string out = s;
	for (char &ch : out)
		ch = char(std::tolower(static_cast<unsigned char>(ch)));
	return out;
}

MicroTexCacheItem AcquireMicroTexture(oapi::VulkanClient *gc, const char *fname)
{
	if (!gc || !fname || !fname[0])
		return {};

	const std::string key = ToLowerStr(fname);
	const auto it = s_microTexCache.find(key);
	if (it != s_microTexCache.end())
		return it->second;

	MicroTexCacheItem item{};
	if (SURFHANDLE hTex = gc->clbkLoadTexture(fname, 0)) {
		item.tex = reinterpret_cast<VkSurfNative *>(hTex);
		DWORD w = 0, h = 0;
		if (gc->clbkGetSurfaceSize(hTex, &w, &h) && w > 0)
			item.width = w;
		else
			item.width = 512u;
	}
	s_microTexCache.emplace(key, item);
	return item;
}

const VkNMVERTEX kDotBillboardVtx[4] = {
	{ 0.0f, -1.0f,  1.0f,  -1.0f, 0.0f, 0.0f,  0.0f, 0.0f, 1.0f,  0.0f, 0.0f, 1.0f },
	{ 0.0f,  1.0f,  1.0f,  -1.0f, 0.0f, 0.0f,  0.0f, 0.0f, 1.0f,  0.0f, 1.0f, 1.0f },
	{ 0.0f, -1.0f, -1.0f,  -1.0f, 0.0f, 0.0f,  0.0f, 0.0f, 1.0f,  1.0f, 0.0f, 1.0f },
	{ 0.0f,  1.0f, -1.0f,  -1.0f, 0.0f, 0.0f,  0.0f, 0.0f, 1.0f,  1.0f, 1.0f, 1.0f }
};

const uint16_t kDotBillboardIdx[6] = { 0, 1, 2, 3, 2, 1 };

template <typename T>
T ReadObjParam(OBJHANDLE hObj, int id, const T &fallback)
{
	if (!hObj)
		return fallback;
	if (const void *p = oapiGetObjectParam(hObj, id))
		return *static_cast<const T *>(p);
	return fallback;
}

bool PathExistsA(const char *path)
{
	if (!path || !*path)
		return false;
	return GetFileAttributesA(path) != INVALID_FILE_ATTRIBUTES;
}

bool DirectoryExistsA(const char *path)
{
	if (!path || !*path)
		return false;
	const DWORD attr = GetFileAttributesA(path);
	return (attr != INVALID_FILE_ATTRIBUTES) && ((attr & FILE_ATTRIBUTE_DIRECTORY) != 0);
}

std::string TrimLeft(const std::string &s)
{
	size_t i = 0;
	while (i < s.size() && std::isspace(static_cast<unsigned char>(s[i])))
		++i;
	return s.substr(i);
}

bool StartsWithToken(const std::string &line, const char *tok)
{
	const size_t n = std::strlen(tok);
	if (line.size() < n)
		return false;
	for (size_t i = 0; i < n; ++i) {
		if (std::tolower(static_cast<unsigned char>(line[i])) != std::tolower(static_cast<unsigned char>(tok[i])))
			return false;
	}
	return line.size() == n || std::isspace(static_cast<unsigned char>(line[n])) || line[n] == '=';
}

double WrapAngle2Pi(double a)
{
	a = std::fmod(a, kPi2);
	if (a < 0.0)
		a += kPi2;
	return a;
}

} // namespace

VkSurfNative *VkVPlanet::dotTex = nullptr;
VkGpuBuffer VkVPlanet::dotVb{};
VkGpuBuffer VkVPlanet::dotIb{};
VkSurfNative *VkVPlanet::cloudMicroTex = nullptr;
VkSurfNative *VkVPlanet::cloudMicroNorm = nullptr;

void VkVPlanet::GlobalInit(oapi::VulkanClient *gc)
{
	if (!gc)
		return;

	SURFHANDLE hTex = gc->clbkLoadTexture("Ball.dds", 0);
	dotTex = reinterpret_cast<VkSurfNative *>(hTex);
	if (!dotTex)
		VkLogWarn("VkVPlanet::GlobalInit: failed to load Ball.dds");

	if (VkContext *ctx = gc->GetContext(); ctx && ctx->IsValid()) {
		dotVb.UploadStatic(*ctx, kDotBillboardVtx, sizeof(kDotBillboardVtx), VK_BUFFER_USAGE_VERTEX_BUFFER_BIT);
		dotIb.UploadStatic(*ctx, kDotBillboardIdx, sizeof(kDotBillboardIdx), VK_BUFFER_USAGE_INDEX_BUFFER_BIT);
	}

	VkTileManager::GlobalInit(gc);
	ParseMicroTexturesFile(gc);

	if (SURFHANDLE hCM = gc->clbkLoadTexture("cloud1.dds", 0))
		cloudMicroTex = reinterpret_cast<VkSurfNative *>(hCM);
	if (SURFHANDLE hCN = gc->clbkLoadTexture("cloud1_norm.dds", 0))
		cloudMicroNorm = reinterpret_cast<VkSurfNative *>(hCN);
}

void VkVPlanet::GlobalExit(oapi::VulkanClient *gc)
{
	VkBeaconArray::GlobalExit(gc);
	VkTileManager::GlobalExit(gc);

	if (gc) {
		if (cloudMicroTex) {
			gc->clbkReleaseTexture(reinterpret_cast<SURFHANDLE>(cloudMicroTex));
			cloudMicroTex = nullptr;
		}
		if (cloudMicroNorm) {
			gc->clbkReleaseTexture(reinterpret_cast<SURFHANDLE>(cloudMicroNorm));
			cloudMicroNorm = nullptr;
		}
		for (auto &kv : s_microTexCache) {
			if (kv.second.tex)
				gc->clbkReleaseTexture(reinterpret_cast<SURFHANDLE>(kv.second.tex));
		}
		s_microTexCache.clear();
		s_microRecords.clear();
		s_microFileParsed = false;

		if (dotTex) {
			gc->clbkReleaseTexture(reinterpret_cast<SURFHANDLE>(dotTex));
			dotTex = nullptr;
		}
		if (VkContext *ctx = gc->GetContext(); ctx && ctx->IsValid()) {
			dotVb.Destroy(*ctx);
			dotIb.Destroy(*ctx);
		}
	} else {
		cloudMicroTex = nullptr;
		cloudMicroNorm = nullptr;
		s_microTexCache.clear();
		s_microRecords.clear();
		s_microFileParsed = false;
		dotTex = nullptr;
		dotVb = {};
		dotIb = {};
	}
}

VkVPlanet::VkVPlanet(OBJHANDLE _hObj, const VkScene *scene)
	: VkVObject(_hObj, scene)
{
	if (!hObj || !gc)
		return;

	minelev = ReadObjParam<double>(hObj, OBJPRM_PLANET_MINELEVATION, 0.0);
	maxelev = ReadObjParam<double>(hObj, OBJPRM_PLANET_MAXELEVATION, 0.0);
	tilebbExcess = ReadObjParam<double>(hObj, OBJPRM_PLANET_TILEBBEXCESS, 0.0);

	physicsPatchRes = ReadObjParam<DWORD>(hObj, OBJPRM_PLANET_SURFACEMAXLEVEL, 8);
	if (const DWORD *pCfgMaxLvl = static_cast<const DWORD *>(gc->GetConfigParam(CFGPRM_SURFACEMAXLEVEL)))
		physicsPatchRes = std::min(physicsPatchRes, *pCfgMaxLvl);
	maxPatchRes = physicsPatchRes + 4;

	tilever = ReadObjParam<int>(hObj, OBJPRM_PLANET_TILEENGINE, 2);
	rprm.tilever = tilever;
	rprm.maxlvl = int(maxPatchRes);
	rprm.horizon_excess = ReadObjParam<double>(hObj, OBJPRM_PLANET_HORIZONEXCESS, 0.0);
	rprm.horizon_minrad = (size > 1.0) ? std::min(1.0 + minelev / size, 1.0 - 1e-4) : 1.0;

	bAtm = oapiPlanetHasAtmosphere(hObj);
	if (bAtm) {
		if (const ATMCONST *atmc = oapiGetPlanetAtmConstants(hObj)) {
			if (atmc->horizonalt > 0.0)
				atmoVisualAlt = atmc->horizonalt;
			const double cmax = std::max({ atmc->color0.x, atmc->color0.y, atmc->color0.z, 0.0 });
			if (cmax > 1e-3) {
				atmoTint = oapi::FVECTOR3(
					float(atmc->color0.x),
					float(atmc->color0.y),
					float(atmc->color0.z));
			}
		}
		if (const VECTOR3 *pHazeCol = static_cast<const VECTOR3 *>(oapiGetObjectParam(hObj, OBJPRM_PLANET_HAZECOLOUR))) {
			const double hmax = std::max({ pHazeCol->x, pHazeCol->y, pHazeCol->z, 0.0 });
			if (hmax > 1e-3) {
				horizonTint = oapi::FVECTOR3(
					float(pHazeCol->x),
					float(pHazeCol->y),
					float(pHazeCol->z));
			}
		}
	}

	if (tilever >= 2) {
		LoadAtmoConfig();
		const int meshResPreset = g_vkConfig ? std::clamp(g_vkConfig->MeshRes, 0, 1) : 1;
		const int gridRes = 1 << (4 + meshResPreset);
		surfmgr2 = std::make_unique<VkSurfManager2>(gc, hObj, scn, size, int(maxPatchRes), gridRes, this);
		LoadMicroTextures();
	} else {
		LoadAtmoConfig();
		surfmgr = std::make_unique<VkSurfManager>(this, hObj, std::min(int(physicsPatchRes), 8));
	}

	bool cfgClouds = true;
	if (const bool *pCfgClouds = static_cast<const bool *>(gc->GetConfigParam(CFGPRM_CLOUDS)))
		cfgClouds = *pCfgClouds;

	const bool hasClouds = cfgClouds && ReadObjParam<bool>(hObj, OBJPRM_PLANET_HASCLOUDS, false);
	if (hasClouds) {
		rprm.cloudalt = ReadObjParam<double>(hObj, OBJPRM_PLANET_CLOUDALT, 0.0);
		rprm.bCloudBrighten = ReadObjParam<bool>(hObj, OBJPRM_PLANET_CLOUDOVERSATURATE, false);

		bool cfgCloudShd = true;
		if (const bool *pCfgShd = static_cast<const bool *>(gc->GetConfigParam(CFGPRM_CLOUDSHADOWS)))
			cfgCloudShd = *pCfgShd;
		rprm.bCloudShadow = cfgCloudShd;
		rprm.shadowalpha = 1.0 - double(ReadObjParam<float>(hObj, OBJPRM_PLANET_CLOUDSHADOWCOL, 0.3f));
		if (rprm.shadowalpha < 0.01)
			rprm.bCloudShadow = false;

		const int cloudVer = ReadObjParam<int>(hObj, OBJPRM_PLANET_CLOUDTILEENGINE, 2);
		if (cloudVer >= 2) {
			int cMaxLvl = ReadObjParam<int>(hObj, OBJPRM_PLANET_CLOUDMAXLEVEL, 8);
			if (const DWORD *pCfgMaxLvl = static_cast<const DWORD *>(gc->GetConfigParam(CFGPRM_SURFACEMAXLEVEL)))
				cMaxLvl = std::min(cMaxLvl, int(*pCfgMaxLvl));
			cloudmgr2 = std::make_unique<VkCloudManager2>(gc, hObj, scn, size, cMaxLvl, 32, this);
		} else {
			int cMaxLvl = ReadObjParam<int>(hObj, OBJPRM_PLANET_CLOUDMAXLEVEL, 8);
			if (const DWORD *pCfgMaxLvl = static_cast<const DWORD *>(gc->GetConfigParam(CFGPRM_SURFACEMAXLEVEL)))
				cMaxLvl = std::min(cMaxLvl, int(*pCfgMaxLvl));
			cloudmgr = std::make_unique<VkCloudManager>(this, hObj, std::min(cMaxLvl, 8));
			if (ReadObjParam<bool>(hObj, OBJPRM_PLANET_CLOUDMICROTEX, false)) {
				cloudMicroAlt0 = ReadObjParam<double>(hObj, OBJPRM_PLANET_CLOUDMICROALTMIN, 0.0);
				cloudMicroAlt1 = ReadObjParam<double>(hObj, OBJPRM_PLANET_CLOUDMICROALTMAX, 0.0);
			}
		}
	}

	if (ReadObjParam<bool>(hObj, OBJPRM_PLANET_HASRINGS, false)) {
		const double ringMin = ReadObjParam<double>(hObj, OBJPRM_PLANET_RINGMINRAD, 0.0);
		const double ringMax = ReadObjParam<double>(hObj, OBJPRM_PLANET_RINGMAXRAD, 0.0);
		if (ringMax > ringMin && ringMin > 0.0) {
			ringmgr = std::make_unique<VkRingManager>(this, ringMin, ringMax);
			if (!ringmgr->HasRing())
				ringmgr.reset();
		}
	}

	ParsePlanetConfig(oapiGetObjectFileName(hObj));

	char path[MAX_PATH]{};
	bHasTextures = (surfmgr && surfmgr->IsLoaded());
	if (gc->PlanetTexturePath(GetName(), path) && DirectoryExistsA(path))
		bHasTextures = true;

	std::string texFile = std::string(GetName()) + ".tex";
	if (gc->PlanetTexturePath(texFile.c_str(), path) && PathExistsA(path))
		bHasTextures = true;
	if (gc->TexturePath(texFile.c_str(), path) && PathExistsA(path))
		bHasTextures = true;

	if (!bHasTextures)
		VkLogWarn("VkVPlanet: surface textures not found for '%s'", GetName());

	const DWORD nbase = oapiGetBaseCount(_hObj);
	vbase.resize(nbase);
	if (nbase > 0 && g_vkConfig && g_vkConfig->PreLBaseVis != 0) {
		if (VESSEL *hVes = oapiGetFocusInterface(); hVes && _hObj == hVes->GetSurfaceRef()) {
			VkLogAlw("VkVPlanet(%s): PreLoading %u Base Visuals", GetName(), nbase);
			for (DWORD i = 0; i < nbase; ++i) {
				if (OBJHANDLE hBase = oapiGetBaseByIndex(_hObj, i))
					vbase[i] = std::make_unique<VkVBase>(hBase, scn, this);
			}
		}
	}

	UpdateBoundingBox();
}

VkVPlanet::~VkVPlanet()
{
	vbase.clear();
	ringmgr.reset();
	cloudmgr.reset();
	surfmgr.reset();
	cloudmgr2.reset();
	surfmgr2.reset();
}

void VkVPlanet::ParseMicroTexturesFile(oapi::VulkanClient *gclient)
{
	(void)gclient;
	if (s_microFileParsed)
		return;
	s_microFileParsed = true;
	s_microRecords.clear();

	std::ifstream fs("Config\\MicroTex.cfg");
	if (!fs.is_open()) {
		VkLogInfo("VkVPlanet: Config\\MicroTex.cfg not found");
		return;
	}

	MicroTexFileRecord *cur = nullptr;
	std::string rawLine;
	while (std::getline(fs, rawLine)) {
		const size_t c1 = rawLine.find("//");
		if (c1 != std::string::npos)
			rawLine.resize(c1);
		const size_t c2 = rawLine.find(';');
		if (c2 != std::string::npos)
			rawLine.resize(c2);

		const std::string line = TrimLeft(rawLine);
		if (line.empty())
			continue;

		std::istringstream iss(line);
		std::string key;
		if (!(iss >> key))
			continue;

		const std::string lkey = ToLowerStr(key);
		if (lkey == "body") {
			std::string bodyName;
			if (iss >> std::ws && std::getline(iss, bodyName)) {
				while (!bodyName.empty() && std::isspace(static_cast<unsigned char>(bodyName.back())))
					bodyName.pop_back();
				if (!bodyName.empty()) {
					s_microRecords.push_back(MicroTexFileRecord{});
					cur = &s_microRecords.back();
					cur->body = ToLowerStr(bodyName);
				}
			}
		} else if (cur && lkey == "normals") {
			int val = 0;
			if (iss >> val)
				cur->bNormals = (val != 0);
		} else if (cur && lkey == "level") {
			int lvl = -1;
			std::string texName;
			double res = 1.0;
			if ((iss >> lvl >> texName >> res) && lvl >= 0 && lvl < 3) {
				cur->texName[lvl] = texName;
				cur->res[lvl] = res;
			}
		}
	}

	VkLogInfo("VkVPlanet: parsed Config\\MicroTex.cfg (%zu bodies)", s_microRecords.size());
}

void VkVPlanet::LoadMicroTextures()
{
	microCfg = MicroTexConfig{};
	if (!gc)
		return;
	if (!s_microFileParsed)
		ParseMicroTexturesFile(gc);

	const std::string bodyKey = ToLowerStr(GetName());
	const MicroTexFileRecord *match = nullptr;
	for (const MicroTexFileRecord &rec : s_microRecords) {
		if (rec.body == bodyKey) {
			match = &rec;
			break;
		}
	}
	if (!match)
		return;

	microCfg.bNormals = match->bNormals;
	bool allLoaded = true;
	for (int i = 0; i < 3; ++i) {
		if (match->texName[i].empty()) {
			allLoaded = false;
			continue;
		}
		const MicroTexCacheItem item = AcquireMicroTexture(gc, match->texName[i].c_str());
		microCfg.levels[i].tex = item.tex;
		microCfg.levels[i].width = item.width;
		microCfg.levels[i].res = match->res[i];
		if (!item.tex)
			allLoaded = false;
	}
	microCfg.bEnabled = allLoaded;
}

bool VkVPlanet::HasMicroTextures() const
{
	if (!microCfg.bEnabled)
		return false;
	if (g_vkConfig && g_vkConfig->MicroMode == 0)
		return false;
	return MicroView(0) != VK_NULL_HANDLE &&
		MicroView(1) != VK_NULL_HANDLE &&
		MicroView(2) != VK_NULL_HANDLE;
}

int VkVPlanet::MicroBlendMode() const
{
	return g_vkConfig ? std::clamp(g_vkConfig->BlendMode, 0, 2) : 1;
}

VkImageView VkVPlanet::MicroView(int lvl) const
{
	if (lvl < 0 || lvl >= 3 || !gc)
		return VK_NULL_HANDLE;
	VkSurfNative *t = microCfg.levels[lvl].tex;
	if (!t || !gc->IsValidSurface(t))
		return VK_NULL_HANDLE;
	return t->GetImageView();
}

double VkVPlanet::MicroRepeats(int lvl) const
{
	if (lvl < 0 || lvl >= 3)
		return 1.0;
	const MicroTexLayer &layer = microCfg.levels[lvl];
	if (!layer.tex || layer.width == 0 || layer.res <= 0.0 || size <= 0.0)
		return 1.0;
	return std::max(1.0, std::round((kPi * size * layer.res) / double(layer.width)));
}

VkImageView VkVPlanet::CloudMicroView()
{
	return (gc && cloudMicroTex && gc->IsValidSurface(cloudMicroTex))
		? cloudMicroTex->GetImageView()
		: VK_NULL_HANDLE;
}

VkImageView VkVPlanet::CloudMicroNormView()
{
	return (gc && cloudMicroNorm && gc->IsValidSurface(cloudMicroNorm))
		? cloudMicroNorm->GetImageView()
		: VK_NULL_HANDLE;
}

void VkVPlanet::UpdateBoundingBox()
{
	VkVObject::UpdateBoundingBox();
	double effRad = size + std::max(0.0, maxelev);
	if (cloudmgr || cloudmgr2)
		effRad = std::max(effRad, size + rprm.cloudalt);
	if (ringmgr && ringmgr->HasRing())
		effRad = std::max(effRad, size * ringmgr->OuterRad());
	const float r = float(effRad);
	BBox.min = oapi::FVECTOR4(-r, -r, -r, 1.0f);
	BBox.max = oapi::FVECTOR4(r, r, r, 1.0f);
	BBox.bs = oapi::FVECTOR4(0.0f, 0.0f, 0.0f, r);
}

void VkVPlanet::ParsePlanetConfig(const char *fname)
{
	if (!fname || !*fname)
		return;

	std::ifstream fs(fname);
	if (!fs.is_open()) {
		std::string cfgPath = std::string("Config\\") + fname;
		fs.open(cfgPath);
	}
	if (!fs.is_open())
		return;

	std::string rawLine;
	while (std::getline(fs, rawLine)) {
		const std::string line = TrimLeft(rawLine);
		if (line.empty() || line[0] == ';')
			continue;

		if (StartsWithToken(line, "AlbedoRGB")) {
			std::string cleaned = line;
			std::replace(cleaned.begin(), cleaned.end(), '=', ' ');
			std::istringstream iss(cleaned);
			std::string key;
			double r = 1.0, g = 1.0, b = 1.0;
			if (iss >> key >> r >> g >> b)
				albedo = _V(r, g, b);
		}
	}
}

void VkVPlanet::LoadAtmoConfig()
{
	if (!hObj)
		return;

	char objName[64]{};
	oapiGetObjectName(hObj, objName, sizeof(objName));
	if (!objName[0])
		return;

	char cfgPath[256]{};
	std::snprintf(cfgPath, sizeof(cfgPath), "GC/%s.atm.cfg", objName);

	FILEHANDLE hFile = oapiOpenFile(cfgPath, FILE_IN_ZEROONFAIL, CONFIG);
	if (!hFile)
		return;

	double visAlt = 0.0;
	if (oapiReadItem_float(hFile, const_cast<char *>("AtmoVisualAlt"), visAlt) && visAlt > 0.0)
		atmoVisualAlt = visAlt;

	VECTOR3 v3{};
	if (oapiReadItem_vec(hFile, const_cast<char *>("zcolor"), v3))
		atmoTint = oapi::FVECTOR3(float(v3.x), float(v3.y), float(v3.z));
	if (oapiReadItem_vec(hFile, const_cast<char *>("acolor"), v3))
		horizonTint = oapi::FVECTOR3(float(v3.x), float(v3.y), float(v3.z));

	double tgamma = 0.0;
	if (oapiReadItem_float(hFile, const_cast<char *>("Srf_TGamma"), tgamma) && tgamma > 0.01)
		trGamma = float(tgamma);

	double expo = 0.0;
	if (oapiReadItem_float(hFile, const_cast<char *>("Srf_Expo"), expo) && expo > 0.01)
		trExpo = float(expo);

	oapiCloseFile(hFile, FILE_IN_ZEROONFAIL);
}

void VkVPlanet::Activate(bool isactive)
{
	VkVObject::Activate(isactive);
	if (!isactive) {
		if (surfmgr2)
			surfmgr2->Unload(1);
		if (cloudmgr2)
			cloudmgr2->Unload(1);
	}
}

void VkVPlanet::ReOrigin(VECTOR3 global_pos)
{
	VkVObject::ReOrigin(global_pos);
	for (auto &vb : vbase) {
		if (vb)
			vb->ReOrigin(global_pos);
	}
}

VkVBase *VkVPlanet::GetBaseByHandle(OBJHANDLE hBase) const
{
	for (const auto &vb : vbase) {
		if (vb && vb->Object() == hBase)
			return vb.get();
	}
	return nullptr;
}

bool VkVPlanet::Update(bool bMainScene)
{
	if (!active)
		return false;
	if (!VkVObject::Update(bMainScene))
		return false;

	if (cloudmgr) {
		const double alt = cdist - size;
		double lvl = 0.0;
		if (cloudMicroAlt1 > cloudMicroAlt0)
			lvl = (cloudMicroAlt1 - alt) / (cloudMicroAlt1 - cloudMicroAlt0);
		cloudmgr->SetMicroLevel(std::clamp(lvl, 0.0, 1.0));
	}
	if (ringmgr) {
		CheckResolution();
		const uint32_t rres = (patchres <= 3) ? 0u : ((patchres <= 4) ? 1u : 2u);
		ringmgr->SetMeshRes(rres);
	}

	if (!vbase.empty() && scn) {
		const VECTOR3 camGPos = scn->GetCameraGPos();
		const double scale = double(scn->GetViewH()) / std::max(1e-6, scn->GetTanAp());
		for (DWORD i = 0; i < DWORD(vbase.size()); ++i) {
			OBJHANDLE hBase = oapiGetBaseByIndex(hObj, i);
			if (!hBase)
				continue;
			VECTOR3 pos{ 0.0, 0.0, 0.0 };
			oapiGetGlobalPos(hBase, &pos);
			const double rad = oapiGetSize(hBase);
			const double d = std::max(1e-3, length(pos - camGPos));
			const double apprad = rad * scale / d;

			if (bMainScene) {
				if (vbase[i]) {
					if (apprad < 1.0)
						vbase[i].reset();
				} else if (apprad > 2.0) {
					vbase[i] = std::make_unique<VkVBase>(hBase, scn, this);
				}
			}

			if (vbase[i]) {
				if (apprad < 1.0)
					vbase[i]->Activate(false);
				else if (apprad > 2.0)
					vbase[i]->Activate(true);
				vbase[i]->Update(bMainScene);
			}
		}
	}

	return true;
}

void VkVPlanet::CheckResolution()
{
	if (!scn)
		return;

	const double alt = std::max(1.0, cdist - size);
	const double apr = size * double(scn->GetViewH()) * 0.5 / (alt * std::max(1e-6, scn->GetTanAp()));

	if (apr < 2.5) {
		renderpix = true;
		patchres = 0;
	} else {
		renderpix = false;
		const double ntx = kPi2 * apr;
		constexpr double invLog2 = 1.44269504088896340736; // 1 / ln(2)
		const double shift = surfmgr2 ? 6.0 : 5.0;
		const int lvl = int(invLog2 * std::log(std::max(1.0, ntx)) - shift);
		patchres = std::clamp(lvl, 1, int(maxPatchRes));
	}
}

bool VkVPlanet::GetMinMaxDistance(float *zmin, float *zmax, float *dmin)
{
	if (!active || renderpix || !zmin || !zmax || !dmin)
		return false;

	const VECTOR3 dir = scn ? scn->GetCameraGDir() : _V(0.0, 0.0, 1.0);
	const double d = dotp(dir, cpos);
	double effMaxRad = size + std::max(0.0, maxelev);
	if (cloudmgr || cloudmgr2)
		effMaxRad = std::max(effMaxRad, size + rprm.cloudalt);
	if (ringmgr && ringmgr->HasRing())
		effMaxRad = std::max(effMaxRad, size * ringmgr->OuterRad());
	*dmin = float(std::max(1.0, cdist - effMaxRad));
	*zmin = float(std::max(1.0, d - effMaxRad));
	*zmax = float(std::max(1e3, d + effMaxRad));
	return true;
}

bool VkVPlanet::GetElevation(double queryLng, double queryLat, double *outElev) const
{
	if (!surfmgr2 || !outElev)
		return false;
	return surfmgr2->GetElevation(queryLng, queryLat, outElev) >= 0;
}

void VkVPlanet::PrepareRender(VkCommandBuffer cmd, uint32_t frameIdx, bool internalPass)
{
	(void)frameIdx;
	if (!active || internalPass || !scn || !gc)
		return;

	CheckResolution();

	if (renderpix) {
		if (cmd != VK_NULL_HANDLE && gc->IsValidSurface(dotTex) && dotTex->GetImageView() != VK_NULL_HANDLE)
			dotTex->TransitionToShaderRead(cmd);
		return;
	}

	if (cloudmgr || cloudmgr2)
		rprm.cloudrot = WrapAngle2Pi(ReadObjParam<double>(hObj, OBJPRM_PLANET_CLOUDROTATION, 0.0));

	bUseZBuf = true;
	int elevMode = eVkElevMode::Elevated;
	const double calt = std::abs(cdist - size);
	if (surfmgr2) {
		if (size < 500e3) {
			if (cdist >= 1000.0 * size) {
				elevMode = eVkElevMode::Spherical;
				bUseZBuf = false;
			} else {
				elevMode = eVkElevMode::ForcedElevated;
			}
		} else {
			const double relElevRange = (maxelev - minelev) / std::max(1.0, size);
			const double cutoffSpherical = 1.0 + std::max(0.6, 400.0 * relElevRange);
			if (cdist >= cutoffSpherical * size) {
				elevMode = eVkElevMode::Spherical;
				bUseZBuf = false;
			} else if (calt > 35e3) {
				if (std::abs(cdist - threshold) > 1e3) {
					threshold = cdist;
					elevMode = (surfmgr2->GetPrevSpheCount() > 3)
						? eVkElevMode::Spherical
						: eVkElevMode::Elevated;
				} else {
					elevMode = surfmgr2->GetElevMode();
				}
				bUseZBuf = (cdist < cutoffSpherical * size);
			} else {
				elevMode = eVkElevMode::Elevated;
			}
		}

		surfmgr2->SetElevMode(elevMode);
		bSpherical = (elevMode == eVkElevMode::Spherical);
	} else {
		bSpherical = false;
		bUseZBuf = (cdist < 1.8 * size);
	}

	double ambLevel = 0.05;
	if (const DWORD *pAmb = static_cast<const DWORD *>(gc->GetConfigParam(CFGPRM_AMBIENTLEVEL)))
		ambLevel = std::clamp(double(*pAmb) / 255.0, 0.0, 0.35);

	bool nightLights = true;
	if (const bool *pLights = static_cast<const bool *>(gc->GetConfigParam(CFGPRM_SURFACELIGHTS)))
		nightLights = *pLights;

	float nightScale = 0.0f;
	if (nightLights) {
		double brt = 0.7;
		if (const double *pBrt = static_cast<const double *>(gc->GetConfigParam(CFGPRM_SURFACELIGHTBRT)))
			brt = *pBrt;
		nightScale = float(std::clamp(brt, 0.0, 2.0));
	}

	const VkSun *sun = scn->GetSunLight();
	const double camAlt = std::max(0.0, cdist - size);

	frameUBO.mViewProj = *scn->GetProjectionViewMatrix();
	frameUBO.mWorld = mWorld;
	frameUBO.vTexOff = oapi::FVECTOR4(0.0f, 0.0f, 1.0f, 1.0f);
	frameUBO.camPos = oapi::FVECTOR4(-float(cpos.x), -float(cpos.y), -float(cpos.z), float(size));
	frameUBO.toSun = oapi::FVECTOR4(float(sundir.x), float(sundir.y), float(sundir.z), float(camAlt));
	frameUBO.sunColor = oapi::FVECTOR4(
		sun ? sun->Color.x : 1.0f,
		sun ? sun->Color.y : 1.0f,
		sun ? sun->Color.z : 1.0f,
		float(ambLevel));
	frameUBO.atmoColor = oapi::FVECTOR4(atmoTint.x, atmoTint.y, atmoTint.z, float(atmoVisualAlt));
	frameUBO.horizonColor = oapi::FVECTOR4(horizonTint.x, horizonTint.y, horizonTint.z, trGamma);
	frameUBO.flags0 = oapi::FVECTOR4(0.0f, 1.0f, 0.0f, bSpherical ? 1.0f : 0.0f);
	frameUBO.flags1 = oapi::FVECTOR4(bAtm ? 1.0f : 0.0f, nightScale, (cloudmgr || cloudmgr2) ? 1.0f : 0.0f, trExpo);
	for (int i = 0; i < 3; ++i)
		frameUBO.vMSc[i] = oapi::FVECTOR4(0.0f, 0.0f, 1.0f, 1.0f);
	frameUBO.flags2 = oapi::FVECTOR4(0.0f, 0.0f, 0.0f, 0.0f);

	if (cmd != VK_NULL_HANDLE) {
		auto ensureShaderRead = [this, cmd](VkSurfNative *surf) {
			if (surf && gc->IsValidSurface(surf) && surf->GetImageView() != VK_NULL_HANDLE &&
			    surf->GetLayout() != VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
			{
				surf->TransitionToShaderRead(cmd);
			}
		};
		ensureShaderRead(cloudMicroTex);
		ensureShaderRead(cloudMicroNorm);
		for (int i = 0; i < 3; ++i)
			ensureShaderRead(microCfg.levels[i].tex);
		for (auto &vb : vbase) {
			if (vb && vb->IsActive())
				vb->PrepareRender(cmd, frameIdx, internalPass);
		}
	}

	if (ringmgr) {
		const uint32_t rres = (patchres <= 3) ? 0u : ((patchres <= 4) ? 1u : 2u);
		ringmgr->SetMeshRes(rres);
		ringmgr->Prepare(cmd);
	}
	if (cloudmgr2) {
		MATRIX4 dmCloud = dmWorld;
		cloudmgr2->Prepare(cmd, dmCloud, bUseZBuf, rprm);
	} else if (cloudmgr) {
		cloudmgr->Prepare(cmd, size + rprm.cloudalt, std::min(patchres, 8), rprm.cloudrot);
	}
	if (surfmgr2) {
		MATRIX4 dmSurf = dmWorld;
		surfmgr2->Prepare(cmd, dmSurf, bUseZBuf, rprm);
	} else if (surfmgr) {
		surfmgr->Prepare(cmd, size, std::min(patchres, 8), 0.0);
	}
}

bool VkVPlanet::Render(VkCommandBuffer cmd)
{
	if (!active || !scn)
		return false;

	if (renderpix) {
		RenderDot(cmd);
		return true;
	}

	double maxVisRad = size + std::max(0.0, maxelev);
	if (cloudmgr || cloudmgr2)
		maxVisRad = std::max(maxVisRad, size + rprm.cloudalt);
	if (ringmgr && ringmgr->HasRing())
		maxVisRad = std::max(maxVisRad, size * ringmgr->OuterRad());

	bool pushedFrustum = false;
	if (!bUseZBuf || (cdist + maxVisRad > 2.5e8)) {
		const double d = dotp(scn->GetCameraGDir(), cpos);
		const double farTarget = std::max(double(scn->GetCameraFarPlane()), std::max(1e3, d + maxVisRad * 1.1));
		double nearTarget = double(scn->GetCameraNearPlane());
		if (!bUseZBuf && cdist > maxVisRad * 1.001) {
			nearTarget = std::max(2.0, d - maxVisRad * 1.1);
			if (farTarget > nearTarget * 1e5)
				nearTarget = std::max(2.0, farTarget * 1e-5);
		}
		const_cast<VkScene *>(scn)->PushCameraFrustumLimits(float(nearTarget), float(farTarget));
		pushedFrustum = true;
	}

	if (ringmgr && ringmgr->HasRing())
		ringmgr->Render(cmd, false);

	uint32_t cloudvis = 0;
	if (cloudmgr || cloudmgr2) {
		const double cloudrad = size + rprm.cloudalt;
		if (cdist < cloudrad)
			cloudvis |= 1u;
		if (cdist > cloudrad * (1.0 - 1.5e-4))
			cloudvis |= 2u;
	}

	if (cloudvis & 1u) {
		if (cloudmgr2) {
			MATRIX4 dmCloud = dmWorld;
			cloudmgr2->SetRenderMode(true, false);
			cloudmgr2->Render(cmd, dmCloud, false, rprm);
		} else if (cloudmgr) {
			cloudmgr->Render(cmd, size + rprm.cloudalt, std::min(patchres, 8), VkPlanetPass::CloudsBelow, 1.0f, cloudmgr->MicroLevel(), rprm.cloudrot);
		}
	}

	if (surfmgr2) {
		MATRIX4 dmSurf = dmWorld;
		surfmgr2->Render(cmd, dmSurf, bUseZBuf, rprm);
	} else if (surfmgr) {
		surfmgr->Render(cmd, size, std::min(patchres, 8), bUseZBuf ? VkPlanetPass::SurfaceZ : VkPlanetPass::SurfaceNoZ);
	}

	if (!vbase.empty()) {
		RenderBaseSurfaces(cmd);
		RenderBaseStructures(cmd);
	}

	if (cloudvis & 2u) {
		if (cloudmgr2) {
			MATRIX4 dmCloud = dmWorld;
			cloudmgr2->SetRenderMode(false, bUseZBuf);
			cloudmgr2->Render(cmd, dmCloud, bUseZBuf, rprm);
		} else if (cloudmgr) {
			const VkPlanetPass cpass = bUseZBuf ? VkPlanetPass::CloudsAboveZ : VkPlanetPass::CloudsAboveNoZ;
			cloudmgr->Render(cmd, size + rprm.cloudalt, std::min(patchres, 8), cpass, 1.0f, cloudmgr->MicroLevel(), rprm.cloudrot);
		}
	}

	if (ringmgr && ringmgr->HasRing())
		ringmgr->Render(cmd, true);

	if (pushedFrustum)
		const_cast<VkScene *>(scn)->PopCameraFrustumLimits();

	return true;
}

void VkVPlanet::RenderBaseSurfaces(VkCommandBuffer cmd)
{
	if (!scn || hObj != oapiCameraProxyGbody())
		return;
	if (!(scn->GetRenderFlags() & 0x20u))
		return;

	for (auto &vb : vbase) {
		if (vb && vb->IsActive()) {
			vb->RenderSurface(cmd);
			vb->RenderRunwayLights(cmd);
		}
	}
}

void VkVPlanet::RenderBaseStructures(VkCommandBuffer cmd)
{
	if (!scn || hObj != oapiCameraProxyGbody())
		return;
	if (!(scn->GetRenderFlags() & 0x20u))
		return;

	for (auto &vb : vbase) {
		if (vb && vb->IsActive())
			vb->RenderStructures(cmd);
	}
	for (auto &vb : vbase) {
		if (vb && vb->IsActive())
			vb->RenderColliders(cmd);
	}
}

void VkVPlanet::RenderDot(VkCommandBuffer cmd)
{
	if (!active || !scn || !dotTex || cdist < 1.0)
		return;

	oapi::VulkanClient *client = scn->GetClient();
	VkMeshRenderer *renderer = scn->GetMeshRenderer();
	if (!client || !renderer || !renderer->IsInitialized() || !client->IsValidSurface(dotTex))
		return;

	const VkImageView view = dotTex->GetImageView();
	if (view == VK_NULL_HANDLE)
		return;

	const double alt = std::max(1.0, cdist - size);
	const double viewH = std::max(1.0, double(scn->GetViewH()));
	const double tanAp = std::max(1e-6, scn->GetTanAp());
	const double apr = size * viewH * 0.5 / (alt * tanAp);
	const double dotPxRad = (apr < 0.3) ? 1.0 : 2.0;

	constexpr double kDotDist = 10000.0;
	const double distScale = kDotDist / cdist;
	const float radScale = float(kDotDist * tanAp * dotPxRad / (0.5 * viewH));

	const VECTOR3 bdir = cpos / cdist;
	const double hz = std::hypot(bdir.x, bdir.z);

	oapi::FMATRIX4 m = VkMatIdentity();
	m.m11 = float(bdir.x) * radScale;
	m.m12 = float(bdir.y) * radScale;
	m.m13 = float(bdir.z) * radScale;
	if (hz > 1e-12) {
		m.m31 = -float(bdir.z / hz);
		m.m32 = 0.0f;
		m.m33 = float(bdir.x / hz);
	} else {
		m.m31 = 1.0f;
		m.m32 = 0.0f;
		m.m33 = 0.0f;
	}
	m.m21 = -(float(bdir.y) * m.m33 - m.m32 * float(bdir.z)) * radScale;
	m.m22 = -(float(bdir.z) * m.m31 - m.m33 * float(bdir.x)) * radScale;
	m.m23 = -(float(bdir.x) * m.m32 - m.m31 * float(bdir.y)) * radScale;
	m.m31 *= radScale;
	m.m32 *= radScale;
	m.m33 *= radScale;

	m.m41 = float(cpos.x * distScale);
	m.m42 = float(cpos.y * distScale);
	m.m43 = float(cpos.z * distScale);

	const double phaseCos = dotp(-bdir, sundir);
	const float phase = float(std::clamp(0.5 + 0.5 * phaseCos, 0.10, 1.0));
	const oapi::FVECTOR4 colorMix(
		float(albedo.x) * phase,
		float(albedo.y) * phase,
		float(albedo.z) * phase,
		1.0f);

	const_cast<VkScene *>(scn)->PushCameraFrustumLimits(100.0f, 50000.0f);
	const oapi::FMATRIX4 mWVP = VkMatMul(m, *scn->GetProjectionViewMatrix());
	const uint32_t frameIdx = client->GetSwapchain() ? client->GetSwapchain()->CurrentFrameIndex() : 0u;
	renderer->DrawBillboard(
		cmd,
		frameIdx,
		view,
		mWVP,
		colorMix,
		dotVb,
		dotIb,
		6);
	const_cast<VkScene *>(scn)->PopCameraFrustumLimits();
}

void VkVPlanet::ActivateLabels(bool activate)
{
	bLabelsActive = activate;
	if (surfmgr2) {
		if (activate)
			surfmgr2->CreateLabels();
		else
			surfmgr2->DeleteLabels();
	}
}

void VkVPlanet::RenderLabels(VkPad *skp, oapi::Font **labelfont, int *fontidx)
{
	if (surfmgr2 && active && bLabelsActive && skp)
		surfmgr2->RenderLabels(skp, labelfont, fontidx);
}
