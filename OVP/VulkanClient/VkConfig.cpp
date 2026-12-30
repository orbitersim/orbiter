// ==============================================================
// VkConfig.cpp
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#define STRICT 1
#include "Orbitersdk.h"
#include "GraphicsAPI.h"
#include "VkConfig.h"
#include "VkLog.h"
#include <algorithm>
#include <cctype>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <string>

VkConfig *g_vkConfig = nullptr;

namespace {
std::string Trim(const std::string &s)
{
	size_t b = 0;
	while (b < s.size() && std::isspace((unsigned char)s[b])) ++b;
	size_t e = s.size();
	while (e > b && std::isspace((unsigned char)s[e - 1])) --e;
	return s.substr(b, e - b);
}

bool EqualsIgnoreCase(const std::string &a, const char *b)
{
	return _stricmp(a.c_str(), b) == 0;
}
} // namespace

VkConfig::VkConfig()
{
	Reset();
	ReadParams();
}

void VkConfig::Reset()
{
	Anisotropy          = 8;
	SceneMSAA           = 1;
	bFlats              = 1;
	ValidationLayers    = 1;
	EnableLimiter       = 0;
	FrameRate           = 120.0;
	DebugLvl            = 2;

	PlanetPreloadMode   = 0;
	PlanetLoadFrequency = 50;
	PlanetTileLoadFlags = 0x3;
	TileMipmaps         = 1;
	TextureMips         = 1;
	LODBias             = 0.0;
	MeshRes             = 1;
	MaxTiles            = 1;
	MicroMode           = 1;
	MicroFilter         = 2;
	BlendMode           = 1;
	MicroBias           = 3;
	CloudMicro          = 1;
	bCloudNormals       = 1;
	SunAngle            = 10.0;
	BumpAmp             = 1.0;
	PlanetGlow          = 1.0f;
	NearClipPlane       = 1;
	VCNearPlane         = 0.1;
	SketchpadFont       = 2;
	ShaderCacheUse      = 1;
	PreLBaseVis         = 0;
	RwyLightAnimate     = 1;
	RwyLightAngle       = 120.0;
	RwyBrightness       = 1.0;
	bShowBaseColliders  = 0;
}

bool VkConfig::ReadParams(const char *cfgFile)
{
	if (!cfgFile || !cfgFile[0])
		return false;

	std::ifstream ifs(cfgFile);
	if (!ifs.is_open()) {
		WriteParams(cfgFile);
		return true;
	}

	std::string line;
	bool bFlatsExplicit = false;

	while (std::getline(ifs, line)) {
		size_t commentPos = line.find(';');
		if (commentPos != std::string::npos) line.erase(commentPos);
		commentPos = line.find("//");
		if (commentPos != std::string::npos) line.erase(commentPos);

		size_t eqPos = line.find('=');
		if (eqPos == std::string::npos) continue;

		std::string key = Trim(line.substr(0, eqPos));
		std::string val = Trim(line.substr(eqPos + 1));
		if (key.empty() || val.empty()) continue;

		if (EqualsIgnoreCase(key, "Anisotropy"))               Anisotropy = std::clamp(std::atoi(val.c_str()), 1, 16);
		else if (EqualsIgnoreCase(key, "SceneMSAA"))           SceneMSAA = std::clamp(std::atoi(val.c_str()), 1, 8);
		else if (EqualsIgnoreCase(key, "bFlats"))            { bFlats = std::atoi(val.c_str()) ? 1 : 0; bFlatsExplicit = true; }
		else if (EqualsIgnoreCase(key, "ValidationLayers"))    ValidationLayers = std::atoi(val.c_str()) ? 1 : 0;
		else if (EqualsIgnoreCase(key, "EnableLimiter"))       EnableLimiter = std::atoi(val.c_str()) ? 1 : 0;
		else if (EqualsIgnoreCase(key, "FrameRate"))           FrameRate = std::clamp(std::atof(val.c_str()), 10.0, 1000.0);
		else if (EqualsIgnoreCase(key, "DebugLvl"))            DebugLvl = std::clamp(std::atoi(val.c_str()), 0, 4);
		else if (EqualsIgnoreCase(key, "PlanetPreloadMode"))   PlanetPreloadMode = std::clamp(std::atoi(val.c_str()), 0, 1);
		else if (EqualsIgnoreCase(key, "PlanetLoadFrequency")) PlanetLoadFrequency = std::clamp(std::atoi(val.c_str()), 1, 1000);
		else if (EqualsIgnoreCase(key, "PlanetTileLoadFlags")) PlanetTileLoadFlags = std::clamp(std::atoi(val.c_str()), 1, 3);
		else if (EqualsIgnoreCase(key, "TileMipmaps"))         TileMipmaps = std::clamp(std::atoi(val.c_str()), 0, 2);
		else if (EqualsIgnoreCase(key, "TextureMips"))         TextureMips = std::clamp(std::atoi(val.c_str()), 0, 1);
		else if (EqualsIgnoreCase(key, "LODBias"))             LODBias = std::clamp(std::atof(val.c_str()), -2.0, 2.0);
		else if (EqualsIgnoreCase(key, "MeshRes"))             MeshRes = std::clamp(std::atoi(val.c_str()), 0, 1);
		else if (EqualsIgnoreCase(key, "MaxTiles"))            MaxTiles = std::clamp(std::atoi(val.c_str()), 0, 2);
		else if (EqualsIgnoreCase(key, "MicroMode"))           MicroMode = std::clamp(std::atoi(val.c_str()), 0, 1);
		else if (EqualsIgnoreCase(key, "MicroFilter"))         MicroFilter = std::clamp(std::atoi(val.c_str()), 0, 5);
		else if (EqualsIgnoreCase(key, "BlendMode"))           BlendMode = std::clamp(std::atoi(val.c_str()), 0, 2);
		else if (EqualsIgnoreCase(key, "MicroBias"))           MicroBias = std::clamp(std::atoi(val.c_str()), 0, 10);
		else if (EqualsIgnoreCase(key, "CloudMicro"))          CloudMicro = std::clamp(std::atoi(val.c_str()), 0, 1);
		else if (EqualsIgnoreCase(key, "bCloudNormals"))       bCloudNormals = std::clamp(std::atoi(val.c_str()), 0, 1);
		else if (EqualsIgnoreCase(key, "SunAngle") ||
		         EqualsIgnoreCase(key, "NightLightsAngle"))    SunAngle = std::clamp(std::atof(val.c_str()), 0.1, 20.0);
		else if (EqualsIgnoreCase(key, "BumpAmp"))             BumpAmp = std::clamp(std::atof(val.c_str()), 0.1, 10.0);
		else if (EqualsIgnoreCase(key, "PlanetGlow"))          PlanetGlow = float(std::clamp(std::atof(val.c_str()), 0.01, 2.5));
		else if (EqualsIgnoreCase(key, "NearClipPlane"))       NearClipPlane = std::atoi(val.c_str()) ? 1 : 0;
		else if (EqualsIgnoreCase(key, "VCNearPlane"))         VCNearPlane = std::clamp(std::atof(val.c_str()), 0.01, 1.0);
		else if (EqualsIgnoreCase(key, "SketchpadFont"))       SketchpadFont = std::clamp(std::atoi(val.c_str()), 0, 3);
		else if (EqualsIgnoreCase(key, "ShaderCacheUse"))      ShaderCacheUse = std::atoi(val.c_str()) ? 1 : 0;
		else if (EqualsIgnoreCase(key, "PreLoadBaseVisuals"))  PreLBaseVis = std::atoi(val.c_str()) ? 1 : 0;
		else if (EqualsIgnoreCase(key, "RwyLightAnimate"))     RwyLightAnimate = std::atoi(val.c_str()) ? 1 : 0;
		else if (EqualsIgnoreCase(key, "RwyLightAngle"))       RwyLightAngle = std::clamp(std::atof(val.c_str()), 10.0, 180.0);
		else if (EqualsIgnoreCase(key, "RwyBrightness"))       RwyBrightness = std::clamp(std::atof(val.c_str()), 0.3, 3.0);
		else if (EqualsIgnoreCase(key, "ShowBaseColliders"))   bShowBaseColliders = std::atoi(val.c_str()) ? 1 : 0;
	}

	if (!bFlatsExplicit) {
		std::ifstream coreCfg("Orbiter.cfg");
		while (coreCfg.is_open() && std::getline(coreCfg, line)) {
			size_t eqPos = line.find('=');
			if (eqPos == std::string::npos) continue;
			std::string key = Trim(line.substr(0, eqPos));
			std::string val = Trim(line.substr(eqPos + 1));
			if (EqualsIgnoreCase(key, "EnableTerrainFlats")) {
				bFlats = (EqualsIgnoreCase(val, "FALSE") || val == "0") ? 0 : 1;
				break;
			}
		}
	}

	return true;
}

bool VkConfig::WriteParams(const char *cfgFile) const
{
	if (!cfgFile || !cfgFile[0])
		return false;

	std::ofstream ofs(cfgFile, std::ios::trunc);
	if (!ofs.is_open()) {
		VkLogWarn("Failed to write %s", cfgFile);
		return false;
	}

	ofs << "; === OpenOrbiter VulkanClient Configuration File ===\n";
	ofs << "Anisotropy = " << Anisotropy << "\n";
	ofs << "SceneMSAA = " << SceneMSAA << "\n";
	ofs << "bFlats = " << bFlats << "\n";
	ofs << "ValidationLayers = " << ValidationLayers << "\n";
	ofs << "EnableLimiter = " << EnableLimiter << "\n";
	ofs << "FrameRate = " << FrameRate << "\n";
	ofs << "DebugLvl = " << DebugLvl << "\n";
	ofs << "PlanetPreloadMode = " << PlanetPreloadMode << "\n";
	ofs << "PlanetLoadFrequency = " << PlanetLoadFrequency << "\n";
	ofs << "PlanetTileLoadFlags = " << PlanetTileLoadFlags << "\n";
	ofs << "TileMipmaps = " << TileMipmaps << "\n";
	ofs << "TextureMips = " << TextureMips << "\n";
	ofs << "LODBias = " << LODBias << "\n";
	ofs << "MeshRes = " << MeshRes << "\n";
	ofs << "MaxTiles = " << MaxTiles << "\n";
	ofs << "MicroMode = " << MicroMode << "\n";
	ofs << "MicroFilter = " << MicroFilter << "\n";
	ofs << "BlendMode = " << BlendMode << "\n";
	ofs << "MicroBias = " << MicroBias << "\n";
	ofs << "CloudMicro = " << CloudMicro << "\n";
	ofs << "bCloudNormals = " << bCloudNormals << "\n";
	ofs << "SunAngle = " << SunAngle << "\n";
	ofs << "BumpAmp = " << BumpAmp << "\n";
	ofs << "PlanetGlow = " << PlanetGlow << "\n";
	ofs << "NearClipPlane = " << NearClipPlane << "\n";
	ofs << "VCNearPlane = " << VCNearPlane << "\n";
	ofs << "SketchpadFont = " << SketchpadFont << "\n";
	ofs << "ShaderCacheUse = " << ShaderCacheUse << "\n";
	ofs << "PreLoadBaseVisuals = " << PreLBaseVis << "\n";
	ofs << "RwyLightAnimate = " << RwyLightAnimate << "\n";
	ofs << "RwyLightAngle = " << RwyLightAngle << "\n";
	ofs << "RwyBrightness = " << RwyBrightness << "\n";
	ofs << "ShowBaseColliders = " << bShowBaseColliders << "\n";
	return true;
}

void VkConfig::SyncFromCore(const oapi::GraphicsClient *gc)
{
	if (!gc)
		return;
	if (const bool *pCoreFlats = static_cast<const bool *>(gc->GetConfigParam(CFGPRM_TERRAINFLATS))) {
		if (!(*pCoreFlats))
			bFlats = 0;
	}
	if (const DWORD *pLoadFlags = static_cast<const DWORD *>(gc->GetConfigParam(CFGPRM_TILELOADFLAGS)))
		PlanetTileLoadFlags = std::clamp(int(*pLoadFlags), 1, 3);
}
