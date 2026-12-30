// ==============================================================
// VkRunwayLights.cpp
// Runway approach/edge/centerline/PAPI/VASI & taxiway beacon arrays
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkRunwayLights.h"
#include "VkConfig.h"
#include "VkLog.h"
#include "VkScene.h"
#include "VkVBase.h"
#include "VkVPlanet.h"
#include <algorithm>
#include <cctype>
#include <cmath>
#include <cstdio>
#include <fstream>
#include <string>

namespace {

constexpr uint32_t kColRed    = 0xFFFF4444u;
constexpr uint32_t kColGreen  = 0xFF00FF88u;
constexpr uint32_t kColWhite  = 0xFFFFEECCu;
constexpr uint32_t kColYellow = 0xFFFFBB33u;

std::string TrimConfigLine(std::string line)
{
	size_t comment = line.find(';');
	if (comment != std::string::npos)
		line.erase(comment);
	size_t start = 0;
	while (start < line.size() && std::isspace(static_cast<unsigned char>(line[start])))
		++start;
	size_t end = line.size();
	while (end > start && std::isspace(static_cast<unsigned char>(line[end - 1])))
		--end;
	return line.substr(start, end - start);
}

uint32_t PackRGBColor(const VECTOR3 &rgb)
{
	const uint32_t r = uint32_t(std::clamp(rgb.x, 0.0, 1.0) * 255.0 + 0.5);
	const uint32_t g = uint32_t(std::clamp(rgb.y, 0.0, 1.0) * 255.0 + 0.5);
	const uint32_t b = uint32_t(std::clamp(rgb.z, 0.0, 1.0) * 255.0 + 0.5);
	return 0xFF000000u | (r << 16) | (g << 8) | b;
}

VECTOR3 SafeUnit(const VECTOR3 &v, const VECTOR3 &fallback)
{
	const double len = length(v);
	return (len > 1e-8) ? (v / len) : fallback;
}

} // namespace

VkRunwayLights::VkRunwayLights(oapi::VulkanClient *gclient, const VkVBase *base, const VkScene *scn)
	: gc(gclient)
	, vB(base)
	, scene(scn)
	, hObj(base ? base->Object() : nullptr)
{
}

void VkRunwayLights::SetCategory(int cat)                  { iCategory = cat; }
void VkRunwayLights::SetSingleEnded(bool singleEnded)      { bSingleEnded = singleEnded; }
void VkRunwayLights::SetEnd1(const VECTOR3 &pos)           { end1 = pos; }
void VkRunwayLights::SetEnd2(const VECTOR3 &pos)           { end2 = pos; }
void VkRunwayLights::SetWidth(double w)                    { width = w; }
void VkRunwayLights::SetTouchZoneDisplacement(double disp) { td_disp = disp; }
void VkRunwayLights::SetTouchZoneDisplacement2(double d)   { td_disp2 = d; bDisp2 = true; }
void VkRunwayLights::SetTouchZoneLength(double len)        { td_length = len; }
void VkRunwayLights::SetDecisionDist(double dist)          { apr_length = dist; }
void VkRunwayLights::SetApproachStart(double dist)         { apr_start = dist; }

void VkRunwayLights::AddPAPI(const VECTOR3 &pos, float disp, DWORD end)
{
	if (nPAPI >= papis.size())
		return;
	papis[nPAPI].pos  = pos;
	papis[nPAPI].disp = disp;
	papis[nPAPI].end  = end;
	++nPAPI;
}

void VkRunwayLights::AddVASI(const VECTOR3 &pos, DWORD end)
{
	if (nVASI >= vasis.size())
		return;
	vasis[nVASI].pos = pos;
	vasis[nVASI].end = end;
	++nVASI;
}

void VkRunwayLights::Init()
{
	beacons1 = BuildLights(end1, end2, td_disp);

	if (!bSingleEnded) {
		beacons2 = BuildLights(end2, end1, bDisp2 ? td_disp2 : td_disp);
	}

	for (DWORD i = 0; i < nVASI; ++i) {
		if (vasis[i].end == 0)
			vasis[i].beacons = BuildVASI(end1, end2, i);
		else if (vasis[i].end == 1)
			vasis[i].beacons = BuildVASI(end2, end1, i);
	}

	for (DWORD i = 0; i < nPAPI; ++i) {
		if (papis[i].end == 0)
			papis[i].beacons = BuildPAPI(end1, end2, i);
		else if (papis[i].end == 1)
			papis[i].beacons = BuildPAPI(end2, end1, i);
	}
}

std::unique_ptr<VkBeaconArray> VkRunwayLights::BuildLights(
	const VECTOR3 &origStart,
	const VECTOR3 &origEnd,
	double disp)
{
	if (iCategory == 3)
		return nullptr;

	constexpr float lightSize = 4.0f;
	constexpr double upAngle = 12.0;

	VECTOR3 start = origStart;
	VECTOR3 dir = SafeUnit(origEnd - start, _V(0.0, 0.0, 1.0));
	start += dir * disp;

	VECTOR3 direction = origEnd - start;
	const double len = length(direction);
	if (len < 1.0)
		return nullptr;

	const double spacing = std::max(1.0, apr_length / 10.0);
	const int numLightsEdge     = std::max(2, int(len / 30.0) + 2);
	const int numLightsEnd      = std::max(2, int(width / 3.0) + 1);
	const int numLightsTouch    = std::max(0, int(td_length / spacing));
	const int numLightsApproach = std::max(0, int((apr_start - apr_length) / spacing));

	if (iCategory == 0)
		iCategory = (width > 59.0) ? 2 : 1;

	const float lightAngle = g_vkConfig ? float(g_vkConfig->RwyLightAngle) : 120.0f;
	const float brightness = g_vkConfig ? float(g_vkConfig->RwyBrightness) : 1.0f;
	const bool animate     = !g_vkConfig || (g_vkConfig->RwyLightAnimate != 0);

	const VECTOR3 widthDir = SafeUnit(crossp(dir, _V(0.0, 1.0, 0.0)), _V(1.0, 0.0, 0.0));

	std::vector<VkBeaconArrayEntry> list;
	list.reserve(size_t(numLightsEdge) * 4 + size_t(numLightsEnd) * 3 + size_t(numLightsTouch) * 6 + size_t(numLightsApproach) * 5 + 256);

	VkBeaconArrayEntry centerLight{};
	centerLight.angle  = lightAngle;
	centerLight.size   = lightSize;
	centerLight.lon    = 0.0f;
	centerLight.loff   = 1.0f;
	centerLight.bright = 1.5f * brightness;
	centerLight.fall   = 0.5f;
	centerLight.dir    = dir * std::cos(upAngle * RAD) + _V(0.0, 1.0, 0.0) * std::sin(upAngle * RAD);

	const VkBeaconArrayEntry endLight  = centerLight;
	const VkBeaconArrayEntry edgeLight = centerLight;

	VkBeaconArrayEntry beaconLight = centerLight;
	beaconLight.size   = lightSize * 2.0f;
	beaconLight.angle  = std::min(180.0f, lightAngle * 4.0f);
	beaconLight.bright = 4.0f * brightness;

	// End lights
	VECTOR3 space = widthDir * (width / double(numLightsEnd - 1));
	VECTOR3 current = origEnd - space * double((numLightsEnd - 1) / 2);
	for (int k = 0; k < numLightsEnd; ++k) {
		VkBeaconArrayEntry e = endLight;
		e.pos = current;
		e.col = kColRed;
		list.push_back(e);
		current += space;
	}

	// Main edge & centerline lights
	space = direction / double(numLightsEdge - 1);
	current = origEnd;
	for (int k = 0; k < numLightsEdge - 1; ++k) {
		const double distanceBack = length(current - origEnd);
		const uint32_t edgeCol = (distanceBack > 610.0) ? kColWhite : kColYellow;

		VkBeaconArrayEntry e0 = edgeLight;
		e0.pos = current + widthDir * (width * 0.5);
		e0.col = edgeCol;
		list.push_back(e0);

		VkBeaconArrayEntry e1 = edgeLight;
		e1.pos = current - widthDir * (width * 0.5);
		e1.col = edgeCol;
		list.push_back(e1);

		VkBeaconArrayEntry c0 = centerLight;
		VkBeaconArrayEntry c1 = centerLight;
		c0.pos = current;
		c1.pos = current - space * 0.5;
		if (distanceBack < 305.0) {
			c0.col = kColRed;
			c1.col = kColRed;
		} else if (distanceBack > 305.0 && distanceBack < 914.0) {
			c0.col = kColWhite;
			c1.col = kColRed;
		} else {
			c0.col = kColWhite;
			c1.col = kColWhite;
		}
		list.push_back(c0);
		list.push_back(c1);

		current -= space;
	}

	// Touchdown zone lights
	space = dir * spacing;
	current = start + space * double(numLightsTouch);
	const VECTOR3 shift = (iCategory == 2) ? (widthDir * 17.0) : (widthDir * std::floor(width / 3.5));

	for (int k = 0; k < numLightsTouch; ++k) {
		VkBeaconArrayEntry base = centerLight;
		base.col = kColWhite;

		const VECTOR3 offsets[6] = {
			shift,
			shift - widthDir * 2.0,
			shift - widthDir * 4.0,
			-shift,
			-shift + widthDir * 2.0,
			-shift + widthDir * 4.0
		};
		for (const VECTOR3 &ofs : offsets) {
			base.pos = current + ofs;
			list.push_back(base);
		}
		current -= space;
	}

	// Threshold green lights
	space = widthDir * (width / double(numLightsEnd - 1));
	int thrCount = numLightsEnd;
	if (iCategory == 2) {
		current = start - space * (double(numLightsEnd - 1) * 0.5) - space * 3.0;
		thrCount = numLightsEnd + 6;
	} else {
		current = start - space * (double(numLightsEnd - 1) * 0.5);
	}
	for (int k = 0; k < thrCount; ++k) {
		VkBeaconArrayEntry e = endLight;
		e.pos = current;
		e.col = kColGreen;
		list.push_back(e);
		current += space;
	}

	if (iCategory == 2) {
		// Pre-touchdown barrettes (red side rows + white center)
		space = dir * spacing;
		current = start - space;
		for (int k = 0; k < 9; ++k) {
			const VECTOR3 barPos[11] = {
				shift,
				shift - widthDir * 2.0,
				shift - widthDir * 4.0,
				_V(0.0, 0.0, 0.0),
				widthDir,
				widthDir * 2.0,
				-widthDir,
				-widthDir * 2.0,
				-shift,
				-shift + widthDir * 2.0,
				-shift + widthDir * 4.0
			};
			for (int eIdx = 0; eIdx < 11; ++eIdx) {
				VkBeaconArrayEntry e = centerLight;
				e.col = (eIdx >= 3 && eIdx < 8) ? kColWhite : kColRed;
				e.pos = current + barPos[eIdx];
				list.push_back(e);
			}
			current -= space;
		}

		// Decision crossbar chevrons
		for (int k = 0; k < 8; ++k) {
			VkBeaconArrayEntry e = centerLight;
			e.col = kColWhite;
			e.pos = current + space * 5.0 + widthDir * double(3 + k);
			list.push_back(e);
			e.pos = current + space * 5.0 - widthDir * double(3 + k);
			list.push_back(e);
		}

		// Decision bar line
		VECTOR3 pos = current - shift;
		const int barCount = std::max(1, int(length(shift) / 2.0) * 2 + 3);
		const VECTOR3 barStep = (shift * 2.0) / double(barCount);
		for (int k = 0; k <= barCount; ++k) {
			VkBeaconArrayEntry e = centerLight;
			e.pos = pos;
			e.col = kColWhite;
			list.push_back(e);
			pos += barStep;
		}
	} else {
		// Pre-touchdown white barrettes
		space = dir * spacing;
		current = start - space;
		for (int k = 0; k < 10; ++k) {
			const VECTOR3 barPos[5] = {
				_V(0.0, 0.0, 0.0),
				widthDir,
				widthDir * 2.0,
				-widthDir,
				-widthDir * 2.0
			};
			for (const VECTOR3 &ofs : barPos) {
				VkBeaconArrayEntry e = centerLight;
				e.col = kColWhite;
				e.pos = current + ofs;
				list.push_back(e);
			}
			current -= space;
		}

		current += space;

		const int halfCount = std::max(1, int(length(shift) / 4.0));
		const VECTOR3 step = shift / double(halfCount * 2);

		VECTOR3 pos = current + step * 4.0;
		for (int k = 0; k <= halfCount; ++k) {
			VkBeaconArrayEntry e = centerLight;
			e.pos = pos;
			e.col = kColWhite;
			list.push_back(e);
			pos += step;
		}

		pos = current - step * 4.0;
		for (int k = 0; k <= halfCount; ++k) {
			VkBeaconArrayEntry e = centerLight;
			e.pos = pos;
			e.col = kColWhite;
			list.push_back(e);
			pos -= step;
		}
	}

	// Approach lights
	space = dir * spacing;
	current -= space;
	const int appCount = (iCategory == 2) ? numLightsApproach : 2;
	for (int k = 0; k < appCount; ++k) {
		const VECTOR3 appPos[5] = {
			_V(0.0, 0.0, 0.0),
			widthDir,
			widthDir * 2.0,
			-widthDir,
			-widthDir * 2.0
		};
		for (const VECTOR3 &ofs : appPos) {
			VkBeaconArrayEntry e = centerLight;
			e.col = kColWhite;
			e.pos = current + ofs;
			list.push_back(e);
		}
		current -= space;
	}

	// Sequential animated approach strobes
	if (iCategory == 1) {
		space = dir * 100.0;
		current -= space * 0.5;
		for (int k = 0; k < 5; ++k) {
			VkBeaconArrayEntry e = beaconLight;
			if (animate) {
				e.lon  = (1.0f - float(k) * 0.10f) - 0.10f;
				e.loff = 1.0f - float(k) * 0.10f;
			} else {
				e.lon  = 0.0f;
				e.loff = 0.0f;
			}
			e.col = kColWhite;
			e.pos = current;
			list.push_back(e);
			current -= space;
		}
	}

	// Snap to base horizontal plane & flip horizontal beam direction toward approaching pilot
	for (VkBeaconArrayEntry &e : list) {
		e.pos.y = 0.0;
		e.dir = _V(-e.dir.x, e.dir.y, -e.dir.z);
	}

	return std::make_unique<VkBeaconArray>(gc, list.data(), uint32_t(list.size()), vB);
}

std::unique_ptr<VkBeaconArray> VkRunwayLights::BuildPAPI(
	const VECTOR3 &start,
	const VECTOR3 &end,
	DWORD idx)
{
	const VECTOR3 dir = SafeUnit(end - start, _V(0.0, 0.0, 1.0));
	const VECTOR3 widthDir = SafeUnit(crossp(dir, _V(0.0, 1.0, 0.0)), _V(1.0, 0.0, 0.0));

	constexpr float lightSize = 4.0f;
	constexpr double upAngle = 7.5;
	constexpr double papiSeparation = 6.0;
	const float disp = papis[idx].disp * float(width);
	const float lightAngle = g_vkConfig ? float(g_vkConfig->RwyLightAngle) : 120.0f;
	const float brightness = g_vkConfig ? float(g_vkConfig->RwyBrightness) : 1.0f;

	VkBeaconArrayEntry papiLight{};
	papiLight.angle  = std::min(180.0f, lightAngle * 2.0f);
	papiLight.size   = 3.0f * lightSize;
	papiLight.lon    = 0.0f;
	papiLight.loff   = 1.0f;
	papiLight.bright = 4.0f * brightness;
	papiLight.fall   = 0.5f;
	papiLight.dir    = dir * std::cos(upAngle * RAD) + _V(0.0, 1.0, 0.0) * std::sin(upAngle * RAD);

	VkBeaconArrayEntry entryPAPI[4]{};
	for (int j = 0; j < 4; ++j) {
		entryPAPI[j] = papiLight;
		entryPAPI[j].dir = _V(-entryPAPI[j].dir.x, entryPAPI[j].dir.y, -entryPAPI[j].dir.z);
		entryPAPI[j].pos = start + dir * papis[idx].pos.z + widthDir * disp +
			widthDir * (double(j) * papiSeparation - papiSeparation * 1.5);
	}

	return std::make_unique<VkBeaconArray>(gc, entryPAPI, 4, nullptr);
}

std::unique_ptr<VkBeaconArray> VkRunwayLights::BuildVASI(
	const VECTOR3 &origStart,
	const VECTOR3 &origEnd,
	DWORD idx)
{
	constexpr float lightSize = 4.0f;
	constexpr double upAngle = 12.0;
	const DWORD e = vasis[idx].end;
	if (e >= 2)
		return nullptr;

	const VECTOR3 dir = SafeUnit(origEnd - origStart, _V(0.0, 0.0, 1.0));
	const VECTOR3 start = origStart + dir * td_disp;
	const VECTOR3 widthDir = SafeUnit(crossp(dir, _V(0.0, 1.0, 0.0)), _V(1.0, 0.0, 0.0));

	const float lightAngle = g_vkConfig ? float(g_vkConfig->RwyLightAngle) : 120.0f;
	const float brightness = g_vkConfig ? float(g_vkConfig->RwyBrightness) : 1.0f;

	VkBeaconArrayEntry vasiLight{};
	vasiLight.angle  = std::min(180.0f, lightAngle * 2.0f);
	vasiLight.size   = 1.5f * lightSize;
	vasiLight.lon    = 0.0f;
	vasiLight.loff   = 1.0f;
	vasiLight.bright = 3.0f * brightness;
	vasiLight.fall   = 0.1f;
	vasiLight.dir    = dir * std::cos(upAngle * RAD) + _V(0.0, 1.0, 0.0) * std::sin(upAngle * RAD);

	std::vector<VkBeaconArrayEntry> list;
	list.reserve(25);

	VECTOR3 current = start + dir * vasis[e].pos.z + widthDir * (width * 0.5 + 30.0);
	current.y = 0.0;

	for (int k = 0; k < 20; ++k) {
		VkBeaconArrayEntry b = vasiLight;
		b.col  = kColRed;
		b.size = 1.0f * lightSize;
		b.pos  = current + widthDir * (2.0 * double(k)) + _V(0.0, 1.0, 0.0);
		list.push_back(b);
	}

	current -= dir * vasis[e].pos.y;
	const double barElev = std::sin(vasis[e].pos.x * RAD) * vasis[e].pos.y;
	for (int k = 0; k < 5; ++k) {
		VkBeaconArrayEntry b = vasiLight;
		b.col = kColWhite;
		b.pos = current + widthDir * (2.0 * double(k)) + _V(0.0, 1.0 + barElev, 0.0);
		list.push_back(b);
	}

	const OBJHANDLE hPlanet = hObj ? oapiGetBasePlanet(hObj) : nullptr;
	const double psize = hPlanet ? oapiGetSize(hPlanet) : 6.371e6;
	for (VkBeaconArrayEntry &item : list) {
		item.dir = _V(-item.dir.x, item.dir.y, -item.dir.z);
		const double dst = length(item.pos);
		const double dif = std::sqrt(dst * dst + psize * psize) - psize;
		item.pos.y -= (dif - 0.2);
	}

	return std::make_unique<VkBeaconArray>(gc, list.data(), uint32_t(list.size()), nullptr);
}

void VkRunwayLights::SetPAPIColors(VkBeaconArray *pPAPI, const oapi::FMATRIX4 &mWorld, size_t idx)
{
	if (!pPAPI || idx >= nPAPI)
		return;

	VkBAVertex *pVrt = pPAPI->LockVertices();
	if (!pVrt)
		return;

	const oapi::FVECTOR3 vUp(mWorld.m21, mWorld.m22, mWorld.m23);
	const oapi::FVECTOR3 vRef(pVrt[0].x, pVrt[0].y, pVrt[0].z);
	oapi::FVECTOR3 vPos{};
	VkMatVectorMatrixMultiply(&vPos, &vRef, &mWorld);
	const float len = std::sqrtf(vPos.x * vPos.x + vPos.y * vPos.y + vPos.z * vPos.z);
	const oapi::FVECTOR3 vFront = (len > 1e-4f) ? (vPos / len) : oapi::FVECTOR3(0.0f, 0.0f, 1.0f);

	const float dotVal = std::clamp(VkVecDot(vFront, vUp), -1.0f, 1.0f);
	const float slope = float(-std::asinf(dotVal) * DEG);
	const VECTOR3 P = papis[idx].pos;

	const uint32_t c0 = (slope < float(P.x - P.y * 1.0)) ? kColRed : kColWhite;
	const uint32_t c1 = (slope < float(P.x - P.y * 0.5)) ? kColRed : kColWhite;
	const uint32_t c2 = (slope < float(P.x + P.y * 0.0)) ? kColRed : kColWhite;
	const uint32_t c3 = (slope < float(P.x + P.y * 0.5)) ? kColRed : kColWhite;

	if (papis[idx].disp < 0.0f) {
		pVrt[0].col = c0;
		pVrt[1].col = c1;
		pVrt[2].col = c2;
		pVrt[3].col = c3;
	} else {
		pVrt[3].col = c0;
		pVrt[2].col = c1;
		pVrt[1].col = c2;
		pVrt[0].col = c3;
	}

	pPAPI->UnlockVertices();
}

void VkRunwayLights::Update(VkVPlanet *vP)
{
	if (beacons1)
		beacons1->Update(50, vP);
	if (beacons2)
		beacons2->Update(50, vP);
}

void VkRunwayLights::Render(
	VkCommandBuffer cmd,
	const oapi::FMATRIX4 &mWorld,
	bool night,
	const oapi::FVECTOR3 &transmission)
{
	if (!scene)
		return;

	currentTime = float(std::fmod(1.7 * oapiGetSimTime(), 1.0));
	if (currentTime < 0.0f)
		currentTime += 1.0f;
	if (g_vkConfig && g_vkConfig->RwyLightAnimate == 0)
		currentTime = 0.5f;

	const VECTOR3 dir = SafeUnit(end2 - end1, _V(0.0, 0.0, 1.0));
	const VECTOR3 camDir = scene->GetCameraGDir();

	// Transform runway local direction by world rotation
	const double gx = dir.x * double(mWorld.m11) + dir.y * double(mWorld.m21) + dir.z * double(mWorld.m31);
	const double gy = dir.x * double(mWorld.m12) + dir.y * double(mWorld.m22) + dir.z * double(mWorld.m32);
	const double gz = dir.x * double(mWorld.m13) + dir.y * double(mWorld.m23) + dir.z * double(mWorld.m33);

	const bool useEnd1 = (camDir.x * gx + camDir.y * gy + camDir.z * gz) > 0.0;
	const DWORD activeEnd = useEnd1 ? 0u : 1u;
	if (!useEnd1 && bSingleEnded)
		return;

	VkBeaconArray *activeBeacons = useEnd1 ? beacons1.get() : beacons2.get();
	if (night && activeBeacons)
		activeBeacons->Render(cmd, scene, mWorld, currentTime, transmission);

	for (DWORD i = 0; i < nVASI; ++i) {
		if (vasis[i].beacons && vasis[i].end == activeEnd)
			vasis[i].beacons->Render(cmd, scene, mWorld, 0.5f, transmission);
	}

	for (DWORD i = 0; i < nPAPI; ++i) {
		if (papis[i].beacons && papis[i].end == activeEnd) {
			SetPAPIColors(papis[i].beacons.get(), mWorld, i);
			papis[i].beacons->Render(cmd, scene, mWorld, 0.5f, transmission);
		}
	}
}

void VkRunwayLights::CreateRunwayLights(
	oapi::VulkanClient *gclient,
	const VkVBase *base,
	const VkScene *scn,
	const char *filename,
	std::vector<std::unique_ptr<VkRunwayLights>> &out)
{
	out.clear();
	if (!filename || !filename[0])
		return;

	std::ifstream ifs(filename);
	if (!ifs.is_open()) {
		VkLogErr("VkRunwayLights: could not open base config %s", filename);
		return;
	}

	std::string raw;
	while (std::getline(ifs, raw)) {
		const std::string line = TrimConfigLine(raw);
		if (line.compare(0, 12, "RUNWAYLIGHTS") != 0)
			continue;

		auto rwy = std::make_unique<VkRunwayLights>(gclient, base, scn);
		while (std::getline(ifs, raw)) {
			const std::string sub = TrimConfigLine(raw);
			if (sub.empty())
				continue;
			if (sub.compare(0, 3, "END") == 0 && (sub.size() == 3 || std::isspace(static_cast<unsigned char>(sub[3]))))
				break;

			VECTOR3 vec{};
			double val = 0.0;
			if (sub.compare(0, 4, "END1") == 0) {
				if (std::sscanf(sub.c_str(), "END1 %lf %lf %lf", &vec.x, &vec.y, &vec.z) == 3)
					rwy->SetEnd1(vec);
			} else if (sub.compare(0, 4, "END2") == 0) {
				if (std::sscanf(sub.c_str(), "END2 %lf %lf %lf", &vec.x, &vec.y, &vec.z) == 3)
					rwy->SetEnd2(vec);
			} else if (sub.compare(0, 5, "WIDTH") == 0) {
				if (std::sscanf(sub.c_str(), "WIDTH %lf", &val) == 1)
					rwy->SetWidth(val);
			} else if (sub.compare(0, 8, "TD_DISP ") == 0) {
				if (std::sscanf(sub.c_str(), "TD_DISP %lf", &val) == 1)
					rwy->SetTouchZoneDisplacement(val);
			} else if (sub.compare(0, 8, "TD_DISP2") == 0) {
				if (std::sscanf(sub.c_str(), "TD_DISP2 %lf", &val) == 1)
					rwy->SetTouchZoneDisplacement2(val);
			} else if (sub.compare(0, 9, "TD_LENGTH") == 0) {
				if (std::sscanf(sub.c_str(), "TD_LENGTH %lf", &val) == 1)
					rwy->SetTouchZoneLength(val);
			} else if (sub.compare(0, 13, "DECISION_DIST") == 0) {
				if (std::sscanf(sub.c_str(), "DECISION_DIST %lf", &val) == 1)
					rwy->SetDecisionDist(val);
			} else if (sub.compare(0, 14, "APPROACH_START") == 0) {
				if (std::sscanf(sub.c_str(), "APPROACH_START %lf", &val) == 1)
					rwy->SetApproachStart(val);
			} else if (sub.compare(0, 4, "PAPI") == 0) {
				unsigned long u = 0, q = 0;
				const int n = std::sscanf(sub.c_str(), "PAPI %lf %lf %lf %lu %lu", &vec.x, &vec.y, &vec.z, &u, &q);
				if (n == 3) {
					rwy->AddPAPI(vec,  1.0f, 0);
					rwy->AddPAPI(vec, -1.0f, 0);
					rwy->AddPAPI(vec,  1.0f, 1);
					rwy->AddPAPI(vec, -1.0f, 1);
				} else if (n == 4) {
					if (!u)    { rwy->AddPAPI(vec,  0.0f, 0); rwy->AddPAPI(vec,  0.0f, 1); }
					if (u & 1) { rwy->AddPAPI(vec,  1.0f, 0); rwy->AddPAPI(vec,  1.0f, 1); }
					if (u & 2) { rwy->AddPAPI(vec, -1.0f, 0); rwy->AddPAPI(vec, -1.0f, 1); }
				} else if (n == 5) {
					if (!u)    rwy->AddPAPI(vec,  0.0f, DWORD(q));
					if (u & 1) rwy->AddPAPI(vec,  1.0f, DWORD(q));
					if (u & 2) rwy->AddPAPI(vec, -1.0f, DWORD(q));
				} else {
					VkLogErr("RUNWAYLIGHTS: Invalid parameter count in PAPI entry in (%s)", filename);
				}
			} else if (sub.compare(0, 4, "VASI") == 0) {
				unsigned long endIdx = 0;
				const int n = std::sscanf(sub.c_str(), "VASI %lf %lf %lf %lu", &vec.x, &vec.y, &vec.z, &endIdx);
				if (n == 3) {
					rwy->AddVASI(vec, 0);
					rwy->AddVASI(vec, 1);
				} else if (n == 4) {
					rwy->AddVASI(vec, DWORD(endIdx));
				}
			} else if (sub.compare(0, 11, "SINGLEENDED") == 0) {
				rwy->SetSingleEnded(true);
			} else if (sub.compare(0, 8, "CATEGORY") == 0) {
				int cat = 0;
				if (std::sscanf(sub.c_str(), "CATEGORY %d", &cat) == 1)
					rwy->SetCategory(std::clamp(cat, 0, 3));
			}
		}

		rwy->Init();
		out.push_back(std::move(rwy));
	}
}

VkTaxiLights::VkTaxiLights(oapi::VulkanClient *gclient, OBJHANDLE handle, const VkScene *scn)
	: gc(gclient)
	, scene(scn)
	, hObj(handle)
{
}

void VkTaxiLights::Init()
{
	if (count <= 0)
		return;

	const VECTOR3 direction = end2 - end1;
	const double len = length(direction);
	const VECTOR3 dir = (len > 1e-8) ? (direction / len) : _V(0.0, 0.0, 1.0);

	std::vector<VkBeaconArrayEntry> entries(static_cast<size_t>(count));
	VkBeaconArrayEntry taxiLight{};
	taxiLight.angle  = 360.0f;
	taxiLight.size   = float(9.0 * size);
	taxiLight.lon    = 0.0f;
	taxiLight.loff   = 1.0f;
	taxiLight.bright = 5.0f;
	taxiLight.fall   = 0.5f;
	taxiLight.dir    = _V(0.0, 1.0, 0.0);
	taxiLight.col    = PackRGBColor(color);

	const VECTOR3 space = (count > 1) ? (dir * (len / double(count - 1))) : _V(0.0, 0.0, 0.0);
	VECTOR3 current = end1;

	for (int i = 0; i < count; ++i) {
		entries[static_cast<size_t>(i)] = taxiLight;
		entries[static_cast<size_t>(i)].pos = current;
		current += space;
	}

	beacons = std::make_unique<VkBeaconArray>(gc, entries.data(), uint32_t(entries.size()), nullptr);
}

void VkTaxiLights::Render(
	VkCommandBuffer cmd,
	const oapi::FMATRIX4 &mWorld,
	bool night,
	const oapi::FVECTOR3 &transmission)
{
	if (night && beacons && scene)
		beacons->Render(cmd, scene, mWorld, 0.5f, transmission);
}

void VkTaxiLights::CreateTaxiLights(
	oapi::VulkanClient *gclient,
	OBJHANDLE base,
	const VkScene *scn,
	const char *filename,
	std::vector<std::unique_ptr<VkTaxiLights>> &out)
{
	out.clear();
	if (!filename || !filename[0])
		return;

	std::ifstream ifs(filename);
	if (!ifs.is_open()) {
		VkLogErr("VkTaxiLights: could not open base config %s", filename);
		return;
	}

	std::string raw;
	while (std::getline(ifs, raw)) {
		const std::string line = TrimConfigLine(raw);
		if (line.compare(0, 11, "BEACONARRAY") != 0)
			continue;

		auto taxi = std::make_unique<VkTaxiLights>(gclient, base, scn);
		while (std::getline(ifs, raw)) {
			const std::string sub = TrimConfigLine(raw);
			if (sub.empty())
				continue;
			if (sub.compare(0, 3, "END") == 0 && (sub.size() == 3 || std::isspace(static_cast<unsigned char>(sub[3]))))
				break;

			VECTOR3 vec{};
			double dval = 0.0;
			int ival = 0;
			if (sub.compare(0, 4, "END1") == 0) {
				if (std::sscanf(sub.c_str(), "END1 %lf %lf %lf", &vec.x, &vec.y, &vec.z) == 3)
					taxi->SetEnd1(vec);
			} else if (sub.compare(0, 4, "END2") == 0) {
				if (std::sscanf(sub.c_str(), "END2 %lf %lf %lf", &vec.x, &vec.y, &vec.z) == 3)
					taxi->SetEnd2(vec);
			} else if (sub.compare(0, 3, "COL") == 0) {
				if (std::sscanf(sub.c_str(), "COL %lf %lf %lf", &vec.x, &vec.y, &vec.z) == 3)
					taxi->SetColor(vec);
			} else if (sub.compare(0, 4, "SIZE") == 0) {
				if (std::sscanf(sub.c_str(), "SIZE %lf", &dval) == 1)
					taxi->SetSize(dval);
			} else if (sub.compare(0, 5, "COUNT") == 0) {
				if (std::sscanf(sub.c_str(), "COUNT %d", &ival) == 1)
					taxi->SetCount(ival);
			}
		}

		taxi->Init();
		out.push_back(std::move(taxi));
	}
}
