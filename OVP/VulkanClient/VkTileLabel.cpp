// ==============================================================
// VkTileLabel.cpp
// Quadtree planetary surface label loader and 2D overlay renderer
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkTileLabel.h"
#include "VkPad.h"
#include "VkScene.h"
#include "VkSurfMgr2.h"
#include "VulkanClient.h"
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <limits>
#include <string_view>

namespace {

constexpr int kLvlShift = 5;
constexpr size_t kMaxVisibleLabelLines = 6;
constexpr double kPi = 3.14159265358979323846;
constexpr double kPi2 = kPi * 2.0;
constexpr double kDegToRad = kPi / 180.0;

bool IsHorizontalSpace(char c)
{
	return c == ' ' || c == '\t';
}

std::string_view SkipHorizontalSpace(std::string_view sv)
{
	size_t i = 0;
	while (i < sv.size() && IsHorizontalSpace(sv[i]))
		++i;
	return sv.substr(i);
}

std::string_view NextToken(std::string_view &sv)
{
	sv = SkipHorizontalSpace(sv);
	size_t i = 0;
	while (i < sv.size() && !IsHorizontalSpace(sv[i]))
		++i;
	const std::string_view tok = sv.substr(0, i);
	sv = sv.substr(i);
	return tok;
}

bool ParseDoubleToken(std::string_view tok, double &outVal)
{
	if (tok.empty())
		return false;
	std::string tmp(tok);
	char *endPtr = nullptr;
	const double val = std::strtod(tmp.c_str(), &endPtr);
	if (endPtr == tmp.c_str() || !std::isfinite(val))
		return false;
	outVal = val;
	return true;
}

std::wstring Utf8ToWide(std::string_view text)
{
	if (text.empty())
		return {};
	const int req = MultiByteToWideChar(CP_UTF8, 0, text.data(), int(text.size()), nullptr, 0);
	if (req <= 0)
		return {};
	std::wstring out(size_t(req), L'\0');
	MultiByteToWideChar(CP_UTF8, 0, text.data(), int(text.size()), out.data(), req);
	return out;
}

void DrawMultiLineLabel(VkPad *skp, int x, int y, const std::wstring &text)
{
	if (!skp || text.empty())
		return;

	std::vector<std::wstring_view> lines;
	size_t start = 0;
	while (start <= text.size()) {
		const size_t nl = text.find(L'\n', start);
		if (nl == std::wstring::npos) {
			lines.emplace_back(text.data() + start, text.size() - start);
			break;
		}
		lines.emplace_back(text.data() + start, nl - start);
		start = nl + 1;
	}

	if (lines.empty())
		return;

	const int lineH = std::max(1, int(skp->GetLineHeight()));
	if (lines.size() <= kMaxVisibleLabelLines) {
		for (size_t i = 0; i < lines.size(); ++i) {
			const std::wstring_view line = lines[i];
			if (!line.empty())
				skp->TextW(x, y, const_cast<LPWSTR>(line.data()), int(line.size()));
			y += lineH;
		}
		return;
	}

	const size_t offset = size_t(std::max(0.0, oapiGetSysTime())) % lines.size();
	for (size_t i = 0; i < kMaxVisibleLabelLines; ++i) {
		const std::wstring_view line = lines[(offset + i) % lines.size()];
		if (!line.empty())
			skp->TextW(x, y, const_cast<LPWSTR>(line.data()), int(line.size()));
		y += lineH;
	}
}

void DrawMarkerShape(VkPad *skp, char markerId, int x, int y, int scale)
{
	switch (markerId) {
	case 'O':
		skp->Ellipse(x - scale, y - scale, x + scale + 1, y + scale + 1);
		break;
	case 'D':
		skp->MoveTo(x, y - scale);
		skp->LineTo(x + scale, y + scale);
		skp->LineTo(x - scale, y + scale);
		skp->LineTo(x, y - scale);
		break;
	case 'N':
		skp->MoveTo(x, y + scale);
		skp->LineTo(x + scale, y - scale);
		skp->LineTo(x - scale, y - scale);
		skp->LineTo(x, y + scale);
		break;
	case 'S':
	default:
		skp->Rectangle(x - scale, y - scale, x + scale + 1, y + scale + 1);
		break;
	}
}

} // namespace

std::unique_ptr<VkTileLabel> VkTileLabel::Create(VkSurfTile *stile)
{
	if (!stile || !stile->SurfMgr())
		return nullptr;

	auto lbl = std::make_unique<VkTileLabel>(stile);
	lbl->Read();

	const int lvl = stile->Level();
	if (lvl >= kLvlShift) {
		if (QuadTreeNode<VkSurfTile> *node = stile->GetNode()) {
			if (QuadTreeNode<VkSurfTile> *ancNode = node->Ancestor(kLvlShift)) {
				if (VkSurfTile *ancTile = ancNode->Entry()) {
					if (!ancTile->Label() && !ancTile->LabelsChecked())
						ancTile->EnableLabels(true);
					if (const VkTileLabel *ancLbl = ancTile->Label())
						lbl->ExtractAncestorData(ancLbl);
				}
			}
		}
	} else if (lvl >= 2) {
		if (VkSurfTile *globTile = stile->SurfMgr()->GlobalTile(lvl - kLvlShift)) {
			if (!globTile->Label() && !globTile->LabelsChecked())
				globTile->EnableLabels(true);
			if (const VkTileLabel *globLbl = globTile->Label())
				lbl->ExtractAncestorData(globLbl);
		}
	}

	if (lbl->IsEmpty())
		return nullptr;

	return lbl;
}

VkTileLabel::VkTileLabel(VkSurfTile *stile)
	: tile(stile)
{
}

bool VkTileLabel::Read()
{
	sourceLabels.clear();
	if (!tile || !tile->SurfMgr())
		return false;

	int ilng = 0, ilat = 0;
	tile->GetIndex(&ilng, &ilat);

	std::vector<uint8_t> rawBytes;
	if (!tile->SurfMgr()->ReadLabelBytes(tile->Level() + 4, ilat, ilng, rawBytes) || rawBytes.empty())
		return false;

	const std::string_view content(reinterpret_cast<const char *>(rawBytes.data()), rawBytes.size());
	size_t cursor = 0;
	while (cursor < content.size()) {
		size_t lineEnd = content.find('\n', cursor);
		if (lineEnd == std::string_view::npos)
			lineEnd = content.size();

		std::string_view line = content.substr(cursor, lineEnd - cursor);
		cursor = lineEnd + 1;

		while (!line.empty() && (line.back() == '\r' || IsHorizontalSpace(line.back())))
			line.remove_suffix(1);

		const std::string_view typeTok = NextToken(line);
		const std::string_view latTok = NextToken(line);
		const std::string_view lngTok = NextToken(line);
		const std::string_view altTok = NextToken(line);
		line = SkipHorizontalSpace(line);

		if (typeTok.empty() || latTok.empty() || lngTok.empty() || altTok.empty() || line.empty())
			continue;

		double latDeg = 0.0;
		double lngDeg = 0.0;
		if (!ParseDoubleToken(latTok, latDeg) || !ParseDoubleToken(lngTok, lngDeg))
			continue;

		const double lat = latDeg * kDegToRad;
		double lng = lngDeg * kDegToRad;
		while (lng < -kPi)
			lng += kPi2;
		while (lng >= kPi)
			lng -= kPi2;

		double alt = std::numeric_limits<double>::quiet_NaN();
		if (altTok.size() != 3 || _strnicmp(altTok.data(), "NaN", 3) != 0)
			ParseDoubleToken(altTok, alt);

		const std::wstring wname = Utf8ToWide(line);
		if (wname.empty())
			continue;

		const char labelType = typeTok[0];
		bool merged = false;
		for (auto it = sourceLabels.rbegin(); it != sourceLabels.rend(); ++it) {
			if (it->labelType == labelType &&
			    std::fabs(it->lat - lat) < 1e-10 &&
			    std::fabs(it->lng - lng) < 1e-10)
			{
				it->text.push_back(L'\n');
				it->text.append(wname);
				merged = true;
				break;
			}
		}

		if (!merged) {
			LabelItem item;
			item.lat = lat;
			item.lng = lng;
			item.alt = alt;
			item.labelType = labelType;
			item.text = wname;
			sourceLabels.push_back(std::move(item));
		}
	}

	return !sourceLabels.empty();
}

bool VkTileLabel::ExtractAncestorData(const VkTileLabel *ancestor)
{
	if (!ancestor || ancestor->sourceLabels.empty() || !tile || !tile->SurfMgr())
		return false;

	const VkSurfManager2 *smgr = tile->SurfMgr();
	const OBJHANDLE hPlanet = smgr->Cbody();
	if (!hPlanet)
		return false;

	const double planetRad = oapiGetSize(hPlanet);
	double latmin = 0.0, latmax = 0.0, lngmin = 0.0, lngmax = 0.0;
	tile->Extents(&latmin, &latmax, &lngmin, &lngmax);

	int ilng = 0, ilat = 0;
	tile->GetIndex(&ilng, &ilat);
	const int lvl = tile->Level();
	const int nlng = (lvl >= 0) ? (2 << lvl) : 1;

	for (const LabelItem &src : ancestor->sourceLabels) {
		const bool latIn = (src.lat >= latmin) && (src.lat < latmax || (ilat == 0 && src.lat <= latmax));
		const bool lngIn = (src.lng >= lngmin) && (src.lng < lngmax || (ilng == nlng - 1 && src.lng <= lngmax));
		if (!latIn || !lngIn)
			continue;

		LabelItem dst = src;
		if (std::isnan(dst.alt))
			dst.alt = Elevation(dst.lat, dst.lng);
		oapiEquToLocal(hPlanet, dst.lng, dst.lat, planetRad + dst.alt, &dst.pos);
		renderLabels.push_back(std::move(dst));
	}

	return !renderLabels.empty();
}

double VkTileLabel::Elevation(double lat, double lng) const
{
	if (!tile)
		return 0.0;
	double elev = 0.0;
	const int rc = tile->GetElevation(lng, lat, &elev, nullptr, nullptr, true, true);
	return (rc == 1) ? elev : 0.0;
}

void VkTileLabel::Render(VkPad *skp, oapi::Font **labelfont, int *fontidx)
{
	if (!skp || renderLabels.empty() || !tile || !tile->SurfMgr())
		return;

	const VkSurfManager2 *smgr = tile->SurfMgr();
	const VkScene *scn = smgr->GetScene();
	oapi::VulkanClient *gc = smgr->GetClient();
	const OBJHANDLE hPlanet = smgr->Cbody();
	if (!scn || !gc || !hPlanet)
		return;

	if (scn->GetCameraProxyBody() != hPlanet)
		return;

	const oapi::GraphicsClient::LABELTYPE *lspec = nullptr;
	const DWORD nlspec = gc->GetSurfaceMarkerLegend(hPlanet, &lspec);
	if (nlspec == 0 || !lspec)
		return;

	MATRIX3 Rpl{};
	VECTOR3 Ppl{};
	oapiGetRotationMatrix(hPlanet, &Rpl);
	oapiGetGlobalPos(hPlanet, &Ppl);
	const VECTOR3 campos = tmul(Rpl, scn->GetCameraGPos() - Ppl);

	skp->SetBrush(nullptr);
	skp->SetTextAlign(oapi::Sketchpad::LEFT, oapi::Sketchpad::TOP);

	const int lvlClamp = std::min(tile->Level(), 12);

	for (const LabelItem &lbl : renderLabels) {
		const oapi::GraphicsClient::LABELTYPE *spec = nullptr;
		for (DWORD k = 0; k < nlspec; ++k) {
			if (lspec[k].labelId == lbl.labelType) {
				spec = &lspec[k];
				break;
			}
		}
		if (!spec || !spec->active)
			continue;

		const VECTOR3 rel = campos - lbl.pos;
		if (dotp(lbl.pos, rel) < 0.0)
			continue;

		const VECTOR3 camlabelpos = mul(Rpl, rel);
		int x = 0;
		int y = 0;
		if (!scn->CameraDirection2Viewport(camlabelpos, x, y))
			continue;

		const double dist = std::max(1.0, length(camlabelpos));
		int size = int(1e4 / dist * double(13 - lvlClamp));
		size = std::clamp(size, 0, 3);

		if (labelfont && labelfont[size] && (!fontidx || *fontidx != size)) {
			skp->SetFont(labelfont[size]);
			if (fontidx)
				*fontidx = size;
		}

		skp->SetTextColor(spec->col);
		const int scale = 4 + size;
		DrawMarkerShape(skp, spec->markerId, x, y, scale);
		DrawMultiLineLabel(skp, x + scale + 2, y - scale - 1, lbl.text);
	}
}
