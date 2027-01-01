// ==============================================================
// VkTileLabel.h
// Quadtree planetary surface label loader and 2D overlay renderer
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKTILELABEL_H
#define __VKCLIENT_VKTILELABEL_H

#include "Orbitersdk.h"
#include <memory>
#include <string>
#include <vector>

class VkPad;
class VkSurfTile;

/**
 * \brief Manages surface feature labels (.lab / ZTreeMgr::LAYER_LABEL) for a quadtree surface tile.
 *
 * Raw label definitions are loaded at archive level (tile level + 4) on each tile as a shared cache,
 * then extracted 5 quadtree levels deeper (or from GlobalTile for tile levels 2..4) with terrain
 * elevation applied for 3D projection onto the 2D Sketchpad overlay.
 */
class VkTileLabel {
public:
	static std::unique_ptr<VkTileLabel> Create(VkSurfTile *stile);

	explicit VkTileLabel(VkSurfTile *stile);
	~VkTileLabel() = default;

	VkTileLabel(const VkTileLabel &) = delete;
	VkTileLabel &operator=(const VkTileLabel &) = delete;

	void Render(VkPad *skp, oapi::Font **labelfont, int *fontidx);
	bool IsEmpty() const { return sourceLabels.empty() && renderLabels.empty(); }

private:
	struct LabelItem {
		double lat = 0.0;
		double lng = 0.0;
		double alt = 0.0;
		VECTOR3 pos{ 0.0, 0.0, 0.0 };
		char labelType = 0;
		std::wstring text;
	};

	bool Read();
	bool ExtractAncestorData(const VkTileLabel *ancestor);
	double Elevation(double lat, double lng) const;

	VkSurfTile *tile = nullptr;
	std::vector<LabelItem> sourceLabels;
	std::vector<LabelItem> renderLabels;
};

#endif // !__VKCLIENT_VKTILELABEL_H
