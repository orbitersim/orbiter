// ==============================================================
// VkVertex.h
// Shared 3D vertex formats for VulkanClient
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKVERTEX_H
#define __VKCLIENT_VKVERTEX_H

#include <cstdint>

struct VkVertexXYZ {
	float x, y, z;
};

struct VkVertexXYZC {
	float x, y, z;
	uint32_t col; // 0xAARRGGBB -> little-endian [B,G,R,A] (VK_FORMAT_B8G8R8A8_UNORM)
};

struct VkVertexXYZTex {
	float x, y, z;
	float tu, tv;
};

struct VkVertex2Tex {
	float x, y, z;
	float nx, ny, nz;
	float tu0, tv0;
	float tu1, tv1;
};

// Planetary quadtree surface/cloud tile vertex (36 bytes)
struct VkVertexTile {
	float x, y, z;
	float nx, ny, nz;
	float tu0, tv0;
	float elev;
};

// Normal-mapped mesh vertex matching D3D9 NMVERTEX (44 bytes)
struct VkNMVERTEX {
	float x, y, z;
	float nx, ny, nz;
	float tx, ty, tz;
	float tu, tv, h;	//triangle winding handiness in 'h' 1.0 regular or -1.0 in mirrored cases
};

// Shadow volume mesh vertex matching D3D9 SMVERTEX (24 bytes)
struct VkSMVERTEX {
	float x, y, z;
	float nx, ny, nz;
};

// Runway / taxiway directional beacon vertex (52 bytes)
struct VkBAVertex {
	float x, y, z;     ///< Local beacon position [m]
	float dx, dy, dz;  ///< Emission direction in local coordinates
	float size;        ///< Reference pixel/world size scale
	float angle;       ///< cos(halfConeDeg * RAD * 0.5)
	float on;          ///< Strobe phase start [0..1], < 0 for continuous
	float off;         ///< Strobe phase end [0..1]
	float bright;      ///< Brightness multiplier
	float falloff;     ///< Cone angular falloff exponent
	uint32_t col;      ///< Packed ARGB color (0xAARRGGBB -> BGRA8 UNORM)
};
static_assert(sizeof(VkBAVertex) == 52, "VkBAVertex must be 52 bytes");

#endif // !__VKCLIENT_VKVERTEX_H
