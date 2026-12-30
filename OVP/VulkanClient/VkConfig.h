// ==============================================================
// VkConfig.h
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKCONFIG_H
#define __VKCLIENT_VKCONFIG_H

namespace oapi { class GraphicsClient; }

class VkConfig {
public:
	VkConfig();
	~VkConfig() = default;

	void Reset();
	bool ReadParams(const char *cfgFile = "VulkanClient.cfg");
	bool WriteParams(const char *cfgFile = "VulkanClient.cfg") const;
	void SyncFromCore(const oapi::GraphicsClient *gc);

	int Anisotropy;            ///< Anisotropic filtering factor (1..16)
	int SceneMSAA;             ///< Scene MSAA sample count (1=off, 2, 4, 8)
	int bFlats;                ///< Enable planetary .flt terrain flattening (0/1)
	int ValidationLayers;      ///< Enable VK_LAYER_KHRONOS_validation when present (0/1)
	int EnableLimiter;         ///< Software frame-rate limiter toggle (0/1)
	double FrameRate;          ///< Target frame-rate limit [Hz]
	int DebugLvl;              ///< Log verbosity (0..4)

	int PlanetPreloadMode;     ///< 0=on demand, 1=preload
	int PlanetLoadFrequency;   ///< Background tile loader frequency [Hz]
	int PlanetTileLoadFlags;   ///< 0x1=cache dir, 0x2=archive, 0x3=both
	int TileMipmaps;           ///< Surface tile mipmap mode (0..2)
	int TextureMips;           ///< Auto-generate tile texture mipmaps (0/1)
	double LODBias;            ///< Planetary quadtree terrain resolution bias (-2..+2)
	int MeshRes;               ///< Tile patch mesh resolution preset (0=32, 1=64)
	int MaxTiles;              ///< Dynamic tile cache cap preset (0=600, 1=1200, 2=2400)
	int MicroMode;             ///< Surface micro-textures toggle (0/1)
	int MicroFilter;           ///< Micro-texture filter preset (0..5)
	int BlendMode;             ///< Micro-texture blend mode (0=soft, 1=normal, 2=hard)
	int MicroBias;             ///< Micro-texture mipmap LOD bias (0..10)
	int CloudMicro;            ///< Cloud layer micro-textures toggle (0/1)
	int bCloudNormals;         ///< Cloud layer normal/bump shading toggle (0/1)
	double SunAngle;           ///< Sun elevation threshold for night lights [deg]
	double BumpAmp;            ///< Terrain normal/bump amplitude multiplier
	float PlanetGlow;          ///< Planetary glow/halo intensity multiplier
	int NearClipPlane;         ///< Dynamic near clip plane adjustment (0/1)
	double VCNearPlane;        ///< Virtual cockpit near clip distance [m]
	int SketchpadFont;         ///< Sketchpad font quality preset (0..3)
	int ShaderCacheUse;        ///< Persist VkPipelineCache under Cache/VulkanClient (0/1)
	int PreLBaseVis;           ///< Pre-load base visuals when planet loads (0/1)
	int RwyLightAnimate;       ///< Animate runway approach strobe beacons (0/1)
	double RwyLightAngle;      ///< Omni runway light cone angle [deg]
	double RwyBrightness;      ///< Runway light brightness multiplier
	int bShowBaseColliders;    ///< Render base structure collision wireframe meshes (0/1)
};

extern VkConfig *g_vkConfig;

#endif // !__VKCLIENT_VKCONFIG_H
