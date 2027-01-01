// ==============================================================
// VkTileMgr2.h
// Quadtree planetary tile manager infrastructure (Vulkan 1.3)
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKTILEMGR2_H
#define __VKCLIENT_VKTILEMGR2_H

#include "Orbitersdk.h"
#include "VkAPI.h"
#include "VkMath.h"
#include "VkSpherePatch.h"
#include "VkQTree.h"
#include "VkZTreeMgr.h"
#include <condition_variable>
#include <cstdint>
#include <deque>
#include <memory>
#include <mutex>
#include <string>
#include <thread>
#include <vector>

class VkScene;
class VkSurfNative;
class VkTile;
class VkTileManager2Base;
class VkVPlanet;
class VkPad;

namespace oapi {
class VulkanClient;
}

#define VK_MAXQUEUE2 32

#define TILE_VALID  0x0001
#define TILE_ACTIVE 0x0002

#define TILE_FILERES 256
#define TILE_ELEVSTRIDE (TILE_FILERES + 3)

#pragma pack(push, 1)
struct ELEVFILEHEADER {
	char id[4];            // 'E','L','E',1
	int hdrsize;           // Expected: 100
	int dtype;             // 0=flat, 8=uint8, -8=int8, 16=uint16, -16=int16
	int xgrd, ygrd;        // Expected: 259 x 259
	int xpad, ypad;        // Expected: 1, 1
	double scale;          // Data scaling factor
	double offset;         // Data offset (elev = raw * scale + offset)
	double latmin, latmax; // Latitude range [rad]
	double lngmin, lngmax; // Longitude range [rad]
	double emin, emax, emean; // Min, max, mean elevation [m]
};
#pragma pack(pop)
static_assert(sizeof(ELEVFILEHEADER) == 100, "ELEVFILEHEADER must be 100 bytes");

struct TEXCRDRANGE2 {
	float tumin = 0.0f;
	float tumax = 1.0f;
	float tvmin = 0.0f;
	float tvmax = 1.0f;
};

union TILEBOUNDS {
	VECTOR4 vec;
	struct {
		double minlng;
		double maxlat;
		double maxlng;
		double minlat;
	};
};

namespace eVkElevMode {
constexpr int DontCare = 0x0;
constexpr int Elevated = 0x1;
constexpr int Spherical = 0x2;
constexpr int ForcedElevated = 0x3;
}

struct VkPlanetRenderPrm {
	int maxlvl = 19;
	double horizon_excess = 0.0;
	double horizon_minrad = 1.0;
	double cloudalt = 0.0;
	double cloudrot = 0.0;
	double cloudmicro = 0.0;
	bool bCloudBrighten = false;
	bool bCloudShadow = false;
	double shadowalpha = 0.7;
	bool bAddBkg = false;
	int tilever = 2;
};

/**
 * \brief Base quadtree tile holding CPU-staged textures/geometry and Vulkan GPU handles.
 */
class VkTile {
	friend class VkTileManager2Base;
	template <class TileType> friend class VkTileManager2;
	friend class VkTileLoader;

public:
	enum TileState {
		Invalid   = 0x0000,
		InQueue   = 0x0004,                            ///< Queued for asynchronous CPU load
		Loading   = 0x0008,                            ///< Worker thread executing LoadCpu()
		CpuReady  = 0x0010,                            ///< CPU staging finished, awaiting main-thread UploadGpu()
		Inactive  = 0x0020 | TILE_VALID,               ///< GPU upload finished, cached in quadtree
		Active    = 0x0040 | TILE_VALID | TILE_ACTIVE, ///< Subdivided into child tiles
		Invisible = 0x0080 | TILE_VALID | TILE_ACTIVE, ///< Outside camera view cone or frustum
		ForRender = 0x0100 | TILE_VALID | TILE_ACTIVE  ///< Leaf tile scheduled for rendering
	};

	VkTile(VkTileManager2Base *mgr, int lvl, int ilat, int ilng);
	virtual ~VkTile();

	VkTile(const VkTile &) = delete;
	VkTile &operator=(const VkTile &) = delete;

	TileState State() const { return state; }
	int Level() const { return lvl; }
	void GetIndex(int *lng, int *lat) const { if (lng) *lng = ilng; if (lat) *lat = ilat; }
	bool HasOwnTex() const { return owntex; }
	VkSurfNative *Tex() const { return tex; }
	const oapi::FMATRIX4 &WorldMatrixF() const { return mWorld; }
	const MATRIX4 &WorldMatrixD() const { return dmWorld; }

	virtual bool PreDelete();
	bool InView(const MATRIX4 &transform) const;
	VECTOR3 Centre() const;
	void Extents(double *latmin, double *latmax, double *lngmin, double *lngmax) const;
	bool IsPointInTile(double lng, double lat) const;

	float GetBoundingSphereRad() const { return mesh ? mesh->bsRad : 0.0f; }
	oapi::FVECTOR3 GetBoundingSpherePos() const { return mesh ? mesh->bsCnt : oapi::FVECTOR3(0.0f, 0.0f, 0.0f); }
	const TEXCRDRANGE2 *GetTexRange() const { return &texrange; }

	virtual void Render(VkCommandBuffer cmd) { (void)cmd; }
	virtual void RenderLabels(VkPad *skp, oapi::Font **labelfont, int *fontidx) { (void)skp; (void)labelfont; (void)fontidx; }
	virtual void EnableLabels(bool enable) { (void)enable; }
	virtual void MatchEdges() {}
	virtual bool IsElevated() const { return false; }

protected:
	virtual VkTile *GetParent() const = 0;

	/// Pure CPU background load step (no Vulkan/VMA calls permitted).
	virtual void LoadCpu() = 0;

	/// Main-thread GPU resource upload before BeginScenePass().
	virtual void UploadGpu(oapi::VulkanClient &gc, VkCommandBuffer cmd) = 0;

	virtual void StepIn() {}

	static bool ReadTextureFileBytes(const char *fullpath, std::vector<uint8_t> &outBytes);
	VkSurfNative *CreateTextureFromBytes(
		oapi::VulkanClient &gc,
		const std::vector<uint8_t> &ddsBytes,
		const char *debugName,
		DWORD surfFlags = 0);
	void ReleaseTileSurface(VkSurfNative *&surf);

	bool GetParentSubTexRange(TEXCRDRANGE2 *subrange) const;
	bool GetParentOverlayRange(TEXCRDRANGE2 *subrange) const;
	bool GetParentMicroTexRange(TEXCRDRANGE2 *subrange) const;
	static oapi::FVECTOR4 SubRangeToVec4(const TEXCRDRANGE2 *subrange);

	std::unique_ptr<VkTileMesh> CreateMesh_quadpatch(
		int grdlat,
		int grdlng,
		const float *elev = nullptr,
		double elev_scale = 1.0,
		double globelev = 0.0,
		const TEXCRDRANGE2 *range = nullptr,
		bool shift_origin = false,
		VECTOR3 *shift = nullptr,
		double bb_excess = 0.0);

	std::unique_ptr<VkTileMesh> CreateMesh_hemisphere(
		int grd,
		const float *elev = nullptr,
		double globelev = 0.0);

	virtual int GetElevationMode() const { return 0; }
	virtual double GetMaxElev() const { return 0.0; }
	virtual void SetEdgeFlags(bool lngedge, bool latedge) { (void)lngedge; (void)latedge; }

	VkTileManager2Base *mgr = nullptr;
	int lvl = 0;
	int ilat = 0;
	int ilng = 0;
	int lngnbr_lvl = 0;
	int latnbr_lvl = 0;
	int dianbr_lvl = 0;

	float width = 0.0f;
	float height = 0.0f;
	float tgtscale = 1.0f;

	TEXCRDRANGE2 texrange{};
	TEXCRDRANGE2 microrange{};
	TEXCRDRANGE2 overlayrange{};
	TILEBOUNDS bnd{};
	VECTOR3 cnt{ 0.0, 0.0, 0.0 };

	MATRIX4 dmWorld = identity4();
	oapi::FMATRIX4 mWorld = VkMatIdentity();

	std::unique_ptr<VkTileMesh> mesh;
	VkSurfNative *tex = nullptr;
	VkSurfNative *overlay = nullptr;

	double last_used = 0.0;
	TileState state = Invalid;
	bool edgeok = false;
	bool owntex = true;
	bool ownoverlay = false;
	bool bMipmaps = false;
	int imicrolvl = 14;
};

/**
 * \brief Background CPU loader thread paired with a main-thread GPU upload queue.
 */
class VkTileLoader {
public:
	explicit VkTileLoader(oapi::VulkanClient *gclient);
	~VkTileLoader();

	VkTileLoader(const VkTileLoader &) = delete;
	VkTileLoader &operator=(const VkTileLoader &) = delete;

	void ShutDown();

	bool LoadTileAsync(VkTile *tile);
	bool PreDeleteTile(VkTile *tile);
	void Unqueue(VkTileManager2Base *mgr);
	void WaitUntilIdle(VkTileManager2Base *mgr);

	uint32_t FlushUploads(VkTileManager2Base *mgr, VkCommandBuffer cmd, uint32_t maxUploads = 8);
	size_t PendingCount() const;
	size_t UploadQueueCount() const;

private:
	void WorkerThreadProc();

	oapi::VulkanClient *gc = nullptr;
	int loadFrequency = 50;

	mutable std::mutex mtx;
	std::condition_variable cv;
	std::condition_variable workerDoneCv;
	std::deque<VkTile *> pendingQueue;
	std::deque<VkTile *> uploadQueue;
	VkTile *activeWorkerTile = nullptr;
	bool stopRequested = false;
	std::thread workerThread;
};

/**
 * \brief Non-templated base class managing planetary quadtree tiles and render state.
 */
class VkTileManager2Base {
	friend class VkTile;
	template <class TileType> friend class VkTileManager2;
	friend class VkTileLoader;

public:
	struct ConfigPrm {
		int elevInterpol = 2;
		bool bSpecular = false;
		bool bLights = false;
		bool bCloudShadow = false;
		double lightfac = 0.5;
		DWORD tileLoadFlags = 3;
	};

	struct RenderPrm {
		MATRIX4 dwmat = identity4();
		MATRIX4 dwmat_tmp = identity4();
		MATRIX4 dviewproj = identity4();
		MATRIX3 grot{};
		VECTOR3 cpos{ 0.0, 0.0, 0.0 };
		VECTOR3 cdir{ 0.0, 0.0, 1.0 };
		VECTOR3 sdir{ 0.0, 0.0, 1.0 };
		double cdist = 1.0;
		double viewap = 0.0;
		double scale = 1.0;
		const VkPlanetRenderPrm *rprm = nullptr;
	};

	static void GlobalInit(oapi::VulkanClient *gclient);
	static void GlobalExit();
	static VkTileLoader *GetLoader() { return loader.get(); }

	VkTileManager2Base(
		oapi::VulkanClient *gclient,
		OBJHANDLE hPlanet,
		const VkScene *scene,
		double objSize,
		int maxres,
		int gridres,
		VkVPlanet *vp = nullptr);
	virtual ~VkTileManager2Base();

	VkTileManager2Base(const VkTileManager2Base &) = delete;
	VkTileManager2Base &operator=(const VkTileManager2Base &) = delete;

	void SetRenderPrm(MATRIX4 &dwmat, double prerot, bool use_zbuf, const VkPlanetRenderPrm &rprm);
	uint32_t FlushUploads(VkCommandBuffer cmd, uint32_t maxUploads = 8);

	virtual void Prepare(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm) = 0;
	virtual void Render(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm) = 0;
	virtual double GetPreRotation(const VkPlanetRenderPrm &rprm) const { (void)rprm; return 0.0; }

	oapi::VulkanClient *GetClient() const { return gc; }
	const VkScene *GetScene() const { return scn; }
	OBJHANDLE Cbody() const { return obj; }
	double CbodySize() const { return obj_size; }
	int GridRes() const { return gridRes; }
	int MaxRes() const { return maxlvl; }
	const std::string &CbodyName() const { return cbodyName; }
	const std::string &DataDir() const { return dataDir; }
	const RenderPrm &GetRenderPrm() const { return prm; }
	static const ConfigPrm &GetConfigPrm() { return cprm; }
	VkVPlanet *GetPlanetVisual() const { return vplanet; }
	VkZTreeMgr *ZTreeManager(int i) const { return (i >= 0 && i < 6) ? treeMgr[i].get() : nullptr; }

	void SetElevMode(int mode) { elevMode = mode; }
	int GetElevMode() const { return elevMode; }
	int GetPrevElevCount() const { return prevstat.Elev; }
	int GetPrevSpheCount() const { return prevstat.Sphe; }
	int TilesAllocatedCount() const { return tilesLoaded; }

protected:
	MATRIX4 WorldMatrix(const VkTile *tile);
	MATRIX4 WorldMatrix(int ilng, int nlng, int ilat, int nlat);

	static oapi::VulkanClient *s_gc;
	static std::unique_ptr<VkTileLoader> loader;
	static ConfigPrm cprm;

	oapi::VulkanClient *gc = nullptr;
	OBJHANDLE obj = nullptr;
	const VkScene *scn = nullptr;
	VkVPlanet *vplanet = nullptr;

	std::string cbodyName;
	std::string dataDir;

	double obj_size = 1.0;
	double resolutionScale = 1.0;
	int maxlvl = 19;
	int gridRes = 64;
	int elevMode = 0; // 0=normal, 1=forced elevated
	int elevModeLvl = 0;
	int tilesLoaded = 0;

	bool bFreeze = false;
	bool bFreezeRenderAll = false;

	RenderPrm prm{};
	std::unique_ptr<VkZTreeMgr> treeMgr[6];

	struct RenderStats {
		int Elev = 0;
		int Sphe = 0;
	} elvstat{}, prevstat{};
};

template <class TileType>
class VkTileManager2 : public VkTileManager2Base {
public:
	VkTileManager2(
		oapi::VulkanClient *gclient,
		OBJHANDLE hPlanet,
		const VkScene *scene,
		double objSize,
		int maxres,
		int gridres,
		VkVPlanet *vp = nullptr);
	~VkTileManager2() override;

	void InitRootTiles();
	void ShutdownManager();
	void Unload(int lvl);
	TileType *GlobalTile(int lvl) const;
	VkTile *SearchTile(double lng, double lat, int maxlvl_lim, bool bOwntex) const;

	void SetRenderPrm(MATRIX4 &dwmat, double prerot, bool use_zbuf, const VkPlanetRenderPrm &rprm);
	void Prepare(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm) override;
	void Render(VkCommandBuffer cmd, MATRIX4 &dwmat, bool use_zbuf, const VkPlanetRenderPrm &rprm) override;
	void RenderLabels(VkPad *skp, oapi::Font **labelfont, int *fontidx);
	virtual void CreateLabels();
	virtual void DeleteLabels();
	void SetSubtreeLabels(QuadTreeNode<TileType> *node, bool activate);
	int Coverage(double latmin, double latmax, double lngmin, double lngmax, int maxlvl_lim, const TileType **tbuf, int nt) const;

protected:
	QuadTreeNode<TileType> *FindNode(int lvl, int ilat, int ilng) const;
	VkTile *SearchTileSub(QuadTreeNode<TileType> *node, double lng, double lat, int maxlvl_lim, bool bOwntex) const;
	void ProcessNode(QuadTreeNode<TileType> *node);
	void MatchEdgesNode(QuadTreeNode<TileType> *node);
	void RenderNode(VkCommandBuffer cmd, QuadTreeNode<TileType> *node);
	void RenderNodeLabels(QuadTreeNode<TileType> *node, VkPad *skp, oapi::Font **labelfont, int *fontidx);
	QuadTreeNode<TileType> *LoadChildNode(QuadTreeNode<TileType> *node, int idx);
	void LoadTileSync(TileType *tile);
	void CheckCoverage(const QuadTreeNode<TileType> *node, double latmin, double latmax, double lngmin, double lngmax, int maxlvl_lim, const TileType **tbuf, int nt, int *nfound) const;

	QuadTreeNode<TileType> *tiletree[2] = { nullptr, nullptr };
	TileType *globtile[3] = { nullptr, nullptr, nullptr };
};

#endif // !__VKCLIENT_VKTILEMGR2_H
