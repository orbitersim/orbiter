// ==============================================================
// VulkanClient.h
// Main oapi::GraphicsClient implementation for OpenOrbiter Vulkan 1.3
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VULKANCLIENT_H
#define __VKCLIENT_VULKANCLIENT_H

#include "Orbitersdk.h"
#include "GraphicsAPI.h"
#include "VkAPI.h"
#include <memory>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <vector>

class VideoTab;
class VkContext;
class VkSwapchain;
class VkBlitPipeline;
class VkPadPipeline;
class VkPanel2D;
class VkSurfNative;
class VkScene;
class VkMeshMgr;

extern uint32_t g_currentFrame;


namespace oapi {

/**
 * \brief Native Vulkan 1.3 rendering client plugin (`oapi::GraphicsClient`) for OpenOrbiter.
 */
class VulkanClient : public GraphicsClient {
public:
	explicit VulkanClient(HINSTANCE hInstance);
	~VulkanClient() override;

	bool clbkInitialise() override;
	void clbkRefreshVideoData() override;
	INT_PTR LaunchpadVideoWndProc(HWND hWnd, UINT uMsg, WPARAM wParam, LPARAM lParam) override;

	bool clbkFullscreenMode() const override;
	void clbkGetViewportSize(DWORD *width, DWORD *height) const override;
	bool clbkGetRenderParam(DWORD prm, DWORD *value) const override;

	void clbkImGuiInit() override;
	void clbkImGuiShutdown() override;
	void clbkImGuiNewFrame() override;
	void clbkImGuiRenderDrawData() override;
	uint64_t clbkImGuiSurfaceTexture(SURFHANDLE surf) override;

	// STUB (Phase 5): Extended client interface query
	void *clbkGetExtendedInterface(const char *name) override;

	// Surface & texture management (Unit 1.1)
	SURFHANDLE clbkLoadTexture(const char *fname, DWORD flags = 0) override;
	SURFHANDLE clbkLoadSurface(const char *fname, DWORD attrib, bool bPath = false) override;
	void clbkReleaseTexture(SURFHANDLE hTex) override;
	SURFHANDLE clbkCreateSurfaceEx(DWORD w, DWORD h, DWORD attrib) override;
	SURFHANDLE clbkCreateSurface(DWORD w, DWORD h, SURFHANDLE hTemplate = NULL) override;
	SURFHANDLE clbkCreateSurface(HBITMAP hBmp) override;
	SURFHANDLE clbkCreateTexture(DWORD w, DWORD h) override;
	void clbkIncrSurfaceRef(SURFHANDLE surf) override;
	bool clbkReleaseSurface(SURFHANDLE surf) override;
	bool clbkGetSurfaceSize(SURFHANDLE surf, DWORD *w, DWORD *h) override;
	bool clbkSetSurfaceColourKey(SURFHANDLE surf, DWORD ckey) override;
	DWORD clbkGetDeviceColour(BYTE r, BYTE g, BYTE b) override;
	bool clbkCopyBitmap(SURFHANDLE pdds, HBITMAP hbm, int x, int y, int dx, int dy) override;
	bool clbkSaveSurfaceToImage(SURFHANDLE surf, const char *fname, ImageFileFormat fmt, float quality = 0.7f) override;

	// Surface blitting, filling & Win32 GDI bridge (Unit 1.2)
	bool clbkBlt(SURFHANDLE tgt, DWORD tgtx, DWORD tgty, SURFHANDLE src, DWORD flag = 0) const override;
	bool clbkBlt(SURFHANDLE tgt, DWORD tgtx, DWORD tgty, SURFHANDLE src, DWORD srcx, DWORD srcy, DWORD w, DWORD h, DWORD flag = 0) const override;
	bool clbkScaleBlt(SURFHANDLE tgt, DWORD tgtx, DWORD tgty, DWORD tgtw, DWORD tgth, SURFHANDLE src, DWORD srcx, DWORD srcy, DWORD srcw, DWORD srch, DWORD flag = 0) const override;
	int clbkBeginBltGroup(SURFHANDLE tgt) override;
	int clbkEndBltGroup() override;
	bool clbkFillSurface(SURFHANDLE surf, DWORD col) const override;
	bool clbkFillSurface(SURFHANDLE surf, DWORD tgtx, DWORD tgty, DWORD w, DWORD h, DWORD col) const override;
	HDC clbkGetSurfaceDC(SURFHANDLE surf) override;
	void clbkReleaseSurfaceDC(SURFHANDLE surf, HDC hDC) override;

	Sketchpad *clbkGetSketchpad(SURFHANDLE surf) override;
	void clbkReleaseSketchpad(Sketchpad *sp) override;
	Font *clbkCreateFont(int height, bool prop, const char *face, FontStyle style = FontStyle::FONT_NORMAL, int orientation = 0) const override;
	Font *clbkCreateFontEx(int height, char *face, int width = 0, int weight = 400, FontStyle style = FontStyle::FONT_NORMAL, float spacing = 0.0f) const override;
	void clbkReleaseFont(Font *font) const override;
	Pen *clbkCreatePen(int style, int width, DWORD col) const override;
	void clbkReleasePen(Pen *pen) const override;
	Brush *clbkCreateBrush(DWORD col) const override;
	void clbkReleaseBrush(Brush *brush) const override;
	void clbkRender2DPanel(SURFHANDLE *hSurf, MESHHANDLE hMesh, MATRIX3 *T, bool additive = false) override;
	void clbkRender2DPanel(SURFHANDLE *hSurf, MESHHANDLE hMesh, MATRIX3 *T, float alpha, bool additive = false) override;

	// STUB (Phase 4): Particle and exhaust stream placeholders
	ParticleStream *clbkCreateParticleStream(PARTICLESTREAMSPEC *pss) override;
	ParticleStream *clbkCreateExhaustStream(PARTICLESTREAMSPEC *pss, OBJHANDLE hVessel, const double *lvl, const VECTOR3 *ref, const VECTOR3 *dir) override;
	ParticleStream *clbkCreateExhaustStream(PARTICLESTREAMSPEC *pss, OBJHANDLE hVessel, const double *lvl, const VECTOR3 &ref, const VECTOR3 &dir) override;
	ParticleStream *clbkCreateReentryStream(PARTICLESTREAMSPEC *pss, OBJHANDLE hVessel) override;

	bool IsValidSurface(const VkSurfNative *surf) const {
		if (surfaceCatalog.count(const_cast<VkSurfNative *>(surf)) != 0) return true;
		assert(false); return false;
	}

	bool IsValidFont(const Font *font) const { return fontCatalog.count(const_cast<Font *>(font)) != 0; }

	// Device mesh lifecycle & property callbacks (Unit 2.3)
	void clbkStoreMeshPersistent(MESHHANDLE hMesh, const char *fname) override;
	bool clbkSetMeshTexture(DEVMESHHANDLE hMesh, DWORD texidx, SURFHANDLE surf) override;
	int clbkSetMeshMaterial(DEVMESHHANDLE hMesh, DWORD matidx, const MATERIAL *mat) override;
	int clbkSetMeshMaterialEx(DEVMESHHANDLE hMesh, DWORD matidx, MatProp mat, const oapi::FVECTOR4 *in) override;
	int clbkMeshMaterial(DEVMESHHANDLE hMesh, DWORD matidx, MATERIAL *mat) override;
	int clbkMeshMaterialEx(DEVMESHHANDLE hMesh, DWORD matidx, MatProp mat, oapi::FVECTOR4 *out) override;
	bool clbkSetMeshProperty(DEVMESHHANDLE hMesh, DWORD property, DWORD value) override;
	MESHHANDLE clbkGetMesh(VISHANDLE vis, UINT idx) override;
	int clbkEditMeshGroup(DEVMESHHANDLE hMesh, DWORD grpidx, GROUPEDITSPEC *ges) override;
	int clbkGetMeshGroup(DEVMESHHANDLE hMesh, DWORD grpidx, GROUPREQUESTSPEC *grs) override;

	DEVMESHHANDLE GetDevMesh(MESHHANDLE hMesh);
	bool CanDeferBufferRetire() const { return deferBufferRetire; }
	void RetireBuffer(VkBuffer buffer, VmaAllocation alloc);
	void RegisterSurface(VkSurfNative *surf);
	void RetireSurface(VkSurfNative *surf);
	uint64_t GetFrameCounter() const { return frameCounter; }

protected:
	bool clbkUseLaunchpadVideoTab() const override { return true; }

	HWND clbkCreateRenderWindow() override;
	void clbkPostCreation() override;
	void clbkCloseSession(bool fastclose) override;
	void clbkDestroyRenderWindow(bool fastclose) override;
	void clbkSetSplashScreen(const char *fname, DWORD textCol) override;

	void clbkBeginFrame() override;
	void clbkUpdate(bool running) override;
	void clbkRenderScene() override;
	void clbkEndFrame() override;
	bool clbkDisplayFrame() override;
	void clbkNewVessel(OBJHANDLE hVessel) override;
	void clbkDeleteVessel(OBJHANDLE hVessel) override;
	int clbkVisEvent(OBJHANDLE hObj, VISHANDLE vis, DWORD msg, DWORD_PTR context) override;
	void clbkOptionChanged(DWORD cat, DWORD item) override;

public:
	VkContext *GetContext() const { return ctx.get(); }
	VkSwapchain *GetSwapchain() const { return swapchain.get(); }
	VkPadPipeline *GetPadPipeline() const { return skpPipeline.get(); }
	VkScene *GetScene() const { return scene.get(); }
	VkMeshMgr *GetMeshManager() const { return meshMgr.get(); }

protected:
private:
	struct RetiredSurface {
		VkSurfNative *surf = nullptr;
		uint64_t retireFrame = 0;
	};
	struct RetiredBuffer {
		VkBuffer buffer = VK_NULL_HANDLE;
		VmaAllocation alloc = VK_NULL_HANDLE;
		uint64_t retireFrame = 0;
	};

	void UpdateViewportSize(HWND hWnd);
	void RenderSplashScreen(HWND hWnd);
	bool CreateImGuiPlaceholderTexture();
	void DestroyImGuiPlaceholderTexture();
	void ReclaimRetiredSurfaces();
	void DestroyAllBuffers();
	void DestroyAllSurfaces();
	void DestroyAllDrawingTools();
#ifdef VKCLIENT_SKETCHPAD_TEST
	void SketchPadTest();
#endif

	std::unique_ptr<VideoTab> vtab;
	std::unique_ptr<VkContext> ctx;                                  ///< Per-session Vulkan device (null outside a session)
	std::unique_ptr<VkSwapchain> swapchain;                          ///< Per-session swapchain and scene target
	std::unique_ptr<VkBlitPipeline> blitter;                         ///< Per-session 2D textured/color-keyed blit pipeline
	std::unique_ptr<VkPadPipeline> skpPipeline;                      ///< Per-session 2D Sketchpad pipeline and pad pool
	std::unique_ptr<VkPanel2D> panel2d;                              ///< Per-session 2D panel, MFD & HUD mesh renderer
	std::unique_ptr<VkMeshMgr> meshMgr;                              ///< Per-session persistent device mesh template cache
	std::unique_ptr<VkScene> scene;                                  ///< Per-session 3D scene coordinator, camera & visuals
	SURFHANDLE defaultPanelTex = nullptr;                            ///< Null.dds fallback texture for inactive MFD slots
	Font *defaultFont = nullptr;                                     ///< Default fixed font for Sketchpad initialization
	std::unordered_set<VkSurfNative *> surfaceCatalog;               ///< All live VkSurfNative instances in the session
	std::vector<RetiredSurface> retiredSurfaces;                     ///< Deferred destruction queue keeping GPU-referenced surfaces alive across in-flight frames
	std::vector<RetiredBuffer> retiredBuffers;                       ///< Deferred destruction queue for retired mesh vertex/index buffers
	bool deferBufferRetire = false;                                  ///< True while device/swapchain are active outside shutdown
	std::unordered_map<std::string, VkSurfNative *> sharedTextures;  ///< Shared/managed texture cache keyed by relative path
	mutable std::unordered_set<Font *> fontCatalog;                  ///< All live VkPadFont instances (not tied to a session)
	mutable std::unordered_set<Pen *> penCatalog;                    ///< All live VkPadPen instances
	mutable std::unordered_set<Brush *> brushCatalog;                ///< All live VkPadBrush instances
	std::vector<std::unique_ptr<ParticleStream>> stubParticleStreams; // STUB (Phase 4): Vessel exhaust stream placeholders
	uint64_t frameCounter = 0;                                       ///< Monotonic count of acquired swapchain frames in this session
	HWND renderWnd = nullptr;                                        ///< Active Win32 render window handle
	SURFHANDLE bltGroupTgt = RENDERTGT_NONE;                         ///< Current target set by clbkBeginBltGroup
	std::string customSplashPath;                                    ///< Optional scenario splash image path
	DWORD customSplashCol = 0xA06060;                                ///< Optional scenario splash text color (COLORREF)
	DWORD viewW = 1280;                                              ///< Active render viewport width [px]
	DWORD viewH = 720;                                               ///< Active render viewport height [px]
	bool bFullscreen = false;                                        ///< Always false: full screen is a borderless window, never exclusive

	bool imguiInitialized = false;                                   ///< True while ImGui_ImplVulkan backend is active
	bool imguiFrameRendered = false;                                 ///< True when clbkImGuiRenderDrawData ran this frame
	VkFormat imguiMainFormat = VK_FORMAT_B8G8R8A8_UNORM;             ///< Color attachment format for main viewport dynamic rendering
	VkFormat imguiViewportFormat = VK_FORMAT_B8G8R8A8_UNORM;         ///< Color attachment format for secondary viewports
	VkImage imguiPlaceholderImage = VK_NULL_HANDLE;                  ///< 1x1 fallback texture when a null/invalid SURFHANDLE is queried
	VmaAllocation imguiPlaceholderAlloc = VK_NULL_HANDLE;
	VkImageView imguiPlaceholderView = VK_NULL_HANDLE;
	VkSampler imguiPlaceholderSampler = VK_NULL_HANDLE;
	VkDescriptorSet imguiPlaceholderDescSet = VK_NULL_HANDLE;
};

} // namespace oapi

#endif // !__VKCLIENT_VULKANCLIENT_H
