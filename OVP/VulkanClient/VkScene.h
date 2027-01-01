// ==============================================================
// VkScene.h
// 3D scene coordinator, camera stack and visual management
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKSCENE_H
#define __VKCLIENT_VKSCENE_H

#include "VkAPI.h"
#include "VkMath.h"
#include "VkVObject.h"
#include "VkSpherePatch.h"
#include <list>
#include <memory>
#include <stack>
#include <vector>

namespace oapi {
class VulkanClient;
}
class VkSwapchain;
class VkCelSphere;
class VkMeshRenderer;
class VkPlanetRenderer;
class slmBuffer;

namespace oapi {
class Font;
class Sketchpad;
}

#define RENDERPASS_UNKNOWN      0x0000
#define RENDERPASS_MAINSCENE    0x0001
#define RENDERPASS_ENVCAM       0x0002
#define RENDERPASS_CUSTOMCAM    0x0003
#define RENDERPASS_SHADOWMAP    0x0004
#define RENDERPASS_PICKSCENE    0x0005
#define RENDERPASS_SKETCHPAD    0x0006
#define RENDERPASS_MAINOVERLAY  0x0007
#define RENDERPASS_NORMAL_DEPTH 0x0008

using namespace oapi;

struct VkSun {
	oapi::FVECTOR4 Color{ 1.0f, 1.0f, 1.0f, 1.0f };
	oapi::FVECTOR3 Dir{ 0.0f, 0.0f, 1.0f };
	float Ambient = 0.0f;
	float Transmission = 1.0f;
	float Inscatter = 0.0f;
};



struct PerSceneUBO {
	FMATRIX4 mViewProj;				// View projection matrix for main scene
	FVECTOR4 sunColor;				// rgb = scaled sun color, w = sun.Transmission
	FVECTOR3 camPos;				// geocentric camera position (ecliptic frame)
	FVECTOR3 sunDir;				// xyz = sun->scene normalized direction
	FVECTOR3 atmColor; 				// Planet glow color
	float	 ambient;				// Ambient light level
	float	 proxySize;				// Planet glow param.
	float	 invProxySize;			// Planet glow param.
	float	 glowConst;				// Planet glow intensity
	VkBool32 bCockpit;				// Camera in virtual cockpit mode
	VkBool32 _padding[3];
};

static_assert(sizeof(PerSceneUBO) == 160, "VkMeshDrawPC must match std140 layout");



/**
 * \brief Represents a 3D world view with camera frustum stack, visual lifecycle,
 * and per-frame scene rendering coordination.
 */
class VkScene {
public:
	struct VOBJREC {
		VkVObject *vobj = nullptr;
		int type = 0;
		float apprad = 0.0f;
		VOBJREC *prev = nullptr;
		VOBJREC *next = nullptr;
	};

	struct _emitters {
		const class VkVVessel *vessel;
		const LightEmitter *emit;
		FVECTOR3 pos;
		FVECTOR3 dir;
		float effectivity;
	};

	struct FRUSTUM {
		float znear = 1.0f;
		float zfar = 1e6f;
	};

	struct CAMERA {
		float aperture = 0.5f;
		float aspect = 1.333333f;
		float nearplane = 1.0f;
		float farplane = 1e6f;
		float apsq = 0.5f;
		float vh = 1.0f, vw = 1.0f, vhf = 1.414f, vwf = 1.414f;

		VECTOR3 pos{ 0.0, 0.0, 0.0 };
		VECTOR3 relpos{ 0.0, 0.0, 0.0 };
		VECTOR3 dir{ 0.0, 0.0, 1.0 };

		oapi::FVECTOR3 x{ 1.0f, 0.0f, 0.0f };
		oapi::FVECTOR3 y{ 0.0f, 1.0f, 0.0f };
		oapi::FVECTOR3 z{ 0.0f, 0.0f, 1.0f };
		oapi::FVECTOR3 upos{ 0.0f, 1.0f, 0.0f };

		oapi::FMATRIX4 mView = VkMatIdentity();
		oapi::FMATRIX4 mProj = VkMatIdentity();
		oapi::FMATRIX4 mProjView = VkMatIdentity();
		oapi::FMATRIX4 mProjViewInf = VkMatIdentity();

		OBJHANDLE hTarget = nullptr;
		OBJHANDLE hObj_proxy = nullptr;
		VkVObject *vProxy = nullptr;
		double alt_proxy = 0.0;

		OBJHANDLE hNear = nullptr;
		VkVObject *vNear = nullptr;
		double alt_near = 0.0;

		OBJHANDLE hGravRef = nullptr;
		VkVObject *vGravRef = nullptr;

		double elev = 0.0;
		double lng = 0.0;
		double lat = 0.0;

		DWORD viewportW = 0;
		DWORD viewportH = 0;
	};

	VkScene(oapi::VulkanClient *client, DWORD w, DWORD h);
	~VkScene();

	void Initialise();
	void OnOptionChanged(int cat, int item);
	void SetViewportSize(DWORD w, DWORD h);

	void Update();
	void RenderMainScene(VkSwapchain &swapchain);
	void RenderOverlay();
	void InitializeSceneUBO(VkSwapchain &swap, bool bViewOnly = false);

	oapi::VulkanClient *GetClient() const { return gc; }
	VkCelSphere *GetCelSphere() const { return celSphere.get(); }
	VkMeshRenderer *GetMeshRenderer() const { return meshRenderer.get(); }
	VkPlanetRenderer *GetPlanetRenderer() const { return planetRenderer.get(); }

	void NewVessel(OBJHANDLE hVessel);
	void DeleteVessel(OBJHANDLE hVessel);
	void CheckVisual(OBJHANDLE hObj);

	VkVObject *GetVisObject(OBJHANDLE hObj) const;
	const std::list<VkVObject *> &GetRenderList() const { return RenderList; }

	bool UpdateCameraFromOrbiter(DWORD dwPass);
	bool SetupInternalCamera(oapi::FMATRIX4 *mView, VECTOR3 *pos, double apr, double asp);
	void SetCameraAperture(float ap, float as);
	void SetCameraFrustumLimits(double nearlimit, double farlimit);
	void PushCamera();
	void PopCamera();
	oapi::FMATRIX4 PushCameraFrustumLimits(float nearlimit, float farlimit);
	oapi::FMATRIX4 PopCameraFrustumLimits();

	void BeginPass(DWORD dwPass);
	void PopPass();
	DWORD GetRenderPass() const;
	DWORD GetRenderFlags() const { return dwRenderFlags; }

	bool IsVisibleInCamera(const oapi::FVECTOR3 *pCnt, float radius) const;
	bool WorldToScreenSpace(const VECTOR3 &wpos, oapi::IVECTOR2 *pt, const oapi::FMATRIX4 *pVP = nullptr, float clip = 1.0f) const;
	bool WorldToScreenSpace2(const VECTOR3 &wpos, oapi::FVECTOR2 *pt, const oapi::FMATRIX4 *pVP = nullptr, float clip = 1.0f) const;
	bool CameraDirection2Viewport(const VECTOR3 &dir, int &x, int &y) const;

	double GetTanAp() const { return std::tan(Camera.aperture); }
	float GetCameraAspect() const { return Camera.aspect; }
	float GetCameraFarPlane() const { return Camera.farplane; }
	float GetCameraNearPlane() const { return Camera.nearplane; }
	float GetCameraAperture() const { return Camera.aperture; }
	VECTOR3 GetCameraGPos() const { return Camera.pos; }
	VECTOR3 GetCameraGDir() const { return Camera.dir; }
	OBJHANDLE GetCameraProxyBody() const { return Camera.hObj_proxy; }
	VkVObject *GetCameraProxyVisual() const { return Camera.vProxy; }
	double GetCameraAltitude() const { return Camera.alt_proxy; }
	OBJHANDLE GetCameraNearBody() const { return Camera.hNear; }
	VkVObject *GetCameraNearVisual() const { return Camera.vNear; }
	double GetCameraNearAltitude() const { return Camera.alt_near; }
	double GetCameraElevation() const { return Camera.elev; }
	void GetCameraLngLat(double *lng, double *lat) const;

	const oapi::FMATRIX4 *GetViewMatrix() const { return &Camera.mView; }
	const oapi::FMATRIX4 *GetProjectionMatrix() const { return &Camera.mProj; }
	const oapi::FMATRIX4 *GetProjectionViewMatrix() const { return &Camera.mProjView; }
	const oapi::FMATRIX4 *GetProjectionViewInfMatrix() const { return &Camera.mProjViewInf; }
	const oapi::FVECTOR3 *GetCameraX() const { return &Camera.x; }
	const oapi::FVECTOR3 *GetCameraY() const { return &Camera.y; }
	const oapi::FVECTOR3 *GetCameraZ() const { return &Camera.z; }
	const CAMERA *GetCamera() const { return &Camera; }

	OBJHANDLE GetSun() const { return hSun; }
	const VkSun *GetSunLight() const { return &sunLight; }
	VECTOR3 GetSkyColour() const { return sky_color; }
	DWORD GetViewW() const { return viewW; }
	DWORD GetViewH() const { return viewH; }
	//DWORD GetFrameId() const { return g_currentFrame; }

	void ClearLocalLights();
	void ActivateLocalLights(class VkVVessel *vv, bool bInterior);
	void ProcessLocalLights();

private:
	double GetObjectAppRad(OBJHANDLE hObj) const;
	double GetObjectAppRad2(OBJHANDLE hObj) const;
	VOBJREC *FindVisual(OBJHANDLE hObj) const;
	VOBJREC *AddVisualRec(OBJHANDLE hObj);
	void DelVisualRec(VOBJREC *pv);
	void DeleteAllVisuals();

	VECTOR3 ComputeSkyColour() const;
	float ComputeNearClipPlane();
	bool UpdateCamVis();
	void RenderObjectMarker(oapi::Sketchpad *pSkp, const VECTOR3 &gpos, const std::string &label1, const std::string &label2, int mode, int scale) const;

	oapi::VulkanClient *gc = nullptr;
	DWORD viewW = 0;
	DWORD viewH = 0;
	DWORD iVCheck = 0;
	OBJHANDLE hSun = nullptr;
	uint32_t nLights = 8;

	VOBJREC *vobjFirst = nullptr;
	VOBJREC *vobjLast = nullptr;

	std::vector<_emitters> emitList;
	std::vector<VkLight> LocalLights;
	std::list<VkVObject *> RenderList;
	std::vector<VkVObject *> planetList;
	std::stack<CAMERA> CameraStack;
	std::stack<FRUSTUM> FrustumStack;
	std::stack<DWORD> PassStack;

	PerSceneUBO ubo;
	CAMERA Camera{};
	DWORD dwRenderFlags = 0xFFFFFFFFu;
	VkSun sunLight{};
	VECTOR3 sky_color{ 0.0, 0.0, 0.0 };
	double bglvl = 0.0;
	DWORD bg_rgba = 0xFF000000;
	std::unique_ptr<VkCelSphere> celSphere;
	std::unique_ptr<VkMeshRenderer> meshRenderer;
	std::unique_ptr<VkPlanetRenderer> planetRenderer;
	oapi::Font *labelFont[4] = { nullptr, nullptr, nullptr, nullptr };
	bool surfLabelsActive = false;
};

#endif // !__VKCLIENT_VKSCENE_H
