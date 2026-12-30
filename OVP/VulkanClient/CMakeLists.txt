# ==============================================================
# OVP/VulkanClient/CMakeLists.txt
# Part of the ORBITER VISUALISATION PROJECT (OVP)
# Licensed under the MIT License
# ==============================================================

include(FetchContent)

# Fetch matching header/single-TU Vulkan 1.3 dependencies.
# SOURCE_SUBDIR points to a dummy directory so CMake populates
# <pkg>_SOURCE_DIR without executing third-party install() targets.
FetchContent_Declare(
  vulkan_headers
  GIT_REPOSITORY https://github.com/KhronosGroup/Vulkan-Headers.git
  GIT_TAG        vulkan-sdk-1.3.296.0
  GIT_SHALLOW    TRUE
  SOURCE_SUBDIR  _noop_header_only
)

FetchContent_Declare(
  volk
  GIT_REPOSITORY https://github.com/zeux/volk.git
  GIT_TAG        vulkan-sdk-1.3.296.0
  GIT_SHALLOW    TRUE
  SOURCE_SUBDIR  _noop_header_only
)

FetchContent_Declare(
  vk_bootstrap
  GIT_REPOSITORY https://github.com/charles-lunarg/vk-bootstrap.git
  GIT_TAG        v1.3.296
  GIT_SHALLOW    TRUE
  SOURCE_SUBDIR  _noop_header_only
)

FetchContent_Declare(
  vma
  GIT_REPOSITORY https://github.com/GPUOpen-LibrariesAndSDKs/VulkanMemoryAllocator.git
  GIT_TAG        v3.1.0
  GIT_SHALLOW    TRUE
  SOURCE_SUBDIR  _noop_header_only
)

FetchContent_MakeAvailable(imgui vulkan_headers volk vk_bootstrap vma)

set(VKCLIENT_SOURCES
  VkAPI.cpp
  VkLog.cpp
  VkConfig.cpp
  VkContext.cpp
  VkSwapchain.cpp
  VkBlit.cpp
  VkPad.cpp
  VkPanel2D.cpp
  VkSurface.cpp
  VkTextMgr.cpp
  VkPadTools.cpp
  VkAABBUtil.cpp
  VkVObject.cpp
  VkVPlanet.cpp
  VkVStar.cpp
  VkVVessel.cpp
  VkScene.cpp
  VkMesh.cpp
  VkMeshMgr.cpp
  VkMeshRenderer.cpp
  VkPlanetRenderer.cpp
  VkSpherePatch.cpp
  VkZTreeMgr.cpp
  VkTexArchive.cpp
  VkRingMgr.cpp
  VkTileMgr.cpp
  VkTileLabel.cpp
  VkTileMgr2.cpp
  VkSurfMgr2.cpp
  VkCloudMgr2.cpp
  VkBeaconArray.cpp
  VkCSphereMgr.cpp
  VkCelSphere.cpp
  VkRunwayLights.cpp
  VkVBase.cpp
  VideoTab.cpp
  VulkanClient.cpp
  VkAbstract.cpp
  ${vk_bootstrap_SOURCE_DIR}/src/VkBootstrap.cpp
  ${imgui_SOURCE_DIR}/backends/imgui_impl_vulkan.cpp
)

set(VKCLIENT_HEADERS
  Resource.h
  VkAPI.h
  VkLog.h
  VkConfig.h
  VkContext.h
  VkSwapchain.h
  VkBlit.h
  VkPad.h
  VkPanel2D.h
  VkSurface.h
  VkTextMgr.h
  VkPadTools.h
  VkVertex.h
  VkMath.h
  VkAABBUtil.h
  VkVObject.h
  VkVPlanet.h
  VkVStar.h
  VkVVessel.h
  VkScene.h
  VkMesh.h
  VkMeshMgr.h
  VkMeshRenderer.h
  VkPlanetRenderer.h
  VkSpherePatch.h
  VkQTree.h
  VkZTreeMgr.h
  VkTexArchive.h
  VkRingMgr.h
  VkTileMgr.h
  VkTileLabel.h
  VkTileMgr2.h
  VkTileMgr2_imp.hpp
  VkSurfMgr2.h
  VkCloudMgr2.h
  VkBeaconArray.h
  VkCSphereMgr.h
  VkCelSphere.h
  VkRunwayLights.h
  VkVBase.h
  VideoTab.h
  VulkanClient.h
  VkAbstract.h
)

set(VKCLIENT_SHADERS
  Shaders/Blit.vert
  Shaders/Blit.frag
  Shaders/BlitVertSpv.h
  Shaders/BlitFragSpv.h
  Shaders/Sketchpad.vert
  Shaders/Sketchpad.frag
  Shaders/SketchpadVertSpv.h
  Shaders/SketchpadFragSpv.h
  Shaders/Panel2D.vert
  Shaders/Panel2D.frag
  Shaders/Panel2DVertSpv.h
  Shaders/Panel2DFragSpv.h
  Shaders/SceneLine.vert
  Shaders/SceneLine.frag
  Shaders/SceneLineVertSpv.h
  Shaders/SceneLineFragSpv.h
  Shaders/SceneStar.vert
  Shaders/SceneStar.frag
  Shaders/SceneStarVertSpv.h
  Shaders/SceneStarFragSpv.h
  Shaders/SceneLabel.vert
  Shaders/SceneLabel.frag
  Shaders/SceneLabelVertSpv.h
  Shaders/SceneLabelFragSpv.h
  Shaders/CelSphere.vert
  Shaders/CelSphere.frag
  Shaders/CelSphereVertSpv.h
  Shaders/CelSphereFragSpv.h
  Shaders/Billboard.vert
  Shaders/Billboard.frag
  Shaders/BillboardVertSpv.h
  Shaders/BillboardFragSpv.h
  Shaders/BeaconArray.vert
  Shaders/BeaconArray.frag
  Shaders/BeaconArrayVertSpv.h
  Shaders/BeaconArrayFragSpv.h
  Shaders/BaseTile.vert
  Shaders/BaseTile.frag
  Shaders/BaseTileVertSpv.h
  Shaders/BaseTileFragSpv.h
  Shaders/MeshBasic.vert
  Shaders/MeshBasic.frag
  Shaders/MeshBasicVertSpv.h
  Shaders/MeshBasicFragSpv.h
  Shaders/NewPlanetBasic.vert
  Shaders/NewPlanetBasic.frag
  Shaders/NewPlanetBasicVertSpv.h
  Shaders/NewPlanetBasicFragSpv.h
  Shaders/PlanetRing.vert
  Shaders/PlanetRing.frag
  Shaders/PlanetRingVertSpv.h
  Shaders/PlanetRingFragSpv.h
)

set(VKCLIENT_API_HEADERS
  ${ORBITER_BINARY_SDK_DIR}/include/gcCoreAPI.h
  ${ORBITER_BINARY_SDK_DIR}/include/gcGUI.h
)
set_source_files_properties(${VKCLIENT_API_HEADERS} PROPERTIES GENERATED TRUE)

source_group("Include Files" FILES ${VKCLIENT_HEADERS})
source_group("Source Files" FILES ${VKCLIENT_SOURCES})
source_group("Shader Files" FILES ${VKCLIENT_SHADERS})
source_group("API Headers" FILES ${VKCLIENT_API_HEADERS})

add_library(VulkanClient MODULE
  ${VKCLIENT_SOURCES}
  ${VKCLIENT_HEADERS}
  ${VKCLIENT_SHADERS}
  ${VKCLIENT_API_HEADERS}
  VulkanClient.rc
)

target_compile_features(VulkanClient PRIVATE cxx_std_17)

target_compile_definitions(VulkanClient PRIVATE
  VULKANCLIENT_EXPORTS
  VK_NO_PROTOTYPES
  VK_USE_PLATFORM_WIN32_KHR
  IMGUI_IMPL_VULKAN_USE_VOLK
  WIN32_LEAN_AND_MEAN
  NOMINMAX
  _CRT_SECURE_NO_WARNINGS
)

target_include_directories(VulkanClient PRIVATE
  ${CMAKE_CURRENT_SOURCE_DIR}
  ${ORBITER_SOURCE_SDK_INCLUDE_DIR}
  ${ORBITER_BINARY_SDK_DIR}/include
  ${vulkan_headers_SOURCE_DIR}/include
  ${volk_SOURCE_DIR}
  ${vk_bootstrap_SOURCE_DIR}/src
  ${vma_SOURCE_DIR}/include
  ${imgui_SOURCE_DIR}
  ${imgui_SOURCE_DIR}/backends
  ${EXTERN_DIR}/stb
)

target_link_directories(VulkanClient PRIVATE
  ${ORBITER_BINARY_SDK_DIR}/lib
)

target_link_libraries(VulkanClient PRIVATE
  orbiter.lib
  orbitersdk.lib
  kernel32.lib
  user32.lib
  gdi32.lib
  comctl32.lib
  comdlg32.lib
  advapi32.lib
  shell32.lib
  shlwapi.lib
  ole32.lib
  oleaut32.lib
  uuid.lib
  imm32.lib
  version.lib
  msimg32.lib
  windowscodecs.lib
)

set_target_properties(VulkanClient PROPERTIES
  LIBRARY_OUTPUT_DIRECTORY_DEBUG   ${CMAKE_BINARY_DIR}/Modules/Plugin
  LIBRARY_OUTPUT_DIRECTORY_RELEASE ${CMAKE_BINARY_DIR}/Modules/Plugin
  FOLDER OVP
)

add_dependencies(VulkanClient
  ${OrbiterTgt}
  Orbitersdk
  OVP_Interface
)

install(TARGETS VulkanClient
  LIBRARY
  DESTINATION ${ORBITER_INSTALL_PLUGIN_DIR}
)
