// ==============================================================
// VkMeshMgr.cpp
// Persistent device mesh template cache
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "VkMeshMgr.h"
#include "VkLog.h"

#include <cmath>

VkMeshMgr::VkMeshMgr(oapi::VulkanClient *gclient)
	: gc(gclient)
{
}

VkMeshMgr::~VkMeshMgr()
{
	DeleteAll();
}

void VkMeshMgr::DeleteAll()
{
	templates.clear();
}

int VkMeshMgr::StoreMesh(MESHHANDLE hMesh, const char *name)
{
	if (!hMesh) {
		VkLogErr("VkMeshMgr::StoreMesh: NULL hMesh");
		return -1;
	}

	if (templates.find(hMesh) != templates.end())
		return -1;

	auto mesh = std::make_unique<VkMesh>(gc, hMesh, true);
	mesh->SetName(name);
	if (!mesh->IsOK()) {
		VkLogErr("VkMeshMgr::StoreMesh(%s): VkMesh build failed", name ? name : "<unnamed>");
		return -1;
	}

	const DWORD count = mesh->GetGroupCount();
	int oversizedGroup = -1;
	constexpr float kLimit = 1e3f;
	for (DWORD i = 0; i < count; ++i) {
		const oapi::FVECTOR3 s = mesh->GetGroupSize(i);
		if (std::fabs(s.x) > kLimit || std::fabs(s.y) > kLimit || std::fabs(s.z) > kLimit) {
			oversizedGroup = int(i);
			break;
		}
	}

	templates.emplace(hMesh, std::move(mesh));
	return oversizedGroup;
}

const VkMesh *VkMeshMgr::GetMesh(MESHHANDLE hMesh) const
{
	const auto it = templates.find(hMesh);
	return (it != templates.end()) ? it->second.get() : nullptr;
}

std::unique_ptr<VkMesh> VkMeshMgr::CreateInstance(MESHHANDLE hMesh)
{
	if (!hMesh)
		return nullptr;

	const VkMesh *tpl = GetMesh(hMesh);
	if (!tpl) {
		StoreMesh(hMesh, "GetDevMesh()");
		tpl = GetMesh(hMesh);
	}
	if (!tpl)
		return nullptr;

	return std::make_unique<VkMesh>(gc, hMesh, *tpl);
}
