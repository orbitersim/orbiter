// ==============================================================
// VkSpherePatch.cpp
// Tessellated spherical patch geometry & static GPU buffer helpers
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#include "DrawAPI.h"
#include "VkSpherePatch.h"
#include "VkContext.h"
#include "VkSwapchain.h"
#include "VkMath.h"
#include "VulkanClient.h"
#include "VkLog.h"
#include <algorithm>
#include <cmath>
#include <cstring>

namespace {
constexpr double kPi = 3.14159265358979323846;

bool CreateStaticStagingPair(
	VkContext &ctx,
	const void *data,
	VkDeviceSize byteSize,
	VkBufferUsageFlags usage,
	VkBuffer &outDstBuf,
	VmaAllocation &outDstAlloc,
	VkBuffer &outSrcBuf,
	VmaAllocation &outSrcAlloc)
{
	VkBufferCreateInfo dstBci{};
	dstBci.sType       = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	dstBci.size        = byteSize;
	dstBci.usage       = usage | VK_BUFFER_USAGE_TRANSFER_DST_BIT;
	dstBci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;

	VmaAllocationCreateInfo dstAci{};
	dstAci.usage = VMA_MEMORY_USAGE_AUTO_PREFER_DEVICE;

	if (vmaCreateBuffer(ctx.Allocator(), &dstBci, &dstAci, &outDstBuf, &outDstAlloc, nullptr) != VK_SUCCESS) {
		VkLogErr("VkGpuBuffer: vmaCreateBuffer(device) failed (bytes=%llu)", (unsigned long long)byteSize);
		outDstBuf = VK_NULL_HANDLE;
		outDstAlloc = VK_NULL_HANDLE;
		return false;
	}

	VkBufferCreateInfo srcBci{};
	srcBci.sType       = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	srcBci.size        = byteSize;
	srcBci.usage       = VK_BUFFER_USAGE_TRANSFER_SRC_BIT;
	srcBci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;

	VmaAllocationCreateInfo srcAci{};
	srcAci.usage = VMA_MEMORY_USAGE_AUTO;
	srcAci.flags = VMA_ALLOCATION_CREATE_HOST_ACCESS_SEQUENTIAL_WRITE_BIT | VMA_ALLOCATION_CREATE_MAPPED_BIT;

	VmaAllocationInfo stagingInfo{};
	if (vmaCreateBuffer(ctx.Allocator(), &srcBci, &srcAci, &outSrcBuf, &outSrcAlloc, &stagingInfo) != VK_SUCCESS) {
		VkLogErr("VkGpuBuffer: vmaCreateBuffer(staging) failed (bytes=%llu)", (unsigned long long)byteSize);
		vmaDestroyBuffer(ctx.Allocator(), outDstBuf, outDstAlloc);
		outDstBuf = VK_NULL_HANDLE;
		outDstAlloc = VK_NULL_HANDLE;
		return false;
	}

	if (!stagingInfo.pMappedData) {
		void *mappedPtr = nullptr;
		if (vmaMapMemory(ctx.Allocator(), outSrcAlloc, &mappedPtr) != VK_SUCCESS || !mappedPtr) {
			vmaDestroyBuffer(ctx.Allocator(), outSrcBuf, outSrcAlloc);
			vmaDestroyBuffer(ctx.Allocator(), outDstBuf, outDstAlloc);
			outSrcBuf = VK_NULL_HANDLE;
			outSrcAlloc = VK_NULL_HANDLE;
			outDstBuf = VK_NULL_HANDLE;
			outDstAlloc = VK_NULL_HANDLE;
			return false;
		}
		std::memcpy(mappedPtr, data, size_t(byteSize));
		vmaUnmapMemory(ctx.Allocator(), outSrcAlloc);
	} else {
		std::memcpy(stagingInfo.pMappedData, data, size_t(byteSize));
	}
	vmaFlushAllocation(ctx.Allocator(), outSrcAlloc, 0, VK_WHOLE_SIZE);
	return true;
}

void RecordStaticBufferCopy(VkCommandBuffer cmd, VkBuffer srcBuf, VkBuffer dstBuf, VkDeviceSize byteSize)
{
	VkBufferCopy copy{};
	copy.size = byteSize;
	vkCmdCopyBuffer(cmd, srcBuf, dstBuf, 1, &copy);

	VkBufferMemoryBarrier2 barrier{};
	barrier.sType         = VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER_2;
	barrier.srcStageMask  = VK_PIPELINE_STAGE_2_COPY_BIT;
	barrier.srcAccessMask = VK_ACCESS_2_TRANSFER_WRITE_BIT;
	barrier.dstStageMask  = VK_PIPELINE_STAGE_2_VERTEX_INPUT_BIT | VK_PIPELINE_STAGE_2_INDEX_INPUT_BIT;
	barrier.dstAccessMask = VK_ACCESS_2_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_2_INDEX_READ_BIT;
	barrier.buffer        = dstBuf;
	barrier.offset        = 0;
	barrier.size          = byteSize;

	VkDependencyInfo dep{};
	dep.sType                    = VK_STRUCTURE_TYPE_DEPENDENCY_INFO;
	dep.bufferMemoryBarrierCount = 1;
	dep.pBufferMemoryBarriers    = &barrier;
	vkCmdPipelineBarrier2(cmd, &dep);
}
}

bool VkGpuBuffer::UploadStatic(VkContext &ctx, const void *data, VkDeviceSize byteSize, VkBufferUsageFlags usage)
{
	Destroy(ctx);

	if (!data || byteSize == 0 || !ctx.IsValid())
		return false;

	VkBuffer stagingBuf = VK_NULL_HANDLE;
	VmaAllocation stagingAlloc = VK_NULL_HANDLE;
	if (!CreateStaticStagingPair(ctx, data, byteSize, usage, buffer, alloc, stagingBuf, stagingAlloc))
		return false;

	VkCommandPool pool = VK_NULL_HANDLE;
	VkCommandPoolCreateInfo cpci{};
	cpci.sType            = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
	cpci.flags            = VK_COMMAND_POOL_CREATE_TRANSIENT_BIT;
	cpci.queueFamilyIndex = ctx.GraphicsQueueFamily();

	if (vkCreateCommandPool(ctx.Device(), &cpci, nullptr, &pool) != VK_SUCCESS) {
		vmaDestroyBuffer(ctx.Allocator(), stagingBuf, stagingAlloc);
		Destroy(ctx);
		return false;
	}

	VkCommandBuffer cmd = VK_NULL_HANDLE;
	VkCommandBufferAllocateInfo cbai{};
	cbai.sType              = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
	cbai.commandPool        = pool;
	cbai.level              = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
	cbai.commandBufferCount = 1;

	VkFence fence = VK_NULL_HANDLE;
	VkFenceCreateInfo fci{};
	fci.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;

	bool ok = false;
	if (vkAllocateCommandBuffers(ctx.Device(), &cbai, &cmd) == VK_SUCCESS &&
	    vkCreateFence(ctx.Device(), &fci, nullptr, &fence) == VK_SUCCESS)
	{
		VkCommandBufferBeginInfo cbbi{};
		cbbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
		cbbi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;

		if (vkBeginCommandBuffer(cmd, &cbbi) == VK_SUCCESS) {
			RecordStaticBufferCopy(cmd, stagingBuf, buffer, byteSize);

			if (vkEndCommandBuffer(cmd) == VK_SUCCESS) {
				VkCommandBufferSubmitInfo cbsi{};
				cbsi.sType         = VK_STRUCTURE_TYPE_COMMAND_BUFFER_SUBMIT_INFO;
				cbsi.commandBuffer = cmd;

				VkSubmitInfo2 si{};
				si.sType                  = VK_STRUCTURE_TYPE_SUBMIT_INFO_2;
				si.commandBufferInfoCount = 1;
				si.pCommandBufferInfos    = &cbsi;

				if (vkQueueSubmit2(ctx.GraphicsQueue(), 1, &si, fence) == VK_SUCCESS) {
					if (vkWaitForFences(ctx.Device(), 1, &fence, VK_TRUE, UINT64_MAX) == VK_SUCCESS)
						ok = true;
				}
			}
		}
	}

	if (fence != VK_NULL_HANDLE)
		vkDestroyFence(ctx.Device(), fence, nullptr);
	vkDestroyCommandPool(ctx.Device(), pool, nullptr);
	vmaDestroyBuffer(ctx.Allocator(), stagingBuf, stagingAlloc);

	if (!ok) {
		VkLogErr("VkGpuBuffer: transfer submit failed (bytes=%llu)", (unsigned long long)byteSize);
		Destroy(ctx);
		return false;
	}

	size = byteSize;
	usageFlags = usage;
	return true;
}

bool VkGpuBuffer::UploadStaticOnCmd(
	VkContext &ctx,
	VkSwapchain &swapchain,
	const void *data,
	VkDeviceSize byteSize,
	VkBufferUsageFlags usage)
{
	if (!swapchain.IsFrameRecording() || swapchain.CurrentCommandBuffer() == VK_NULL_HANDLE)
		return UploadStatic(ctx, data, byteSize, usage);

	Destroy(ctx);

	if (!data || byteSize == 0 || !ctx.IsValid())
		return false;

	VkBuffer stagingBuf = VK_NULL_HANDLE;
	VmaAllocation stagingAlloc = VK_NULL_HANDLE;
	if (!CreateStaticStagingPair(ctx, data, byteSize, usage, buffer, alloc, stagingBuf, stagingAlloc))
		return false;

	RecordStaticBufferCopy(swapchain.CurrentCommandBuffer(), stagingBuf, buffer, byteSize);
	swapchain.DeferStagingFree(stagingBuf, stagingAlloc);
	size = byteSize;
	usageFlags = usage;
	return true;
}

bool VkGpuBuffer::UploadDynamic(VkContext &ctx, const void *data, VkDeviceSize byteSize, VkBufferUsageFlags usage)
{
	Destroy(ctx);

	if (byteSize == 0 || !ctx.IsValid())
		return false;

	VkBufferCreateInfo bci{};
	bci.sType       = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bci.size        = byteSize;
	bci.usage       = usage;
	bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;

	VmaAllocationCreateInfo aci{};
	aci.usage = VMA_MEMORY_USAGE_AUTO;
	aci.flags = VMA_ALLOCATION_CREATE_HOST_ACCESS_SEQUENTIAL_WRITE_BIT | VMA_ALLOCATION_CREATE_MAPPED_BIT;

	VmaAllocationInfo info{};
	if (vmaCreateBuffer(ctx.Allocator(), &bci, &aci, &buffer, &alloc, &info) != VK_SUCCESS) {
		VkLogErr("VkGpuBuffer: vmaCreateBuffer(dynamic) failed (bytes=%llu)", (unsigned long long)byteSize);
		buffer = VK_NULL_HANDLE;
		alloc = VK_NULL_HANDLE;
		return false;
	}

	mapped = info.pMappedData;
	if (!mapped) {
		if (vmaMapMemory(ctx.Allocator(), alloc, &mapped) != VK_SUCCESS || !mapped) {
			vmaDestroyBuffer(ctx.Allocator(), buffer, alloc);
			buffer = VK_NULL_HANDLE;
			alloc = VK_NULL_HANDLE;
			mapped = nullptr;
			return false;
		}
	}

	if (data) {
		std::memcpy(mapped, data, size_t(byteSize));
		vmaFlushAllocation(ctx.Allocator(), alloc, 0, byteSize);
	}

	size = byteSize;
	usageFlags = usage;
	return true;
}

bool VkGpuBuffer::UpdateDynamic(VkContext &ctx, const void *data, VkDeviceSize byteSize, VkBufferUsageFlags usage)
{
	if (!data || byteSize == 0)
		return false;

	if (mapped && buffer != VK_NULL_HANDLE && byteSize <= size && (usageFlags & usage) == usage) {
		std::memcpy(mapped, data, size_t(byteSize));
		vmaFlushAllocation(ctx.Allocator(), alloc, 0, byteSize);
		return true;
	}

	return UploadDynamic(ctx, data, byteSize, usage);
}

void VkGpuBuffer::Detach(VkBuffer &outBuffer, VmaAllocation &outAlloc)
{
	outBuffer = buffer;
	outAlloc = alloc;
	buffer = VK_NULL_HANDLE;
	alloc = VK_NULL_HANDLE;
	size = 0;
	mapped = nullptr;
	usageFlags = 0;
}

void VkGpuBuffer::Destroy(VkContext &ctx)
{
	if (buffer != VK_NULL_HANDLE && ctx.Allocator() != VK_NULL_HANDLE)
		vmaDestroyBuffer(ctx.Allocator(), buffer, alloc);
	buffer = VK_NULL_HANDLE;
	alloc = VK_NULL_HANDLE;
	size = 0;
	mapped = nullptr;
	usageFlags = 0;
}

VkShaderModule VkCreateShaderModuleFromBytes(VkDevice device, const void *spvBytes, size_t byteSize)
{
	if (device == VK_NULL_HANDLE || !spvBytes || byteSize == 0)
		return VK_NULL_HANDLE;

	VkShaderModuleCreateInfo smci{};
	smci.sType    = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO;
	smci.codeSize = byteSize;
	smci.pCode    = reinterpret_cast<const uint32_t *>(spvBytes);

	VkShaderModule mod = VK_NULL_HANDLE;
	if (vkCreateShaderModule(device, &smci, nullptr, &mod) != VK_SUCCESS)
		return VK_NULL_HANDLE;
	return mod;
}

bool VBMESH::Upload(VkContext &ctx)
{
	if (vtx.empty() || idx.empty())
		return false;

	nv = uint32_t(vtx.size());
	ni = uint32_t(idx.size());

	if (!vb.UploadStatic(ctx, vtx.data(), VkDeviceSize(nv) * sizeof(VkVertex2Tex), VK_BUFFER_USAGE_VERTEX_BUFFER_BIT))
		return false;
	if (!ib.UploadStatic(ctx, idx.data(), VkDeviceSize(ni) * sizeof(uint16_t), VK_BUFFER_USAGE_INDEX_BUFFER_BIT)) {
		vb.Destroy(ctx);
		return false;
	}
	return true;
}

void VBMESH::Destroy(VkContext &ctx)
{
	vb.Destroy(ctx);
	ib.Destroy(ctx);
	nv = 0;
	ni = 0;
	ClearCpu();
}

void VBMESH::ClearCpu()
{
	std::vector<VkVertex2Tex>().swap(vtx);
	std::vector<uint16_t>().swap(idx);
}

bool VkTileMesh::Upload(VkContext &ctx, VkSwapchain &swapchain, bool dynamicVb)
{
	if (vtx.empty() || idx.empty())
		return false;

	if (nv == 0)
		nv = uint32_t(vtx.size());
	if (nf == 0)
		nf = uint32_t(idx.size() / 3u);

	bDynamicVb = dynamicVb;
	const VkDeviceSize vbBytes = VkDeviceSize(nv) * sizeof(VkVertexTile);
	const VkDeviceSize ibBytes = VkDeviceSize(nf) * 3u * sizeof(uint16_t);

	const bool vbOk = dynamicVb
		? vb.UploadDynamic(ctx, vtx.data(), vbBytes, VK_BUFFER_USAGE_VERTEX_BUFFER_BIT)
		: vb.UploadStaticOnCmd(ctx, swapchain, vtx.data(), vbBytes, VK_BUFFER_USAGE_VERTEX_BUFFER_BIT);
	if (!vbOk)
		return false;

	if (!ib.UploadStaticOnCmd(ctx, swapchain, idx.data(), ibBytes, VK_BUFFER_USAGE_INDEX_BUFFER_BIT)) {
		vb.Destroy(ctx);
		return false;
	}

	if (!bHasBox)
		ComputeSphereFromVertices();
	else
		ComputeSphere();
	return true;
}

bool VkTileMesh::UpdateVertices(oapi::VulkanClient &gc, VkContext &ctx)
{
	if (vtx.empty() || nv == 0)
		return false;

	const VkDeviceSize vbBytes = VkDeviceSize(nv) * sizeof(VkVertexTile);
	const uint64_t frame = gc.GetFrameCounter();

	if (vb.buffer != VK_NULL_HANDLE &&
		vb.mapped != nullptr &&
		frame >= lastDrawnFrame + VkSwapchain::kMaxFramesInFlight + 1)
	{
		return vb.UpdateDynamic(ctx, vtx.data(), vbBytes, VK_BUFFER_USAGE_VERTEX_BUFFER_BIT);
	}

	if (vb.buffer != VK_NULL_HANDLE) {
		VkBuffer oldBuf = VK_NULL_HANDLE;
		VmaAllocation oldAlloc = VK_NULL_HANDLE;
		vb.Detach(oldBuf, oldAlloc);
		gc.RetireBuffer(oldBuf, oldAlloc);
	}
	return vb.UploadDynamic(ctx, vtx.data(), vbBytes, VK_BUFFER_USAGE_VERTEX_BUFFER_BIT);
}

void VkTileMesh::ComputeSphere()
{
	const VECTOR3 mid = (Box[0] + Box[7]) * 0.5;
	const VECTOR3 halfDiag = (Box[0] - Box[7]) * 0.5;
	bsCnt = VkVec3(mid);
	bsRad = float(length(halfDiag));
}

void VkTileMesh::ComputeSphereFromVertices()
{
	if (vtx.empty()) {
		bsCnt = oapi::FVECTOR3(0.0f, 0.0f, 0.0f);
		bsRad = 0.0f;
		return;
	}
	const uint32_t count = (nv > 0 && nv <= uint32_t(vtx.size())) ? nv : uint32_t(vtx.size());
	double cx = 0.0, cy = 0.0, cz = 0.0;
	for (uint32_t i = 0; i < count; ++i) {
		cx += vtx[i].x;
		cy += vtx[i].y;
		cz += vtx[i].z;
	}
	const double inv = 1.0 / double(count);
	cx *= inv;
	cy *= inv;
	cz *= inv;

	float maxDistSq = 0.0f;
	for (uint32_t i = 0; i < count; ++i) {
		const float dx = vtx[i].x - float(cx);
		const float dy = vtx[i].y - float(cy);
		const float dz = vtx[i].z - float(cz);
		maxDistSq = std::max(maxDistSq, dx * dx + dy * dy + dz * dz);
	}
	bsCnt = oapi::FVECTOR3(float(cx), float(cy), float(cz));
	bsRad = std::sqrtf(maxDistSq);
}

void VkTileMesh::Destroy(oapi::VulkanClient *gc, VkContext *ctx)
{
	if (gc && gc->CanDeferBufferRetire()) {
		VkBuffer b = VK_NULL_HANDLE;
		VmaAllocation a = VK_NULL_HANDLE;
		if (vb.buffer != VK_NULL_HANDLE) {
			vb.Detach(b, a);
			gc->RetireBuffer(b, a);
		}
		if (ib.buffer != VK_NULL_HANDLE) {
			ib.Detach(b, a);
			gc->RetireBuffer(b, a);
		}
	} else if (ctx && ctx->IsValid()) {
		vb.Destroy(*ctx);
		ib.Destroy(*ctx);
	}
	nv = 0;
	nf = 0;
	ClearCpu();
}

void VkTileMesh::ClearCpu()
{
	std::vector<VkVertexTile>().swap(vtx);
	std::vector<uint16_t>().swap(idx);
}

static VBMESH BuildGridPatch(
	VkContext &ctx,
	double phiMin,
	double phiMax,
	double latMin,
	double latMax,
	uint32_t segLon,
	uint32_t segLat,
	double radius,
	bool inwardWinding,
	bool fullSphere)
{
	VBMESH mesh;
	const uint32_t cols = segLon + 1;
	const uint32_t rows = segLat + 1;
	mesh.vtx.resize(size_t(cols) * rows);
	mesh.idx.reserve(size_t(segLon) * segLat * 6);

	double cx = 0.0, cy = 0.0, cz = 0.0;
	for (uint32_t iy = 0; iy < rows; ++iy) {
		const double v = double(iy) / double(segLat);
		const double lat = latMax - v * (latMax - latMin);
		const double cosLat = std::cos(lat);
		const double sinLat = std::sin(lat);

		for (uint32_t ix = 0; ix < cols; ++ix) {
			const double u = double(ix) / double(segLon);
			const double phi = phiMin + u * (phiMax - phiMin);
			const double cosPhi = std::cos(phi);
			const double sinPhi = std::sin(phi);

			const float nx = float(cosLat * cosPhi);
			const float ny = float(sinLat);
			const float nz = float(cosLat * sinPhi);

			VkVertex2Tex &vert = mesh.vtx[size_t(iy) * cols + ix];
			vert.x   = nx * float(radius);
			vert.y   = ny * float(radius);
			vert.z   = nz * float(radius);
			vert.nx  = inwardWinding ? -nx : nx;
			vert.ny  = inwardWinding ? -ny : ny;
			vert.nz  = inwardWinding ? -nz : nz;
			vert.tu0 = float(u);
			vert.tv0 = float(v);
			vert.tu1 = float(u);
			vert.tv1 = float(v);

			cx += vert.x;
			cy += vert.y;
			cz += vert.z;
		}
	}

	if (fullSphere) {
		mesh.bnd = oapi::FVECTOR4(0.0f, 0.0f, 0.0f, float(radius));
	} else {
		const double invCount = 1.0 / double(mesh.vtx.size());
		cx *= invCount;
		cy *= invCount;
		cz *= invCount;
		float maxDistSq = 0.0f;
		for (const VkVertex2Tex &vert : mesh.vtx) {
			const float dx = vert.x - float(cx);
			const float dy = vert.y - float(cy);
			const float dz = vert.z - float(cz);
			maxDistSq = std::max(maxDistSq, dx * dx + dy * dy + dz * dz);
		}
		mesh.bnd = oapi::FVECTOR4(float(cx), float(cy), float(cz), std::sqrtf(maxDistSq) + 1e-4f);
	}

	for (uint32_t iy = 0; iy < segLat; ++iy) {
		for (uint32_t ix = 0; ix < segLon; ++ix) {
			const uint16_t i00 = uint16_t(iy * cols + ix);
			const uint16_t i10 = uint16_t(iy * cols + (ix + 1));
			const uint16_t i01 = uint16_t((iy + 1) * cols + ix);
			const uint16_t i11 = uint16_t((iy + 1) * cols + (ix + 1));

			if (inwardWinding) {
				// Clockwise when viewed from origin inside sphere:
				// TopLeft (i10) -> TopRight (i00) -> BottomRight (i01)
				mesh.idx.push_back(i10);
				mesh.idx.push_back(i00);
				mesh.idx.push_back(i01);
				mesh.idx.push_back(i10);
				mesh.idx.push_back(i01);
				mesh.idx.push_back(i11);
			} else {
				// Clockwise when viewed from outside sphere:
				mesh.idx.push_back(i00);
				mesh.idx.push_back(i10);
				mesh.idx.push_back(i11);
				mesh.idx.push_back(i00);
				mesh.idx.push_back(i11);
				mesh.idx.push_back(i01);
			}
		}
	}

	mesh.Upload(ctx);
	mesh.ClearCpu();
	return mesh;
}

VBMESH VkCreateSphere(VkContext &ctx, uint32_t segLon, uint32_t segLat, double radius, bool inwardWinding)
{
	return BuildGridPatch(
		ctx,
		-kPi,
		kPi,
		-kPi * 0.5,
		kPi * 0.5,
		segLon,
		segLat,
		radius,
		inwardWinding,
		true);
}

VBMESH VkCreateSpherePatch(
	VkContext &ctx,
	double latMin,
	double latMax,
	double dPhi,
	uint32_t segLon,
	uint32_t segLat,
	double radius,
	bool inwardWinding)
{
	return BuildGridPatch(
		ctx,
		-0.5 * dPhi,
		0.5 * dPhi,
		latMin,
		latMax,
		segLon,
		segLat,
		radius,
		inwardWinding,
		false);
}





// Light Emitter ============================================================================
//
VkLight::VkLight()
{
}

VkLight::~VkLight()
{
}

void VkLight::Reset()
{
	type = 0;
	diffuse = FVECTOR3(0.0f);
	attenuation = FVECTOR3(1.0f);
	position = FVECTOR3(0.0f);
}

void VkLight::UpdateLight(const LightEmitter *le, const FVECTOR3 &pos, const FVECTOR3 &dir)
{
	position = pos;
	const double *att = ((PointLight*)le)->GetAttenuation();
	attenuation = FVECTOR3((float)att[0], (float)att[1], (float)att[2]);
	param = FVECTOR4(0.0f);
	direction = dir;

	switch (le->GetType()) {
	case LightEmitter::LT_NONE: {
		type = 0;
		diffuse = FVECTOR3(0.0f);
		attenuation = FVECTOR3(1.0f);
		return;
	} break;
	case LightEmitter::LT_POINT: {
		type = 0;
	} break;
	case LightEmitter::LT_SPOT: {
		type = 1;
		float P = float(((SpotLight*)le)->GetPenumbra());
		float U = float(((SpotLight*)le)->GetUmbra());
		if (P > 3.05f) P = 3.05f;
		if (U > 2.96f) U = 2.96f;
		float cosp = cos(P * 0.5f);
		float cosu = cos(U * 0.5f);
		param.w = cosp;
		param.z = 1.0f / (cosu - cosp);
	} break;
	case LightEmitter::LT_DIRECTIONAL: {
		type = 2;
	} break;
	default:
		break;
	}

	const float intensity = float(le->GetIntensity());
	const FVECTOR4 &col_d = le->GetDiffuseColour();
	diffuse.r = (col_d.r * intensity);
	diffuse.g = (col_d.g * intensity);
	diffuse.b = (col_d.b * intensity);
}


