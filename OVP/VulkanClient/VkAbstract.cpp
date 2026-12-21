// ============================================================================================================
// Abstraction and Utility layer
// Part of the ORBITER VISUALISATION PROJECT (OVP)
// Licensed under MIT
//
// Uses stb_dxt compressor by Fabian "ryg" Giesen + other contributors.
// ============================================================================================================
//

#include "OrbiterAPI.h"
#include "stb_dxt.h"
#include "VkAbstract.h"
#include "VkLog.h"
#include <cassert>
#include <algorithm>

extern __int64 g_qpcFrq;

std::map<VkFormat, ddsCode> g_VkDX = {};

double utiGetTime()
{
	__int64 qpcCurrent;
	QueryPerformanceCounter((LARGE_INTEGER*)&qpcCurrent);
	return double(qpcCurrent) * 1e6 / double(g_qpcFrq);
}


bool ddsIsCompressed(VkFormat fmt)
{
	if (fmt == VK_FORMAT_BC1_RGBA_UNORM_BLOCK) return true;
	if (fmt == VK_FORMAT_BC1_RGB_UNORM_BLOCK) return true;
	if (fmt == VK_FORMAT_BC2_UNORM_BLOCK) return true;
	if (fmt == VK_FORMAT_BC3_UNORM_BLOCK) return true;
	if (fmt == VK_FORMAT_BC4_UNORM_BLOCK) return true;
	if (fmt == VK_FORMAT_BC4_SNORM_BLOCK) return true;
	if (fmt == VK_FORMAT_BC5_UNORM_BLOCK) return true;
	if (fmt == VK_FORMAT_BC5_SNORM_BLOCK) return true;
	return false;
}


bool ddsIsPowerOfTwo(uint32_t w, uint32_t h)
{
	uint32_t z = 0, x = 0;
	while (w) { if ((w & 1) != 0) z++;	w = w >> 1; }
	while (h) { if ((h & 1) != 0) x++;	h = h >> 1; }
	if (z == 1 && x == 1) return true;
	return false;
}


uint32_t ddsGetLevelCount(uint32_t w, uint32_t h)
{
	uint32_t mips = 0, s = std::max(w, h);
	while (s >= 1) { s >>= 1; mips++; };
	return mips;
}

void ddsInitMap()
{
	g_VkDX.clear();
	g_VkDX[VK_FORMAT_R8_UNORM]				= {   0, 0x000000FF, 0x00000000, 0x00000000, 0x00000000, false };					
	g_VkDX[VK_FORMAT_R8G8_UNORM]			= {   0, 0x000000FF, 0x00000000, 0x00000000, 0x0000FF00, false };
	//g_VkDX[VK_FORMAT_R8G8_UNORM]			= {   0, 0x000000FF, 0x0000FF00, 0x00000000, 0x00000000, false };
	g_VkDX[VK_FORMAT_R16_SINT]				= {   0, 0x0000FFFF, 0x00000000, 0x00000000, 0x00000000, false };
	g_VkDX[VK_FORMAT_R16_SFLOAT]			= { 111, 0x00000000, 0x00000000, 0x00000000, 0x00000000, false };
	g_VkDX[VK_FORMAT_R16G16_SFLOAT]			= { 112, 0x00000000, 0x00000000, 0x00000000, 0x00000000, false };
	g_VkDX[VK_FORMAT_R16G16B16A16_SFLOAT]	= { 113, 0x00000000, 0x00000000, 0x00000000, 0x00000000, true };
	g_VkDX[VK_FORMAT_R32_SFLOAT]			= { 114, 0x00000000, 0x00000000, 0x00000000, 0x00000000, false };
	g_VkDX[VK_FORMAT_R32G32_SFLOAT]			= { 115, 0x00000000, 0x00000000, 0x00000000, 0x00000000, false };
	g_VkDX[VK_FORMAT_R32G32B32A32_SFLOAT]	= { 116, 0x00000000, 0x00000000, 0x00000000, 0x00000000, true };
	g_VkDX[VK_FORMAT_BC1_RGBA_UNORM_BLOCK]	= { '1TXD', 0x00000000, 0x00000000, 0x00000000, 0x00000000, true };
	g_VkDX[VK_FORMAT_BC1_RGB_UNORM_BLOCK]	= { '1TXD', 0x00000000, 0x00000000, 0x00000000, 0x00000000, false };
	g_VkDX[VK_FORMAT_BC2_UNORM_BLOCK]		= { '3TXD', 0x00000000, 0x00000000, 0x00000000, 0x00000000, true };
	g_VkDX[VK_FORMAT_BC3_UNORM_BLOCK]		= { '5TXD', 0x00000000, 0x00000000, 0x00000000, 0x00000000, true };
	g_VkDX[VK_FORMAT_BC4_UNORM_BLOCK]		= { 'U4CB', 0x00000000, 0x00000000, 0x00000000, 0x00000000, false };
	g_VkDX[VK_FORMAT_BC5_UNORM_BLOCK]		= { '2ITA', 0x00000000, 0x00000000, 0x00000000, 0x00000000, false };
	g_VkDX[VK_FORMAT_R4G4B4A4_UNORM_PACK16] = { 0, 0x0000F000, 0x00000F00, 0x000000F0, 0x0000000F, true };
	g_VkDX[VK_FORMAT_B4G4R4A4_UNORM_PACK16] = { 0, 0x000000F0, 0x00000F00, 0x0000F000, 0x0000000F, true };
	g_VkDX[VK_FORMAT_A4R4G4B4_UNORM_PACK16] = { 0, 0x00000F00, 0x000000F0, 0x0000000F, 0x0000F000, true };
	g_VkDX[VK_FORMAT_R8G8B8A8_UNORM]		= { 0, 0x000000FF, 0x0000FF00, 0x00FF0000, 0xFF000000, true }; // No DDS support
	g_VkDX[VK_FORMAT_B8G8R8A8_UNORM]		= { 0, 0x00FF0000, 0x0000FF00, 0x000000FF, 0xFF000000, true };
	g_VkDX[VK_FORMAT_R5G6B5_UNORM_PACK16]   = { 0, 0x0000F800, 0x000007E0, 0x0000001F, 0x00000000, false };
}

uint32_t ddsGetFormatSize(VkFormat fmt)
{
	switch (fmt)
	{
	case VK_FORMAT_BC1_RGB_UNORM_BLOCK:
	case VK_FORMAT_BC1_RGBA_UNORM_BLOCK:
	case VK_FORMAT_BC4_UNORM_BLOCK:
		return 4;

	case VK_FORMAT_R8_UNORM:
	case VK_FORMAT_BC2_UNORM_BLOCK:
	case VK_FORMAT_BC3_UNORM_BLOCK:
	case VK_FORMAT_BC5_UNORM_BLOCK:
		return 8;

	case VK_FORMAT_R8G8_UNORM:
	case VK_FORMAT_R8G8_SNORM:
	case VK_FORMAT_R16_SFLOAT:
	case VK_FORMAT_R16_SINT:
	case VK_FORMAT_R5G6B5_UNORM_PACK16:
	case VK_FORMAT_B5G6R5_UNORM_PACK16:
	case VK_FORMAT_R5G5B5A1_UNORM_PACK16:
	case VK_FORMAT_B5G5R5A1_UNORM_PACK16:
	case VK_FORMAT_A1R5G5B5_UNORM_PACK16:
	case VK_FORMAT_R4G4B4A4_UNORM_PACK16:
	case VK_FORMAT_B4G4R4A4_UNORM_PACK16:
	case VK_FORMAT_A4R4G4B4_UNORM_PACK16:
		return 16;

	case VK_FORMAT_R16G16_SFLOAT:
	case VK_FORMAT_R32_SFLOAT:
	case VK_FORMAT_R8G8B8A8_UNORM:
	case VK_FORMAT_R8G8B8A8_SNORM:
	case VK_FORMAT_R8G8B8A8_UINT:
	case VK_FORMAT_R8G8B8A8_SINT:
	case VK_FORMAT_B8G8R8A8_UNORM:
	case VK_FORMAT_B8G8R8A8_SNORM:
	case VK_FORMAT_B8G8R8A8_UINT:
	case VK_FORMAT_B8G8R8A8_SINT:
		return 32;

	case VK_FORMAT_R16G16B16_SFLOAT:
		return 48;

	case VK_FORMAT_R32G32_SFLOAT:
	case VK_FORMAT_R16G16B16A16_SFLOAT:
	case VK_FORMAT_R16G16B16A16_SINT:
		return 64;

	case VK_FORMAT_R32G32B32_SFLOAT:
		return 96;

	case VK_FORMAT_R32G32B32A32_SFLOAT:
		return 128;

	default:
		assert(false);
		return 0;
	}
}


VkExtent2D ddsGetMipmapSize(VkExtent2D orig, uint32_t mip_level)
{
	VkExtent2D x = { std::max(1u, orig.width >> mip_level), std::max(1u, orig.height >> mip_level) };
	return x;
}


uint32_t ddsGetImageByteCount(uint32_t w, uint32_t h, VkFormat fmt, uint32_t miplvls)
{
	uint32_t mip = 0;
	uint32_t nPx = 0; //accumulated pixel count including padding
	if (miplvls == 0) return 0;  //miplvls = 1;
	
	if (ddsIsCompressed(fmt)) {
		while (w >= 1 || h >= 1) {
			nPx += ddsCompSize(w) * ddsCompSize(h);
			w >>= 1; h >>= 1; mip++;
			if (mip == miplvls) break;
		}
	} else {
		while (w >= 1 || h >= 1) {
			nPx += std::max(1u, w) * std::max(1u, h);
			w >>= 1; h >>= 1; mip++;
			if (mip == miplvls) break;
		}
	}
	assert(miplvls <= mip); // Image doesn't have the numbers of levels requested
	return (nPx * ddsGetFormatSize(fmt)) >> 3;
}


// Generate a mip sub-level. (Used only for mipmap genaretion for compressed textures)
// Render targets will auto-generate mipmaps as needed in realtime
//
void ddsGenerateMipSublevel(uint32_t w, uint32_t h, uint32_t nc, const uint8_t* Src, uint8_t *Tgt)
{
	uint32_t k = 0;
	uint32_t s = nc >> 1;
	uint32_t wi = std::max(1u, w >> 1) - 1;
	uint32_t hi = std::max(1u, h >> 1) - 1;

	for (uint32_t my = 0; my <= hi; my++) {
		for (uint32_t mx = 0; mx <= wi; mx++)
		{
			uint32_t x = 0, y = 0;
			if (wi > 0) x = ((w - 2) * mx) / wi;
			if (hi > 0) y = ((h - 2) * my) / hi;

			uint32_t a = (x + y * w) << s;
			uint32_t b = (x + 1 + y * w) << s;
			uint32_t c = (x + 1 + (y + 1) * w) << s;
			uint32_t d = (x + (y + 1) * w) << s;

			if (nc == 4) {
				Tgt[k + 0] = (Src[a + 0] + Src[b + 0] + Src[c + 0] + Src[d + 0]) >> 2;
				Tgt[k + 1] = (Src[a + 1] + Src[b + 1] + Src[c + 1] + Src[d + 1]) >> 2;
				Tgt[k + 2] = (Src[a + 2] + Src[b + 2] + Src[c + 2] + Src[d + 2]) >> 2;
				Tgt[k + 3] = (Src[a + 3] + Src[b + 3] + Src[c + 3] + Src[d + 3]) >> 2;
			} else
			if (nc == 2) {
				Tgt[k + 0] = (Src[a + 0] + Src[b + 0] + Src[c + 0] + Src[d + 0]) >> 2;
				Tgt[k + 1] = (Src[a + 1] + Src[b + 1] + Src[c + 1] + Src[d + 1]) >> 2;
			} else
			if (nc == 1) {
				Tgt[k + 0] = (Src[a + 0] + Src[b + 0] + Src[c + 0] + Src[d + 0]) >> 2;			
			}
			k += nc;
		}
	}
}


// ===================================================================================================
//
void ddsCompressBC1Block(uint32_t width, uint32_t x, uint32_t y, uint32_t sx, uint32_t sy, const uint32_t* src, uint8_t* tgt, bool bAlpha)
{
	uint32_t block[16];
	uint32_t n = 0;

	// Transfer linear image to a 4x4 block
	for (uint32_t i = 0; i < 4; i++) for (uint32_t k = 0; k < 4; k++) {
		if (i < sx && k < sy) block[n++] = src[k + i * width];
		else block[n++] = src[0];
	}

	bool bTransparent = false;
	if (bAlpha) for (auto x : block) if ((x & 0xFF000000) < 0x80000000) { bTransparent = true; break; }
		
	// Compress block
	if (bTransparent) ddsCompressBC1aBlock(tgt, (const uint32_t*)&block);
	else stb_compress_dxt_block((unsigned char*)tgt, (unsigned char*)block, 0, 0);
}


// Monochromatic - compressor for BC1(alpha) for planetary nightlights and water mask
//
void ddsCompressBC1aBlock(uint8_t* tgt, const uint32_t* src)
{
	BC1Block* pc = (BC1Block*)tgt;
	uint8_t* p8 = (uint8_t*)tgt;
	uint16_t s[16];
	uint8_t x[16];
	uint8_t i0 = 0xFF, i1 = 0xFF;
	uint16_t s0 = 0xFFFF, s1 = 0;

	// Find min/max
	for (uint32_t i = 0; i < 16; i++) {
		uint8_t r, g, b, a;
		ddsGetARGB(src[i], r, g, b, a);
		s[i] = r + g + b; x[i] = a;
		if (a > 128) { // opaque
			if (s[i] <= s0) s0 = s[i], i0 = i;
			if (s[i] >= s1) s1 = s[i], i1 = i;
		}
	}

	// All transparent
	if (i0 == 0xFF) {	
		pc->color1 = 0xFFFF; pc->color0 = 0x0000;
		pc->row[0] = pc->row[1] = pc->row[2] = pc->row[3] = 0xFF;
		return;
	}

	uint8_t r, g, b, a;
	ddsGetARGB(src[i0], b, g, r, a);
	uint16_t c0 = ddsMakeRGB565(r, g, b);
	ddsGetARGB(src[i1], b, g, r, a);
	uint16_t c1 = ddsMakeRGB565(r, g, b);

	if (c1 > c0) pc->color0 = c0, pc->color1 = c1, s0 = s[i0], s1 = s[i1];
	else		 pc->color0 = c1, pc->color1 = c0, s0 = s[i1], s1 = s[i0];

	uint16_t s2 = (s0 + s1) >> 1;
	uint8_t idx = 0;
	for (uint32_t n = 0, k = 0; k < 4; k++) {
		p8[4 + k] = 0; // Clear index row
		for (uint32_t i = 0; i < 4; i++) {
			if (x[n] < 128) idx = 3;
			else {			
				uint16_t d0 = abs(int16_t(s[n]) - int16_t(s0));
				uint16_t d1 = abs(int16_t(s[n]) - int16_t(s1));
				uint16_t d2 = abs(int16_t(s[n]) - int16_t(s2));
				if ((d0 < d1) && (d0 < d2)) idx = 0;
				else if ((d1 < d0) && (d1 < d2)) idx = 1;
				else idx = 2;
			}		
			n++;
			p8[4 + k] |= idx << (i * 2); // append index data
		}
	}
}


// ===================================================================================================
//
void ddsCompressBC2Block(uint32_t width, uint32_t x, uint32_t y, uint32_t sx, uint32_t sy, const uint32_t* src, uint8_t* tgt)
{
	uint32_t block[16];	// input
	uint32_t n = 0;

	// Transfer linear image to a 4x4 block
	for (uint32_t i = 0; i < 4; i++) for (uint32_t k = 0; k < 4; k++) {
		if (i < sx && k < sy) block[n++] = src[k + i * width];
		else block[n++] = src[0];
	}
	// Store alpha to compressed block
	for (uint32_t k = 0, i = 0; k < 8; k++, i += 2) 
		tgt[k] = (uint8_t)((block[i] & 0xF0000000) >> 28) | ((block[i + 1] & 0xF0000000) >> 24);
	
	// Store color to compressed block
	stb_compress_dxt_block((unsigned char*)(tgt + 8), (unsigned char*)block, 0, 0);
}


// ===================================================================================================
//
void ddsCompressBC3Block(uint32_t width, uint32_t x, uint32_t y, uint32_t sx, uint32_t sy, const uint32_t* src, uint8_t* tgt)
{
	uint32_t block[16];	// input
	uint32_t n = 0;

	// Transfer linear image to a 4x4 block
	for (uint32_t i = 0; i < 4; i++) for (uint32_t k = 0; k < 4; k++) {
		if (i < sx && k < sy) block[n++] = src[k + i * width];
		else block[n++] = src[0];
	}

	// Compress block
	//stb_compress_bc4_block(tgt, ((uint8_t*)block) + 3);
	//stb_compress_dxt_block(((uint8_t*)tgt) + 8, (uint8_t*)block, 0, 0);
	stb_compress_dxt_block(((uint8_t*)tgt), (uint8_t*)block, 1, 0);
}


// ===================================================================================================
//
void ddsCompressBC4Block(uint32_t width, uint32_t x, uint32_t y, uint32_t sx, uint32_t sy, const uint8_t* src, uint8_t* tgt)
{
	uint8_t block[16];	// input
	uint32_t n = 0;
	// Transfer linear image to a 4x4 block
	for (uint32_t i = 0; i < 4; i++) for (uint32_t k = 0; k < 4; k++) {
		if (i < sx && k < sy) block[n++] = src[k + i * width];
		else block[n++] = src[0];
	}
	// Compress block
	stb_compress_bc4_block(tgt, block);
}


// ===================================================================================================
//
void ddsCompressBC5Block(uint32_t width, uint32_t x, uint32_t y, uint32_t sx, uint32_t sy, const uint16_t* src, uint8_t* tgt)
{
	uint16_t block[16];	// input
	uint32_t n = 0;
	// Transfer linear image to a 4x4 block
	for (uint32_t i = 0; i < 4; i++) for (uint32_t k = 0; k < 4; k++) {
		if (i < sx && k < sy) block[n++] = src[k + i * width];
		else block[n++] = src[0];
	}
	// Compress block
	stb_compress_bc5_block(tgt, (const uint8_t*)block);
}


// ===================================================================================================
// Compress BC1,BC2,BC3 levels from R8G8B8A8 data
// Compress BC4 levels from R8 data
// Compress BC5 levels from R8G8 data
//
bool ddsCompressLevel(uint32_t width, uint32_t height, VkFormat cmpfmt, const uint8_t* pUncomp, uint8_t* pComp, bool bIgnoreAlpha)
{
	bIgnoreAlpha |= (cmpfmt == VK_FORMAT_BC1_RGB_UNORM_BLOCK);

	// Find out a proper compressor
	bool bBC1 = (cmpfmt == VK_FORMAT_BC1_RGB_UNORM_BLOCK) || (cmpfmt == VK_FORMAT_BC1_RGBA_UNORM_BLOCK);
	bool bBC2 = (cmpfmt == VK_FORMAT_BC2_UNORM_BLOCK);
	bool bBC3 = (cmpfmt == VK_FORMAT_BC3_UNORM_BLOCK);
	bool bBC4 = (cmpfmt == VK_FORMAT_BC4_UNORM_BLOCK) || (cmpfmt == VK_FORMAT_BC4_SNORM_BLOCK);
	bool bBC5 = (cmpfmt == VK_FORMAT_BC5_UNORM_BLOCK) || (cmpfmt == VK_FORMAT_BC5_SNORM_BLOCK);

	if (!bBC1 && !bBC2 && !bBC3 && !bBC4 && !bBC5) {
		VkLogErr("[VK][ERR] ddsCompressLevel() Requested format [0x%X] not supported", cmpfmt);
		return false;
	}

	const uint32_t nX = ddsCompSize(width) >> 2;	// Number of blocks
	const uint32_t nY = ddsCompSize(height) >> 2;	// Number of blocks
	const uint32_t sX = std::min(4u, width);		// Active pixels in a block
	const uint32_t sY = std::min(4u, height);		// Active pixels in a block

	uint32_t  bits_per_pixel = 32; //Uncompressed
	if (bBC5) bits_per_pixel = 16;
	if (bBC4) bits_per_pixel = 8;
	
	const uint32_t bytes_per_row = (bits_per_pixel * width) >> 3;

	for (uint32_t y = 0; y < nY; y++) {

		const uint32_t* p32 = (const uint32_t*)pUncomp;
		const uint16_t* p16 = (const uint16_t*)pUncomp;
		const uint8_t*  p8  = (const uint8_t*)pUncomp;

		for (uint32_t x = 0; x < nX; x++)
		{
			if (bBC1) {
				ddsCompressBC1Block(width, x, y, sX, sY, p32, pComp, !bIgnoreAlpha);
				pComp += 8;			// 64bits/8bytes per block
				p32 += 4;			// Advance X pixels to next block
			} else 	
			if (bBC2) {			
				ddsCompressBC2Block(width, x, y, sX, sY, p32, pComp);			
				pComp += 16;		// 128bits per block
				p32 += 4;			// Advance X pixels to next block
			} else
			if (bBC3) {
				ddsCompressBC3Block(width, x, y, sX, sY, p32, pComp);			
				pComp += 16;		// 128bits per block
				p32 += 4;			// Advance X pixels to next block
			} else
			if (bBC4) {
				ddsCompressBC4Block(width, x, y, sX, sY, p8, pComp);
				pComp += 8;			// 64bits/8bytes per block
				p8 += 4;			// Advance X pixels to next block
			} else
			if (bBC5) {
				ddsCompressBC5Block(width, x, y, sX, sY, p16, pComp);
				pComp += 16;		// 128bits per block
				p16 += 4;			// Advance X pixels to next block
			}
		}
		pUncomp += (bytes_per_row * 4); // Advance 4 rows to next line of blocks
	}
	return true;
}


VkFormat ddsDecompressFormat(VkFormat fmt)
{
	if (fmt == VK_FORMAT_BC4_UNORM_BLOCK) return VK_FORMAT_R8_UNORM;
	if (fmt == VK_FORMAT_BC4_SNORM_BLOCK) return VK_FORMAT_R8_UNORM;
	if (fmt == VK_FORMAT_BC5_UNORM_BLOCK) return VK_FORMAT_R8G8_UNORM;
	if (fmt == VK_FORMAT_BC5_SNORM_BLOCK) return VK_FORMAT_R8G8_UNORM;
	return VK_FORMAT_R8G8B8A8_UNORM;
}


// Output format 0xAABBGGRR
//
void ddsDecompressBC1Block(const BC1Block* block, uint32_t* data_out, uint32_t pitch)
{
	uint16_t alpha;
	uint16_t r0, g0, b0;
	uint16_t r1, g1, b1;
	uint16_t r2, g2, b2;
	uint16_t r3, g3, b3;

	ddsGetRGB565(block->color0, r0, g0, b0);
	ddsGetRGB565(block->color1, r1, g1, b1);

	if (block->color0 <= block->color1) {
		r2 = (r0 + r1) >> 1; g2 = (g0 + g1) >> 1; b2 = (b0 + b1) >> 1;
		r3 = 0;	g3 = 0;	b3 = 0;
		alpha = 0;
	} else {
		r2 = ((r0 << 1) + r1) / 3; g2 = ((g0 << 1) + g1) / 3; b2 = ((b0 << 1) + b1) / 3;
		r3 = ((r1 << 1) + r0) / 3; g3 = ((g1 << 1) + g0) / 3; b3 = ((b1 << 1) + b0) / 3;
		alpha = 255;
	}

	uint32_t color[4];
	color[0] = ddsMakeRGBA((uint8_t)r0, (uint8_t)g0, (uint8_t)b0, (uint8_t)255);
	color[1] = ddsMakeRGBA((uint8_t)r1, (uint8_t)g1, (uint8_t)b1, (uint8_t)255);
	color[2] = ddsMakeRGBA((uint8_t)r2, (uint8_t)g2, (uint8_t)b2, (uint8_t)255);
	color[3] = ddsMakeRGBA((uint8_t)r3, (uint8_t)g3, (uint8_t)b3, (uint8_t)alpha);	// Transparency

	for (int i = 0; i < 4; i++) {
		data_out[0] = color[(block->row[i] >> 0) & 0x3];
		data_out[1] = color[(block->row[i] >> 2) & 0x3];
		data_out[2] = color[(block->row[i] >> 4) & 0x3];
		data_out[3] = color[(block->row[i] >> 6) & 0x3];
		data_out += pitch;
	}
}


void ddsDecompressBC4Block(const BC4Block* block, uint8_t* data_out, uint32_t pitch, uint32_t badding)
{
	uint8_t alpha[8];
	uint16_t alpha0 = alpha[0] = block->alpha0;
	uint16_t alpha1 = alpha[1] = block->alpha1;
	uint64_t Indices = 0; memcpy(&Indices, &block->indices[0], 6);

	if (alpha0 > alpha1) {
		alpha[2] = uint8_t((6 * alpha0 + 1 * alpha1) / 7);
		alpha[3] = uint8_t((5 * alpha0 + 2 * alpha1) / 7);
		alpha[4] = uint8_t((4 * alpha0 + 3 * alpha1) / 7);
		alpha[5] = uint8_t((3 * alpha0 + 4 * alpha1) / 7);
		alpha[6] = uint8_t((2 * alpha0 + 5 * alpha1) / 7);
		alpha[7] = uint8_t((1 * alpha0 + 6 * alpha1) / 7);
	} else {
		alpha[2] = uint8_t((4 * alpha0 + 1 * alpha1) / 5);
		alpha[3] = uint8_t((3 * alpha0 + 2 * alpha1) / 5);
		alpha[4] = uint8_t((2 * alpha0 + 3 * alpha1) / 5);
		alpha[5] = uint8_t((1 * alpha0 + 4 * alpha1) / 5);
		alpha[6] = uint8_t(0);
		alpha[7] = uint8_t(255);
	}
	for (uint32_t m = 0, i = 0; i < 4; i++) {
		for (uint32_t x = 0, k = 0; k < 4; k++) {
			data_out[x] = alpha[(Indices >> m) & 0x7];
			x += badding; m += 3;
		}
		data_out += pitch;
	}
}


void ddsDecompressBC2Block(const BC2Block* block, uint32_t* data_out, uint32_t pitch)
{
	ddsDecompressBC1Block(&block->bc1, data_out, pitch);

	for (uint32_t i = 0; i < 4; i++) {
		data_out[0] &= 0x00FFFFFF; data_out[0] |= ((block->alpha[i] >> 0) & 0x0F) << 28;
		data_out[1] &= 0x00FFFFFF; data_out[1] |= ((block->alpha[i] >> 4) & 0x0F) << 28;
		data_out[2] &= 0x00FFFFFF; data_out[2] |= ((block->alpha[i] >> 8) & 0x0F) << 28;
		data_out[3] &= 0x00FFFFFF; data_out[3] |= ((block->alpha[i] >> 12) & 0x0F) << 28;
		data_out += pitch;
	}
}


void ddsDecompressBC3Block(const BC3Block* block, uint32_t* data_out, uint32_t pitch)
{
	ddsDecompressBC1Block(&block->bc1, data_out, pitch);
	ddsDecompressBC4Block(&block->alpha, ((uint8_t*)data_out) + 3, pitch<<2, 4);
}


void ddsDecompressBC5Block(const BC5Block* block, uint8_t* data_out, uint32_t pitch)
{
	ddsDecompressBC4Block(&block->red, data_out, pitch, 2);
	ddsDecompressBC4Block(&block->green, data_out + 1, pitch, 2);
}

bool ddsDecompressLevel(uint32_t w, uint32_t h, VkFormat cmpfmt, VkFormat& ucfmt, uint32_t& nCh, const uint8_t* data, std::vector<uint8_t> &dout)
{
	uint32_t wb = w >> 2; // Block count
	uint32_t hb = h >> 2; // Block count

	// Find out a proper compressor
	bool bBC1 = (cmpfmt == VK_FORMAT_BC1_RGB_UNORM_BLOCK) || (cmpfmt == VK_FORMAT_BC1_RGBA_UNORM_BLOCK);
	bool bBC2 = (cmpfmt == VK_FORMAT_BC2_UNORM_BLOCK);
	bool bBC3 = (cmpfmt == VK_FORMAT_BC3_UNORM_BLOCK);
	bool bBC4 = (cmpfmt == VK_FORMAT_BC4_UNORM_BLOCK) || (cmpfmt == VK_FORMAT_BC4_SNORM_BLOCK);
	bool bBC5 = (cmpfmt == VK_FORMAT_BC5_UNORM_BLOCK) || (cmpfmt == VK_FORMAT_BC5_SNORM_BLOCK);

	if (!bBC1 && !bBC2 && !bBC3 && !bBC4 && !bBC5) {
		VkLogErr("[VK][ERR] ddsDecompressLevel() Requested format [0x%X] not supported", cmpfmt);
		return false;
	}

	const BC1Block* pBC1 = (const BC1Block*)data;
	const BC2Block* pBC2 = (const BC2Block*)data;
	const BC3Block* pBC3 = (const BC3Block*)data;
	const BC4Block* pBC4 = (const BC4Block*)data;
	const BC5Block* pBC5 = (const BC5Block*)data;

	ucfmt = ddsDecompressFormat(cmpfmt);
	dout.resize(ddsGetImageByteCount(w, h, ucfmt, 1));
	
	uint32_t* p32 = (uint32_t*)dout.data();
	uint8_t*  p8  = (uint8_t*)dout.data();
	uint32_t k = 0;

	for (uint32_t y = 0; y < hb; y++) {
		for (uint32_t x = 0; x < wb; x++) {
			if (bBC1) {
				ddsDecompressBC1Block(&pBC1[k++], p32, w);
				p32 += 4;	// Advance to next block on a side;
			}
			if (bBC2) {
				ddsDecompressBC2Block(&pBC2[k++], p32, w);
				p32 += 4;	// Advance to next block on a side;
			}
			if (bBC3) {
				ddsDecompressBC3Block(&pBC3[k++], p32, w);
				p32 += 4;	// Advance to next block on a side;
			}
			if (bBC4) {
				ddsDecompressBC4Block(&pBC4[k++], p8, w);
				p8 += 4;	// Advance to next block on a side;
			}
			if (bBC5) {
				ddsDecompressBC5Block(&pBC5[k++], p8, w<<1);
				p8 += 8;	// Advance to next block on a side;
			}
		}

		// Advance additional 3 rows to start new set of lines
		if (bBC1 || bBC2 || bBC3) p32 += (3 * w); 
		if (bBC4) p8 += (3 * w);
		if (bBC5) p8 += (6 * w);
	}

	return true;
}


VkFormat ddsGetFormat(const DdsHeader& hdr)
{
	// Some sanity checks
	if (hdr.size != sizeof(DdsHeader)) return VK_FORMAT_UNDEFINED;
	if (hdr.ddspf.size != sizeof(DdsPixelFormat)) return VK_FORMAT_UNDEFINED;

	bool bAlpha = hdr.ddspf.flags & 0x1;
	bool bAlphaOnly = hdr.ddspf.flags & 0x2;
	bool bFourCC = hdr.ddspf.flags & 0x4;		// dwFourCC field valid (Compressed Format)
	bool bLuminance = hdr.ddspf.flags & 0x20000;

	if (bFourCC)  for (auto &x : g_VkDX) if (x.second.fourCC == hdr.ddspf.fourCC) return x.first;
	if (bAlphaOnly) return VK_FORMAT_R8_UNORM;
	if (bLuminance) {
		if (bAlpha) return VK_FORMAT_R8G8_UNORM;
		else		return VK_FORMAT_R8_UNORM;
	}	
	for (auto &x : g_VkDX) {
		if ((x.second.am == hdr.ddspf.aBitMask) &&
			(x.second.rm == hdr.ddspf.rBitMask) &&
			(x.second.gm == hdr.ddspf.gBitMask) &&
			(x.second.bm == hdr.ddspf.bBitMask)) {
			return x.first;
		}
	}	
	return VK_FORMAT_UNDEFINED;
}
