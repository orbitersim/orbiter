// ============================================================================================================
// Abstraction and Utility layer
// Part of the ORBITER VISUALISATION PROJECT (OVP)
// Licensed under MIT
//
// Uses stb_dxt compressor by Fabian "ryg" Giesen and other contributors.
// ============================================================================================================
//

#ifndef __ABSTARCT_H
#define __ABSTARCT_H

#include <vulkan/vulkan.h>
#include "VkAPI.h"
#include "DrawAPI.h"
#include "VkLog.h"
#include <algorithm>
#include <vector>
#include <list>
#include <sstream>
#include <map>

struct gcLayoutDesc {
	uint32_t binding;
	VkDescriptorType descType;
	VkShaderStageFlags flags;
};

struct gcSmpDesc {
	uint32_t bind;
	uint32_t flags;
	VkSampler smp;
};

#pragma pack(push, 1)
struct BC1Block {
	uint16_t color0;
	uint16_t color1;
	uint8_t  row[4];
};

struct BC4Block {
	uint8_t	  alpha0;
	uint8_t	  alpha1;
	uint8_t   indices[6];
};

struct BC2Block {
	uint16_t  alpha[4];
	BC1Block  bc1;
};

struct BC3Block {
	BC4Block  alpha;
	BC1Block  bc1;
};

struct BC5Block {
	BC4Block  red;
	BC4Block  green;
};

struct DdsPixelFormat {
	uint32_t size;
	uint32_t flags;
	uint32_t fourCC;
	uint32_t rgbBitCount;
	uint32_t rBitMask;
	uint32_t gBitMask;
	uint32_t bBitMask;
	uint32_t aBitMask;
};

struct DdsHeader {
	uint32_t size;
	uint32_t flags;
	uint32_t height;
	uint32_t width;
	uint32_t pitchOrLinearSize;
	uint32_t depth;
	uint32_t mipMapCount;
	uint32_t reserved1[11];
	DdsPixelFormat ddspf;
	uint32_t caps;
	uint32_t caps2;
	uint32_t caps3;
	uint32_t caps4;
	uint32_t reserved2;
};

struct ddsCode {
	uint32_t fourCC;
	uint32_t rm, gm, bm, am;
	bool alpha;
};
#pragma pack(pop)


extern std::list<VkDescriptorSetLayout> g_Layouts;

constexpr uint32_t MakeFourCC(char a, char b, char c, char d)
{
	return (uint32_t)(uint8_t)a |
		((uint32_t)(uint8_t)b << 8) |
		((uint32_t)(uint8_t)c << 16) |
		((uint32_t)(uint8_t)d << 24);
}



// =========================================================================================
// Basic utility functions
//
double utiGetTime();
VkShaderModule VkLoadShader(VkDevice dev, const char* spirv_filename);



// =========================================================================================
// Set & Layout management
//
void	slmBindUniformToSet(VkDevice dev, VkDescriptorSet set, uint32_t slot, VkBuffer pBuf);
void	slmBindImageToSet(VkDevice dev, VkDescriptorSet set, uint32_t slot, const class VkSurfNative *pImage, VkSampler smp = VK_NULL_HANDLE);

VkDescriptorSet			slmCreateDescriptorSet(VkDevice dev, VkDescriptorSetLayout lo, VkDescriptorPool pool);
VkDescriptorSetLayout	slmCreateSamplerLayout(VkDevice dev, const std::vector<gcSmpDesc> &smp);
VkDescriptorSetLayout	slmCreateLayout(VkDevice dev, const std::vector<gcLayoutDesc> &tex);



// ===================================================================================================
// DDS - Mipmaps and Formats
//
bool		ddsIsCompressed(VkFormat fmt);
uint32_t	ddsGetImageByteCount(uint32_t w, uint32_t h, VkFormat fmt, uint32_t miplvls);
uint32_t	ddsGetLevelCount(uint32_t w, uint32_t h);
uint32_t	ddsGetFormatSize(VkFormat fmt);
VkExtent2D	ddsGetMipmapSize(VkExtent2D orig, uint32_t mip_level);
bool		ddsIsPowerOfTwo(uint32_t w, uint32_t h);
VkFormat	ddsGetFormat(const DdsHeader& hdr);
void		ddsInitMap();
			// nc = number of color channels in data 4, 2 or 1
void		ddsGenerateMipSublevel(uint32_t w, uint32_t h, uint32_t nc, const uint8_t *Src, uint8_t *Tgt);

// ===================================================================================================
// DDS - Compression
//
void		ddsCompressBC1aBlock(uint8_t* tgt, const uint32_t* src);
void		ddsCompressBC1Block(uint32_t width, uint32_t x, uint32_t y, uint32_t sx, uint32_t sy, const uint32_t* src, uint8_t* tgt, bool bEnableAlphaSupport = false);
void		ddsCompressBC2Block(uint32_t width, uint32_t x, uint32_t y, uint32_t sx, uint32_t sy, const uint32_t* src, uint8_t* tgt);
void		ddsCompressBC3Block(uint32_t width, uint32_t x, uint32_t y, uint32_t sx, uint32_t sy, const uint32_t* src, uint8_t* tgt);
void		ddsCompressBC4Block(uint32_t width, uint32_t x, uint32_t y, uint32_t sx, uint32_t sy, const uint8_t* src, uint8_t* tgt);
void		ddsCompressBC5Block(uint32_t width, uint32_t x, uint32_t y, uint32_t sx, uint32_t sy, const uint16_t* src, uint8_t* tgt);
bool		ddsCompressLevel(uint32_t width, uint32_t height, VkFormat cmpfmt, const uint8_t* src, uint8_t* tgt, bool nIgnoreAlpha = false);


// ===============================================================================================
// DDS - DeCompression
//
void		ddsDecompressBC1Block(const BC1Block* block, uint32_t* data_out, uint32_t pitch);
void		ddsDecompressBC2Block(const BC2Block* block, uint32_t* data_out, uint32_t pitch);
void		ddsDecompressBC3Block(const BC3Block* block, uint32_t* data_out, uint32_t pitch);
void		ddsDecompressBC4Block(const BC4Block* block, uint8_t*  data_out, uint32_t pitch, uint32_t badding = 1);
void		ddsDecompressBC5Block(const BC5Block* block, uint8_t*  data_out, uint32_t pitch);
bool		ddsDecompressLevel(uint32_t w, uint32_t h, VkFormat cmpfmt, VkFormat& out_ucfmt, uint32_t& out_nCh, const uint8_t* data, std::vector<uint8_t> &out);
VkFormat	ddsDecompressFormat(VkFormat fmt);


// ===================================================================================================
// msb      - uint32 - 			lsb
//   b3   |   b2  |   b1  |  b0   |	//b0 is the first byte pointed by "uint8*"
//				   rrrrrggggggbbbbb	//VK_FORMAT_R5G6B5_UNORM_PACK16																	
// aaaaaaaabbbbbbbbggggggggrrrrrrrr	//VK_FORMAT_R8G8B8A8_UNORM
// aaaaaaaarrrrrrrrggggggggbbbbbbbb	//VK_FORMAT_B8G8R8A8_UNORM
//				   arrrrrgggggbbbbb	//VK_FORMAT_A1R5G5B5_UNORM_PACK16
//                 rrrrggggbbbbaaaa	//VK_FORMAT_R4G4B4A4_UNORM_PACK16
// ===================================================================================================

// Compressed image size in pixels
inline uint32_t ddsCompSize(uint32_t x)
{
	if (x & 0x3) return (x & 0xFFFFFFFC) + 4;
	return std::max(4u, x);
}

inline void ddsGetRGB565(uint16_t rgb, uint16_t& r, uint16_t& g, uint16_t& b)
{
	r = (rgb & 0xF800) >> 8; r |= r >> 5;
	g = (rgb & 0x07E0) >> 3; g |= g >> 6;
	b = (rgb & 0x001F) << 3; b |= b >> 5;
}

inline void ddsGetARGB1555(uint16_t rgb, uint16_t& r, uint16_t& g, uint16_t& b, uint16_t& a)
{
	a = (rgb & 0x8000) ? 0xFF : 0x00;
	r = (rgb & 0x7C00) >> 7; r |= r >> 5;
	g = (rgb & 0x03E0) >> 2; g |= g >> 5;
	b = (rgb & 0x001F) << 3; b |= b >> 5;
}

inline void ddsGetARGB4444(uint16_t rgb, uint16_t& r, uint16_t& g, uint16_t& b, uint16_t& a)
{
	a = (rgb & 0xF000) >> 8; a |= a >> 4;
	r = (rgb & 0x0F00) >> 4; r |= r >> 4;
	g = (rgb & 0x00F0) >> 0; g |= g >> 4;
	b = (rgb & 0x000F) << 4; b |= b >> 4;
}

inline void ddsGetARGB(uint32_t rgb, uint8_t& r, uint8_t& g, uint8_t& b, uint8_t& a)
{
	a = (rgb & 0xFF000000) >> 24;
	r = (rgb & 0x00FF0000) >> 16;
	g = (rgb & 0x0000FF00) >> 8; 
	b = (rgb & 0x000000FF) >> 0; 
}

inline void ddsGetABGR(uint32_t rgb, uint8_t& r, uint8_t& g, uint8_t& b, uint8_t& a)
{
	a = (rgb & 0xFF000000) >> 24;
	b = (rgb & 0x00FF0000) >> 16;
	g = (rgb & 0x0000FF00) >> 8;
	r = (rgb & 0x000000FF) >> 0;
}

inline uint16_t ddsMakeRGB565(uint16_t r, uint16_t g, uint16_t b)
{
	return ((r << 8) & 0xF800) | ((g << 3) & 0x07E0) | ((b >> 3) & 0x1F);
}

inline uint16_t ddsMakeARGB4444(uint16_t r, uint16_t g, uint16_t b, uint16_t a)
{
	return ((a << 8) & 0xF000 | (r << 4) & 0x0F00) | ((g << 0) & 0x00F0) | ((b >> 4) & 0x000F);
}

inline uint32_t ddsMakeRGBA(uint8_t r, uint8_t g, uint8_t b, uint8_t a)
{
	return (a << 24) | (b << 16) | (g << 8) | r;
}




// ============================================================================================================
// slmBuffer class declaration
// Manager for uniform buffers and sets, will maintain as many buffers as needed.
// Can be updated multiple times per frame
// ============================================================================================================
//
class slmBuffer
{
public:
	struct _buf {
		VkDescriptorSet set = VK_NULL_HANDLE;
		VkBuffer buf = VK_NULL_HANDLE;
		VmaAllocation alloc = VK_NULL_HANDLE;
		uint8_t* pMapped = nullptr;
		uint32_t frame_last_used = 0;
	};



	static VkDescriptorSetLayout layout;

					slmBuffer(uint32_t frames, uint32_t size, bool bSet = true, const char* dbg_name = nullptr);
					~slmBuffer();

	bool			Update(const void* pData, uint32_t datasize = 0, const void* pDataSec = nullptr, uint32_t size_sec = 0);
	uint32_t		Count() const {	return buf.size(); }
	VkBuffer		GetBuffer();
	VkDescriptorSet	GetSet() const;
	VkDescriptorSetLayout GetLayout() { return layout; }

	static void		Destroy();
	static void		Allocate();

private:
	bool					set = false;
	uint32_t				size = 0;
	uint32_t				frames_in_flight = 0;
	std::vector<_buf>		buf;
	std::vector<_buf>::iterator currentIt;
};



void debug_matrix(const oapi::FMATRIX4 *m, bool bOnSceen);


#endif
