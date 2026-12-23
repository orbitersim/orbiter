// Copyright (c) 2026 Gondos
// Licensed under the MIT License

#pragma once
#include "VFSAPI.h"
#include <string>


namespace VFS
{
	void InitVFS();
	std::string GetWritePath();
	bool IsInsideCwd(const char *directory);
};
