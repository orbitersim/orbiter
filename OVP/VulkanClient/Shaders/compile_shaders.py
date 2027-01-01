#!/usr/bin/env python3
"""
Temporary dev helper to compile GLSL shaders in this directory into *Spv.h
C++ headers (using glslc, with glslangValidator fallback).

NOTE: Temporary convenience script - to be removed once shader compilation is
wired into CMake or replaced by a proper asset build step.

Usage:
    python compile_shaders.py                  # rebuild all shaders here
    python compile_shaders.py MeshBasic.frag   # rebuild specific shader(s)
"""

import os
import shutil
import struct
import subprocess
import sys
import tempfile
from pathlib import Path

STAGES = {
    ".vert": "Vert",
    ".frag": "Frag",
    ".comp": "Comp",
    ".geom": "Geom",
    ".tesc": "Tesc",
    ".tese": "Tese",
}


def find_compiler():
    sdk = os.environ.get("VULKAN_SDK", "")
    sdk_bins = [Path(sdk) / "Bin", Path(sdk) / "bin"] if sdk else []

    for tool in ("glslc", "glslangValidator"):
        found = shutil.which(tool)
        if found:
            return tool, found
        for d in sdk_bins:
            for ext in ("", ".exe"):
                cand = d / (tool + ext)
                if cand.is_file():
                    return tool, str(cand)
    sys.exit("Error: neither glslc nor glslangValidator found (install Vulkan SDK or add to PATH).")


def compile_shader(tool: str, exe: str, src: Path) -> bytes:
    with tempfile.NamedTemporaryFile(suffix=".spv", delete=False) as tf:
        spv_path = Path(tf.name)
    try:
        if tool == "glslc":
            cmd = [exe, "-O", str(src), "-o", str(spv_path)]
        else:
            cmd = [exe, "-V", str(src), "-o", str(spv_path)]
        res = subprocess.run(cmd, capture_output=True, text=True)
        if res.returncode != 0:
            sys.stderr.write(res.stdout + res.stderr)
            sys.exit(f"Failed to compile {src.name}")
        return spv_path.read_bytes()
    finally:
        spv_path.unlink(missing_ok=True)


def write_header(src: Path, spv: bytes) -> Path:
    stage = STAGES[src.suffix.lower()]
    hdr_name = f"{src.stem}{stage}Spv.h"
    sym_name = f"g_{src.stem}{stage}Spv"
    guard = f"__VKCLIENT_{src.stem.upper()}{stage.upper()}SPV_H"

    words = struct.unpack(f"<{len(spv) // 4}I", spv)
    rows = []
    for i in range(0, len(words), 8):
        rows.append("\t" + ",".join(f"0x{w:08x}" for w in words[i : i + 8]))
    body = ",\n".join(rows)

    text = (
        "// ==============================================================\n"
        f"// {hdr_name}\n"
        f"// Precompiled SPIR-V bytecode for {src.name}\n"
        "// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient\n"
        "// Licensed under the MIT License\n"
        "// ==============================================================\n\n"
        f"#ifndef {guard}\n"
        f"#define {guard}\n\n"
        "#include <cstdint>\n\n"
        f"static constexpr uint32_t {sym_name}[] = {{\n"
        f"{body}\n"
        "};\n\n"
        f"#endif // !{guard}\n"
    )
    out = src.with_name(hdr_name)
    out.write_text(text, encoding="utf-8")
    return out


def main():
    shader_dir = Path(__file__).resolve().parent
    tool, exe = find_compiler()

    if len(sys.argv) > 1:
        targets = [Path(a) if Path(a).is_file() else shader_dir / a for a in sys.argv[1:]]
    else:
        targets = sorted(p for p in shader_dir.iterdir() if p.suffix.lower() in STAGES)

    for src in targets:
        if not src.is_file() or src.suffix.lower() not in STAGES:
            sys.exit(f"Unsupported or missing shader: {src}")
        spv = compile_shader(tool, exe, src)
        out = write_header(src, spv)
        print(f"{src.name} -> {out.name} ({len(spv)} bytes, {tool})")


if __name__ == "__main__":
    main()
