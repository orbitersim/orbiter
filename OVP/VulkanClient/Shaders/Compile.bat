forfiles /M *.vert /C "glslc.exe -O --target-env=vulkan @file -o @file.spv"
forfiles /M *.frag /C "glslc.exe -O --target-env=vulkan @file -o @file.spv"