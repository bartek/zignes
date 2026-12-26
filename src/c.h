// C headers translated by build.zig (b.addTranslateC) and imported as @import("c").
//
// SDL_cpuinfo.h pulls in arm_neon.h, which zig's translate-c can't parse
// (missing __mfp8 builtin). Disable until upstream fixes it.
#define SDL_DISABLE_ARM_NEON_H 1
#include <SDL2/SDL.h>
#include <SDL2/SDL_ttf.h>
