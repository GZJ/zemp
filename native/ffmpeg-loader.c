/* Keep optional FFmpeg dependencies private to the module directory.
   SPDX-License-Identifier: GPL-3.0-or-later */
#include <windows.h>
#include "emacs-module.h"

int plugin_is_GPL_compatible;
extern IMAGE_DOS_HEADER __ImageBase;

int emacs_module_init(struct emacs_runtime *runtime)
{
    wchar_t path[32768];
    DWORD n = GetModuleFileNameW((HMODULE)&__ImageBase, path, 32768);
    if (!n || n >= 32768) return 1;
    wchar_t *name = wcsrchr(path, L'\\');
    const wchar_t core[] = L"zemp-ffmpeg-core.dll";
    if (!name || name + 1 - path > 32768 - sizeof(core)/sizeof(*core)) return 1;
    memcpy(name + 1, core, sizeof core);
    HMODULE mod = LoadLibraryExW(path, NULL, LOAD_LIBRARY_SEARCH_DLL_LOAD_DIR |
                                            LOAD_LIBRARY_SEARCH_SYSTEM32);
    if (!mod) return 2;
    typedef int (*init_fn)(struct emacs_runtime *);
    init_fn init = (init_fn)GetProcAddress(mod, "emacs_module_init");
    /* Emacs retains function pointers into the core for its lifetime. */
    if (!init) { FreeLibrary(mod); return 3; }
    return init(runtime);
}
