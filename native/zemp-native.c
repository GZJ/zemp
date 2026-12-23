/* Zemp in-process audio. SPDX-License-Identifier: GPL-3.0-or-later */
#define MA_NO_NULL
#define MA_NO_ENCODING
#define MA_NO_GENERATION
#define MINIAUDIO_IMPLEMENTATION
#include "miniaudio.h"
#include "emacs-module.h"

#ifdef _WIN32
#define EXPORT /* Both Windows exports are listed in zemp-native.def. */
#else
#define EXPORT __attribute__((visibility("default")))
#endif

EXPORT int plugin_is_GPL_compatible;

/* Only the Emacs thread enters these functions. miniaudio owns all
   streaming and device callbacks; they never retain Lisp references. */
static ma_engine engine;
static ma_sound sound;
static bool opened;

#ifdef ZEMP_FFMPEG
#include "zemp-ffmpeg.h"
#define ZEMP_ENTRY "zemp-ffmpeg--call"
#else
#define ZEMP_ENTRY "zemp-native--call"
#endif

static void close_engine(void)
{
    ma_engine_uninit(&engine);
#ifdef ZEMP_FFMPEG
    ma_resource_manager_uninit(&ff_manager);
#endif
}

static void close_track(void)
{
    if (opened) {
        ma_sound_uninit(&sound);
        close_engine();
        opened = false;
    }
}

static ma_result open_track(const char *path)
{
    close_track();
    ma_engine_config cfg = ma_engine_config_init();
#ifdef ZEMP_FFMPEG
    ma_resource_manager_config rm = ma_resource_manager_config_init();
    rm.ppCustomDecodingBackendVTables = ff_backends;
    rm.customDecodingBackendCount = 1;
    ma_result init = ma_resource_manager_init(&rm, &ff_manager);
    if (init != MA_SUCCESS) return init;
    cfg.pResourceManager = &ff_manager;
#endif
    ma_result rc = ma_engine_init(&cfg, &engine);
#ifdef ZEMP_FFMPEG
    if (rc != MA_SUCCESS) ma_resource_manager_uninit(&ff_manager);
#endif
    if (rc != MA_SUCCESS) return rc;
    const ma_uint32 flags = MA_SOUND_FLAG_STREAM | MA_SOUND_FLAG_NO_SPATIALIZATION;
#ifdef _WIN32
    int n = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, path, -1, NULL, 0);
    wchar_t *wide = n > 0 ? calloc(n, sizeof *wide) : NULL;
    if (wide && MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, path, -1, wide, n))
        rc = ma_sound_init_from_file_w(&engine, wide, flags, NULL, NULL, &sound);
    else
        rc = MA_INVALID_ARGS;
    free(wide);
#else
    rc = ma_sound_init_from_file(&engine, path, flags, NULL, NULL, &sound);
#endif
    if (rc != MA_SUCCESS) close_engine();
    else opened = true;
    return rc;
}

static emacs_value dispatch(emacs_env *e, ptrdiff_t argc, emacs_value *args, void *data)
{
    (void)argc;
    (void)data;
    emacs_value lisp_nil = e->intern(e, "nil");
    ma_result rc = MA_SUCCESS;
#define OP(name) e->eq(e, args[0], e->intern(e, name))
    if (OP("close")) {
        close_track();
    } else if (OP("open")) {
        ptrdiff_t size = 0;
        if (!e->copy_string_contents(e, args[1], NULL, &size)) return lisp_nil;
        char *path = malloc(size);
        if (!path) rc = MA_OUT_OF_MEMORY;
        else {
            if (!e->copy_string_contents(e, args[1], path, &size)) {
                free(path);
                return lisp_nil;
            }
            rc = strlen(path) + 1 == (size_t)size ? open_track(path) : MA_INVALID_ARGS;
            free(path);
        }
    } else if (!opened) {
        rc = MA_INVALID_OPERATION;
    } else if (OP("start")) {
        rc = ma_sound_start(&sound);
    } else if (OP("pause")) {
        rc = ma_sound_stop(&sound);
    } else if (OP("status")) {
        float pos = 0, len = 0;
        rc = ma_sound_get_cursor_in_seconds(&sound, &pos);
        if (rc == MA_SUCCESS) {
            /* Some compressed streams have no reliable duration. */
            ma_sound_get_length_in_seconds(&sound, &len);
            emacs_value fields[] = {
                e->make_float(e, pos), e->make_float(e, len),
                ma_sound_at_end(&sound) ? e->intern(e, "t") : lisp_nil
            };
            return e->funcall(e, e->intern(e, "list"), 3, fields);
        }
    } else if (OP("volume") || OP("seek")) {
        double val = e->extract_float(e, args[1]);
        if (e->non_local_exit_check(e) != emacs_funcall_exit_return) return lisp_nil;
        if (OP("volume") && val >= 0 && val <= 1)
            ma_sound_set_volume(&sound, (float)val);
        else if (OP("seek") && val >= 0 && val < 1e9)
            rc = ma_sound_seek_to_second(&sound, (float)val);
        else rc = MA_INVALID_ARGS;
    } else rc = MA_INVALID_ARGS;
    if (rc != MA_SUCCESS) {
        const char *why = ma_result_description(rc);
        emacs_value msg = e->make_string(e, why, strlen(why));
        emacs_value err = e->funcall(e, e->intern(e, "list"), 1, &msg);
        e->non_local_exit_signal(e, e->intern(e, "error"), err);
    }
    return lisp_nil;
}

EXPORT int emacs_module_init(struct emacs_runtime *runtime)
{
    if (runtime->size < (ptrdiff_t)sizeof *runtime) return 1;
    emacs_env *e = runtime->get_environment(runtime);
    if (e->size < (ptrdiff_t)sizeof *e) return 2;
    emacs_value binding[] = {
        e->intern(e, ZEMP_ENTRY),
        e->make_function(e, 2, 2, dispatch, "Run a Zemp audio operation.", NULL)
    };
    e->funcall(e, e->intern(e, "fset"), 2, binding);
    return e->non_local_exit_check(e) == emacs_funcall_exit_return ? 0 : 3;
}
