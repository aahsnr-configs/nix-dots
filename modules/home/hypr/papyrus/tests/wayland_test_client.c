#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <signal.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/wait.h>
#include <unistd.h>
#include <wayland-client.h>

#include "xdg-shell-client-protocol.h"

static volatile sig_atomic_t g_running = 1;

static void handle_sig(int sig) {
    (void)sig;
    g_running = 0;
}

typedef enum {
    PATTERN_SOLID = 0,
    PATTERN_QUADRANTS,
} RenderPattern;

typedef struct {
    struct wl_display*    display;
    struct wl_registry*   registry;
    struct wl_compositor* compositor;
    uint32_t              compositor_version;
    struct wl_shm*        shm;
    struct xdg_wm_base*   wm_base;
    struct wl_surface*    surface;
    struct xdg_surface*   xdg_surface;
    struct xdg_toplevel*  toplevel;
    int                   width;
    int                   height;
    int                   pending_w;
    int                   pending_h;
    int                   shrink_px;
    uint32_t              argb;
    RenderPattern         pattern;
    const char*           title;
    const char*           app_id;
    const char*           size_file;
    const char*           self_exe;
    const char*           spawn_child_title;
    pid_t                 child_pid;
} AppState;

static void buffer_release(void* data, struct wl_buffer* buffer) {
    (void)data;
    wl_buffer_destroy(buffer);
}

static const struct wl_buffer_listener g_buffer_listener = {
    .release = buffer_release,
};

static uint32_t premultiply_argb(uint32_t argb) {
    uint32_t a = (argb >> 24) & 0xFFu;
    uint32_t r = (((argb >> 16) & 0xFFu) * a + 127u) / 255u;
    uint32_t g = (((argb >> 8) & 0xFFu) * a + 127u) / 255u;
    uint32_t b = ((argb & 0xFFu) * a + 127u) / 255u;
    return (a << 24) | (r << 16) | (g << 8) | b;
}

static void write_size_file_atomic(const char* path, int w, int h) {
    if (!path || !path[0])
        return;
    char tmp_path[PATH_MAX];
    const int n = snprintf(tmp_path, sizeof(tmp_path), "%s.tmp.%ld", path, (long)getpid());
    if (n <= 0 || (size_t)n >= sizeof(tmp_path))
        return;
    FILE* f = fopen(tmp_path, "w");
    if (!f)
        return;
    const int ok = (fprintf(f, "%d %d\n", w, h) > 0) && (fflush(f) == 0);
    if (fclose(f) != 0 || !ok) {
        unlink(tmp_path);
        return;
    }
    if (rename(tmp_path, path) != 0)
        unlink(tmp_path);
}

static void fill_pixels(uint32_t* pixels, int w, int h, RenderPattern pattern, uint32_t argb) {
    if (pattern == PATTERN_QUADRANTS) {
        // 4 distinct quadrant colors + crisp white outer border so UV crop/smear cannot hide:
        //   TL: Red    (238,  34,  34)
        //   TR: Green  ( 34, 238,  34)
        //   BL: Blue   ( 34,  68, 238)
        //   BR: Yellow (238, 238,  34)
        //   Border: White (255, 255, 255)
        const uint32_t col_tl  = 0xFFEE2222u;
        const uint32_t col_tr  = 0xFF22EE22u;
        const uint32_t col_bl  = 0xFF2244EEu;
        const uint32_t col_br  = 0xFFEEEE22u;
        const uint32_t col_bdr = 0xFFFFFFFFu;

        const int half_w = w / 2;
        const int half_h = h / 2;
        int       bdr    = (w < h ? w : h) / 40;
        if (bdr < 4)
            bdr = 4;
        if (bdr > 12)
            bdr = 12;

        for (int y = 0; y < h; ++y) {
            uint32_t* row = pixels + (size_t)y * (size_t)w;
            const bool y_edge = (y < bdr || y >= h - bdr);
            const bool top    = (y < half_h);
            for (int x = 0; x < w; ++x) {
                if (y_edge || x < bdr || x >= w - bdr) {
                    row[x] = col_bdr;
                } else if (top) {
                    row[x] = (x < half_w) ? col_tl : col_tr;
                } else {
                    row[x] = (x < half_w) ? col_bl : col_br;
                }
            }
        }
        return;
    }

    const uint32_t fill  = premultiply_argb(argb);
    const size_t   count = (size_t)w * (size_t)h;
    for (size_t i = 0; i < count; ++i)
        pixels[i] = fill;
}

static void render_frame(AppState* app) {
    if (app->width <= 0 || app->height <= 0 || app->width > 16384 || app->height > 16384 || !app->shm || !app->surface)
        return;

    const int    stride = app->width * 4;
    const size_t size   = (size_t)stride * (size_t)app->height;
    if (size == 0 || size > (size_t)INT32_MAX)
        return;

    int fd = memfd_create("papyrus-test-shm", MFD_CLOEXEC);
    if (fd < 0)
        return;
    if (ftruncate(fd, (off_t)size) < 0) {
        close(fd);
        return;
    }

    uint32_t* pixels = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (pixels == MAP_FAILED) {
        close(fd);
        return;
    }

    fill_pixels(pixels, app->width, app->height, app->pattern, app->argb);
    munmap(pixels, size);

    struct wl_shm_pool* pool = wl_shm_create_pool(app->shm, fd, (int32_t)size);
    close(fd);
    if (!pool)
        return;
    struct wl_buffer* buffer = wl_shm_pool_create_buffer(pool, 0, app->width, app->height, stride, WL_SHM_FORMAT_ARGB8888);
    wl_shm_pool_destroy(pool);
    if (!buffer)
        return;

    wl_buffer_add_listener(buffer, &g_buffer_listener, app);

    const bool is_opaque = (app->pattern == PATTERN_QUADRANTS) || (((app->argb >> 24) & 0xFFu) == 0xFFu);
    if (is_opaque) {
        struct wl_region* opaque = wl_compositor_create_region(app->compositor);
        if (opaque) {
            wl_region_add(opaque, 0, 0, app->width, app->height);
            wl_surface_set_opaque_region(app->surface, opaque);
            wl_region_destroy(opaque);
        }
    } else {
        wl_surface_set_opaque_region(app->surface, NULL);
    }

    wl_surface_attach(app->surface, buffer, 0, 0);
    if (app->compositor_version >= 4u)
        wl_surface_damage_buffer(app->surface, 0, 0, app->width, app->height);
    else
        wl_surface_damage(app->surface, 0, 0, app->width, app->height);
    wl_surface_commit(app->surface);
}

static void xdg_wm_base_ping(void* data, struct xdg_wm_base* wm_base, uint32_t serial) {
    (void)data;
    xdg_wm_base_pong(wm_base, serial);
}

static const struct xdg_wm_base_listener g_wm_base_listener = {
    .ping = xdg_wm_base_ping,
};

static void xdg_surface_configure(void* data, struct xdg_surface* xdg_surface, uint32_t serial) {
    AppState* app = (AppState*)data;
    xdg_surface_ack_configure(xdg_surface, serial);
    if (app->pending_w > 0)
        app->width = (app->pending_w > app->shrink_px + 32) ? (app->pending_w - app->shrink_px) : app->pending_w;
    if (app->pending_h > 0)
        app->height = (app->pending_h > app->shrink_px + 32) ? (app->pending_h - app->shrink_px) : app->pending_h;
    write_size_file_atomic(app->size_file, app->width, app->height);
    render_frame(app);
    if (app->spawn_child_title && app->spawn_child_title[0] && app->child_pid == 0 && app->self_exe) {
        pid_t pid = fork();
        if (pid == 0) {
            execl(app->self_exe, app->self_exe, app->spawn_child_title, "0xFF997744", "640", "480", (char*)NULL);
            _exit(127);
        } else if (pid > 0) {
            app->child_pid = pid;
        }
    }
}

static const struct xdg_surface_listener g_xdg_surface_listener = {
    .configure = xdg_surface_configure,
};

static void xdg_toplevel_configure(void* data, struct xdg_toplevel* toplevel, int32_t width, int32_t height, struct wl_array* states) {
    (void)toplevel;
    (void)states;
    AppState* app  = (AppState*)data;
    app->pending_w = width;
    app->pending_h = height;
}

static void xdg_toplevel_close(void* data, struct xdg_toplevel* toplevel) {
    (void)data;
    (void)toplevel;
    g_running = 0;
}

static const struct xdg_toplevel_listener g_xdg_toplevel_listener = {
    .configure = xdg_toplevel_configure,
    .close     = xdg_toplevel_close,
};

static void registry_global(void* data, struct wl_registry* registry, uint32_t name, const char* interface, uint32_t version) {
    AppState* app = (AppState*)data;
    if (strcmp(interface, wl_compositor_interface.name) == 0) {
        const uint32_t bind_ver = (version < 4u) ? version : 4u;
        app->compositor         = wl_registry_bind(registry, name, &wl_compositor_interface, bind_ver);
        app->compositor_version = app->compositor ? bind_ver : 0u;
    } else if (strcmp(interface, wl_shm_interface.name) == 0) {
        app->shm = wl_registry_bind(registry, name, &wl_shm_interface, 1);
    } else if (strcmp(interface, xdg_wm_base_interface.name) == 0) {
        app->wm_base = wl_registry_bind(registry, name, &xdg_wm_base_interface, 1);
        if (app->wm_base)
            xdg_wm_base_add_listener(app->wm_base, &g_wm_base_listener, app);
    }
}

static void registry_global_remove(void* data, struct wl_registry* registry, uint32_t name) {
    (void)data;
    (void)registry;
    (void)name;
}

static const struct wl_registry_listener g_registry_listener = {
    .global        = registry_global,
    .global_remove = registry_global_remove,
};

int main(int argc, char** argv) {
    const char*   pos_args[5]       = {NULL, NULL, NULL, NULL, NULL};
    int           pos_count         = 0;
    RenderPattern pattern           = PATTERN_SOLID;
    const char*   app_id            = "papyrus-test";
    const char*   spawn_child_title = NULL;
    int           shrink_px         = 0;

    for (int i = 1; i < argc; ++i) {
        if (strcmp(argv[i], "--pattern") == 0 && i + 1 < argc) {
            const char* mode = argv[++i];
            if (strcmp(mode, "quadrants") == 0)
                pattern = PATTERN_QUADRANTS;
            else if (strcmp(mode, "solid") == 0)
                pattern = PATTERN_SOLID;
            else {
                fprintf(stderr, "wayland_test_client: unknown --pattern '%s'\n", mode);
                return 2;
            }
        } else if (strcmp(argv[i], "--app-id") == 0 && i + 1 < argc) {
            app_id = argv[++i];
        } else if (strcmp(argv[i], "--spawn-child-title") == 0 && i + 1 < argc) {
            spawn_child_title = argv[++i];
        } else if (strcmp(argv[i], "--shrink-px") == 0 && i + 1 < argc) {
            shrink_px = atoi(argv[++i]);
            if (shrink_px < 0)
                shrink_px = 0;
        } else if (pos_count < 5) {
            pos_args[pos_count++] = argv[i];
        }
    }

    if (pos_count < 2) {
        fprintf(stderr, "Usage: %s <title> <0xAARRGGBB> [w] [h] [size_file] [--pattern solid|quadrants] [--app-id id] [--spawn-child-title title] [--shrink-px N]\n", argv[0]);
        return 2;
    }

    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = handle_sig;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = 0; // explicitly omit SA_RESTART so SIGTERM interrupts wl_display_dispatch immediately
    sigaction(SIGTERM, &sa, NULL);
    sigaction(SIGINT, &sa, NULL);

    AppState app;
    memset(&app, 0, sizeof(app));
    app.title             = pos_args[0];
    app.app_id            = app_id;
    app.argb              = (uint32_t)strtoul(pos_args[1], NULL, 0);
    app.width             = (pos_count > 2) ? atoi(pos_args[2]) : 640;
    app.height            = (pos_count > 3) ? atoi(pos_args[3]) : 480;
    app.shrink_px         = shrink_px;
    app.size_file         = (pos_count > 4) ? pos_args[4] : NULL;
    app.pattern           = pattern;
    app.self_exe          = argv[0];
    app.spawn_child_title = spawn_child_title;

    int rc      = 0;
    app.display = wl_display_connect(NULL);
    if (!app.display) {
        fprintf(stderr, "wayland_test_client: failed to connect to Wayland display\n");
        return 1;
    }

    app.registry = wl_display_get_registry(app.display);
    if (!app.registry) {
        rc = 1;
        goto cleanup;
    }
    wl_registry_add_listener(app.registry, &g_registry_listener, &app);
    if (wl_display_roundtrip(app.display) < 0) {
        fprintf(stderr, "wayland_test_client: wl_display_roundtrip failed\n");
        rc = 1;
        goto cleanup;
    }

    if (!app.compositor || !app.shm || !app.wm_base) {
        fprintf(stderr, "wayland_test_client: missing compositor/shm/xdg_wm_base\n");
        rc = 1;
        goto cleanup;
    }

    app.surface = wl_compositor_create_surface(app.compositor);
    if (!app.surface) {
        rc = 1;
        goto cleanup;
    }
    app.xdg_surface = xdg_wm_base_get_xdg_surface(app.wm_base, app.surface);
    if (!app.xdg_surface) {
        rc = 1;
        goto cleanup;
    }
    xdg_surface_add_listener(app.xdg_surface, &g_xdg_surface_listener, &app);

    app.toplevel = xdg_surface_get_toplevel(app.xdg_surface);
    if (!app.toplevel) {
        rc = 1;
        goto cleanup;
    }
    xdg_toplevel_add_listener(app.toplevel, &g_xdg_toplevel_listener, &app);
    xdg_toplevel_set_app_id(app.toplevel, app.app_id);
    xdg_toplevel_set_title(app.toplevel, app.title);

    wl_surface_commit(app.surface);
    wl_display_flush(app.display);

    while (g_running && wl_display_dispatch(app.display) != -1) {
    }

cleanup:
    if (app.child_pid > 0) {
        kill(app.child_pid, SIGTERM);
        waitpid(app.child_pid, NULL, 0);
    }
    if (app.toplevel)
        xdg_toplevel_destroy(app.toplevel);
    if (app.xdg_surface)
        xdg_surface_destroy(app.xdg_surface);
    if (app.surface)
        wl_surface_destroy(app.surface);
    if (app.wm_base)
        xdg_wm_base_destroy(app.wm_base);
    if (app.shm)
        wl_shm_destroy(app.shm);
    if (app.compositor)
        wl_compositor_destroy(app.compositor);
    if (app.registry)
        wl_registry_destroy(app.registry);
    wl_display_disconnect(app.display);
    return rc;
}
