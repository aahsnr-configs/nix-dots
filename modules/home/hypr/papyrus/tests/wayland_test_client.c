#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>
#include <wayland-client.h>

#include "xdg-shell-client-protocol.h"

static volatile sig_atomic_t g_running = 1;

static void handle_sig(int sig) {
    (void)sig;
    g_running = 0;
}

typedef struct {
    struct wl_display*    display;
    struct wl_registry*   registry;
    struct wl_compositor* compositor;
    struct wl_shm*        shm;
    struct xdg_wm_base*   wm_base;
    struct wl_surface*    surface;
    struct xdg_surface*   xdg_surface;
    struct xdg_toplevel*  toplevel;
    int                   width;
    int                   height;
    int                   pending_w;
    int                   pending_h;
    uint32_t              argb;
    const char*           title;
    const char*           size_file;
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

    const uint32_t fill  = premultiply_argb(app->argb);
    const size_t   count = (size_t)app->width * (size_t)app->height;
    for (size_t i = 0; i < count; ++i)
        pixels[i] = fill;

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

    if (((app->argb >> 24) & 0xFFu) == 0xFFu) {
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
    wl_surface_damage_buffer(app->surface, 0, 0, app->width, app->height);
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
        app->width = app->pending_w;
    if (app->pending_h > 0)
        app->height = app->pending_h;
    if (app->size_file && app->size_file[0]) {
        FILE* f = fopen(app->size_file, "w");
        if (f) {
            fprintf(f, "%d %d\n", app->width, app->height);
            fclose(f);
        }
    }
    render_frame(app);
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
    if (argc < 3) {
        fprintf(stderr, "Usage: %s <title> <0xAARRGGBB> [w] [h]\n", argv[0]);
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
    app.title     = argv[1];
    app.argb      = (uint32_t)strtoul(argv[2], NULL, 0);
    app.width     = (argc > 3) ? atoi(argv[3]) : 640;
    app.height    = (argc > 4) ? atoi(argv[4]) : 480;
    app.size_file = (argc > 5) ? argv[5] : NULL;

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
    wl_display_roundtrip(app.display);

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
    xdg_toplevel_set_app_id(app.toplevel, "papyrus-test");
    xdg_toplevel_set_title(app.toplevel, app.title);

    wl_surface_commit(app.surface);
    wl_display_flush(app.display);

    while (g_running && wl_display_dispatch(app.display) != -1) {
    }

cleanup:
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
