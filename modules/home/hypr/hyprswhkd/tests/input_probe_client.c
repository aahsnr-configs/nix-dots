#define _GNU_SOURCE
#include <fcntl.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>
#include <wayland-client.h>

#include "xdg-shell-client-protocol.h"

static volatile sig_atomic_t g_running   = 1;
static struct wl_compositor* g_comp      = NULL;
static struct wl_shm*        g_shm       = NULL;
static struct xdg_wm_base*   g_wm_base   = NULL;
static struct wl_seat*       g_seat      = NULL;
static struct wl_keyboard*   g_kb        = NULL;
static struct wl_pointer*    g_ptr       = NULL;
static struct wl_surface*    g_surface   = NULL;
static struct xdg_surface*   g_xdg_surf  = NULL;
static struct xdg_toplevel*  g_toplevel  = NULL;
static struct wl_buffer*     g_buffer    = NULL;
static FILE*                 g_log_file  = NULL;
static int                   g_committed = 0;

static void on_sig(int s) {
    (void)s;
    g_running = 0;
}

static void log_event(const char* kind, uint32_t code, uint32_t state) {
    if (!g_log_file)
        return;
    fprintf(g_log_file, "%s %u %u\n", kind, code, state);
    fflush(g_log_file);
}

static void kb_keymap(void* data, struct wl_keyboard* kb, uint32_t fmt, int32_t fd, uint32_t size) {
    (void)data; (void)kb; (void)fmt; (void)size;
    if (fd >= 0) close(fd);
}
static void kb_enter(void* data, struct wl_keyboard* kb, uint32_t ser, struct wl_surface* surf, struct wl_array* keys) {
    (void)data; (void)kb; (void)ser; (void)surf; (void)keys;
}
static void kb_leave(void* data, struct wl_keyboard* kb, uint32_t ser, struct wl_surface* surf) {
    (void)data; (void)kb; (void)ser; (void)surf;
}
static void kb_key(void* data, struct wl_keyboard* kb, uint32_t ser, uint32_t time, uint32_t key, uint32_t state) {
    (void)data; (void)kb; (void)ser; (void)time;
    log_event("KEY", key, state);
}
static void kb_modifiers(void* data, struct wl_keyboard* kb, uint32_t ser, uint32_t dep, uint32_t lat, uint32_t lck, uint32_t grp) {
    (void)data; (void)kb; (void)ser; (void)dep; (void)lat; (void)lck; (void)grp;
}
static void kb_repeat(void* data, struct wl_keyboard* kb, int32_t rate, int32_t delay) {
    (void)data; (void)kb; (void)rate; (void)delay;
}
static const struct wl_keyboard_listener g_kb_listener = {
    .keymap = kb_keymap, .enter = kb_enter, .leave = kb_leave, .key = kb_key, .modifiers = kb_modifiers, .repeat_info = kb_repeat,
};

static void ptr_enter(void* data, struct wl_pointer* p, uint32_t ser, struct wl_surface* s, wl_fixed_t x, wl_fixed_t y) {
    (void)data; (void)p; (void)ser; (void)s; (void)x; (void)y;
}
static void ptr_leave(void* data, struct wl_pointer* p, uint32_t ser, struct wl_surface* s) {
    (void)data; (void)p; (void)ser; (void)s;
}
static void ptr_motion(void* data, struct wl_pointer* p, uint32_t t, wl_fixed_t x, wl_fixed_t y) {
    (void)data; (void)p; (void)t; (void)x; (void)y;
}
static void ptr_button(void* data, struct wl_pointer* p, uint32_t ser, uint32_t t, uint32_t btn, uint32_t state) {
    (void)data; (void)p; (void)ser; (void)t;
    log_event("BTN", btn, state);
}
static void ptr_axis(void* data, struct wl_pointer* p, uint32_t t, uint32_t axis, wl_fixed_t val) {
    (void)data; (void)p; (void)t; (void)axis; (void)val;
}
static void ptr_frame(void* data, struct wl_pointer* p) { (void)data; (void)p; }
static void ptr_axis_source(void* data, struct wl_pointer* p, uint32_t src) { (void)data; (void)p; (void)src; }
static void ptr_axis_stop(void* data, struct wl_pointer* p, uint32_t t, uint32_t a) { (void)data; (void)p; (void)t; (void)a; }
static void ptr_axis_discrete(void* data, struct wl_pointer* p, uint32_t a, int32_t d) { (void)data; (void)p; (void)a; (void)d; }
static void ptr_axis_v120(void* data, struct wl_pointer* p, uint32_t a, int32_t v) { (void)data; (void)p; (void)a; (void)v; }
static void ptr_axis_rel(void* data, struct wl_pointer* p, uint32_t a, uint32_t dir) { (void)data; (void)p; (void)a; (void)dir; }

static const struct wl_pointer_listener g_ptr_listener = {
    .enter = ptr_enter, .leave = ptr_leave, .motion = ptr_motion, .button = ptr_button, .axis = ptr_axis,
    .frame = ptr_frame, .axis_source = ptr_axis_source, .axis_stop = ptr_axis_stop, .axis_discrete = ptr_axis_discrete,
    .axis_value120 = ptr_axis_v120, .axis_relative_direction = ptr_axis_rel,
};

static void seat_caps(void* data, struct wl_seat* seat, uint32_t caps) {
    (void)data;
    if ((caps & WL_SEAT_CAPABILITY_KEYBOARD) && !g_kb) {
        g_kb = wl_seat_get_keyboard(seat);
        wl_keyboard_add_listener(g_kb, &g_kb_listener, NULL);
    }
    if ((caps & WL_SEAT_CAPABILITY_POINTER) && !g_ptr) {
        g_ptr = wl_seat_get_pointer(seat);
        wl_pointer_add_listener(g_ptr, &g_ptr_listener, NULL);
    }
}
static void seat_name(void* data, struct wl_seat* seat, const char* name) { (void)data; (void)seat; (void)name; }
static const struct wl_seat_listener g_seat_listener = {.capabilities = seat_caps, .name = seat_name};

static void wm_ping(void* data, struct xdg_wm_base* wm, uint32_t ser) { (void)data; xdg_wm_base_pong(wm, ser); }
static const struct xdg_wm_base_listener g_wm_listener = {.ping = wm_ping};

static struct wl_buffer* create_shm_buffer(int w, int h) {
    const int stride = w * 4;
    const int size   = stride * h;
    int       fd     = memfd_create("probe-shm", MFD_CLOEXEC);
    if (fd < 0 || ftruncate(fd, size) != 0)
        return NULL;
    uint32_t* pixels = mmap(NULL, (size_t)size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (pixels != MAP_FAILED) {
        for (int i = 0; i < w * h; ++i)
            pixels[i] = 0xFF223344u;
        munmap(pixels, (size_t)size);
    }
    struct wl_shm_pool* pool = wl_shm_create_pool(g_shm, fd, size);
    struct wl_buffer*   buf  = wl_shm_pool_create_buffer(pool, 0, w, h, stride, WL_SHM_FORMAT_XRGB8888);
    wl_shm_pool_destroy(pool);
    close(fd);
    return buf;
}

static void xdg_surf_configure(void* data, struct xdg_surface* xs, uint32_t ser) {
    (void)data;
    xdg_surface_ack_configure(xs, ser);
    if (!g_committed && g_shm) {
        g_buffer = create_shm_buffer(400, 300);
        if (g_buffer) {
            wl_surface_attach(g_surface, g_buffer, 0, 0);
            wl_surface_commit(g_surface);
            g_committed = 1;
        }
    }
}
static const struct xdg_surface_listener g_xdg_surf_listener = {.configure = xdg_surf_configure};

static void toplevel_configure(void* data, struct xdg_toplevel* tl, int32_t w, int32_t h, struct wl_array* states) {
    (void)data; (void)tl; (void)w; (void)h; (void)states;
}
static void toplevel_close(void* data, struct xdg_toplevel* tl) { (void)data; (void)tl; g_running = 0; }
static const struct xdg_toplevel_listener g_toplevel_listener = {.configure = toplevel_configure, .close = toplevel_close};

static void reg_global(void* data, struct wl_registry* reg, uint32_t name, const char* iface, uint32_t ver) {
    (void)data;
    if (strcmp(iface, wl_compositor_interface.name) == 0) {
        g_comp = wl_registry_bind(reg, name, &wl_compositor_interface, ver < 4 ? ver : 4);
    } else if (strcmp(iface, wl_shm_interface.name) == 0) {
        g_shm = wl_registry_bind(reg, name, &wl_shm_interface, 1);
    } else if (strcmp(iface, xdg_wm_base_interface.name) == 0) {
        g_wm_base = wl_registry_bind(reg, name, &xdg_wm_base_interface, ver < 2 ? ver : 2);
        xdg_wm_base_add_listener(g_wm_base, &g_wm_listener, NULL);
    } else if (strcmp(iface, wl_seat_interface.name) == 0) {
        g_seat = wl_registry_bind(reg, name, &wl_seat_interface, ver < 5 ? ver : 5);
        wl_seat_add_listener(g_seat, &g_seat_listener, NULL);
    }
}
static void reg_remove(void* data, struct wl_registry* reg, uint32_t name) { (void)data; (void)reg; (void)name; }
static const struct wl_registry_listener g_reg_listener = {.global = reg_global, .global_remove = reg_remove};

int main(int argc, char** argv) {
    const char* log_path = (argc > 1) ? argv[1] : "/tmp/input_probe.log";
    g_log_file           = fopen(log_path, "a");
    if (!g_log_file)
        return 1;

    signal(SIGTERM, on_sig);
    signal(SIGINT, on_sig);

    struct wl_display* dpy = wl_display_connect(NULL);
    if (!dpy)
        return 1;

    struct wl_registry* reg = wl_display_get_registry(dpy);
    wl_registry_add_listener(reg, &g_reg_listener, NULL);
    wl_display_roundtrip(dpy);
    wl_display_roundtrip(dpy);

    if (!g_comp || !g_shm || !g_wm_base)
        return 1;

    g_surface  = wl_compositor_create_surface(g_comp);
    g_xdg_surf = xdg_wm_base_get_xdg_surface(g_wm_base, g_surface);
    xdg_surface_add_listener(g_xdg_surf, &g_xdg_surf_listener, NULL);
    g_toplevel = xdg_surface_get_toplevel(g_xdg_surf);
    xdg_toplevel_add_listener(g_toplevel, &g_toplevel_listener, NULL);
    xdg_toplevel_set_app_id(g_toplevel, "hyprswhkd-probe");
    xdg_toplevel_set_title(g_toplevel, "hyprswhkd-probe");
    wl_surface_commit(g_surface);
    wl_display_roundtrip(dpy);

    while (g_running && wl_display_dispatch(dpy) != -1) {
    }

    if (g_buffer) wl_buffer_destroy(g_buffer);
    if (g_toplevel) xdg_toplevel_destroy(g_toplevel);
    if (g_xdg_surf) xdg_surface_destroy(g_xdg_surf);
    if (g_surface) wl_surface_destroy(g_surface);
    if (g_kb) wl_keyboard_destroy(g_kb);
    if (g_ptr) wl_pointer_destroy(g_ptr);
    if (g_seat) wl_seat_destroy(g_seat);
    wl_display_disconnect(dpy);
    fclose(g_log_file);
    return 0;
}
