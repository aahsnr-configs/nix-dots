#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <sys/timerfd.h>
#include <time.h>
#include <unistd.h>
#include <wayland-server.h>
#include <xkbcommon/xkbcommon.h>

#include "linux-dmabuf-v1-server-protocol.h"
#include "xdg-shell-server-protocol.h"

static struct wl_display*      g_display        = NULL;
static dev_t                   g_render_dev     = 0;
static uint32_t                g_configure_ser  = 0;
static uint32_t                g_input_ser      = 1;
static int                     g_frame_timer_fd = -1;
static struct wl_event_source* g_frame_timer    = NULL;
static struct wl_list          g_pending_frames;
static int                     g_timer_armed    = 0;

static struct wl_resource* g_active_surface = NULL;
static struct wl_resource* g_keyboard_res   = NULL;
static struct wl_resource* g_pointer_res    = NULL;
static int                 g_kb_entered     = 0;
static int                 g_ptr_entered    = 0;
static char                g_stdin_buf[4096];
static size_t              g_stdin_len = 0;

typedef struct {
    struct wl_list      link;
    struct wl_resource* cb;
    struct wl_listener  destroy_listener;
} QueuedFrameCb;

static int on_term_signal(int sig, void* data) {
    (void)sig;
    struct wl_display* display = (struct wl_display*)data;
    if (display)
        wl_display_terminate(display);
    return 0;
}

static uint32_t now_ms(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint32_t)(ts.tv_sec * 1000u + ts.tv_nsec / 1000000u);
}

static void arm_frame_timer(void) {
    if (g_frame_timer_fd < 0 || g_timer_armed)
        return;
    struct itimerspec its;
    memset(&its, 0, sizeof(its));
    its.it_value.tv_nsec = 16000000L;
    if (timerfd_settime(g_frame_timer_fd, 0, &its, NULL) == 0)
        g_timer_armed = 1;
}

static void on_queued_frame_cb_destroy(struct wl_listener* listener, void* data) {
    (void)data;
    QueuedFrameCb* item = wl_container_of(listener, item, destroy_listener);
    wl_list_remove(&item->destroy_listener.link);
    wl_list_remove(&item->link);
    free(item);
}

static void queue_frame_callback(struct wl_resource* cb) {
    if (!cb)
        return;
    QueuedFrameCb* item = calloc(1, sizeof(QueuedFrameCb));
    if (!item) {
        wl_callback_send_done(cb, now_ms());
        wl_resource_destroy(cb);
        return;
    }
    item->cb                      = cb;
    item->destroy_listener.notify = on_queued_frame_cb_destroy;
    wl_resource_add_destroy_listener(cb, &item->destroy_listener);
    wl_list_insert(g_pending_frames.prev, &item->link);
    arm_frame_timer();
}

static int on_frame_timer(int fd, uint32_t mask, void* data) {
    (void)mask;
    (void)data;
    uint64_t expirations = 0;
    while (read(fd, &expirations, sizeof(expirations)) < 0 && errno == EINTR) {
    }
    g_timer_armed = 0;

    struct wl_list batch;
    wl_list_init(&batch);
    wl_list_insert_list(&batch, &g_pending_frames);
    wl_list_init(&g_pending_frames);

    const uint32_t ts = now_ms();
    QueuedFrameCb* item;
    QueuedFrameCb* tmp;
    wl_list_for_each_safe(item, tmp, &batch, link) {
        wl_list_remove(&item->destroy_listener.link);
        wl_list_remove(&item->link);
        struct wl_resource* cb = item->cb;
        free(item);
        if (cb) {
            wl_callback_send_done(cb, ts);
            wl_resource_destroy(cb);
        }
    }

    if (!wl_list_empty(&g_pending_frames))
        arm_frame_timer();
    return 0;
}

static void clear_queued_frames(void) {
    QueuedFrameCb* item;
    QueuedFrameCb* tmp;
    wl_list_for_each_safe(item, tmp, &g_pending_frames, link) {
        wl_list_remove(&item->destroy_listener.link);
        wl_list_remove(&item->link);
        free(item);
    }
}

static void maybe_send_seat_enter(void) {
    if (!g_active_surface)
        return;
    if (g_keyboard_res && !g_kb_entered) {
        struct wl_array keys;
        wl_array_init(&keys);
        wl_keyboard_send_enter(g_keyboard_res, ++g_input_ser, g_active_surface, &keys);
        wl_array_release(&keys);
        g_kb_entered = 1;
    }
    if (g_pointer_res && !g_ptr_entered) {
        wl_pointer_send_enter(g_pointer_res, ++g_input_ser, g_active_surface, wl_fixed_from_int(320), wl_fixed_from_int(240));
        wl_pointer_send_frame(g_pointer_res);
        g_ptr_entered = 1;
    }
    if (g_display)
        wl_display_flush_clients(g_display);
}

static void send_us_keymap(struct wl_resource* kb) {
    struct xkb_context* ctx = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
    if (!ctx)
        return;
    struct xkb_rule_names rules;
    memset(&rules, 0, sizeof(rules));
    rules.layout           = "us";
    struct xkb_keymap* km  = xkb_keymap_new_from_names(ctx, &rules, XKB_KEYMAP_COMPILE_NO_FLAGS);
    char*              str = km ? xkb_keymap_get_as_string(km, XKB_KEYMAP_FORMAT_TEXT_V1) : NULL;
    if (str) {
        const size_t len = strlen(str) + 1;
        int          fd  = memfd_create("parent-keymap", MFD_CLOEXEC);
        if (fd >= 0) {
            if (write(fd, str, len) == (ssize_t)len)
                wl_keyboard_send_keymap(kb, WL_KEYBOARD_KEYMAP_FORMAT_XKB_V1, fd, (uint32_t)len);
            close(fd);
        }
        free(str);
    }
    if (km)
        xkb_keymap_unref(km);
    xkb_context_unref(ctx);
}

static void noop_destroy(struct wl_client* c, struct wl_resource* r) {
    (void)c;
    wl_resource_destroy(r);
}

static const struct wl_buffer_interface g_buf_impl = {
    .destroy = noop_destroy,
};

typedef struct {
    struct wl_resource* pending_buf;
    struct wl_listener  buf_destroy_listener;
    int                 has_buf_listener;
    struct wl_resource* pending_frame_cb;
    struct wl_listener  frame_cb_destroy_listener;
    int                 has_frame_cb_listener;
    struct wl_resource* xdg_surface;
    struct wl_listener  xdg_destroy_listener;
    int                 has_xdg_listener;
    struct wl_resource* xdg_toplevel;
    struct wl_listener  toplevel_destroy_listener;
    int                 has_toplevel_listener;
    int                 configured;
} SurfaceState;

static void detach_buf_listener(SurfaceState* s) {
    if (s->has_buf_listener) {
        wl_list_remove(&s->buf_destroy_listener.link);
        s->has_buf_listener = 0;
    }
    s->pending_buf = NULL;
}
static void on_pending_buf_destroy(struct wl_listener* listener, void* data) {
    (void)data;
    SurfaceState* s = wl_container_of(listener, s, buf_destroy_listener);
    detach_buf_listener(s);
}
static void detach_frame_cb_listener(SurfaceState* s) {
    if (s->has_frame_cb_listener) {
        wl_list_remove(&s->frame_cb_destroy_listener.link);
        s->has_frame_cb_listener = 0;
    }
    s->pending_frame_cb = NULL;
}
static void on_pending_frame_cb_destroy(struct wl_listener* listener, void* data) {
    (void)data;
    SurfaceState* s = wl_container_of(listener, s, frame_cb_destroy_listener);
    detach_frame_cb_listener(s);
}
static void detach_xdg_listener(SurfaceState* s) {
    if (s->has_xdg_listener) {
        wl_list_remove(&s->xdg_destroy_listener.link);
        s->has_xdg_listener = 0;
    }
    s->xdg_surface = NULL;
}
static void on_xdg_surface_destroy(struct wl_listener* listener, void* data) {
    (void)data;
    SurfaceState* s = wl_container_of(listener, s, xdg_destroy_listener);
    detach_xdg_listener(s);
}
static void detach_toplevel_listener(SurfaceState* s) {
    if (s->has_toplevel_listener) {
        wl_list_remove(&s->toplevel_destroy_listener.link);
        s->has_toplevel_listener = 0;
    }
    s->xdg_toplevel = NULL;
}
static void on_xdg_toplevel_destroy(struct wl_listener* listener, void* data) {
    (void)data;
    SurfaceState* s = wl_container_of(listener, s, toplevel_destroy_listener);
    detach_toplevel_listener(s);
}

static void surface_destroy(struct wl_client* c, struct wl_resource* r) {
    (void)c;
    wl_resource_destroy(r);
}
static void surface_attach(struct wl_client* c, struct wl_resource* r, struct wl_resource* buf, int32_t x, int32_t y) {
    (void)c;
    (void)x;
    (void)y;
    SurfaceState* s = wl_resource_get_user_data(r);
    if (!s)
        return;
    detach_buf_listener(s);
    if (buf) {
        s->pending_buf                 = buf;
        s->buf_destroy_listener.notify = on_pending_buf_destroy;
        wl_resource_add_destroy_listener(buf, &s->buf_destroy_listener);
        s->has_buf_listener = 1;
    }
}
static void surface_damage(struct wl_client* c, struct wl_resource* r, int32_t x, int32_t y, int32_t w, int32_t h) {
    (void)c;
    (void)r;
    (void)x;
    (void)y;
    (void)w;
    (void)h;
}
static void surface_frame(struct wl_client* c, struct wl_resource* r, uint32_t cb_id) {
    SurfaceState*       s  = wl_resource_get_user_data(r);
    struct wl_resource* cb = wl_resource_create(c, &wl_callback_interface, 1, cb_id);
    if (!cb) {
        wl_client_post_no_memory(c);
        return;
    }
    if (s) {
        if (s->pending_frame_cb) {
            struct wl_resource* old = s->pending_frame_cb;
            detach_frame_cb_listener(s);
            wl_callback_send_done(old, now_ms());
            wl_resource_destroy(old);
        }
        s->pending_frame_cb                 = cb;
        s->frame_cb_destroy_listener.notify = on_pending_frame_cb_destroy;
        wl_resource_add_destroy_listener(cb, &s->frame_cb_destroy_listener);
        s->has_frame_cb_listener = 1;
    } else {
        queue_frame_callback(cb);
    }
}
static void surface_set_region(struct wl_client* c, struct wl_resource* r, struct wl_resource* reg) {
    (void)c;
    (void)r;
    (void)reg;
}
static void surface_commit(struct wl_client* c, struct wl_resource* r) {
    (void)c;
    SurfaceState* s = wl_resource_get_user_data(r);
    if (!s)
        return;
    if (s->xdg_surface && s->xdg_toplevel && !s->configured) {
        s->configured = 1;
        struct wl_array states;
        wl_array_init(&states);
        xdg_toplevel_send_configure(s->xdg_toplevel, 1280, 720, &states);
        wl_array_release(&states);
        xdg_surface_send_configure(s->xdg_surface, ++g_configure_ser);
        g_active_surface = r;
        maybe_send_seat_enter();
    }
    if (s->pending_buf) {
        struct wl_resource* buf = s->pending_buf;
        detach_buf_listener(s);
        wl_buffer_send_release(buf);
    }
    if (s->pending_frame_cb) {
        struct wl_resource* cb = s->pending_frame_cb;
        detach_frame_cb_listener(s);
        queue_frame_callback(cb);
    }
}
static void surface_set_i32(struct wl_client* c, struct wl_resource* r, int32_t v) {
    (void)c;
    (void)r;
    (void)v;
}
static void surface_offset(struct wl_client* c, struct wl_resource* r, int32_t x, int32_t y) {
    (void)c;
    (void)r;
    (void)x;
    (void)y;
}

static const struct wl_surface_interface g_surface_impl = {
    .destroy              = surface_destroy,
    .attach               = surface_attach,
    .damage               = surface_damage,
    .frame                = surface_frame,
    .set_opaque_region    = surface_set_region,
    .set_input_region     = surface_set_region,
    .commit               = surface_commit,
    .set_buffer_transform = surface_set_i32,
    .set_buffer_scale     = surface_set_i32,
    .damage_buffer        = surface_damage,
    .offset               = surface_offset,
};

static void surface_res_destroy(struct wl_resource* r) {
    if (g_active_surface == r) {
        g_active_surface = NULL;
        g_kb_entered     = 0;
        g_ptr_entered    = 0;
    }
    SurfaceState* s = wl_resource_get_user_data(r);
    if (!s)
        return;
    detach_buf_listener(s);
    detach_xdg_listener(s);
    detach_toplevel_listener(s);
    if (s->pending_frame_cb) {
        struct wl_resource* cb = s->pending_frame_cb;
        detach_frame_cb_listener(s);
        wl_resource_destroy(cb);
    }
    free(s);
}

static void region_op(struct wl_client* c, struct wl_resource* r, int32_t x, int32_t y, int32_t w, int32_t h) {
    (void)c;
    (void)r;
    (void)x;
    (void)y;
    (void)w;
    (void)h;
}
static const struct wl_region_interface g_region_impl = {
    .destroy  = noop_destroy,
    .add      = region_op,
    .subtract = region_op,
};

static void comp_create_surface(struct wl_client* c, struct wl_resource* r, uint32_t id) {
    SurfaceState* s = calloc(1, sizeof(SurfaceState));
    if (!s) {
        wl_client_post_no_memory(c);
        return;
    }
    struct wl_resource* res = wl_resource_create(c, &wl_surface_interface, wl_resource_get_version(r), id);
    if (!res) {
        free(s);
        wl_client_post_no_memory(c);
        return;
    }
    wl_resource_set_implementation(res, &g_surface_impl, s, surface_res_destroy);
}
static void comp_create_region(struct wl_client* c, struct wl_resource* r, uint32_t id) {
    struct wl_resource* res = wl_resource_create(c, &wl_region_interface, wl_resource_get_version(r), id);
    if (!res) {
        wl_client_post_no_memory(c);
        return;
    }
    wl_resource_set_implementation(res, &g_region_impl, NULL, NULL);
}
static const struct wl_compositor_interface g_comp_impl = {
    .create_surface = comp_create_surface,
    .create_region  = comp_create_region,
};
static void bind_compositor(struct wl_client* c, void* data, uint32_t version, uint32_t id) {
    (void)data;
    struct wl_resource* res = wl_resource_create(c, &wl_compositor_interface, version, id);
    if (res)
        wl_resource_set_implementation(res, &g_comp_impl, NULL, NULL);
}

/* ---- xdg_wm_base ---- */
static void toplevel_set_parent(struct wl_client* c, struct wl_resource* r, struct wl_resource* p) { (void)c; (void)r; (void)p; }
static void toplevel_set_str(struct wl_client* c, struct wl_resource* r, const char* s) { (void)c; (void)r; (void)s; }
static void toplevel_show_menu(struct wl_client* c, struct wl_resource* r, struct wl_resource* s, uint32_t ser, int32_t x, int32_t y) { (void)c; (void)r; (void)s; (void)ser; (void)x; (void)y; }
static void toplevel_move(struct wl_client* c, struct wl_resource* r, struct wl_resource* s, uint32_t ser) { (void)c; (void)r; (void)s; (void)ser; }
static void toplevel_resize(struct wl_client* c, struct wl_resource* r, struct wl_resource* s, uint32_t ser, uint32_t edges) { (void)c; (void)r; (void)s; (void)ser; (void)edges; }
static void toplevel_set_size(struct wl_client* c, struct wl_resource* r, int32_t w, int32_t h) { (void)c; (void)r; (void)w; (void)h; }
static void toplevel_noop(struct wl_client* c, struct wl_resource* r) { (void)c; (void)r; }
static void toplevel_set_fs(struct wl_client* c, struct wl_resource* r, struct wl_resource* out) { (void)c; (void)r; (void)out; }
static const struct xdg_toplevel_interface g_toplevel_impl = {
    .destroy = noop_destroy, .set_parent = toplevel_set_parent, .set_title = toplevel_set_str, .set_app_id = toplevel_set_str,
    .show_window_menu = toplevel_show_menu, .move = toplevel_move, .resize = toplevel_resize, .set_max_size = toplevel_set_size,
    .set_min_size = toplevel_set_size, .set_maximized = toplevel_noop, .unset_maximized = toplevel_noop,
    .set_fullscreen = toplevel_set_fs, .unset_fullscreen = toplevel_noop, .set_minimized = toplevel_noop,
};
static void xdg_surf_get_toplevel(struct wl_client* c, struct wl_resource* r, uint32_t id) {
    struct wl_resource* tl = wl_resource_create(c, &xdg_toplevel_interface, wl_resource_get_version(r), id);
    if (!tl) { wl_client_post_no_memory(c); return; }
    wl_resource_set_implementation(tl, &g_toplevel_impl, NULL, NULL);
    struct wl_resource* surf = wl_resource_get_user_data(r);
    SurfaceState* s = surf ? wl_resource_get_user_data(surf) : NULL;
    if (s) {
        detach_toplevel_listener(s);
        s->xdg_toplevel = tl;
        s->toplevel_destroy_listener.notify = on_xdg_toplevel_destroy;
        wl_resource_add_destroy_listener(tl, &s->toplevel_destroy_listener);
        s->has_toplevel_listener = 1;
    }
}
static void xdg_surf_get_popup(struct wl_client* c, struct wl_resource* r, uint32_t id, struct wl_resource* p, struct wl_resource* pos) { (void)c; (void)r; (void)id; (void)p; (void)pos; }
static void xdg_surf_set_geom(struct wl_client* c, struct wl_resource* r, int32_t x, int32_t y, int32_t w, int32_t h) { (void)c; (void)r; (void)x; (void)y; (void)w; (void)h; }
static void xdg_surf_ack(struct wl_client* c, struct wl_resource* r, uint32_t ser) { (void)c; (void)r; (void)ser; }
static const struct xdg_surface_interface g_xdg_surf_impl = {
    .destroy = noop_destroy, .get_toplevel = xdg_surf_get_toplevel, .get_popup = xdg_surf_get_popup,
    .set_window_geometry = xdg_surf_set_geom, .ack_configure = xdg_surf_ack,
};
static void pos_noop_2i(struct wl_client* c, struct wl_resource* r, int32_t a, int32_t b) { (void)c; (void)r; (void)a; (void)b; }
static void pos_noop_4i(struct wl_client* c, struct wl_resource* r, int32_t a, int32_t b, int32_t x, int32_t y) { (void)c; (void)r; (void)a; (void)b; (void)x; (void)y; }
static void pos_noop_1u(struct wl_client* c, struct wl_resource* r, uint32_t v) { (void)c; (void)r; (void)v; }
static void pos_noop_0(struct wl_client* c, struct wl_resource* r) { (void)c; (void)r; }
static const struct xdg_positioner_interface g_pos_impl = {
    .destroy = noop_destroy, .set_size = pos_noop_2i, .set_anchor_rect = pos_noop_4i, .set_anchor = pos_noop_1u,
    .set_gravity = pos_noop_1u, .set_constraint_adjustment = pos_noop_1u, .set_offset = pos_noop_2i,
    .set_reactive = pos_noop_0, .set_parent_size = pos_noop_2i, .set_parent_configure = pos_noop_1u,
};
static void xdg_wm_create_positioner(struct wl_client* c, struct wl_resource* r, uint32_t id) {
    struct wl_resource* res = wl_resource_create(c, &xdg_positioner_interface, wl_resource_get_version(r), id);
    if (res) wl_resource_set_implementation(res, &g_pos_impl, NULL, NULL);
}
static void xdg_wm_get_xdg_surface(struct wl_client* c, struct wl_resource* r, uint32_t id, struct wl_resource* surf) {
    struct wl_resource* res = wl_resource_create(c, &xdg_surface_interface, wl_resource_get_version(r), id);
    if (!res) { wl_client_post_no_memory(c); return; }
    wl_resource_set_implementation(res, &g_xdg_surf_impl, surf, NULL);
    SurfaceState* s = surf ? wl_resource_get_user_data(surf) : NULL;
    if (s) {
        detach_xdg_listener(s);
        s->xdg_surface = res;
        s->xdg_destroy_listener.notify = on_xdg_surface_destroy;
        wl_resource_add_destroy_listener(res, &s->xdg_destroy_listener);
        s->has_xdg_listener = 1;
    }
}
static void xdg_wm_pong(struct wl_client* c, struct wl_resource* r, uint32_t ser) { (void)c; (void)r; (void)ser; }
static const struct xdg_wm_base_interface g_xdg_wm_impl = {
    .destroy = noop_destroy, .create_positioner = xdg_wm_create_positioner,
    .get_xdg_surface = xdg_wm_get_xdg_surface, .pong = xdg_wm_pong,
};
static void bind_xdg_wm(struct wl_client* c, void* data, uint32_t version, uint32_t id) {
    (void)data;
    struct wl_resource* res = wl_resource_create(c, &xdg_wm_base_interface, version, id);
    if (res) wl_resource_set_implementation(res, &g_xdg_wm_impl, NULL, NULL);
}

/* ---- wl_seat with live keyboard + pointer injection ---- */
static void ptr_set_cursor(struct wl_client* c, struct wl_resource* r, uint32_t s, struct wl_resource* surf, int32_t hx, int32_t hy) {
    (void)c; (void)r; (void)s; (void)surf; (void)hx; (void)hy;
}
static const struct wl_pointer_interface  g_ptr_impl   = {.set_cursor = ptr_set_cursor, .release = noop_destroy};
static const struct wl_keyboard_interface g_kb_impl    = {.release = noop_destroy};
static const struct wl_touch_interface    g_touch_impl = {.release = noop_destroy};

static void on_ptr_res_destroy(struct wl_resource* r) {
    if (g_pointer_res == r) {
        g_pointer_res = NULL;
        g_ptr_entered = 0;
    }
}
static void on_kb_res_destroy(struct wl_resource* r) {
    if (g_keyboard_res == r) {
        g_keyboard_res = NULL;
        g_kb_entered   = 0;
    }
}

static void seat_get_ptr(struct wl_client* c, struct wl_resource* r, uint32_t id) {
    struct wl_resource* res = wl_resource_create(c, &wl_pointer_interface, wl_resource_get_version(r), id);
    if (!res) { wl_client_post_no_memory(c); return; }
    wl_resource_set_implementation(res, &g_ptr_impl, NULL, on_ptr_res_destroy);
    g_pointer_res = res;
    g_ptr_entered = 0;
    maybe_send_seat_enter();
}
static void seat_get_kb(struct wl_client* c, struct wl_resource* r, uint32_t id) {
    struct wl_resource* res = wl_resource_create(c, &wl_keyboard_interface, wl_resource_get_version(r), id);
    if (!res) { wl_client_post_no_memory(c); return; }
    wl_resource_set_implementation(res, &g_kb_impl, NULL, on_kb_res_destroy);
    g_keyboard_res = res;
    g_kb_entered   = 0;
    send_us_keymap(res);
    if (wl_resource_get_version(res) >= 4)
        wl_keyboard_send_repeat_info(res, 40, 260);
    maybe_send_seat_enter();
}
static void seat_get_touch(struct wl_client* c, struct wl_resource* r, uint32_t id) {
    struct wl_resource* res = wl_resource_create(c, &wl_touch_interface, wl_resource_get_version(r), id);
    if (res) wl_resource_set_implementation(res, &g_touch_impl, NULL, NULL);
}
static const struct wl_seat_interface g_seat_impl = {
    .get_pointer = seat_get_ptr, .get_keyboard = seat_get_kb, .get_touch = seat_get_touch, .release = noop_destroy,
};
static void bind_seat(struct wl_client* c, void* data, uint32_t version, uint32_t id) {
    (void)data;
    struct wl_resource* res = wl_resource_create(c, &wl_seat_interface, version, id);
    if (!res) { wl_client_post_no_memory(c); return; }
    wl_resource_set_implementation(res, &g_seat_impl, NULL, NULL);
    wl_seat_send_capabilities(res, WL_SEAT_CAPABILITY_POINTER | WL_SEAT_CAPABILITY_KEYBOARD);
    if (version >= 2)
        wl_seat_send_name(res, "seat0");
}

/* ---- zwp_linux_dmabuf_v1 ---- */
static void params_add(struct wl_client* c, struct wl_resource* r, int32_t fd, uint32_t plane, uint32_t off, uint32_t stride, uint32_t mod_hi, uint32_t mod_lo) {
    (void)c; (void)r; (void)plane; (void)off; (void)stride; (void)mod_hi; (void)mod_lo;
    if (fd >= 0) close(fd);
}
static void params_create(struct wl_client* c, struct wl_resource* r, int32_t w, int32_t h, uint32_t fmt, uint32_t flags) {
    (void)w; (void)h; (void)fmt; (void)flags;
    struct wl_resource* buf = wl_resource_create(c, &wl_buffer_interface, 1, 0);
    if (!buf) { wl_client_post_no_memory(c); return; }
    wl_resource_set_implementation(buf, &g_buf_impl, NULL, NULL);
    zwp_linux_buffer_params_v1_send_created(r, buf);
}
static void params_create_immed(struct wl_client* c, struct wl_resource* r, uint32_t buf_id, int32_t w, int32_t h, uint32_t fmt, uint32_t flags) {
    (void)r; (void)w; (void)h; (void)fmt; (void)flags;
    struct wl_resource* buf = wl_resource_create(c, &wl_buffer_interface, 1, buf_id);
    if (!buf) { wl_client_post_no_memory(c); return; }
    wl_resource_set_implementation(buf, &g_buf_impl, NULL, NULL);
}
static const struct zwp_linux_buffer_params_v1_interface g_params_impl   = {.destroy = noop_destroy, .add = params_add, .create = params_create, .create_immed = params_create_immed};
static const struct zwp_linux_dmabuf_feedback_v1_interface g_feedback_impl = {.destroy = noop_destroy};

static void send_dmabuf_feedback(struct wl_resource* fb) {
    struct __attribute__((packed)) {
        uint32_t format;
        uint32_t pad;
        uint64_t modifier;
    } entries[2] = {
        {0x34325258u, 0u, 0ULL},
        {0x34325241u, 0u, 0ULL},
    };
    int fd = memfd_create("dmabuf-fmt-table", MFD_CLOEXEC);
    if (fd >= 0) {
        if (write(fd, entries, sizeof(entries)) == (ssize_t)sizeof(entries))
            zwp_linux_dmabuf_feedback_v1_send_format_table(fb, fd, sizeof(entries));
        close(fd);
    }
    struct wl_array dev_arr;
    wl_array_init(&dev_arr);
    dev_t* d = wl_array_add(&dev_arr, sizeof(dev_t));
    if (d) {
        *d = g_render_dev;
        zwp_linux_dmabuf_feedback_v1_send_main_device(fb, &dev_arr);
        zwp_linux_dmabuf_feedback_v1_send_tranche_target_device(fb, &dev_arr);
    }
    wl_array_release(&dev_arr);
    zwp_linux_dmabuf_feedback_v1_send_tranche_flags(fb, 0);
    struct wl_array fmt_arr;
    wl_array_init(&fmt_arr);
    uint16_t* idxs = wl_array_add(&fmt_arr, sizeof(uint16_t) * 2);
    if (idxs) {
        idxs[0] = 0;
        idxs[1] = 1;
        zwp_linux_dmabuf_feedback_v1_send_tranche_formats(fb, &fmt_arr);
    }
    wl_array_release(&fmt_arr);
    zwp_linux_dmabuf_feedback_v1_send_tranche_done(fb);
    zwp_linux_dmabuf_feedback_v1_send_done(fb);
}
static void dmabuf_create_params(struct wl_client* c, struct wl_resource* r, uint32_t id) {
    struct wl_resource* res = wl_resource_create(c, &zwp_linux_buffer_params_v1_interface, wl_resource_get_version(r), id);
    if (res) wl_resource_set_implementation(res, &g_params_impl, NULL, NULL);
}
static void dmabuf_get_default_fb(struct wl_client* c, struct wl_resource* r, uint32_t id) {
    struct wl_resource* fb = wl_resource_create(c, &zwp_linux_dmabuf_feedback_v1_interface, wl_resource_get_version(r), id);
    if (!fb) { wl_client_post_no_memory(c); return; }
    wl_resource_set_implementation(fb, &g_feedback_impl, NULL, NULL);
    send_dmabuf_feedback(fb);
}
static void dmabuf_get_surf_fb(struct wl_client* c, struct wl_resource* r, uint32_t id, struct wl_resource* surf) {
    (void)surf;
    dmabuf_get_default_fb(c, r, id);
}
static const struct zwp_linux_dmabuf_v1_interface g_dmabuf_impl = {
    .destroy = noop_destroy, .create_params = dmabuf_create_params,
    .get_default_feedback = dmabuf_get_default_fb, .get_surface_feedback = dmabuf_get_surf_fb,
};
static void bind_dmabuf(struct wl_client* c, void* data, uint32_t version, uint32_t id) {
    (void)data;
    struct wl_resource* res = wl_resource_create(c, &zwp_linux_dmabuf_v1_interface, version, id);
    if (res) wl_resource_set_implementation(res, &g_dmabuf_impl, NULL, NULL);
}

/* ---- Stdin input-injection protocol ---- */
static void handle_cmd_line(const char* line) {
    unsigned int a = 0, b = 0, c = 0, d = 0;
    int          ia = 0, ib = 0;

    if (strncmp(line, "PING", 4) == 0) {
        maybe_send_seat_enter();
        fprintf(stdout, "PONG kb=%d ptr=%d\n", g_kb_entered, g_ptr_entered);
        fflush(stdout);
        return;
    }

    if (sscanf(line, "KEY %u %u", &a, &b) == 2) {
        maybe_send_seat_enter();
        if (g_keyboard_res) {
            wl_keyboard_send_key(g_keyboard_res, ++g_input_ser, now_ms(), a, b ? WL_KEYBOARD_KEY_STATE_PRESSED : WL_KEYBOARD_KEY_STATE_RELEASED);
            wl_display_flush_clients(g_display);
        }
        return;
    }

    if (sscanf(line, "MODS %u %u %u %u", &a, &b, &c, &d) == 4) {
        maybe_send_seat_enter();
        if (g_keyboard_res) {
            wl_keyboard_send_modifiers(g_keyboard_res, ++g_input_ser, a, b, c, d);
            wl_display_flush_clients(g_display);
        }
        return;
    }

    if (sscanf(line, "BTN %u %u", &a, &b) == 2) {
        maybe_send_seat_enter();
        if (g_pointer_res) {
            wl_pointer_send_button(g_pointer_res, ++g_input_ser, now_ms(), a, b ? WL_POINTER_BUTTON_STATE_PRESSED : WL_POINTER_BUTTON_STATE_RELEASED);
            wl_pointer_send_frame(g_pointer_res);
            wl_display_flush_clients(g_display);
        }
        return;
    }

    if (sscanf(line, "AXIS %d %d", &ia, &ib) == 2) {
        maybe_send_seat_enter();
        if (g_pointer_res) {
            const uint32_t axis = ia ? WL_POINTER_AXIS_HORIZONTAL_SCROLL : WL_POINTER_AXIS_VERTICAL_SCROLL;
            const uint32_t ver  = wl_resource_get_version(g_pointer_res);
            if (ver >= 5)
                wl_pointer_send_axis_source(g_pointer_res, WL_POINTER_AXIS_SOURCE_WHEEL);
            if (ver >= 8)
                wl_pointer_send_axis_value120(g_pointer_res, axis, ib);
            else if (ver >= 5)
                wl_pointer_send_axis_discrete(g_pointer_res, axis, ib / 120);
            wl_pointer_send_axis(g_pointer_res, now_ms(), axis, wl_fixed_from_double((double)ib / 8.0));
            wl_pointer_send_frame(g_pointer_res);
            wl_display_flush_clients(g_display);
        }
        return;
    }

    if (sscanf(line, "MOTION %d %d", &ia, &ib) == 2) {
        maybe_send_seat_enter();
        if (g_pointer_res) {
            wl_pointer_send_motion(g_pointer_res, now_ms(), wl_fixed_from_int(ia), wl_fixed_from_int(ib));
            wl_pointer_send_frame(g_pointer_res);
            wl_display_flush_clients(g_display);
        }
        return;
    }
}

static int on_stdin_readable(int fd, uint32_t mask, void* data) {
    (void)data;
    if (mask & (WL_EVENT_HANGUP | WL_EVENT_ERROR)) {
        wl_display_terminate(g_display);
        return 0;
    }

    char          tmp[512];
    const ssize_t n = read(fd, tmp, sizeof(tmp));
    if (n <= 0) {
        if (n == 0)
            wl_display_terminate(g_display);
        return 0;
    }

    for (ssize_t i = 0; i < n; ++i) {
        if (tmp[i] == '\n') {
            g_stdin_buf[g_stdin_len] = '\0';
            handle_cmd_line(g_stdin_buf);
            g_stdin_len = 0;
        } else if (g_stdin_len + 1 < sizeof(g_stdin_buf)) {
            g_stdin_buf[g_stdin_len++] = tmp[i];
        }
    }
    return 0;
}

int main(int argc, char** argv) {
    const char* sock_name   = (argc > 1) ? argv[1] : "parent-wl";
    const char* render_node = (argc > 2) ? argv[2] : "/dev/dri/renderD128";

    struct stat st;
    if (stat(render_node, &st) != 0 && stat("/dev/dri/renderD129", &st) != 0) {
        fprintf(stderr, "headless_input_parent: no DRM render node found (%s)\n", render_node);
        return 1;
    }
    g_render_dev = st.st_rdev;
    wl_list_init(&g_pending_frames);

    g_display = wl_display_create();
    if (!g_display)
        return 1;

    struct wl_event_loop*   loop     = wl_display_get_event_loop(g_display);
    struct wl_event_source* sig_term = wl_event_loop_add_signal(loop, SIGTERM, on_term_signal, g_display);
    struct wl_event_source* sig_int  = wl_event_loop_add_signal(loop, SIGINT, on_term_signal, g_display);

    const int flags = fcntl(STDIN_FILENO, F_GETFL, 0);
    if (flags >= 0)
        fcntl(STDIN_FILENO, F_SETFL, flags | O_NONBLOCK);
    struct wl_event_source* stdin_src = wl_event_loop_add_fd(loop, STDIN_FILENO, WL_EVENT_READABLE, on_stdin_readable, NULL);

    g_frame_timer_fd = timerfd_create(CLOCK_MONOTONIC, TFD_NONBLOCK | TFD_CLOEXEC);
    if (g_frame_timer_fd >= 0)
        g_frame_timer = wl_event_loop_add_fd(loop, g_frame_timer_fd, WL_EVENT_READABLE, on_frame_timer, NULL);

    if (g_frame_timer_fd < 0 || !g_frame_timer ||
        wl_display_init_shm(g_display) != 0 ||
        !wl_global_create(g_display, &wl_compositor_interface, 6, NULL, bind_compositor) ||
        !wl_global_create(g_display, &xdg_wm_base_interface, 6, NULL, bind_xdg_wm) ||
        !wl_global_create(g_display, &wl_seat_interface, 9, NULL, bind_seat) ||
        !wl_global_create(g_display, &zwp_linux_dmabuf_v1_interface, 4, NULL, bind_dmabuf) ||
        wl_display_add_socket(g_display, sock_name) != 0) {
        fprintf(stderr, "headless_input_parent: failed to initialize Wayland display\n");
        return 1;
    }

    fprintf(stdout, "READY %s\n", sock_name);
    fflush(stdout);
    wl_display_run(g_display);

    clear_queued_frames();
    if (stdin_src) wl_event_source_remove(stdin_src);
    if (g_frame_timer) wl_event_source_remove(g_frame_timer);
    if (g_frame_timer_fd >= 0) close(g_frame_timer_fd);
    if (sig_term) wl_event_source_remove(sig_term);
    if (sig_int) wl_event_source_remove(sig_int);
    wl_display_destroy(g_display);
    return 0;
}
