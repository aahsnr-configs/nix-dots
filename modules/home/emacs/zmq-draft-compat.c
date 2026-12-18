// Assisted-by: Antigravity:gemini-4-argon (2026-12-18)
/* Compatibility shim implementing libzmq's draft zmq_poller_* API on top of
 * the stable zmq_poll() function so emacs-zmq links against cached nixpkgs
 * zeromq (enableDrafts = false) without compiling libzmq from source.
 *
 * Unused draft socket/message APIs (zmq_join/leave, routing_id, group) fail
 * loudly with ENOTSUP instead of silently succeeding.
 */

#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include <zmq.h>

typedef struct {
    zmq_pollitem_t *items;
    void **user_data;
    size_t count;
    size_t cap;
} ezmq_poller_shim_t;

static int
ezmq_poller_find_socket(const ezmq_poller_shim_t *p, void *socket)
{
    for (size_t i = 0; i < p->count; i++) {
        if (p->items[i].socket == socket)
            return (int)i;
    }
    return -1;
}

static int
ezmq_poller_find_fd(const ezmq_poller_shim_t *p, zmq_fd_t fd)
{
    for (size_t i = 0; i < p->count; i++) {
        if (p->items[i].socket == NULL && p->items[i].fd == fd)
            return (int)i;
    }
    return -1;
}

static int
ezmq_poller_grow(ezmq_poller_shim_t *p)
{
    if (p->count < p->cap)
        return 0;
    size_t new_cap = p->cap ? p->cap * 2 : 8;
    zmq_pollitem_t *new_items = realloc(p->items, new_cap * sizeof(*new_items));
    if (!new_items) {
        errno = ENOMEM;
        return -1;
    }
    p->items = new_items;
    void **new_ud = realloc(p->user_data, new_cap * sizeof(*new_ud));
    if (!new_ud) {
        errno = ENOMEM;
        return -1;
    }
    p->user_data = new_ud;
    p->cap = new_cap;
    return 0;
}

void *
zmq_poller_new(void)
{
    ezmq_poller_shim_t *p = calloc(1, sizeof(*p));
    if (!p)
        errno = ENOMEM;
    return p;
}

int
zmq_poller_destroy(void **poller_p)
{
    if (!poller_p || !*poller_p) {
        errno = EFAULT;
        return -1;
    }
    ezmq_poller_shim_t *p = (ezmq_poller_shim_t *)(*poller_p);
    free(p->items);
    free(p->user_data);
    free(p);
    *poller_p = NULL;
    return 0;
}

int
zmq_poller_add(void *poller, void *socket, void *user_data, short events)
{
    if (!poller) {
        errno = EFAULT;
        return -1;
    }
    if (!socket) {
        errno = ENOTSOCK;
        return -1;
    }
    ezmq_poller_shim_t *p = (ezmq_poller_shim_t *)poller;
    if (ezmq_poller_find_socket(p, socket) >= 0) {
        errno = EINVAL;
        return -1;
    }
    if (ezmq_poller_grow(p) < 0)
        return -1;
    p->items[p->count].socket = socket;
    p->items[p->count].fd = 0;
    p->items[p->count].events = events;
    p->items[p->count].revents = 0;
    p->user_data[p->count] = user_data;
    p->count++;
    return 0;
}

int
zmq_poller_add_fd(void *poller, zmq_fd_t fd, void *user_data, short events)
{
    if (!poller) {
        errno = EFAULT;
        return -1;
    }
    if (fd < 0) {
        errno = EBADF;
        return -1;
    }
    ezmq_poller_shim_t *p = (ezmq_poller_shim_t *)poller;
    if (ezmq_poller_find_fd(p, fd) >= 0) {
        errno = EINVAL;
        return -1;
    }
    if (ezmq_poller_grow(p) < 0)
        return -1;
    p->items[p->count].socket = NULL;
    p->items[p->count].fd = fd;
    p->items[p->count].events = events;
    p->items[p->count].revents = 0;
    p->user_data[p->count] = user_data;
    p->count++;
    return 0;
}

int
zmq_poller_modify(void *poller, void *socket, short events)
{
    if (!poller) {
        errno = EFAULT;
        return -1;
    }
    if (!socket) {
        errno = ENOTSOCK;
        return -1;
    }
    ezmq_poller_shim_t *p = (ezmq_poller_shim_t *)poller;
    int idx = ezmq_poller_find_socket(p, socket);
    if (idx < 0) {
        errno = EINVAL;
        return -1;
    }
    p->items[idx].events = events;
    return 0;
}

int
zmq_poller_modify_fd(void *poller, zmq_fd_t fd, short events)
{
    if (!poller) {
        errno = EFAULT;
        return -1;
    }
    if (fd < 0) {
        errno = EBADF;
        return -1;
    }
    ezmq_poller_shim_t *p = (ezmq_poller_shim_t *)poller;
    int idx = ezmq_poller_find_fd(p, fd);
    if (idx < 0) {
        errno = EINVAL;
        return -1;
    }
    p->items[idx].events = events;
    return 0;
}

static void
ezmq_poller_remove_at(ezmq_poller_shim_t *p, int idx)
{
    size_t i = (size_t)idx;
    if (i + 1 < p->count) {
        memmove(&p->items[i], &p->items[i + 1], (p->count - i - 1) * sizeof(*p->items));
        memmove(&p->user_data[i], &p->user_data[i + 1], (p->count - i - 1) * sizeof(*p->user_data));
    }
    p->count--;
}

int
zmq_poller_remove(void *poller, void *socket)
{
    if (!poller) {
        errno = EFAULT;
        return -1;
    }
    if (!socket) {
        errno = ENOTSOCK;
        return -1;
    }
    ezmq_poller_shim_t *p = (ezmq_poller_shim_t *)poller;
    int idx = ezmq_poller_find_socket(p, socket);
    if (idx < 0) {
        errno = EINVAL;
        return -1;
    }
    ezmq_poller_remove_at(p, idx);
    return 0;
}

int
zmq_poller_remove_fd(void *poller, zmq_fd_t fd)
{
    if (!poller) {
        errno = EFAULT;
        return -1;
    }
    if (fd < 0) {
        errno = EBADF;
        return -1;
    }
    ezmq_poller_shim_t *p = (ezmq_poller_shim_t *)poller;
    int idx = ezmq_poller_find_fd(p, fd);
    if (idx < 0) {
        errno = EINVAL;
        return -1;
    }
    ezmq_poller_remove_at(p, idx);
    return 0;
}

int
zmq_poller_wait_all(void *poller, zmq_poller_event_t *events, int n_events, long timeout)
{
    if (!poller) {
        errno = EFAULT;
        return -1;
    }
    if (n_events < 0) {
        errno = EINVAL;
        return -1;
    }
    if (n_events > 0 && !events) {
        errno = EFAULT;
        return -1;
    }
    ezmq_poller_shim_t *p = (ezmq_poller_shim_t *)poller;
    if (p->count == 0) {
        if (timeout > 0)
            zmq_poll(NULL, 0, timeout);
        errno = EAGAIN;
        return -1;
    }

    int rc = zmq_poll(p->items, (int)p->count, timeout);
    if (rc < 0)
        return -1;
    if (rc == 0) {
        errno = EAGAIN;
        return -1;
    }

    int out = 0;
    for (size_t i = 0; i < p->count && out < n_events; i++) {
        if (p->items[i].revents != 0) {
            events[out].socket = p->items[i].socket;
            events[out].fd = p->items[i].fd;
            events[out].user_data = p->user_data[i];
            events[out].events = p->items[i].revents;
            out++;
        }
    }
    return out;
}

int
zmq_poller_wait(void *poller, zmq_poller_event_t *event, long timeout)
{
    if (!event) {
        errno = EFAULT;
        return -1;
    }
    int rc = zmq_poller_wait_all(poller, event, 1, timeout);
    return (rc >= 1) ? 0 : -1;
}

/* Unused draft APIs: fail loudly with ENOTSUP if invoked. */
int
zmq_join(void *s, const char *group)
{
    (void)s;
    (void)group;
    errno = ENOTSUP;
    return -1;
}

int
zmq_leave(void *s, const char *group)
{
    (void)s;
    (void)group;
    errno = ENOTSUP;
    return -1;
}

uint32_t
zmq_msg_routing_id(zmq_msg_t *msg)
{
    (void)msg;
    errno = ENOTSUP;
    return 0;
}

int
zmq_msg_set_routing_id(zmq_msg_t *msg, uint32_t routing_id)
{
    (void)msg;
    (void)routing_id;
    errno = ENOTSUP;
    return -1;
}

const char *
zmq_msg_group(zmq_msg_t *msg)
{
    (void)msg;
    errno = ENOTSUP;
    return NULL;
}

int
zmq_msg_set_group(zmq_msg_t *msg, const char *group)
{
    (void)msg;
    (void)group;
    errno = ENOTSUP;
    return -1;
}
