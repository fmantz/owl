// Created by Claude Code
// Checked by Florian Mantz
//
// sttp binds curl_multi_poll without @blocking, and waits in it for up to a second at a time. The garbage collector
// stops all threads and waits for every thread inside a foreign call that is not @blocking, so each collection would
// freeze the UI for that long while a request waits for its server. build.mill links this file with
// -Wl,--wrap=curl_multi_poll, so sttp's calls end up here; it does what Scala Native generates around a @blocking call.
// curl_multi_perform can't be treated like this: it runs sttp's write callback, which is Scala code.

void scalanative_GC_set_mutator_thread_state(int state);
void scalanative_GC_yield(void);

int __real_curl_multi_poll(void *multi, void *extra_fds, unsigned int extra_nfds, int timeout_ms, int *ret);

int __wrap_curl_multi_poll(void *multi, void *extra_fds, unsigned int extra_nfds, int timeout_ms, int *ret) {
    enum { Managed = 0, Unmanaged = 1 };
    scalanative_GC_set_mutator_thread_state(Unmanaged);
    int code = __real_curl_multi_poll(multi, extra_fds, extra_nfds, timeout_ms, ret);
    scalanative_GC_yield();
    scalanative_GC_set_mutator_thread_state(Managed);
    return code;
}
