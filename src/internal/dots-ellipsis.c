#include "rlang.h"

r_obj* ffi_has_dots_unnamed(r_obj* env) {
    if (r_typeof(env) != R_TYPE_environment) {
        r_abort("`env` is a not an environment.");
    }

    if (!r_env_dots_exist(env)) {
        r_abort("No `...` found.");
    }

    int n = r_env_dots_length(env);

    // Empty dots count as unnamed
    if (n == 0) {
        return r_true;
    }

    r_obj* names = KEEP(r_env_dots_names(env));
    r_obj* unnamed = (names == r_null) ? r_true : r_false;
    FREE(1);
    return unnamed;
}

r_obj* ffi_ellipsis_dots_used(r_obj* env) {
    if (!r_env_dots_exist(env)) {
        return r_true;
    }

    // Empty or missing dots count as used
    if (r_env_dots_length(env) == 0) {
        return r_true;
    }

    // Walk the list directly, see `capturedots()`
    r_obj* dots = KEEP(r_env_get(env, r_syms.dots));
    r_obj* promise_env = KEEP(r_alloc_empty_environment(r_envs.empty));
    r_obj* out = r_true;

    for (; dots != r_null; dots = r_node_cdr(dots)) {
        r_obj* elt = r_node_car(dots);
        if (r_typeof(elt) != R_TYPE_promise) {
            continue;
        }

        r_env_bind(promise_env, r_syms.x, elt);
        if (r_env_binding_type(promise_env, r_syms.x) ==
            R_ENV_BINDING_TYPE_delayed) {
            out = r_false;
            break;
        }
    }

    // Release the last promise so its value isn't marked as shared
    r_env_bind(promise_env, r_syms.x, r_null);

    FREE(2);
    return out;
}
