#include <assert.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <threads.h>
#include <unistd.h>

#include "emacs-module.h"

#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/printexc.h>
#include <caml/threads.h>
/* For Int63 macros */
#include "ocaml_utils.h"

#include "ecaml_stubs.h"

int plugin_is_GPL_compatible;

/* [active_env] is the currently active Emacs environment.  It is only correct
   to look at it and set it from the Emacs thread.  It is set for the duration
   of a call from Emacs to OCaml, in the [Fdispatch] function.  It is NULL when
   we're not in a call from Emacs to OCaml.

   To decrease the chance that it's used outside the Emacs thread, it's
   thread-local. */
static thread_local emacs_env *active_env = NULL;

/* [thread_holds_runtime_lock] tracks whether the current thread already holds
   the OCaml runtime lock because it is inside a call from Emacs to OCaml.  The
   OCaml runtime lock is not recursive, so a nested attempt to acquire it would
   deadlock.

   Normally Emacs cannot call into OCaml while the lock is held, because we
   release the lock around [env->funcall].  However, Emacs runs the debugger for
   errors signaled inside module API primitives (e.g.  [copy_string_contents]
   applied to a non-string) when [debug-on-error] is non-nil.  The debugger runs
   arbitrary Elisp while the primitive's caller (an Ecaml trampoline) still
   holds the lock, and that Elisp can call back into an Ecaml function.  In that
   case the nested trampoline must not try to acquire the lock again; the thread
   already holds it. */
static thread_local bool thread_holds_runtime_lock = false;

/* Wrappers around releasing/re-acquiring the OCaml runtime lock while calling
   from OCaml into Emacs (e.g. around [env->funcall]), keeping
   [thread_holds_runtime_lock] accurate. */
static void release_runtime_lock_around_elisp_call(void) {
  thread_holds_runtime_lock = false;
  caml_release_runtime_system();
}

static void acquire_runtime_lock_after_elisp_call(void) {
  caml_acquire_runtime_system();
  thread_holds_runtime_lock = true;
}

#define CAML_CALLBACK_1 caml_callback
#define CAML_CALLBACK_2 caml_callback2
#define CAML_CALLBACK_3 caml_callback3
#define CAML_CALLBACK_1_res caml_callback_res
#define CAML_CALLBACK_2_res caml_callback2_res
#define CAML_CALLBACK_3_res caml_callback3_res

#define CAML_NAMED_CALLBACK(val, name, arity_and_return, ...)                            \
  do {                                                                                   \
    static const value *name = NULL;                                                     \
    if (name == NULL) {                                                                  \
      name = caml_named_value(#name);                                                    \
      if (name == NULL) {                                                                \
        fprintf(stderr, "caml_named_value(\"%s\") returned NULL!\n", #name);             \
        exit(1);                                                                         \
      }                                                                                  \
    }                                                                                    \
    val = CAML_CALLBACK_##arity_and_return(*name, __VA_ARGS__);                          \
  } while (0)

// We don't use the CAML macros here we don't care about the returned
// value so it's not an issue if it gets moved/collected.
#define CAML_NAMED_CALLBACK_I(name, arity_and_return, ...)                               \
  do {                                                                                   \
    __attribute__((unused)) value bogus;                                                 \
    CAML_NAMED_CALLBACK(bogus, name, arity_and_return, __VA_ARGS__);                     \
  } while (0)

#define EMACS_STRING(env, s) (env->make_string(env, s, sizeof(s) - 1))

emacs_env *ecaml_active_env_or_die() {
  if (active_env == NULL) {
    CAML_NAMED_CALLBACK_I(no_active_env, 1, Val_unit);
    exit(1);
  }
  return active_env;
}

/* The GC can finalize an Emacs value on any OCaml domain. Domain locks
   do not protect this shared stack. Only the Emacs thread may release the
   global references. Never call Emacs or OCaml while holding this mutex. */
static pthread_mutex_t to_free_mutex = PTHREAD_MUTEX_INITIALIZER;
static struct pending_refs {
  emacs_value *data;
  size_t length;
  size_t capacity;
} to_free;
static size_t num_emacs_free_scheduled = 0;
static size_t num_emacs_free_performed = 0;

/* Allocations do not take the stack lock. Stats can be read on any domain. */
static _Atomic size_t num_emacs_root_allocated = 0;

CAMLprim value ecaml_num_emacs_free_scheduled(value unit) {
  (void)unit;
  pthread_mutex_lock(&to_free_mutex);
  size_t count = num_emacs_free_scheduled;
  pthread_mutex_unlock(&to_free_mutex);
  return Val_long(count);
}

CAMLprim value ecaml_num_emacs_free_performed(value unit) {
  (void)unit;
  pthread_mutex_lock(&to_free_mutex);
  size_t count = num_emacs_free_performed;
  pthread_mutex_unlock(&to_free_mutex);
  return Val_long(count);
}

CAMLprim value ecaml_num_emacs_root_allocated(value unit) {
  (void)unit;
  return Val_long(atomic_load_explicit(&num_emacs_root_allocated, memory_order_relaxed));
}

static void push_to_free(emacs_value v) {
  pthread_mutex_lock(&to_free_mutex);
  if (to_free.length == to_free.capacity) {
    to_free.capacity = 2 * to_free.capacity + 1;
    to_free.data = realloc(to_free.data, sizeof(emacs_value) * to_free.capacity);
  }
  to_free.data[to_free.length++] = v;
  num_emacs_free_scheduled++;
  pthread_mutex_unlock(&to_free_mutex);
}

static void free_emacs_values_assuming_in_emacs_thread(emacs_env *env) {
  /* [free_global_ref] is a no-op during a pending non-local exit. Leave the
     batch for the next call from Emacs in that case. */
  if (env == NULL || env->non_local_exit_check(env) != emacs_funcall_exit_return) {
    return;
  }

  pthread_mutex_lock(&to_free_mutex);
  if (to_free.length == 0) {
    pthread_mutex_unlock(&to_free_mutex);
    return;
  }
  struct pending_refs batch = to_free;
  to_free = (struct pending_refs){0};
  pthread_mutex_unlock(&to_free_mutex);

  /* Concurrent finalizers enqueue into the next batch. */
  for (size_t i = batch.length; i > 0; i--) {
    env->free_global_ref(env, batch.data[i - 1]);
  }

  pthread_mutex_lock(&to_free_mutex);
  num_emacs_free_performed += batch.length;
  /* Reuse the allocation unless a new stack has already been built. */
  if (to_free.data == NULL) {
    to_free.data = batch.data;
    to_free.capacity = batch.capacity;
    batch.data = NULL;
  }
  pthread_mutex_unlock(&to_free_mutex);
  free(batch.data);
}

// extract wrapped emacs_value. also lvalue.
#define Emacs_val(val) *(emacs_value *)Data_custom_val(val)

static void finalize_emacs_value(value val) {
  // val is not an int since it was finalized
  emacs_value the_val = Emacs_val(val);
  push_to_free(the_val);
}

static struct custom_operations emacs_value_ops = {
    .identifier = "ecaml/emacs_value",
    .finalize = finalize_emacs_value,
    .compare = custom_compare_default,
    .compare_ext = custom_compare_ext_default,
    .hash = custom_hash_default,
    .serialize = custom_serialize_default,
    .deserialize = custom_deserialize_default,
};

// caml_nil cannot conflict with any ordinary [Value.t] because it is an
// immediate value.
static value caml_nil = Val_unit;

emacs_value ecaml_cache_symbol_and_keep_alive(emacs_env *env, emacs_value *cache,
                                              char *symbol) {
  if (*cache == NULL) {
    *cache = env->make_global_ref(env, env->intern(env, symbol));
  }
  return *cache;
}

static emacs_value emacs_nil(emacs_env *env) {
  static emacs_value cache = NULL;
  return ecaml_cache_symbol_and_keep_alive(env, &cache, "nil");
}

static value ecaml_nil(emacs_env *env) {
  /* We allocate [caml_nil] the first time it is used. */
  if (Is_long(caml_nil)) {
    caml_register_generational_global_root(&caml_nil);
    caml_modify_generational_global_root(
        &caml_nil, caml_alloc_custom(&emacs_value_ops, sizeof(emacs_value), 0, 1));
    Emacs_val(caml_nil) = emacs_nil(env);
  }
  return caml_nil;
}

static bool is_emacs_integer(emacs_env *env, emacs_value val) {
  static emacs_value cache = NULL;
  emacs_value integer_type = ecaml_cache_symbol_and_keep_alive(env, &cache, "integer");
  return (env->eq(env, env->type_of(env, val), integer_type));
}

static value ocaml_of_emacs(emacs_env *env, emacs_value val) {
  CAMLparam0();
  CAMLlocal1(v);
  if (!(env->is_not_nil(env, val))) {
    v = ecaml_nil(env);
  } else if (is_emacs_integer(env, val)) {
    /* This is ok because emacs integers range is subset of OCaml integer range
       and we have tests for it. */
    v = Val_long(env->extract_integer(env, val));
  } else {
    v = caml_alloc_custom(&emacs_value_ops, sizeof(emacs_value), 0, 1);
    atomic_fetch_add_explicit(&num_emacs_root_allocated, 1, memory_order_relaxed);
    Emacs_val(v) = env->make_global_ref(env, val);
  }
  CAMLreturn(v);
}

emacs_value emacs_of_ocaml(emacs_env *env, value val) {
  emacs_value ret;
  if (Is_block(val)) {
    ret = Emacs_val(val);
  } else {
    /* If [val] is an int, it either came from emacs or it was created by
       [Value.of_int_exn] which checks bounds. In either case, it is within the
       range of emacs integers so [env->make_integer] shouldn't fail. */
    ret = env->make_integer(env, Long_val(val));
  }
  return ret;
}

CAMLprim value ecaml_have_active_env(value unit) {
  CAMLparam1(unit);
  CAMLreturn(Val_bool(active_env != NULL));
}

/* [env->non_local_exit_get] checks a [pending_error] value in the environment
   that ends up being set by many of the [env] functions.  For robustness, in
   [value.ml], we follow all calls to [env] functions with a call to
   [ecaml_non_local_exit_get_and_clear]. */
CAMLprim value ecaml_non_local_exit_get_and_clear(value unit) {
  CAMLparam1(unit);
  CAMLlocal3(ret, symbol, data);

  emacs_env *env = ecaml_active_env_or_die();

  emacs_value non_local_exit_symbol;
  emacs_value non_local_exit_data;
  enum emacs_funcall_exit non_local_exit =
      env->non_local_exit_get(env, &non_local_exit_symbol, &non_local_exit_data);

  env->non_local_exit_clear(env);

  switch (non_local_exit) {
  case emacs_funcall_exit_return: // Return
    ret = Val_long(0);
    break;
  case emacs_funcall_exit_signal: // Signal (symbol, data)
    symbol = ocaml_of_emacs(env, non_local_exit_symbol);
    data = ocaml_of_emacs(env, non_local_exit_data);
    ret = caml_alloc(2, 0);
    Store_field(ret, 0, symbol);
    Store_field(ret, 1, data);
    break;
  case emacs_funcall_exit_throw: // Throw (tag, value)
    symbol = ocaml_of_emacs(env, non_local_exit_symbol);
    data = ocaml_of_emacs(env, non_local_exit_data);
    ret = caml_alloc(2, 1);
    Store_field(ret, 0, symbol);
    Store_field(ret, 1, data);
    break;
  }

  CAMLreturn(ret);
}

CAMLprim value ecaml_process_input(value unit) {
  CAMLparam1(unit);

  emacs_env *env = ecaml_active_env_or_die();

  enum emacs_process_input_result result = env->process_input(env);

  CAMLreturn(Val_long(result));
}

CAMLprim value ecaml_non_local_exit_signal(value symbol, value data) {
  CAMLparam2(symbol, data);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value non_local_exit_symbol = emacs_of_ocaml(env, symbol);
  emacs_value non_local_exit_data = emacs_of_ocaml(env, data);
  env->non_local_exit_signal(env, non_local_exit_symbol, non_local_exit_data);
  CAMLreturn(Val_unit);
}

CAMLprim value ecaml_non_local_exit_throw(value tag, value throw_value) {
  CAMLparam2(tag, throw_value);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value non_local_exit_tag = emacs_of_ocaml(env, tag);
  emacs_value non_local_exit_value = emacs_of_ocaml(env, throw_value);
  env->non_local_exit_throw(env, non_local_exit_tag, non_local_exit_value);
  CAMLreturn(Val_unit);
}

static void define_ocaml_exception_error(emacs_env *env) {
  emacs_value args[] = {env->intern(env, "uncaught-ocaml-exception"),
                        EMACS_STRING(env, "Uncaught OCaml exception")};
  env->funcall(env, env->intern(env, "define-error"), 2, args);
}

/* Format an OCaml exception as an Emacs string.  Tries to use the registered
   [format_ocaml_exception] callback first (which calls [Exn.to_string_mach] and
   uses custom exception printers for nice sexp output with [@@deriving sexp_of]
   exceptions), falling back to [caml_format_exception] (which only uses the
   built-in OCaml exception formatter and produces unhelpful output like
   [Base__Info.Exn(_)] for such exceptions).

   The fallback is needed because the callback may not be available: if the
   exception happened during [caml_startup_exn] before [ecaml_callback.ml]
   initialized and registered the callback, [caml_named_value] returns NULL.
   It's also possible for [caml_callback_res] itself to raise (e.g. out of
   memory). */
static emacs_value format_exception(emacs_env *env, value exn) {
  /* The formatting callback may move [exn] before the fallback uses it. */
  CAMLparam1(exn);
  static const value *format_ocaml_exception = NULL;
  if (format_ocaml_exception == NULL) {
    format_ocaml_exception = caml_named_value("format_ocaml_exception");
  }
  if (format_ocaml_exception != NULL) {
    caml_result result = CAML_CALLBACK_1_res(*format_ocaml_exception, exn);
    if (!caml_result_is_exception(result)) {
      emacs_value emacs_result =
          env->make_string(env, String_val(result.data), caml_string_length(result.data));
      CAMLreturnT(emacs_value, emacs_result);
    }
  }
  /* Fallback to the built-in OCaml exception formatter. */
  char *msg = caml_format_exception(exn);
  emacs_value emacs_msg = env->make_string(env, msg, strlen(msg));
  free(msg);
  CAMLreturnT(emacs_value, emacs_msg);
}

/* This should be used in every place where Emacs calls OCaml and we use
   [caml_callback] (i.e. the place where we start by acquiring the OCaml lock)
   along with using the _res variant of [caml_callback] (which is the one that
   doesn't raise), so that on exception, OCaml doesn't unwind the stack past the
   Emacs code, or just exit without giving Emacs a chance to do whatever cleanup
   it needs to do.  Regardless of this we could still raise [Out_of_memory] with
   every allocation, but there is no documented way to either allocate OCaml
   blocks without raising [Out_of_memory] or catch OCaml exceptions from C. */
static void if_exception_signal_emacs(emacs_env *env, char *symbol_string,
                                      caml_result result) {
  if (caml_result_is_exception(result)) {
    value exn = result.data;
    emacs_value data_args[] = {env->intern(env, symbol_string),
                               format_exception(env, exn)};
    env->non_local_exit_signal(env, env->intern(env, "uncaught-ocaml-exception"),
                               env->funcall(env, env->intern(env, "list"), 2, data_args));
  }
}

static emacs_value ecaml_function_trampoline_assuming_lock_is_held(emacs_env *env,
                                                                   ptrdiff_t nargs,
                                                                   emacs_value args[],
                                                                   void *func_root) {
  CAMLparam0();
  CAMLlocal2(arg_array, tmp);
  caml_result ret;

  if (nargs == 0) {
    // A zero-length array.  The OCaml manual says not to use [caml_alloc] to
    // allocate a zero-length block.
    arg_array = Atom(0);
  } else {
    arg_array = caml_alloc(nargs, 0);
    for (int i = 0; i < nargs; i++) {
      tmp = ocaml_of_emacs(env, args[i]);
      Store_field(arg_array, i, tmp);
    }
  }

  emacs_value ret_val = emacs_nil(env);
  ret = caml_callback_res(*((value *)func_root), arg_array);
  if (caml_result_is_exception(ret)) {
    /* We rely on the callback to handle exceptions and call non_local_exit_signal itself,
       rather than doing it here.  This is so that the Async scheduler lock can be held
       the whole time, and we don't have the non_local_exit_signal calls for different
       OCaml callbacks being incorrectly interleaved. */
    env->non_local_exit_signal(env, env->intern(env, "error"),
                               env->intern(env, "ecaml_make_function"));

  } else {
    ret_val = emacs_of_ocaml(env, ret.data);
  }

  CAMLreturnT(emacs_value, ret_val);
}

// forward
static void free_embedded_caml_values(emacs_env *);

typedef struct {
  emacs_env *old_env;
  bool acquired_runtime_lock;
} acquire_lock;

static acquire_lock acquire_ocaml_lock_from_emacs(emacs_env *env) {
  /* If this thread already holds the runtime lock, we are in a nested call
     from Emacs to OCaml (e.g. the debugger running inside a module API
     primitive; see [thread_holds_runtime_lock]).  Acquiring the non-recursive
     lock again would deadlock, so skip it and remember not to release it. */
  bool acquired_runtime_lock = !thread_holds_runtime_lock;
  if (acquired_runtime_lock) {
    caml_c_thread_register();
    caml_acquire_runtime_system();
    thread_holds_runtime_lock = true;
  }
  free_emacs_values_assuming_in_emacs_thread(env);
  free_embedded_caml_values(env);

  acquire_lock acquire_lock = {.old_env = active_env,
                               .acquired_runtime_lock = acquired_runtime_lock};

  active_env = env;

  return acquire_lock;
}

static void release_ocaml_lock_from_emacs(acquire_lock acquire_lock, emacs_env *env) {
  active_env = acquire_lock.old_env;
  free_emacs_values_assuming_in_emacs_thread(env);
  if (acquire_lock.acquired_runtime_lock) {
    thread_holds_runtime_lock = false;
    caml_release_runtime_system();
  }
}

static void ecaml_function_finalizer(void *func_root) {
  caml_remove_generational_global_root(func_root);
  caml_stat_free(func_root);
}

static emacs_value ecaml_function_trampoline(emacs_env *env, ptrdiff_t nargs,
                                             emacs_value args[], void *func_root) {
  /* We take the OCaml lock at the start of every Ecaml function, unless this thread
   * already holds it because we are in a nested call from Emacs to OCaml (see
   * [thread_holds_runtime_lock]).  The OCaml lock is not recursive, so we must make sure
   * to release the OCaml lock around calls into Emacs which might call an Ecaml
   * function.  At the moment, that's env->funcall (with arbitrary functions), plus the
   * debugger running inside any module API primitive that signals. */
  acquire_lock lock_state = acquire_ocaml_lock_from_emacs(env);
  emacs_value ret;

  ret = ecaml_function_trampoline_assuming_lock_is_held(env, nargs, args, func_root);

  release_ocaml_lock_from_emacs(lock_state, env);

  return ret;
}

/* OCAML_FUNC should be a function of one argument, a Value.t array.  ecaml_make_function
 * returns (an OCaml wrapper for) an emacs_value which is a function; when called, that
 * function packages up its arguments as an array and calls OCAML_FUNC with them. */
CAMLprim value ecaml_make_function(value min_args, value max_args, value ocaml_func) {
  CAMLparam1(ocaml_func);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  value *ocaml_func_root = caml_stat_alloc(sizeof(*ocaml_func_root));
  *ocaml_func_root = ocaml_func;
  caml_register_generational_global_root(ocaml_func_root);
  /* We pass OCAML_FUNC (wrapped in the GC root) as the arbitrary "data" parameter to
   * make_function.  ecaml_function_trampoline will call it. */
  emacs_value emacs_func = env->make_function(
      env, Long_val(min_args),
      Is_some(max_args) ? Long_val(Some_val(max_args)) : emacs_variadic_function,
      ecaml_function_trampoline, NULL, ocaml_func_root);
  /* When EMACS_FUNC is GC'd (by the Emacs GC), Emacs will call ecaml_function_finalizer,
   * which will free OCAML_FUNC_ROOT, which then allows OCAML_FUNC to also be GC'd. */
  env->set_function_finalizer(env, emacs_func, ecaml_function_finalizer);
  ret = ocaml_of_emacs(env, emacs_func);
  CAMLreturn(ret);
}

int emacs_module_init(struct emacs_runtime *ert) {
  emacs_env *env = ert->get_environment(ert);
  assert(active_env == NULL);
  active_env = env;

  define_ocaml_exception_error(env);

  char *argv[2] = {"emacs", NULL};
  value startup_encoded = caml_startup_exn(argv);
  /* [caml_startup_exn] leaves the runtime lock held by this thread. */
  thread_holds_runtime_lock = true;
  caml_result startup_res = Is_exception_result(startup_encoded)
                                ? Result_exception(Extract_exception(startup_encoded))
                                : Result_value(startup_encoded);
  if_exception_signal_emacs(env, "caml_startup_exn", startup_res);

  caml_result end_of_init_res;
  CAML_NAMED_CALLBACK(end_of_init_res, end_of_module_initialization, 1_res, Val_unit);
  if_exception_signal_emacs(env, "end_of_module_initialization", end_of_init_res);

  active_env = NULL;
  thread_holds_runtime_lock = false;
  caml_release_runtime_system();
  return 0;
}

value ecaml_funcall(emacs_env *env, value fun, emacs_value *args, size_t nargs,
                    value should_return_result) {
  CAMLparam2(fun, should_return_result);
  CAMLlocal1(ret);
  emacs_value the_fun = emacs_of_ocaml(env, fun);
  /* We release the OCaml runtime lock around arbitrary calls into Lisp to allow other
   * OCaml threads to run in parallel with Lisp evaluation.  */
  release_runtime_lock_around_elisp_call();
  emacs_value ret_val = env->funcall(env, the_fun, nargs, args);
  acquire_runtime_lock_after_elisp_call();
  if (Bool_val(should_return_result)) {
    ret = ocaml_of_emacs(env, ret_val);
  } else {
    ret = ecaml_nil(env);
  }
  CAMLreturn(ret);
}

CAMLprim value ecaml_funcall_array(value fun, value args, value should_return_result) {
  CAMLparam3(fun, args, should_return_result);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  size_t nargs = caml_array_length(args);

  // If [nargs > cutoff], we use malloc/free to allocate [the_args], whereas if
  // [nargs <= cutoff], we use a stack-allocated array instead.
  const size_t cutoff = 64;
  emacs_value arg_array[cutoff];
  emacs_value *the_args;

  if (nargs > cutoff) {
    the_args = (emacs_value *)malloc(nargs * sizeof(emacs_value));
  } else {
    the_args = arg_array;
  }

  for (size_t i = 0; i < nargs; i++) {
    the_args[i] = emacs_of_ocaml(env, Field(args, i));
  }
  ret = ecaml_funcall(env, fun, the_args, nargs, should_return_result);
  if (nargs > cutoff) {
    free(the_args);
  }
  CAMLreturn(ret);
}

CAMLprim value ecaml_funcall0(value fun, value should_return_result) {
  emacs_env *env = ecaml_active_env_or_die();
  return ecaml_funcall(env, fun, NULL, 0, should_return_result);
}

CAMLprim value ecaml_funcall1(value fun, value arg0, value should_return_result) {
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_arg;
  the_arg = emacs_of_ocaml(env, arg0);
  return ecaml_funcall(env, fun, &the_arg, 1, should_return_result);
}

CAMLprim value ecaml_funcall2(value fun, value arg0, value arg1,
                              value should_return_result) {
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_args[2];
  the_args[0] = emacs_of_ocaml(env, arg0);
  the_args[1] = emacs_of_ocaml(env, arg1);
  return ecaml_funcall(env, fun, the_args, 2, should_return_result);
}

CAMLprim value ecaml_funcall3(value fun, value arg0, value arg1, value arg2,
                              value should_return_result) {
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_args[3];
  the_args[0] = emacs_of_ocaml(env, arg0);
  the_args[1] = emacs_of_ocaml(env, arg1);
  the_args[2] = emacs_of_ocaml(env, arg2);
  return ecaml_funcall(env, fun, the_args, 3, should_return_result);
}

CAMLprim value ecaml_funcall4(value fun, value arg0, value arg1, value arg2, value arg3,
                              value should_return_result) {
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_args[4];
  the_args[0] = emacs_of_ocaml(env, arg0);
  the_args[1] = emacs_of_ocaml(env, arg1);
  the_args[2] = emacs_of_ocaml(env, arg2);
  the_args[3] = emacs_of_ocaml(env, arg3);
  return ecaml_funcall(env, fun, the_args, 4, should_return_result);
}

CAMLprim value ecaml_funcall_int_int_value_unit(value fun, value arg0, value arg1,
                                                value arg2) {
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_args[3];
  the_args[0] = env->make_integer(env, Long_val(arg0));
  the_args[1] = env->make_integer(env, Long_val(arg1));
  the_args[2] = emacs_of_ocaml(env, arg2);
  return ecaml_funcall(env, fun, the_args, 3, false);
}

CAMLprim value ecaml_funcall_int_int_value_value_unit(value fun, value arg0, value arg1,
                                                      value arg2, value arg3) {
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_args[4];
  the_args[0] = env->make_integer(env, Long_val(arg0));
  the_args[1] = env->make_integer(env, Long_val(arg1));
  the_args[2] = emacs_of_ocaml(env, arg2);
  the_args[3] = emacs_of_ocaml(env, arg3);
  return ecaml_funcall(env, fun, the_args, 4, false);
}

CAMLprim value ecaml_funcall5(value fun, value arg0, value arg1, value arg2, value arg3,
                              value arg4, value should_return_result) {
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_args[5];
  the_args[0] = emacs_of_ocaml(env, arg0);
  the_args[1] = emacs_of_ocaml(env, arg1);
  the_args[2] = emacs_of_ocaml(env, arg2);
  the_args[3] = emacs_of_ocaml(env, arg3);
  the_args[4] = emacs_of_ocaml(env, arg4);
  return ecaml_funcall(env, fun, the_args, 5, should_return_result);
}

CAMLprim value ecaml_funcall4_byte(value *argv, int argn) {
  assert(argn == 6);
  return ecaml_funcall4(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

CAMLprim value ecaml_funcall5_byte(value *argv, int argn) {
  assert(argn == 7);
  return ecaml_funcall5(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5], argv[6]);
}

CAMLprim value ecaml_intern(value symbol_name) {
  CAMLparam1(symbol_name);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  /* ok because we don't trigger CAML gc below */
  const char *the_symbol_name = String_val(symbol_name);
  emacs_value ret_val = env->intern(env, the_symbol_name);
  ret = ocaml_of_emacs(env, ret_val);
  CAMLreturn(ret);
}

CAMLprim value ecaml_type_of(value val) {
  CAMLparam1(val);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_val = emacs_of_ocaml(env, val);
  emacs_value ret_val = env->type_of(env, the_val);
  ret = ocaml_of_emacs(env, ret_val);
  CAMLreturn(ret);
}

CAMLprim value ecaml_is_not_nil(value val) {
  CAMLparam1(val);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_val = emacs_of_ocaml(env, val);
  ret = Val_bool(env->is_not_nil(env, the_val));
  CAMLreturn(ret);
}

CAMLprim value ecaml_eq(value a, value b) {
  CAMLparam2(a, b);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_a = emacs_of_ocaml(env, a);
  emacs_value the_b = emacs_of_ocaml(env, b);
  ret = Val_bool(env->eq(env, the_a, the_b));
  CAMLreturn(ret);
}

CAMLprim value ecaml_to_float(value val) {
  CAMLparam1(val);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_val = emacs_of_ocaml(env, val);
  double ret_val = env->extract_float(env, the_val);
  CAMLreturn(caml_copy_double(ret_val));
}

CAMLprim value ecaml_of_float(value val) {
  CAMLparam1(val);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  double the_val = Double_val(val);
  emacs_value ret_val = env->make_float(env, the_val);
  ret = ocaml_of_emacs(env, ret_val);
  CAMLreturn(ret);
}

#define NANOS_PER_SECOND 1000000000

CAMLprim value ecaml_to_time_ns(value val) {
  CAMLparam1(val);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_val = emacs_of_ocaml(env, val);
  struct timespec time = env->extract_time(env, the_val);
  ret = caml_alloc_int63(time.tv_sec * NANOS_PER_SECOND + time.tv_nsec);
  CAMLreturn(ret);
}

CAMLprim value ecaml_of_time_ns(value val) {
  CAMLparam1(val);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  int63 the_val = Int63_val(val);
  struct timespec time = {.tv_sec = the_val / NANOS_PER_SECOND,
                          .tv_nsec = the_val % NANOS_PER_SECOND};
  emacs_value ret_val = env->make_time(env, time);
  ret = ocaml_of_emacs(env, ret_val);
  CAMLreturn(ret);
}

CAMLprim value ecaml_to_string(value val) {
  CAMLparam1(val);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_val = emacs_of_ocaml(env, val);
  ptrdiff_t size = 0;
  env->copy_string_contents(env, the_val, NULL, &size);
  /* [copy_string_contents] writes [size] including space for a NUL byte at the
     end. Since [caml_alloc_string] allocates enough space for a NUL byte at the
     end anyway, we pass [size - 1] to [caml_alloc_string] and it is safe to
     allow [copy_string_contents]
     to blit into this buffer (since the last byte is NUL). */
  ret = caml_alloc_string(size - 1);
  env->copy_string_contents(env, the_val, (char *)Bytes_val(ret), &size);
  CAMLreturn(ret);
}

CAMLprim value ecaml_multibyte_of_string(value val) {
  CAMLparam1(val);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  const char *buf = String_val(val);
  int len = caml_string_length(val);
  emacs_value ret_val = env->make_string(env, buf, len);
  ret = ocaml_of_emacs(env, ret_val);
  CAMLreturn(ret);
}

CAMLprim value ecaml_unibyte_of_string(value val) {
  CAMLparam1(val);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  const char *buf = String_val(val);
  int len = caml_string_length(val);
  emacs_value ret_val = env->make_unibyte_string(env, buf, len);
  ret = ocaml_of_emacs(env, ret_val);
  CAMLreturn(ret);
}

CAMLprim value ecaml_unibyte_of_buffer(value val) {
  CAMLparam1(val);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  /* This is the internal representation of [Stdlib.Buffer.t].  It's possible that it
     might change, but probably not often, so we have tests that specifically exercise
     [ecaml_unibyte_of_buffer].

type inner_buffer = {
  buffer: bytes;
  length: int;
}

type t =
 {mutable inner : inner_buffer;
  mutable position : int;
  initial_buffer : bytes}
   */
  /* buffer.inner.buffer is a bytes, which we can read as string.  make_unibyte_string
     wants [const char *]. */
  const char *buf = String_val(Field(Field(val, 0), 0));
  /* buffer.position */
  long len = Long_val(Field(val, 1));
  emacs_value ret_val = env->make_unibyte_string(env, buf, len);
  ret = ocaml_of_emacs(env, ret_val);
  CAMLreturn(ret);
}

CAMLprim value ecaml_vec_get(value vec, value index) {
  CAMLparam2(vec, index);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_vec = emacs_of_ocaml(env, vec);
  long the_index = Long_val(index);
  emacs_value ret_val = env->vec_get(env, the_vec, the_index);
  ret = ocaml_of_emacs(env, ret_val);
  CAMLreturn(ret);
}

CAMLprim value ecaml_vec_set(value vec, value index, value val) {
  CAMLparam3(vec, index, val);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_vec = emacs_of_ocaml(env, vec);
  long the_index = Long_val(index);
  emacs_value the_val = emacs_of_ocaml(env, val);
  env->vec_set(env, the_vec, the_index, the_val);
  CAMLreturn(Val_unit);
}

CAMLprim value ecaml_vec_size(value vec) {
  CAMLparam1(vec);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value the_vec = emacs_of_ocaml(env, vec);
  ptrdiff_t ret_val = env->vec_size(env, the_vec);
  CAMLreturn(Val_long(ret_val));
}

CAMLprim value ecaml_text_to_char_array(value text) {
  CAMLparam1(text);
  CAMLlocal1(arr);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value string = emacs_of_ocaml(env, text);
  release_runtime_lock_around_elisp_call();
  emacs_value vector =
      env->funcall(env, env->intern(env, "string-to-vector"), 1, &string);
  acquire_runtime_lock_after_elisp_call();
  ptrdiff_t size = env->vec_size(env, vector);
  arr = caml_alloc(size, 0);
  for (ptrdiff_t i = 0; i < size; i++) {
    Field(arr, i) = Val_long(env->extract_integer(env, env->vec_get(env, vector, i)));
  }
  CAMLreturn(arr);
}

static value *caml_embedded_ids_to_free = NULL;
static long caml_embedded_ids_to_free_size = 0;
static long caml_embedded_ids_to_free_index = 0;

/* This function runs in the middle of emacs GC so we avoid calling into OCaml
   and simply just store the [caml_embedded_id] to be processed later by
   [free_embedded_caml_values].

   Note that all [value]s below are [Caml_embedded_id.t] which is an immediate
   so we don't have to worry about GC.
*/
static void finalize_caml_embedded(void *data) {
  if (caml_embedded_ids_to_free_size == caml_embedded_ids_to_free_index) {
    caml_embedded_ids_to_free_size = 2 * caml_embedded_ids_to_free_size + 1;
    caml_embedded_ids_to_free = realloc(caml_embedded_ids_to_free,
                                        sizeof(value) * caml_embedded_ids_to_free_size);
  }
  value caml_embedded_id = *((value *)data);
  caml_embedded_ids_to_free[caml_embedded_ids_to_free_index++] = caml_embedded_id;
  free(data);
}

void free_embedded_caml_values(emacs_env *env) {
  CAMLparam0();
  CAMLlocal1(ids);
  caml_result ret;
  if (caml_embedded_ids_to_free_index > 0) {
    ids = caml_alloc(caml_embedded_ids_to_free_index, 0);
    memcpy(Op_val(ids), caml_embedded_ids_to_free,
           caml_embedded_ids_to_free_index * sizeof(value));
    caml_embedded_ids_to_free_index = 0;
    CAML_NAMED_CALLBACK(ret, free_embedded_caml_values, 1_res, ids);
    if_exception_signal_emacs(env, "free_embedded_caml_values", ret);
  }
  CAMLreturn0;
}

CAMLprim value ecaml_inject(value caml_embedded_id) {
  CAMLparam1(caml_embedded_id);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  value *data = malloc(sizeof(value));
  *data = caml_embedded_id;
  emacs_value user_ptr = env->make_user_ptr(env, finalize_caml_embedded, (void *)data);
  ret = ocaml_of_emacs(env, user_ptr);
  CAMLreturn(ret);
}

bool user_ptrp(emacs_env *env, emacs_value val) {
  static emacs_value cache = NULL;
  emacs_value function = ecaml_cache_symbol_and_keep_alive(env, &cache, "user-ptrp");
  release_runtime_lock_around_elisp_call();
  emacs_value result = env->funcall(env, function, 1, &val);
  acquire_runtime_lock_after_elisp_call();
  return (env->is_not_nil(env, result));
}

CAMLprim value ecaml_project(value val) {
  CAMLparam1(val);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value user_ptr = emacs_of_ocaml(env, val);
  if (!user_ptrp(env, user_ptr))
    caml_failwith("tried to project something that's not a user pointer");
  void *data = env->get_user_ptr(env, user_ptr);
  if (!data)
    caml_failwith("tried to project a NULL user pointer");
  CAMLreturn(*((value *)data));
}

CAMLprim value ecaml_open_channel(value lisp_pipe_process) {
  CAMLparam1(lisp_pipe_process);
  CAMLlocal1(ret);
  emacs_env *env = ecaml_active_env_or_die();
  emacs_value pipe_process = emacs_of_ocaml(env, lisp_pipe_process);
  int infd = env->open_channel(env, pipe_process);
  /* The fd range is much less than the entire OCaml integer range. */
  ret = Val_long(infd);
  CAMLreturn(ret);
}
