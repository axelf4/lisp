#include <stddef.h>
#include <stdlib.h>
#include <stdio.h>
#include <assert.h>
#include <errno.h>
#include <getopt.h>
#include <limits.h>
#include <signal.h>
#include <string.h>
#include <unistd.h>
#include <lisp.h>
#include "util.h"

/** Loops over @p list with @p var bound to each car from it, in turn. */
#define DOLIST(ctx, var, list)									\
	for (LispObject _tail = (list), var;						\
			var = lisp_car(ctx, _tail), !LISP_NILP(ctx, _tail); \
			_tail = lisp_cdr(ctx, _tail))

#define STRING(s) (struct Str){ sizeof(s) - 1, s }
#define STDLIB_LANDMARK "lisp/core.lisp"

struct Str { size_t len; const char *p; };

struct Config {
	const char *script, ///< File name of script to run, or NULL.
		*checkpoint_file, *restore_file;
};

static struct LispCtx *ctx;

static bool parse_args(int argc, char *argv[], struct Config *config) {
	config->script = config->checkpoint_file = config->restore_file = NULL;

	const char *shortopts = "hs:";
	struct option longopts[] = {
		{"help", no_argument, NULL, 'h' },
		{"script", required_argument, NULL, 's' },
		{"checkpoint", required_argument, NULL, 'c' },
		{"restore", required_argument, NULL, 'r' },
		{}
	};
	int c;
	while ((c = getopt_long(argc, argv, shortopts, longopts, NULL)) >= 0)
		switch (c) {
		case 's': config->script = optarg; break;
		case 'c': config->checkpoint_file = optarg; break;
		case 'r': config->restore_file = optarg; break;
		case 'h': case '?': goto err;
		default: unreachable();
		}

	if (optind >= argc
		&& !(config->checkpoint_file && config->restore_file)) return true;
err: fprintf(stderr, "usage: %s [--script=<file>]\n", *argv);
	return false;
}

[[gnu::cold]] static void signal_handler(int sig, siginfo_t *info, void *ucontext) {
	if (lisp_signal_handler(sig, info, ucontext, ctx)) return;

	signal(sig, SIG_DFL);
	// Returning is not defined by POSIX, but in practice allows the
	// signal to be re-delivered.
}

static size_t search_up(size_t len, char s[static len], struct Str *landmarks) {
	for (char *sep; (sep = strrchr(s, '/')); *sep = '\0')
		for (struct Str *landmark = landmarks; landmark->p; ++landmark) {
			size_t n = sep + 1 - s + landmark->len;
			if (n >= len) continue;
			memcpy(sep + 1, landmark->p, landmark->len);
			s[n] = '\0';
			if (!access(s, F_OK)) return n;
		}
	return 0;
}

static void init_lisp_path(struct LispCtx *ctx,
	const struct Config *config, const char *argv0) {
	LispObject list = LISP_NIL(ctx);

	if (!argv0) argv0 = "";
	char s[PATH_MAX];
	ssize_t n = readlink( "/proc/self/exe", s, sizeof s);
	if (n < 0 || sizeof s <= (size_t)n) strncpy(s, argv0, n = sizeof s - 1);
	s[n] = '\0';
	// Push standard library directory if landmark is found
	struct Str landmarks[]
		= { STRING(DATADIR "/" STDLIB_LANDMARK), STRING(STDLIB_LANDMARK), {} };
	if ((n = search_up(sizeof s, s, landmarks))) {
		LispObject stdlib_dir = lisp_str(ctx, n - (sizeof "/core.lisp" - 1), s);
		list = lisp_cons(ctx, stdlib_dir, list);
	}

	// TODO Consult LISPPATH environment variable

	list = lisp_cons(ctx, lisp_str(ctx, 0, ""), list); // Push the current directory

	// Push directory of input script
	const char *script = config->script, *script_base;
	if (script && (script_base = strrchr(script, '/')))
		list = lisp_cons(ctx, lisp_str(ctx, script_base - script, script), list);

	struct LispSymbol *sload_path = LISP_UNTAG_OBJ(LISP_INTERN(ctx, "load-path"));
	sload_path->value = list;
}

static char *file_contents(FILE *f, char *buf) {
	long pos;
	size_t len = 0,
		size = fseek(f, 0, SEEK_END) || (pos = ftell(f)) < 0 ? 4096 : pos + 1u;
	fseek(f, 0, SEEK_SET);
	for (;; size *= 2) {
		if (!(buf = realloc(buf, size))) die("malloc failed");
		if ((len += fread(buf + len, 1, size - 1 - len, f)) < size) break;
	}
	if (ferror(f)) { fputs("fread failed\n", stderr); free(buf); return NULL; }
	buf[len] = '\0';
	return buf;
}

static LispObject eval(struct LispCtx *ctx, LispObject form) {
	int err;
	LispObject value;
	if ((err = lisp_eval(ctx, form, &value))) throw(err); else return value;
}

/** Executes a file of Lisp code named @p filename. */
static LispObject lisp_load(struct LispCtx *ctx, const char *filename) {
	char *buf = NULL;
	FILE *f;
	bool ok = false;
	if (!strcmp(filename, "-")) { f = stdin; goto found; }
	size_t filename_len = strlen(filename);
	struct LispSymbol *sload_path = LISP_UNTAG_OBJ(LISP_INTERN(ctx, "load-path"));
	DOLIST(ctx, x, sload_path->value) {
		if (lisp_type(x) != LISP_STRING) goto out_free_buf;
		struct LispString *dir = LISP_UNTAG_OBJ(x);
		if (!(buf = realloc(buf, dir->len + sizeof "/" + filename_len)))
			die("malloc failed");
		memcpy(buf, dir->s, dir->len);
		buf[dir->len] = '/';
		memcpy(buf + dir->len + 1, filename, filename_len + 1);

		if ((f = fopen(dir->len ? buf : filename, "rb"))) goto found;
		if (errno != ENOENT) { perror("fopen failed"); goto out_free_buf; }
	}
	fprintf(stderr, "file not found: %s\n", filename);
	goto out_free_buf;
found:
	if (!(buf = file_contents(f, buf))) goto out_close;

	LispObject form, result = LISP_NIL(ctx);
	const char *s = buf;
	enum LispReadError err;
	while (!(err = lisp_read(ctx, &s, &form))) result = eval(ctx, form);
	switch (err) {
	case LISP_READ_EMPTY: assert(!*s); ok = true; break;
	default: fprintf(stderr, "lisp_read failed: %d\n", err);
	}
out_close: if (f != stdin) fclose(f);
out_free_buf: free(buf);
	if (ok) return result; else throw(1);
}

void do_repl() {
	puts("Type forms to execute:");
	char line[256];
	while (fputs("> ", stdout), fgets(line, sizeof line, stdin)) {
		LispObject form, value = LISP_NIL(ctx);
		enum LispReadError error;
		if ((error = lisp_read_whole(ctx, line, &form))) {
			fprintf(stderr, "lisp_read failed: %d\n", error);
			continue;
		}
		int err;
		if ((err = lisp_eval(ctx, form, &value)))
			fprintf(stderr, "caught error\n");
		lisp_print(ctx, value, stdout);
		putchar('\n');
	}
}

#if ENABLE_CHECKPOINT_RESTORE
#include <fcntl.h>

void do_checkpoint(struct Config *config) {
	int fd;
	if ((fd = open(config->checkpoint_file, O_CREAT | O_WRONLY | O_TRUNC, S_IRUSR | S_IWUSR)) < 0)
		die("open failed");
	config->script = checkpoint(fd);
	if (!*config->script) config->script = NULL;
}
void do_restore(struct Config *config) {
	int fd;
	if ((fd = open(config->restore_file, O_RDONLY , 0)) < 0) die("open failed");
	if (!config->script) config->script = "";
	restore(fd, strlen(config->script) + 1, config->script);
}
#else
void do_checkpoint(struct Config *) { die("missing checkpoint/restore"); }
void do_restore(struct Config *) { die("missing checkpoint/restore"); }
#endif

int main(int argc, char *argv[]) {
	struct Config config;
	if (!parse_args(argc, argv, &config)) return EXIT_FAILURE;

	if (config.restore_file) do_restore(&config);

	if (!(ctx = lisp_new())) return EXIT_FAILURE;

	struct sigaction action;
	action.sa_sigaction = signal_handler;
	sigemptyset(&action.sa_mask);
	action.sa_flags = SA_SIGINFO | SA_NODEFER | SA_RESTART;
	if (sigaction(SIGSEGV, &action, NULL)) return EXIT_FAILURE;

	init_lisp_path(ctx, &config, *argv);
	lisp_load(ctx, "core.lisp");

	if (config.checkpoint_file) do_checkpoint(&config);
	if (config.script) lisp_load(ctx, config.script); else do_repl();

#ifndef NDEBUG
	lisp_free(ctx);
#endif
}
