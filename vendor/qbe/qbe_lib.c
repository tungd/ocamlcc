#include "all.h"
#include "config.h"
#include "qbe_lib.h"
#include <errno.h>

Target T;
char debug['Z'+1];

extern Target T_amd64_sysv;
extern Target T_amd64_apple;
extern Target T_amd64_win;
extern Target T_arm64;
extern Target T_arm64_apple;
extern Target T_rv64;

static Target *tlist[] = {
	&T_amd64_sysv,
	&T_amd64_apple,
	&T_amd64_win,
	&T_arm64,
	&T_arm64_apple,
	&T_rv64,
	0
};

static FILE *lib_outf;

static void
lib_data(Dat *d)
{
	emitdat(d, lib_outf);
	if (d->type == DEnd) {
		fputs("/* end data */\n\n", lib_outf);
		freeall();
	}
}

static void
lib_func(Fn *fn)
{
	uint n;

	T.abi0(fn);
	fillcfg(fn);
	filluse(fn);
	promote(fn);
	filluse(fn);
	ssa(fn);
	filluse(fn);
	ssacheck(fn);
	fillalias(fn);
	loadopt(fn);
	filluse(fn);
	fillalias(fn);
	coalesce(fn);
	filluse(fn);
	filldom(fn);
	ssacheck(fn);
	gvn(fn);
	fillcfg(fn);
	simplcfg(fn);
	filluse(fn);
	filldom(fn);
	gcm(fn);
	filluse(fn);
	ssacheck(fn);
	if (T.cansel) {
		ifconvert(fn);
		fillcfg(fn);
		filluse(fn);
		filldom(fn);
		ssacheck(fn);
	}
	T.abi1(fn);
	simpl(fn);
	fillcfg(fn);
	filluse(fn);
	T.isel(fn);
	fillcfg(fn);
	filllive(fn);
	fillloop(fn);
	fillcost(fn);
	spill(fn);
	rega(fn);
	fillcfg(fn);
	simpljmp(fn);
	fillcfg(fn);
	assert(fn->rpo[0] == fn->start);
	for (n=0;; n++)
		if (n == fn->nblk-1) {
			fn->rpo[n]->link = 0;
			break;
		} else
			fn->rpo[n]->link = fn->rpo[n+1];
	T.emitfn(fn, lib_outf);
	fprintf(lib_outf, "/* end function %s */\n\n", fn->name);
	freeall();
}

static void
lib_dbgfile(char *fn)
{
	emitdbgfile(fn, lib_outf);
}

static void
qbe_reset_all(void)
{
	qbe_parse_reset();
	qbe_emit_reset();
	qbe_arm64_emit_reset();
	qbe_amd64_emit_reset();
	qbe_rv64_emit_reset();
	qbe_util_reset();
	memset(debug, 0, sizeof debug);
}

int
ocamlcc_qbe_compile(
	const char *target,
	const char *ssa_path,
	const char *asm_path,
	char *err_buf,
	size_t err_cap)
{
	Target **t;
	FILE *inf = 0;
	FILE *outf = 0;
	jmp_buf jb;
	int status = 0;

	if (err_buf && err_cap > 0)
		err_buf[0] = '\0';

	if (!target || target[0] == '\0') {
		T = Deftgt;
	} else {
		for (t = tlist; *t; t++) {
			if (strcmp(target, (*t)->name) == 0) {
				T = **t;
				break;
			}
		}
		if (!*t) {
			if (err_buf && err_cap > 0)
				snprintf(err_buf, err_cap, "unknown qbe target '%s'", target);
			return 1;
		}
	}

	inf = fopen(ssa_path, "r");
	if (!inf) {
		if (err_buf && err_cap > 0)
			snprintf(err_buf, err_cap, "cannot open '%s': %s", ssa_path, strerror(errno));
		return 1;
	}
	outf = fopen(asm_path, "w");
	if (!outf) {
		if (err_buf && err_cap > 0)
			snprintf(err_buf, err_cap, "cannot open '%s': %s", asm_path, strerror(errno));
		fclose(inf);
		return 1;
	}

	qbe_reset_all();
	lib_outf = outf;
	qbe_err_jmp = &jb;
	qbe_err_buf = err_buf;
	qbe_err_cap = err_cap;

	if (setjmp(jb) == 0) {
		parse(inf, (char *)ssa_path, lib_dbgfile, lib_data, lib_func);
		T.emitfin(outf);
		if (ferror(outf)) {
			if (err_buf && err_cap > 0)
				snprintf(err_buf, err_cap, "write error on '%s'", asm_path);
			status = 1;
		}
	} else {
		if (err_buf && err_cap > 0 && err_buf[0] == '\0')
			snprintf(err_buf, err_cap, "qbe failed on '%s'", ssa_path);
		status = 1;
	}

	qbe_err_jmp = 0;
	qbe_err_buf = 0;
	qbe_err_cap = 0;
	lib_outf = 0;
	fclose(inf);
	if (fclose(outf) != 0 && status == 0) {
		if (err_buf && err_cap > 0)
			snprintf(err_buf, err_cap, "close error on '%s': %s", asm_path, strerror(errno));
		status = 1;
	}
	qbe_reset_all();
	if (status != 0)
		remove(asm_path);
	return status;
}
