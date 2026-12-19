#define explicitwidth 1
#include "lower.inc"

static const char *
classname(int c)
{
	switch (c) {
	case 'w': return "i32";
	case 'l': return "i64";
	case 's': return "f32";
	case 'd': return "f64";
	default: fatal("mercury: invalid scalar class");
	}
}

static const char *
retname(struct type *t)
{
	if (t->size == 1)
		return t->u.arith.issigned ? "i8" : "u8";
	if (t->size == 2)
		return t->u.arith.issigned ? "i16" : "u16";
	return classname(qbetype(t).base);
}

static void
emittype(struct type *t)
{
	if (t->kind == TYPESTRUCT || t->kind == TYPEUNION)
		fatal("mercury: aggregate arguments and returns are unsupported");
}

static void
symbol(struct value *v)
{
	if ((v->kind & ~VALUE_EXTERN) != VALUE_GLOBAL)
		fatal("mercury: unsupported symbol");
	printf("&%s", v->u.name);
	if (v->id)
		printf(".%u", v->id);
}

static void
dataheader(struct decl *d)
{
	struct type *t = d->type;
	enum typequal qual = d->qual;

	if (d->linkage == LINKEXTERN)
		fputs("export ", stdout);
	for (; t->kind == TYPEARRAY; t = t->base)
		qual |= t->qual;
	if (qual & QUALCONST)
		fputs("readonly ", stdout);
	fputs("data ", stdout);
	symbol(d->value);
	printf(" = align %d { ", d->u.obj.align);
}

static void
bytes(const void *data, size_t n)
{
	const unsigned char *p = data;

	fputs("bytes ", stdout);
	for (; n; --n)
		printf("%02x", *p++);
}

static void
dataitem(struct expr *e, unsigned long long size)
{
	struct decl *d;
	size_t n;
	float f;

	switch (e->kind) {
	case EXPRBINARY:
		if (e->op != TADD || e->u.binary.l->kind != EXPRUNARY || e->u.binary.r->kind != EXPRCONST)
			error(&tok.loc, "initializer is not a constant expression");
		dataitem(e->u.binary.l, size);
		printf(" + %lld", (long long)e->u.binary.r->u.constant.u);
		break;
	case EXPRUNARY:
		if (e->op != TBAND || e->base->kind != EXPRIDENT || size != 8)
			error(&tok.loc, "invalid address initializer");
		d = e->base->u.ident.decl;
		if (d->kind == DECLOBJECT && d->u.obj.storage != SDSTATIC)
			error(&tok.loc, "initializer is not a constant expression");
		fputs("addr ", stdout);
		symbol(d->value);
		break;
	case EXPRCONST:
		if (size > 8)
			fatal("mercury: unsupported initializer size");
		if (!(e->type->prop & PROPFLOAT))
			bytes(&e->u.constant.u, size);
		else if (size == 4) {
			f = e->u.constant.f;
			bytes(&f, sizeof f);
		} else
			bytes(&e->u.constant.f, size);
		break;
	case EXPRSTRING:
		n = e->u.string.size * e->type->base->size;
		if (n > size)
			n = size;
		bytes(e->u.string.data, n);
		if (n < size)
			printf(", zero %llu", size - n);
		break;
	default:
		error(&tok.loc, "initializer is not a constant expression");
	}
}

#include "data.inc"

void
emitdata(struct decl *d, struct init *init)
{
	emitlayout(d, init, "i8", "zero");
}

static void
emitfuncname(struct value *v, char *name)
{
	fputs("readonly data ", stdout);
	symbol(v);
	fputs(" = align 1 { ", stdout);
	bytes(name, strlen(name) + 1);
	puts(" }");
}

static void
operand(struct value *v)
{
	switch (v->kind & 0xf) {
	case VALUE_GLOBAL: symbol(v); break;
	case VALUE_TEMP: printf("%%v%u", v->id); break;
	case VALUE_INTCONST: printf("%lld", (long long)v->u.i); break;
	case VALUE_FLTCONST: printf("f32:%.9g", (double)(float)v->u.f); break;
	case VALUE_DBLCONST: printf("f64:%.17g", v->u.f); break;
	default: fatal("mercury: invalid operand");
	}
}

static void
typed(struct value *v, int c)
{
	operand(v);
	printf(": %s", classname(c));
}

static struct inst **
emitinst(struct inst **it, struct inst **end)
{
	static const char *const mem[] = {
		[ISTORED] = "f64", [ISTORES] = "f32", [ISTOREL] = "i64",
		[ISTOREW] = "i32", [ISTOREH] = "i16", [ISTOREB] = "i8",
		[ILOADD] = "f64", [ILOADS] = "f32", [ILOADL] = "i64",
		[ILOADW] = "i32", [ILOADSH] = "i16.sign", [ILOADUH] = "i16.zero",
		[ILOADSB] = "i8.sign", [ILOADUB] = "i8.zero",
	};
	static const char *const conv[] = {
		[IEXTSB] = "sext.i8", [IEXTUB] = "zext.i8",
		[IEXTSH] = "sext.i16", [IEXTUH] = "zext.i16",
		[IEXTSW] = "sext.i32", [IEXTUW] = "zext.i32", [ITRUNCW] = "trunc.i64",
		[IEXTS] = "fconv.f32", [ITRUNCD] = "fconv.f64",
		[ISTOSI] = "fptosi.f32", [ISTOUI] = "fptoui.f32",
		[IDTOSI] = "fptosi.f64", [IDTOUI] = "fptoui.f64",
		[ISWTOF] = "sitofp.i32", [IUWTOF] = "uitofp.i32",
		[ISLTOF] = "sitofp.i64", [IULTOF] = "uitofp.i64",
	};
	static const char *const icmp[] = {"eq","ne","le","lt","ge","gt","ule","ult","uge","ugt"};
	static const char *const fcmp[] = {"eq","ne","le","lt","ge","gt","ordered","unordered"};
	struct inst *i = *it++, *arg;
	struct value *a = i->arg[0], *b = i->arg[1];
	enum instkind op = i->kind;
	const char *type = i->class ? classname(i->class) : NULL;
	bool first = true;

	fputs("    ", stdout);
	if (i->res.kind) {
		typed(&i->res, i->class);
		fputs(" = ", stdout);
	}
	if (op == ICALL) {
		if (i->calltype->u.func.isvararg)
			fatal("mercury: variadic calls are unsupported");
		fputs("call ", stdout);
		if ((a->kind & ~(VALUE_EXTERN | VALUE_THREAD | VALUE_QUOTE)) == VALUE_GLOBAL)
			symbol(a);
		else
			operand(a);
		putchar('(');
		while (it != end && (*it)->kind == IARG) {
			arg = *it++;
			if (!first)
				fputs(", ", stdout);
			typed(arg->arg[0], arg->class);
			first = false;
		}
		putchar(')');
		if (type)
			printf(" -> %s", retname(i->calltype->base));
	} else if (op >= IALLOC4 && op <= IALLOC16) {
		if (a->kind != VALUE_INTCONST)
			fatal("mercury: dynamic alloca is unsupported");
		printf("alloca %llu, %d", a->u.i, op == IALLOC4 ? 4 : op == IALLOC8 ? 8 : 16);
	} else if (op >= ISTORED && op <= ISTOREB) {
		printf("store.%s ", mem[op]);
		operand(b);
		fputs(", ", stdout);
		operand(a);
	} else if (op >= ILOADD && op <= ILOADUB) {
		printf("load.%s.%s ", mem[op], type);
		operand(a);
	} else if (op < countof(conv) && conv[op]) {
		printf("%s ", conv[op]);
		operand(a);
		printf(" to %s", type);
	} else {
		/* ops.h groups comparisons by operand class in predicate order. */
		if (op >= ICEQW && op <= ICUGTL)
			printf("cmp.%s.%s ", icmp[(op - ICEQW) % countof(icmp)], op < ICEQL ? "i32" : "i64");
		else if (op >= ICEQS && op <= ICUOD)
			printf("cmp.%s.%s ", fcmp[(op - ICEQS) % countof(fcmp)], op < ICEQD ? "f32" : "f64");
		else if (op >= IADD && op <= ISHL)
			printf("%s.%s ", instname[op], type);
		else
			fatal("mercury: unsupported instruction %d", op);
		operand(a);
		if (b) {
			fputs(", ", stdout);
			operand(b);
		}
	}
	putchar('\n');
	return it;
}

static void
edge(struct block *from, struct block *to)
{
	printf("@b%u(", to->label.id);
	if (to->phi.res.kind) {
		assert(from == to->phi.blk[0] || from == to->phi.blk[1]);
		operand(to->phi.val[from != to->phi.blk[0]]);
	}
	putchar(')');
}

void
emitfunc(struct func *f, bool global)
{
	struct block *b;
	struct decl *p;
	struct value *v;
	struct inst **it, **end;

	if (f->type->u.func.isvararg)
		fatal("mercury: variadic functions are unsupported");
	if (f->end->jump.kind == JUMP_NONE)
		funcret(f, !strcmp(f->name, "main") && f->type->base == &typeint ? mkintconst(0) : NULL);
	if (global)
		fputs("export ", stdout);
	fputs("func ", stdout);
	symbol(f->decl->value);
	putchar('(');
	for (p = f->type->u.func.params, v = f->paramtemps; p; p = p->next, ++v) {
		if (p != f->type->u.func.params)
			fputs(", ", stdout);
		typed(v, qbetype(p->type).base);
	}
	puts(") {");
	for (b = f->start; b; b = b->next) {
		printf("  @b%u(", b->label.id);
		if (b->phi.res.kind)
			typed(&b->phi.res, b->phi.class);
		puts("):");
		if (b->insts.len) {
			it = b->insts.val;
			end = it + b->insts.len / sizeof(*it);
			while (it != end)
				it = emitinst(it, end);
		}
		v = b->jump.arg;
		switch (b->jump.kind) {
		case JUMP_NONE:
		case JUMP_JMP:
			fputs("    goto ", stdout);
			edge(b, b->jump.kind == JUMP_NONE ? b->next : b->jump.blk[0]);
			break;
		case JUMP_JNZ:
			fputs("    goto ", stdout);
			operand(v);
			fputs(" { 0 -> ", stdout);
			edge(b, b->jump.blk[1]);
			fputs(" 1 -> ", stdout);
			edge(b, b->jump.blk[0]);
			fputs(" }", stdout);
			break;
		case JUMP_RET:
			fputs("    return", stdout);
			if (v) {
				putchar(' ');
				operand(v);
				printf(": %s", retname(f->type->base));
			}
			break;
		case JUMP_HLT:
			fatal("mercury: unreachable terminator is unsupported");
		}
		putchar('\n');
	}
	puts("}");
}
