// Code generation for the 2.0 front end.
// Invariant: a value of width w sits zero-extended in %rax; a bool is 0 or 1.
#pragma once
#include "v2.hpp"

namespace v2 {
static const char *REG[] = {"%rdi","%rsi","%rdx","%rcx","%r8","%r9"};
struct Const { uint64_t v; int w; };

class Gen {
    Unit &u;
    std::vector<str> out;
    std::map<str, Var> globals;
    std::map<str, str> symbols;                // data labels and procedures -> assembly name
    std::map<str, std::vector<str>> codeLabels;
    const Proc *p = nullptr;
    std::map<str, std::pair<int, int>> locals; // name -> (frame offset, width)
    std::map<str, int> stack;                  // stackdata name -> frame offset
    int frame = 0, depth = 0, maxdepth = 0, nlab = 0;

    void emit(const str &s) { out.push_back("\t" + s); }
    void label(const str &s) { out.push_back(s + ":"); }
    str fresh() { return ".L2_" + N(++nlab); }
    static uint64_t mask(int w) { return w >= 64 ? ~0ULL : (1ULL << w) - 1; }
    static str tn(int w) { return w ? "bits" + N(w) : "bool"; }
    void zx(int w) {
        if (w == 8) emit("movzbl %al, %eax");
        else if (w == 16) emit("movzwl %ax, %eax");
        else if (w == 32) emit("movl %eax, %eax");
        else if (w == 1 || w == 2) emit("andl $" + N(w == 1 ? 1 : 3) + ", %eax");
    }
    void sx(int w, bool c = false) {
        str r = c ? "rcx" : "rax", e = c ? "c" : "a";
        if (w == 8) emit("movsbq %" + e + "l, %" + r);
        else if (w == 16) emit("movswq %" + e + "x, %" + r);
        else if (w == 32) emit("movslq %e" + e + "x, %" + r);
    }
    void need(int w, int want, int line) {
        if (w != want) fail(line, "expected " + tn(want) + " but found " + tn(w) +
                            " (there are no implicit conversions; literals can be written n::bits64)");
    }

    // ---- constants
    const E *constDef(const str &n) {
        if (p && p->consts.count(n)) return &p->consts.at(n);
        return u.consts.count(n) ? &u.consts.at(n) : nullptr;
    }
    Const fold(const Expr &e, int guard = 0) {
        if (guard > 200) fail(e.line, "constant defined in terms of itself");
        if (e.k == X::Lit) return {e.v, e.w};
        if (e.k == X::Name) if (const E *d = constDef(e.s)) return fold(**d, guard + 1);
        if (e.k == X::Prim) {
            if (!e.s.compare(0, 6, "$typed")) {
                Const c = fold(*e.a[0], guard + 1);
                need(c.w, std::stoi(e.s.substr(6)), e.line);
                return c;
            }
            if (e.s == "com" || e.s == "neg") {
                Const c = fold(*e.a.at(0), guard + 1);
                return {(e.s == "com" ? ~c.v : 0 - c.v) & mask(c.w), c.w};
            }
            if (e.a.size() == 2) {
                Const a = fold(*e.a[0], guard + 1), b = fold(*e.a[1], guard + 1);
                need(b.w, a.w, e.line);
                uint64_t x = a.v, y = b.v, r;
                const str &o = e.s;
                if ((o == "divu" || o == "modu") && !y) fail(e.line, "division by zero in constant");
                if (o == "add") r = x + y; else if (o == "sub") r = x - y; else if (o == "mul") r = x * y;
                else if (o == "divu") r = x / y; else if (o == "modu") r = x % y;
                else if (o == "and") r = x & y; else if (o == "or") r = x | y; else if (o == "xor") r = x ^ y;
                else if (o == "shl") r = y < 64 ? x << y : 0; else if (o == "shrl") r = y < 64 ? x >> y : 0;
                else fail(e.line, "%" + o + " is not available in constants");
                return {r & mask(a.w), a.w};
            }
        }
        fail(e.line, "not a compile-time constant");
    }
    // link-time constant: symbol (may be empty) plus offset
    std::pair<str, uint64_t> link(const Expr &e, int &w) {
        if (e.k == X::Name && !constDef(e.s)) {
            w = 64;
            if (symbols.count(e.s)) return {symbols[e.s], 0};
            if (u.imports.count(e.s)) return {u.imports[e.s], 0};
            if (codeLabels.count(e.s) && codeLabels[e.s].size() == 1) return {codeLabels[e.s][0], 0};
            fail(e.line, "'" + e.s + "' is not a link-time constant");
        }
        if (e.k == X::Prim && e.a.size() == 2 && (e.s == "add" || e.s == "sub")) {
            int w1, w2;
            auto a = link(*e.a[0], w1), b = link(*e.a[1], w2);
            need(w2, w1, e.line);
            w = w1;
            if (e.s == "add" && (a.first.empty() || b.first.empty()))
                return {a.first + b.first, (a.second + b.second) & mask(w)};
            if (e.s == "sub" && b.first.empty()) return {a.first, (a.second - b.second) & mask(w)};
            if (e.s == "sub") return {a.first + "-" + b.first, (a.second - b.second) & mask(w)};
            fail(e.line, "cannot add two addresses");
        }
        Const c = fold(e);
        w = c.w;
        return {"", c.v};
    }

    // ---- static data
    void datum(const Datum &d) {
        if (d.k == Datum::Label) {
            if (u.exports.count(d.name)) emit(".globl " + symbols[d.name]);
            label(symbols[d.name]);
        } else if (d.k == Datum::Align) {
            uint64_t n = fold(*d.count).v;
            if (!n || (n & (n - 1)) || n > 65536) fail(d.line, "alignment must be a power of 2");
            emit(".balign " + N(n));
        } else {
            uint64_t count = d.count ? fold(*d.count).v : d.init ? d.vals.size() : 1;
            if (count > (1u << 28)) fail(d.line, "datum too large");
            if (!d.init) { emit(".zero " + N(count * d.w / 8)); return; }
            if (count != d.vals.size()) fail(d.line, "size does not match the number of initial values");
            for (auto &e : d.vals) {
                int w;
                auto v = link(*e, w);
                if (w != d.w) {
                    if (w == 64 && !v.first.empty() && d.w == 32) w = 32;   // linked below 4GB
                    need(w, d.w, d.line);
                }
                str val = v.first.empty() ? std::to_string(v.second)
                                          : v.first + "+" + std::to_string(v.second);
                emit(str(d.w == 8 ? ".byte " : d.w == 16 ? ".2byte " : d.w == 32 ? ".4byte " : ".8byte ") + val);
            }
        }
    }

    // ---- expressions
    str slot(int off) { return "-" + N(off) + "(%rbp)"; }
    str push() {
        maxdepth = std::max(maxdepth, ++depth);
        str s = slot(frame + 8 * depth);
        emit("movq %rax, " + s);
        return s;
    }
    int value(const Expr &e) {
        switch (e.k) {
        case X::Lit: emit("movabsq $" + N((int64_t)e.v) + ", %rax"); return e.w;
        case X::Mem: {
            need(value(*e.a[0]), 64, e.line);
            emit(e.w == 8 ? "movzbl (%rax), %eax" : e.w == 16 ? "movzwl (%rax), %eax"
                 : e.w == 32 ? "movl (%rax), %eax" : "movq (%rax), %rax");
            return e.w;
        }
        case X::Name: {
            const str &n = e.s;
            if (locals.count(n)) { emit("movq " + slot(locals[n].first) + ", %rax"); return locals[n].second; }
            if (p && p->consts.count(n)) return constant(e);
            if (stack.count(n)) { emit("leaq " + slot(stack[n]) + ", %rax"); return 64; }
            if (p->labels.count(n)) { emit("leaq .Lc." + p->name + "." + n + "(%rip), %rax"); return 64; }
            if (globals.count(n)) { emit("movq %fs:cmm_greg_" + n + "@tpoff, %rax"); return globals[n].w; }
            if (u.consts.count(n)) return constant(e);
            if (u.imports.count(n)) { emit("movq " + u.imports[n] + "@GOTPCREL(%rip), %rax"); return 64; }
            if (symbols.count(n)) { emit("leaq " + symbols[n] + "(%rip), %rax"); return 64; }
            fail(e.line, "'" + n + "' is undefined");
        }
        case X::Prim: return primitive(e);
        }
        return 0;
    }
    int constant(const Expr &e) {
        Const c = fold(e);
        emit("movabsq $" + N((int64_t)c.v) + ", %rax");
        return c.w;
    }
    void rounding(const str &body) {      // %rdx holds the bits2 rounding mode
        emit("stmxcsr -4(%rsp)");
        emit("movl -4(%rsp), %esi"); emit("andl $-24577, %esi");
        emit("shll $13, %edx"); emit("orl %edx, %esi");
        emit("movl %esi, -8(%rsp)"); emit("ldmxcsr -8(%rsp)");
        emit(body);
        emit("ldmxcsr -4(%rsp)");
    }

    int primitive(const Expr &e) {
        const str &o = e.s; int line = e.line;
        if (!o.compare(0, 6, "$typed")) return value(*e.a[0]);
        static const std::map<str, int> arity = {
            {"add",2},{"sub",2},{"mul",2},{"div",2},{"divu",2},{"mod",2},{"modu",2},{"quot",2},{"rem",2},
            {"and",2},{"or",2},{"xor",2},{"shl",2},{"shrl",2},{"shra",2},{"rotl",2},{"rotr",2},
            {"neg",1},{"com",1},{"popcnt",1},{"parity",1},
            {"eq",2},{"ne",2},{"lt",2},{"le",2},{"gt",2},{"ge",2},{"ltu",2},{"leu",2},{"gtu",2},{"geu",2},
            {"add_overflows",2},{"sub_overflows",2},{"mul_overflows",2},{"mulu_overflows",2},
            {"div_overflows",2},{"quot_overflows",2},{"addc",3},{"subb",3},{"carry",3},{"borrow",3},
            {"mulx",2},{"mulux",2},{"bit",1},{"bool",1},{"not",1},{"conjoin",2},{"disjoin",2},
            {"true",0},{"false",0},{"fadd",3},{"fsub",3},{"fmul",3},{"fdiv",3},{"fsqrt",2},{"fneg",1},{"fabs",1},
            {"feq",2},{"fne",2},{"flt",2},{"fle",2},{"fgt",2},{"fge",2},{"fordered",2},{"funordered",2},
            {"round_nearest",0},{"round_down",0},{"round_up",0},{"round_zero",0}};
        str base = o; int k = 0;
        for (const char *pre : {"sx","zx","lobits","i2f","f2i","f2f","pinf","minf","pzero","mzero"}) {
            str s = pre;
            if (!o.compare(0, s.size(), s) && o.size() > s.size() && o.size() < s.size() + 3 &&
                o.find_first_not_of("0123456789", s.size()) == str::npos) {
                base = s; k = std::stoi(o.substr(s.size()));
                if (k != 8 && k != 16 && k != 32 && k != 64) fail(line, "unsupported width in %" + o);
            }
        }
        size_t n;
        if (k) n = base == "i2f" || base == "f2i" || base == "f2f" ? 2 : base[0] == 's' || base[0] == 'z' || base[0] == 'l' ? 1 : 0;
        else {
            if (!arity.count(o)) fail(line, "unknown primitive %" + o);
            n = arity.at(o);
        }
        if (e.a.size() != n) fail(line, "%" + o + " takes " + N(n) + " argument(s)");
        if (n == 0) {
            if (o == "true" || o == "false") { emit(o == "true" ? "movl $1, %eax" : "xorl %eax, %eax"); return 0; }
            if (k) {
                if (k < 32) fail(line, "floating point is bits32 or bits64");
                uint64_t v = base == "pinf" ? (k == 64 ? 0x7ff0000000000000ULL : 0x7f800000ULL)
                           : base == "minf" ? (k == 64 ? 0xfff0000000000000ULL : 0xff800000ULL)
                           : base == "mzero" ? 1ULL << (k - 1) : 0;
                emit("movabsq $" + N((int64_t)v) + ", %rax");
                return k;
            }
            int m = o == "round_nearest" ? 0 : o == "round_down" ? 1 : o == "round_up" ? 2 : 3;
            emit("movl $" + N(m) + ", %eax");
            return 2;
        }
        // evaluate the arguments into temporaries: afterwards a=%rax b=%rcx c=%rdx
        std::vector<int> w; std::vector<str> tmp;
        for (auto &a : e.a) { w.push_back(value(*a)); tmp.push_back(push()); }
        static const char *r[] = {"%rax","%rcx","%rdx"};
        for (size_t i = 0; i < n; i++) emit("movq " + tmp[i] + ", " + r[i]);
        depth -= n;
        int W = w[0];
        auto same = [&] { if (n > 1) need(w[1], W, line); };
        auto bitsv = [&] { if (!W) fail(line, "%" + o + " needs bit values, not conditions"); };

        if (k) {
            bitsv();
            if (base == "sx" || base == "zx") {
                if (k <= W) fail(line, "%" + o + " must widen");
                if (base == "sx") sx(W);
                zx(k); return k;
            }
            if (base == "lobits") { if (k >= W) fail(line, "%" + o + " must narrow"); zx(k); return k; }
            need(w[1], 2, line);
            emit("movl %ecx, %edx");
            if (k < 32 && base != "f2i") fail(line, "floating point is bits32 or bits64");
            if (base == "i2f") {
                sx(W);
                rounding(str("cvtsi2") + (k == 64 ? "sd" : "ss") + "q %rax, %xmm0");
            } else {
                if (W != 32 && W != 64) fail(line, "floating point is bits32 or bits64");
                emit("movq %rax, %xmm1");
                str s = W == 64 ? "sd" : "ss";
                if (base == "f2i") { rounding("cvt" + s + "2si %xmm1, %rax"); zx(k); return k; }
                if ((int)W == k) return k;
                rounding("cvt" + s + "2" + (k == 64 ? "sd" : "ss") + " %xmm1, %xmm0");
            }
            emit("movq %xmm0, %rax"); zx(k); return k;
        }
        if (o == "bit") { need(W, 0, line); return 1; }
        if (o == "bool") { need(W, 1, line); return 0; }
        if (o == "not" || o == "conjoin" || o == "disjoin") {
            need(W, 0, line); same();
            emit(o == "not" ? "xorl $1, %eax" : o == "conjoin" ? "andl %ecx, %eax" : "orl %ecx, %eax");
            return 0;
        }
        bitsv();
        if (o[0] == 'f') {
            if (W != 32 && W != 64) fail(line, "%" + o + " needs bits32 or bits64");
            str s = W == 64 ? "sd" : "ss";
            if (o == "fneg" || o == "fabs") {
                emit(str(o == "fneg" ? "btcq" : "btrq") + " $" + N(W - 1) + ", %rax"); return W;
            }
            if (o == "fsqrt") {
                need(w[1], 2, line);
                emit("movq %rax, %xmm1"); emit("movl %ecx, %edx");
                rounding("sqrt" + s + " %xmm1, %xmm0");
                emit("movq %xmm0, %rax"); zx(W); return W;
            }
            need(w[1], W, line);
            emit("movq %rax, %xmm0"); emit("movq %rcx, %xmm1");
            if (n == 3) {
                need(w[2], 2, line);
                rounding(o.substr(1) + s + " %xmm1, %xmm0");
                emit("movq %xmm0, %rax"); zx(W); return W;
            }
            // comparisons: an unordered result sets ZF, PF and CF
            bool swap = o == "flt" || o == "fle";
            emit("ucomi" + s + (swap ? " %xmm0, %xmm1" : " %xmm1, %xmm0"));
            if (o == "feq") { emit("sete %al"); emit("setnp %cl"); emit("andb %cl, %al"); }
            else if (o == "fne") { emit("setne %al"); emit("setp %cl"); emit("orb %cl, %al"); }
            else emit(str(o == "fgt" || o == "flt" ? "seta" : o == "fge" || o == "fle" ? "setae"
                          : o == "fordered" ? "setnp" : "setp") + " %al");
            emit("movzbl %al, %eax");
            return 0;
        }
        if (o == "addc" || o == "subb" || o == "carry" || o == "borrow") {
            need(w[1], W, line); need(w[2], 1, line);
            str sf(1, W == 8 ? 'b' : W == 16 ? 'w' : W == 32 ? 'l' : 'q');
            str a = W == 8 ? "%al" : W == 16 ? "%ax" : W == 32 ? "%eax" : "%rax";
            str c = W == 8 ? "%cl" : W == 16 ? "%cx" : W == 32 ? "%ecx" : "%rcx";
            emit("btl $0, %edx");
            emit((o == "addc" || o == "carry" ? "adc" : "sbb") + sf + " " + c + ", " + a);
            if (o == "carry" || o == "borrow") { emit("setc %al"); emit("movzbl %al, %eax"); return 1; }
            zx(W); return W;
        }
        same();
        static const std::map<str, str> cc = {{"eq","e"},{"ne","ne"},{"lt","l"},{"le","le"},{"gt","g"},{"ge","ge"},
            {"ltu","b"},{"leu","be"},{"gtu","a"},{"geu","ae"}};
        if (cc.count(o)) {
            if (o[o.size()-1] != 'u' && o != "eq" && o != "ne") { sx(W); sx(W, true); }
            emit("cmpq %rcx, %rax"); emit("set" + cc.at(o) + " %al"); emit("movzbl %al, %eax");
            return 0;
        }
        str sf(1, W == 8 ? 'b' : W == 16 ? 'w' : W == 32 ? 'l' : 'q');
        str a = W == 8 ? "%al" : W == 16 ? "%ax" : W == 32 ? "%eax" : "%rax";
        str c = W == 8 ? "%cl" : W == 16 ? "%cx" : W == 32 ? "%ecx" : "%rcx";
        if (o.size() > 10 && !o.compare(o.size() - 10, 10, "_overflows")) {
            if (o == "div_overflows" || o == "quot_overflows") {
                emit("movabsq $" + N((int64_t)(1ULL << (W - 1))) + ", %rdx");
                emit("cmpq %rdx, %rax"); emit("sete %dl");
                emit("movq %rcx, %rax"); sx(W);
                emit("cmpq $-1, %rax"); emit("sete %al"); emit("andb %dl, %al");
            } else {
                if (o == "add_overflows") emit("add" + sf + " " + c + ", " + a);
                else if (o == "sub_overflows") emit("sub" + sf + " " + c + ", " + a);
                else emit((o == "mulu_overflows" ? "mul" : "imul") + sf + " " + c);
                emit("seto %al");
            }
            emit("movzbl %al, %eax");
            return 0;
        }
        if (o == "mulx" || o == "mulux") {
            if (W > 32) fail(line, "%" + o + " is supported up to bits32");
            if (o == "mulx") { sx(W); sx(W, true); }
            emit("imulq %rcx, %rax"); zx(2 * W); return 2 * W;
        }
        if (o == "add") emit("addq %rcx, %rax");
        else if (o == "sub") emit("subq %rcx, %rax");
        else if (o == "mul") emit("imulq %rcx, %rax");
        else if (o == "and" || o == "or" || o == "xor") emit(o + "q %rcx, %rax");
        else if (o == "neg") emit("negq %rax");
        else if (o == "com") emit("notq %rax");
        else if (o == "popcnt" || o == "parity") {
            str top = fresh(), end = fresh();
            emit("xorl %ecx, %ecx"); label(top);
            emit("testq %rax, %rax"); emit("jz " + end);
            emit("leaq -1(%rax), %rdx"); emit("andq %rdx, %rax"); emit("incl %ecx"); emit("jmp " + top);
            label(end); emit("movl %ecx, %eax");
            if (o == "parity") { emit("andl $1, %eax"); return 1; }
        } else if (o == "shl") emit("shl" + sf + " %cl, " + a);
        else if (o == "shrl") emit("shr" + sf + " %cl, " + a);
        else if (o == "shra") emit("sar" + sf + " %cl, " + a);
        else if (o == "rotl") emit("rol" + sf + " %cl, " + a);
        else if (o == "rotr") emit("ror" + sf + " %cl, " + a);
        else if (o == "divu" || o == "modu") {
            emit("xorl %edx, %edx"); emit("divq %rcx");
            if (o == "modu") emit("movq %rdx, %rax");
        } else {                                   // div mod quot rem
            sx(W); sx(W, true);
            str plain = fresh(), done = fresh();
            emit("cmpq $-1, %rcx"); emit("jne " + plain);    // avoid the MinInt/-1 fault
            emit("negq %rax"); emit("xorl %edx, %edx"); emit("jmp " + done);
            label(plain); emit("cqto"); emit("idivq %rcx");
            if (o == "div" || o == "mod") {                  // round toward minus infinity
                emit("testq %rdx, %rdx"); emit("jz " + done);
                emit("movq %rdx, %rsi"); emit("xorq %rcx, %rsi"); emit("jns " + done);
                emit("decq %rax"); emit("addq %rcx, %rdx");
            }
            label(done);
            if (o == "mod" || o == "rem") emit("movq %rdx, %rax");
        }
        zx(W);
        return W;
    }

    // ---- statements
    void store(const Expr &l, int w, const str &val, const str &addr) {
        if (l.k == X::Mem) {
            need(w, l.w, l.line);
            emit("movq " + val + ", %rax"); emit("movq " + addr + ", %rcx");
            emit(w == 8 ? "movb %al, (%rcx)" : w == 16 ? "movw %ax, (%rcx)"
                 : w == 32 ? "movl %eax, (%rcx)" : "movq %rax, (%rcx)");
            return;
        }
        emit("movq " + val + ", %rax");
        assign(l.s, w, l.line);
    }
    void assign(const str &n, int w, int line) {
        if (locals.count(n)) { need(w, locals[n].second, line); emit("movq %rax, " + slot(locals[n].first)); }
        else if (globals.count(n)) { need(w, globals[n].w, line); emit("movq %rax, %fs:cmm_greg_" + n + "@tpoff"); }
        else fail(line, "'" + n + "' is not a register variable");
    }

    void block(const Block &b) { for (auto &s : b) stmt(*s); }

    void stmt(const Stmt &s) {
        int line = s.line;
        switch (s.k) {
        case Stmt::If: {
            need(value(*s.e), 0, line);
            str no = fresh(), end = fresh();
            emit("testl %eax, %eax"); emit("jz " + no);
            block(s.body); emit("jmp " + end);
            label(no); block(s.els); label(end);
            break;
        }
        case Stmt::Switch: {
            int w = value(*s.e);
            if (!w) fail(line, "switch needs a value");
            str end = fresh();
            std::vector<str> arms;
            for (auto &a : s.arms) {
                arms.push_back(fresh());
                for (auto &r : a.ranges) {
                    Const lo = fold(*r.first), hi = fold(*r.second);
                    need(lo.w, w, line); need(hi.w, w, line);
                    if (lo.v > hi.v) continue;         // an empty range
                    emit("movabsq $" + N((int64_t)lo.v) + ", %rcx");
                    emit("movq %rax, %rdx"); emit("subq %rcx, %rdx");
                    emit("movabsq $" + N((int64_t)(hi.v - lo.v)) + ", %rcx");
                    emit("cmpq %rcx, %rdx"); emit("jbe " + arms.back());
                }
            }
            emit("ud2");                               // no arm matched: unchecked error
            for (size_t i = 0; i < s.arms.size(); i++) { label(arms[i]); block(s.arms[i].body); emit("jmp " + end); }
            label(end);
            break;
        }
        case Stmt::Assign: {                           // evaluate everything, then store
            std::vector<str> vals, addrs; std::vector<int> ws;
            for (size_t i = 0; i < s.lhs.size(); i++) {
                if (s.lhs[i]->k == X::Mem) { need(value(*s.lhs[i]->a[0]), 64, line); addrs.push_back(push()); }
                else addrs.push_back("");
                ws.push_back(value(*s.rhs[i])); vals.push_back(push());
            }
            for (size_t i = 0; i < s.lhs.size(); i++) store(*s.lhs[i], ws[i], vals[i], addrs[i]);
            depth = 0;
            break;
        }
        case Stmt::Label: label(".Lc." + p->name + "." + s.e->s); break;
        case Stmt::Goto: {
            bool direct = s.e->k == X::Name && p->labels.count(s.e->s);
            if (!direct && s.results.empty()) fail(line, "a computed goto needs a 'targets' list");
            for (auto &t : s.results) if (!p->labels.count(t.name)) fail(line, "'" + t.name + "' is not a label here");
            if (direct) emit("jmp .Lc." + p->name + "." + s.e->s);
            else { need(value(*s.e), 64, line); emit("jmp *%rax"); }
            break;
        }
        case Stmt::Return: {
            if (s.conv != p->conv && !(s.conv == "C" && p->conv.empty()))
                fail(line, "return convention differs from the procedure's: write foreign \"C\" return");
            std::vector<str> t; std::vector<int> w;
            for (auto &a : s.args) { w.push_back(value(*a.e)); if (!w.back()) fail(line, "cannot return a condition"); t.push_back(push()); }
            for (size_t i = 0; i < t.size(); i++) {
                emit("movq " + t[i] + ", %rax"); emit("movq %rax, %fs:cmm_args@tpoff+" + N(8 * i));
            }
            if (!t.empty()) { emit("movq " + t[0] + ", %rax"); emit("movq %rax, %xmm0"); }
            depth = 0;
            emit("leave"); emit("ret");
            break;
        }
        case Stmt::Call: case Stmt::Jump: call(s); break;
        }
    }

    void call(const Stmt &s) {
        bool jump = s.k == Stmt::Jump;
        int line = s.line;
        const Expr &target = *s.e;
        str direct;
        if (target.k == X::Name && !locals.count(target.s) && !globals.count(target.s)) {
            if (u.imports.count(target.s)) direct = u.imports[target.s] + "@PLT";
            else if (symbols.count(target.s)) direct = symbols[target.s];
        }
        if (s.args.size() > 64 || s.results.size() > 64) fail(line, "too many arguments");
        if (jump && s.conv == "C") fail(line, "foreign \"C\" does not support tail calls");
        if (s.conv == "C" && s.results.size() > 1) fail(line, "a C procedure returns at most one value");
        static const std::set<str> libc = {"printf","puts","putchar","getchar","scanf","malloc","free","exit",
            "strlen","strcmp","strcpy","memcpy","memset","abs","atoi","fopen","fclose","fgets","qsort"};
        if (s.conv.empty() && target.k == X::Name && u.imports.count(target.s) && libc.count(u.imports[target.s]))
            std::cerr << "warning: line " << line << ": imported '" << target.s
                      << "' is a C function; calling it needs foreign \"C\"\n";
        str tgt;
        if (direct.empty()) { need(value(target), 64, line); tgt = push(); }
        std::vector<std::pair<str, str>> t;         // temporary, kind
        for (auto &a : s.args) {
            if (!value(*a.e)) fail(line, "cannot pass a condition");
            t.push_back({push(), a.kind});
        }
        std::vector<str> regs, spill; int ni = 0, nf = 0;
        for (auto &x : t) {
            if (x.second == "float" && nf < 8) regs.push_back("movq " + x.first + ", %xmm" + N(nf++));
            else if (x.second != "float" && ni < 6) regs.push_back("movq " + x.first + ", " + REG[ni++]);
            else spill.push_back(x.first);
        }
        if (s.conv.empty())
            for (size_t i = 0; i < t.size(); i++) {
                emit("movq " + t[i].first + ", %rax"); emit("movq %rax, %fs:cmm_args@tpoff+" + N(8 * i));
            }
        if (!tgt.empty()) emit("movq " + tgt + ", %r11");
        str dest = direct.empty() ? "*%r11" : direct;
        if (jump) {
            for (auto &r : regs) emit(r);
            emit("movl $" + N(nf) + ", %eax"); emit("leave"); emit("jmp " + dest);
        } else {
            int pad = 0;
            if (s.conv == "C") {
                pad = spill.size() % 2;
                if (pad) emit("subq $8, %rsp");
                for (size_t i = spill.size(); i-- > 0;) emit("pushq " + spill[i]);
                for (auto &r : regs) emit(r);
                emit("movl $" + N(nf) + ", %eax");
            }
            emit("call " + dest);
            if (s.conv == "C") {
                if (spill.size() + pad) emit("addq $" + N(8 * (spill.size() + pad)) + ", %rsp");
                if (!s.results.empty()) {
                    const str &n = s.results[0].name;
                    int w = locals.count(n) ? locals[n].second : globals.count(n) ? globals[n].w : 0;
                    if (s.results[0].kind == "float") emit("movq %xmm0, %rax");
                    zx(w); assign(n, w, line);
                }
            } else
                for (size_t i = 0; i < s.results.size(); i++) {
                    const str &n = s.results[i].name;
                    int w = locals.count(n) ? locals[n].second : globals.count(n) ? globals[n].w : 0;
                    emit("movq %fs:cmm_args@tpoff+" + N(8 * i) + ", %rax");
                    zx(w); assign(n, w, line);
                }
        }
        depth = 0;
    }

    void proc(const Proc &q) {
        p = &q; locals.clear(); stack.clear(); depth = maxdepth = 0;
        int off = 0;
        for (auto *vs : {&q.formals, &q.locals})
            for (auto &v : *vs) locals[v.name] = {off += 8, v.w};
        // stackdata: lay out upwards, then place the area below the registers
        uint64_t size = 0; std::map<str, uint64_t> at;
        for (auto &d : q.stack) {
            if (d.k == Datum::Label) at[d.name] = size;
            else if (d.k == Datum::Align) {
                uint64_t n = fold(*d.count).v;
                if (!n || (n & (n - 1)) || n > 16) fail(d.line, "stack alignment is 1, 2, 4, 8 or 16");
                size = (size + n - 1) / n * n;
            } else size += (d.count ? fold(*d.count).v : 1) * d.w / 8;
            if (size > (1u << 20)) fail(d.line, "stackdata too large");
        }
        int area = (size + 15) / 16 * 16;
        off = (off + area + 15) / 16 * 16;
        for (auto &x : at) stack[x.first] = off - x.second;
        frame = off;
        std::vector<str> saved; saved.swap(out);
        block(q.body);
        emit("ud2");
        std::vector<str> body; body.swap(out); out.swap(saved);
        str sym = symbols.at(q.name);
        emit(".text"); emit(".balign 16");
        if (u.exports.count(q.name)) { emit(".globl " + sym); emit(".type " + sym + ", @function"); }
        label(sym);
        emit("pushq %rbp"); emit("movq %rsp, %rbp");
        emit("subq $" + N((frame + 8 * maxdepth + 15) / 16 * 16) + ", %rsp");
        int ni = 0, nf = 0, ns = 0;
        for (size_t i = 0; i < q.formals.size(); i++) {
            const Var &f = q.formals[i];
            if (q.conv.empty()) emit("movq %fs:cmm_args@tpoff+" + N(8 * i) + ", %rax");
            else if (f.kind == "float" && nf < 8) emit("movq %xmm" + N(nf++) + ", %rax");
            else if (f.kind != "float" && ni < 6) emit("movq " + str(REG[ni++]) + ", %rax");
            else emit("movq " + N(16 + 8 * ns++) + "(%rbp), %rax");
            zx(f.w);
            emit("movq %rax, " + slot(locals[f.name].first));
        }
        out.insert(out.end(), body.begin(), body.end());
        p = nullptr;
    }

    void define(const str &n, int line) {
        if (symbols.count(n) || u.imports.count(n) || globals.count(n) || u.consts.count(n))
            fail(line, "'" + n + "' is declared more than once");
        symbols[n] = u.exports.count(n) ? u.exports[n] : "cm.." + n;
    }

public:
    explicit Gen(Unit &u) : u(u) {
        for (auto &g : u.globals)
            if (!globals.emplace(g.name, g).second) fail(1, "global register " + g.name + " declared twice");
        for (auto &s : u.sections) for (auto &d : s.second) if (d.k == Datum::Label) define(d.name, d.line);
        for (auto &q : u.procs) {
            define(q.second->name, q.second->line);
            for (auto &l : q.second->labels) codeLabels[l].push_back(".Lc." + q.second->name + "." + l);
        }
        for (auto &x : u.exports) if (!symbols.count(x.first)) fail(1, "exported name '" + x.first + "' is not defined here");
    }
    str run() {
        for (auto &s : u.sections) {
            if (s.first == "data") emit(".data");
            else if (s.first == "text") emit(".text");
            else {
                if (s.first.find_first_of("\"\n\\ ,") != str::npos) fail(1, "bad section name");
                emit(".section " + s.first + ",\"aw\"");
            }
            for (auto &d : s.second) datum(d);
        }
        for (auto &q : u.procs) {
            if (q.first != "text") fail(q.second->line, "procedures can only be placed in section \"text\"");
            proc(*q.second);
        }
        for (auto &g : globals) {
            emit(".section .tbss,\"awT\",@nobits"); emit(".balign 8");
            emit(".weak cmm_greg_" + g.first); label("cmm_greg_" + g.first); emit(".zero 8");
        }
        emit(".section .note.GNU-stack,\"\",@progbits");
        str all;
        for (auto &l : out) all += l + "\n";
        return all;
    }
};

inline str compile(const str &src) {
    Unit u = Parser(lex(src)).unit();
    return Gen(u).run();
}
}  // namespace v2
