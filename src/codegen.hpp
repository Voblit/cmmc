// x86-64 (System V) code generation and static data layout
#pragma once
#include <cmath>
#include <initializer_list>
#include <iostream>
#include "parser.hpp"

namespace gen {
using str = std::string;
inline str N(long long v) { return std::to_string(v); }
inline int ix(int n) { return n == 1 ? 0 : n == 2 ? 1 : n == 4 ? 2 : 3; }
inline str A(int n) { static const char *r[] = {"%al","%ax","%eax","%rax"}; return r[ix(n)]; }
inline str C(int n) { static const char *r[] = {"%cl","%cx","%ecx","%rcx"}; return r[ix(n)]; }
inline str SUF(int n) { return str(1, "bwlq"[ix(n)]); }
static const char *INTREGS[] = {"%rdi","%rsi","%rdx","%rcx","%r8","%r9"};
const int MAXARGS = 64;
const str IND = "%fs:cmm_indicators@tpoff";
enum { X_IOVER = 1, X_FOVER = 2, X_UNDER = 4, X_UNDEF = 8, X_INEXACT = 16, X_DIVZ = 32, X_INVALID = 64 };

inline uint64_t fbits(double v, int n) {
    uint64_t r = 0;
    if (n == 8) std::memcpy(&r, &v, 8);
    else { float f = (float)v; std::memcpy(&r, &f, 4); }
    return r;
}

struct SysConst { Type t; Int v; double f; };
// Sys.* constants of sections 6.5, 6.7 and 6.8
inline bool sysconst(const str &name, SysConst &out) {
    if (name.compare(0, 4, "Sys.")) return false;
    static const std::map<str, int> exc = {{"IntegerOverflow",1},{"FloatingOverflow",2},{"Underflow",4},
        {"Undefined",8},{"Inexact",16},{"DivideByZero",32},{"Invalid",64}};
    str rest = name.substr(4);
    if (exc.count(rest)) { out = {NOTYPE, exc.at(rest), 0}; return true; }
    size_t dot = rest.find('.');
    if (dot == str::npos) return false;
    str ty = rest.substr(0, dot), m = rest.substr(dot + 1);
    if (!isType(ty)) return false;
    Type t = mktype(ty);
    if (t.k == 'w') {
        int b = 8 * t.n;
        Int one = 1;
        if (m == "MaxSigned") out = {t, (one << (b-1)) - 1, 0};
        else if (m == "MinSigned") out = {t, -(one << (b-1)), 0};
        else if (m == "MaxUnSigned") out = {t, (one << b) - 1, 0};
        else if (m == "MinUnSigned") out = {t, 0, 0};
        else return false;
        return true;
    }
    bool s = t.n == 4;
    int prec = s ? 24 : 53, emin = s ? -125 : -1021, emax = s ? 128 : 1024, dmin = s ? -149 : -1074;
    std::map<str, int> ints = {{"Radix",2},{"Precision",prec},{"ExpMin",emin},{"ExpMax",emax},
                               {"Denorm",1},{"IEC559",1}};
    if (ints.count(m)) { out = {NOTYPE, ints[m], 0}; return true; }
    double f;
    if (m == "Max") f = (1 - std::ldexp(1.0, -prec)) * std::ldexp(1.0, emax - 1) * 2;
    else if (m == "Min") f = std::ldexp(1.0, dmin);
    else if (m == "MinN") f = std::ldexp(1.0, emin - 1);
    else if (m == "Epsilon") f = std::ldexp(1.0, 1 - prec);
    else return false;
    out = {t, 0, f};
    return true;
}

struct CV { bool isF = false; double f = 0; str sym; Int v = 0; };

class Compiler {
    const std::vector<Pal> &pals;
    bool lowNarrow;
    std::vector<str> out;
    struct Lit { str label; std::vector<uint32_t> codes; int width; };
    std::vector<Lit> strings;
    int nlab = 0, depth = 0, maxdepth = 0;
    std::set<str> imports, exports, globals, visible, labels;
    std::map<str, const Proc *> procs;
    std::map<str, std::pair<Type, int>> locals;
    const Proc *p = nullptr;

    void emit(const str &s) { out.push_back("\t" + s); }
    void emit(std::initializer_list<str> l) { for (auto &s : l) emit(s); }
    void label(const str &l) { out.push_back(l + ":"); }
    str fresh() { return ".L" + N(++nlab); }
    str addString(const std::vector<uint32_t> &c, int w) {
        str l = fresh();
        strings.push_back({l, c, w});
        return l;
    }
    str sym(const str &n) { return exports.count(n) || imports.count(n) ? n : "cm.." + n; }
    void define(const str &n, int line) {
        if (globals.count(n) || imports.count(n) || !n.compare(0, 4, "Sys."))
            fail(line, "'" + n + "' is already defined, imported or reserved");
        globals.insert(n);
    }
    void collect(const std::vector<Item> &items) {
        for (auto &it : items) if (it.k == Item::Label) define(it.name, it.line);
    }

    // ---- static data (section 4)
    CV constant(const Expr &e) {
        CV r;
        switch (e.k) {
        case E::Int: case E::Chr: case E::Uchr: r.v = e.v; return r;
        case E::Flt: r.isF = true; r.f = e.f; return r;
        case E::Str: r.sym = addString(e.codes, e.width); return r;
        case E::Name: {
            SysConst s;
            if (sysconst(e.s, s)) {
                if (s.t.k == 'f') { r.isF = true; r.f = s.f; } else r.v = s.v;
                return r;
            }
            if (globals.count(e.s) || imports.count(e.s)) { r.sym = sym(e.s); return r; }
            fail(e.line, "'" + e.s + "' is not a constant");
        }
        case E::Not: {
            CV v = constant(*e.kids[0]);
            if (!v.isF && v.sym.empty()) { v.v = ~v.v; return v; }
            break;
        }
        case E::Bin: {
            CV a = constant(*e.kids[0]), b = constant(*e.kids[1]);
            const str &op = e.s;
            if (a.isF && b.isF && e.flag == "f") {
                if (op == "/" && b.f == 0) fail(e.line, "division by zero in constant");
                r.isF = true;
                if (op == "+") r.f = a.f + b.f;
                else if (op == "-") r.f = a.f - b.f;
                else if (op == "*") r.f = a.f * b.f;
                else if (op == "/") r.f = a.f / b.f;
                else break;
                return r;
            }
            if (a.isF || b.isF || !e.flag.empty()) break;
            using U = unsigned __int128;
            Int x = a.v, y = b.v;
            if (op == "+" && !(a.sym.size() && b.sym.size())) {
                r.sym = a.sym.size() ? a.sym : b.sym; r.v = (U)x + (U)y; return r;
            }
            if (op == "-" && b.sym.empty()) { r.sym = a.sym; r.v = (U)x - (U)y; return r; }
            if (a.sym.size() || b.sym.size()) break;
            if (op == "/" || op == "%") {
                if (y == 0) fail(e.line, "division by zero in constant");
                Int q = x / y, m = x % y;
                if (m != 0 && (m < 0) != (y < 0)) q -= 1, m += y;
                r.v = op == "/" ? q : m;
            } else if (op == "<<" || op == ">>") {
                if (y < 0) fail(e.line, "negative shift in constant");
                int k = y > 127 ? 127 : (int)y;
                r.v = op == "<<" ? (Int)((U)x << k) : x >> k;
            } else if (op == "*") r.v = (U)x * (U)y;
            else if (op == "&") r.v = x & y;
            else if (op == "|") r.v = x | y;
            else if (op == "^") r.v = x ^ y;
            else break;
            return r;
        }
        default: break;
        }
        fail(e.line, "expression is not a compile-time constant");
    }

    void datablock(const std::vector<Item> &items) {
        for (auto &it : items) {
            if (it.k == Item::Align) {
                Int n = it.align;
                if (n < 1 || (n & (n - 1)) || n > 65536) fail(it.line, "alignment must be a power of 2");
                emit(".balign " + N(n));
            } else if (it.k == Item::Label) {
                if (exports.count(it.name)) emit(".globl " + sym(it.name));
                label(sym(it.name));
            } else {
                Type t = it.t;
                long long count = it.count;
                if (it.count < 0) fail(it.line, "negative element count");
                if (!it.hasInit) { emit(".zero " + N(count * t.n)); continue; }
                if (!count) continue;
                std::vector<str> words;
                for (auto &e : it.init) {
                    CV v = constant(*e);
                    if (t.k == 'f') {
                        if (!v.isF) fail(it.line, "float datum needs a float constant");
                        words.push_back(std::to_string(fbits(v.f, t.n)));
                        continue;
                    }
                    if (v.isF) fail(it.line, "word datum needs a word constant");
                    uint64_t mask = t.n == 8 ? ~0ULL : (1ULL << 8 * t.n) - 1;
                    str w = std::to_string((uint64_t)v.v & mask);
                    if (!v.sym.empty()) {
                        // word4 works because the program is linked below 4GB
                        if (t.n < 4) fail(it.line, "an address needs a word4 or word8 datum");
                        w = v.sym + "+" + w;
                    }
                    words.push_back(w);
                }
                static const char *d[] = {".byte",".2byte",".4byte",".8byte"};
                str dir = d[ix(t.n)];
                long long reps = count / (long long)words.size(), rest = count % (long long)words.size();
                if (reps > 1) emit(".rept " + N(reps));
                for (auto &w : words) emit(dir + " " + w);
                if (reps > 1) emit(".endr");
                for (long long k = 0; k < rest; k++) emit(dir + " " + words[k]);
            }
        }
    }

    // ---- procedures
    void addlocal(Type t, const str &n, int line) {
        if (locals.count(n) || !n.compare(0, 4, "Sys.")) fail(line, "'" + n + "' is declared twice or reserved");
        int k = locals.size();
        locals[n] = {t, k};
    }
    void scan(const Block &b) {
        for (auto &s : b) {
            if (s->k == S::Decl) for (auto &n : s->names) addlocal(s->t, n, s->line);
            else if (s->k == S::Label) {
                if (!labels.insert(s->name).second) fail(s->line, "label '" + s->name + "' defined twice");
            } else if (s->k == S::Block) scan(s->body);
            else if (s->k == S::If) { scan(s->body); scan(s->els); }
            else if (s->k == S::Switch) { for (auto &a : s->arms) scan(a.body); scan(s->els); }
        }
    }
    str slot(const str &n) { return "-" + N(8 * (locals.at(n).second + 1)) + "(%rbp)"; }
    str push() {
        maxdepth = std::max(maxdepth, ++depth);
        str s = "-" + N(8 * (locals.size() + depth)) + "(%rbp)";
        emit("movq %rax, " + s);
        return s;
    }
    str glocal(const str &l) { return ".Lg." + p->name + "." + l; }
    Type vartype(const str &n, int line) {
        if (n == "Sys.Indicators") return W4;
        if (!visible.count(n)) fail(line, "'" + n + "' is not a declared local variable");
        return locals.at(n).first;
    }
    void setvar(const str &n, Type src, int line) {
        if (n == "Sys.Indicators") {
            if (src != W4) fail(line, "Sys.Indicators is a word4");
            emit("movl %eax, " + IND);
            return;
        }
        if (vartype(n, line) != src) fail(line, "type mismatch assigning to '" + n + "'");
        emit("movq %rax, " + slot(n));
    }

    void proc(const Proc &q) {
        p = &q;
        locals.clear(); visible.clear(); labels.clear();
        for (auto &a : q.args) { addlocal(a.first, a.second, q.line); visible.insert(a.second); }
        scan(q.body);
        if (q.body.empty()) fail(q.line, "a procedure body needs at least one statement");
        if (q.args.size() > MAXARGS) fail(q.line, "too many arguments");
        depth = maxdepth = 0;
        std::vector<str> saved;
        saved.swap(out);
        stmts(q.body);
        emit("ud2");   // falling off the end is unspecified: trap
        std::vector<str> body;
        body.swap(out);
        out.swap(saved);
        long long frame = (8 * (long long)(locals.size() + maxdepth) + 15) / 16 * 16;
        str s = sym(q.name);
        emit({".text", ".balign 16"});
        if (q.hasData) datablock(q.data);   // sits immediately before the entry point
        if (exports.count(q.name)) emit({".globl " + s, ".type " + s + ", @function"});
        label(s);
        emit({"pushq %rbp", "movq %rsp, %rbp", "subq $" + N(frame) + ", %rsp"});
        int ni = 0, nf = 0, ns = 0, count = q.args.size();
        for (int i = 0; i < count; i++) {
            Type t = q.args[i].first;
            str dst = slot(q.args[i].second);
            if (q.conv.empty())
                emit({"movq %fs:cmm_args@tpoff+" + N(8*i) + ", %rax", "movq %rax, " + dst});
            else if (q.conv == "Pascal")
                emit({"movq " + N(16 + 8*(count-1-i)) + "(%rbp), %rax", "movq %rax, " + dst});
            else if (t.k == 'w' && ni < 6) emit("movq " + str(INTREGS[ni++]) + ", " + dst);
            else if (t.k == 'f' && nf < 8) emit("movq %xmm" + N(nf++) + ", " + dst);
            else emit({"movq " + N(16 + 8*ns++) + "(%rbp), %rax", "movq %rax, " + dst});
        }
        out.insert(out.end(), body.begin(), body.end());
    }

    // ---- statements (section 5)
    void stmts(const Block &b) { for (auto &s : b) stmt(*s); }

    void stmt(const Stmt &s) {
        int line = s.line;
        switch (s.k) {
        case S::Decl: visible.insert(s.names.begin(), s.names.end()); break;
        case S::Block: stmts(s.body); break;
        case S::Assign: {
            Type t = vartype(s.name, line);
            value(*s.a, t);
            setvar(s.name, t, line);
            break;
        }
        case S::Store: {
            value(*s.a, W8);
            str a = push();
            value(*s.b, s.t);
            emit({"movq " + a + ", %rcx", "mov" + SUF(s.t.n) + " " + A(s.t.n) + ", (%rcx)"});
            depth--;
            break;
        }
        case S::If: {
            str no = fresh();
            str end = fresh();
            compare(s.rel, s.flag, *s.a, *s.b, no, line);
            stmts(s.body);
            emit("jmp " + end);
            label(no);
            stmts(s.els);
            label(end);
            break;
        }
        case S::Switch: {
            Type t = typ(*s.a);
            if (!t) t = W4;
            if (t.k != 'w') fail(line, "switch needs a word expression");
            value(*s.a, t);
            str end = fresh();
            str dflt = fresh();
            std::set<uint64_t> seen;
            std::vector<str> targets;
            uint64_t mask = t.n == 8 ? ~0ULL : (1ULL << 8 * t.n) - 1;
            for (auto &arm : s.arms) {
                str l = fresh();
                targets.push_back(l);
                for (Int v : arm.vals) {
                    uint64_t u = (uint64_t)v & mask;
                    if (!seen.insert(u).second) fail(line, "duplicate switch alternative");
                    if (u >> (8 * t.n - 1)) u |= ~mask;   // sign extend
                    emit({"movabsq $" + N((int64_t)u) + ", %rcx",
                          "cmp" + SUF(t.n) + " " + C(t.n) + ", " + A(t.n), "je " + l});
                }
            }
            emit("jmp " + dflt);
            for (size_t k = 0; k < s.arms.size(); k++) {
                label(targets[k]);
                stmts(s.arms[k].body);
                emit("jmp " + end);
            }
            label(dflt);
            stmts(s.els);
            label(end);
            break;
        }
        case S::Label: label(glocal(s.name)); break;
        case S::Goto:
            if (!labels.count(s.name)) fail(line, "goto needs a local control label, not '" + s.name + "'");
            emit("jmp " + glocal(s.name));
            break;
        case S::Return: ret(s); break;
        case S::Jump: transfer(s, true); break;
        case S::Call: transfer(s, false); break;
        }
    }

    void ret(const Stmt &s) {
        const str &mine = p->conv;
        if (!s.conv.empty() && s.conv != mine && (s.conv == "Pascal" || mine == "Pascal"))
            fail(s.line, "return convention does not match the procedure");
        if (s.args.size() > MAXARGS) fail(s.line, "too many results");
        std::vector<str> temps;
        for (auto &v : s.args) { value(*v, NOTYPE); temps.push_back(push()); }
        for (size_t i = 0; i < temps.size(); i++)
            emit({"movq " + temps[i] + ", %rax", "movq %rax, %fs:cmm_args@tpoff+" + N(8*i)});
        depth -= temps.size();
        if (!temps.empty())   // the first result also goes where a C caller looks
            emit({"movq " + temps[0] + ", %rax", "movq %rax, %xmm0"});
        emit("leave");
        size_t n = p->args.size();
        emit(mine == "Pascal" && n ? "ret $" + N(8*n) : str("ret"));
    }

    void transfer(const Stmt &s, bool jump) {
        int line = s.line;
        const Expr &target = *s.a;
        str conv = jump ? "" : s.conv, direct;
        if (target.k == E::Name && !visible.count(target.s) &&
            (globals.count(target.s) || imports.count(target.s)))
            direct = target.s;
        const Proc *q = procs.count(direct) ? procs.at(direct) : nullptr;
        std::vector<Type> types;
        if (q) {
            if (!jump && q->conv != conv)
                fail(line, "'" + direct + "' must be called with its own calling convention");
            if (s.args.size() != q->args.size())
                std::cerr << "warning: line " << line << ": '" << direct << "' expects " << q->args.size()
                          << " arguments, got " << s.args.size() << " (effect unspecified)\n";
            else for (auto &a : q->args) types.push_back(a.first);
        }
        if (jump && p->conv == "Pascal") fail(line, "jump out of a Pascal procedure is not supported");
        if (s.args.size() > MAXARGS || s.names.size() > MAXARGS) fail(line, "too many arguments");
        if (!conv.empty() && s.names.size() > 1) fail(line, "a foreign " + conv + " call returns at most one value");
        int used = depth;
        str tgt;
        if (direct.empty()) { value(target, W8); tgt = push(); }
        std::vector<std::pair<str, Type>> temps;
        for (size_t i = 0; i < s.args.size(); i++) {
            Type t = value(*s.args[i], types.empty() ? NOTYPE : types[i]);
            if (t.k == 'w') extend(t.n, true);
            str tmp = push();
            temps.push_back({tmp, t});
        }
        std::vector<str> regs, stack;
        int ni = 0, nf = 0;
        for (auto &x : temps) {
            if (x.second.k == 'w' && ni < 6) regs.push_back("movq " + x.first + ", " + INTREGS[ni++]);
            else if (x.second.k == 'f' && nf < 8) regs.push_back("movq " + x.first + ", %xmm" + N(nf++));
            else stack.push_back(x.first);
        }
        if (conv == "Pascal") {   // all on the stack, left to right, callee pops
            stack.clear(); regs.clear(); nf = 0;
            for (auto &x : temps) stack.push_back(x.first);
        }
        if (conv.empty())
            for (size_t i = 0; i < temps.size(); i++)
                emit({"movq " + temps[i].first + ", %rax", "movq %rax, %fs:cmm_args@tpoff+" + N(8*i)});
        if (!tgt.empty()) emit("movq " + tgt + ", %r11");
        str dest = direct.empty() ? str("*%r11") : sym(direct);
        if (imports.count(direct)) dest += "@PLT";
        if (jump) {
            if (!stack.empty() && (!q || !q->conv.empty()))
                fail(line, "too many arguments for a jump to a foreign procedure");
            for (auto &r : regs) emit(r);   // lets a jump reach a foreign C procedure too
            emit({"movl $" + N(nf) + ", %eax", "leave", "jmp " + dest});
        } else {
            int pad = 0;
            if (!conv.empty()) {
                pad = stack.size() % 2;
                if (pad) emit("subq $8, %rsp");
                if (conv != "Pascal") std::reverse(stack.begin(), stack.end());
                for (auto &t : stack) emit("pushq " + t);
                for (auto &r : regs) emit(r);
                emit("movl $" + N(nf) + ", %eax");
            }
            emit("call " + dest);
            if (!conv.empty()) {
                long long n = 8 * (pad + (conv == "C" ? (int)stack.size() : 0));
                if (n) emit("addq $" + N(n) + ", %rsp");
                if (!s.names.empty()) {
                    Type t = vartype(s.names[0], line);
                    if (t.k == 'f') emit("movq %xmm0, %rax");
                    setvar(s.names[0], t, line);
                }
            } else {
                for (size_t i = 0; i < s.names.size(); i++) {
                    emit("movq %fs:cmm_args@tpoff+" + N(8*i) + ", %rax");
                    setvar(s.names[i], vartype(s.names[i], line), line);
                }
            }
        }
        depth = used;
    }

    void compare(const str &rel, const str &flag, const Expr &l, const Expr &r, const str &no, int line) {
        Type t = typ(l);
        if (!t) t = typ(r);
        bool isf = flag == "f" || flag == "fo";
        if (!t) t = isf ? F8 : W4;
        if ((t.k == 'f') != isf) fail(line, "relation '" + rel + flag + "' does not suit " + tname(t) + " operands");
        value(l, t);
        str a = push();
        value(r, t);
        static const std::map<str, str> sg = {{"==","jne"},{"!=","je"},{">","jle"},{"<","jge"},{">=","jl"},{"<=","jg"}};
        static const std::map<str, str> us = {{"==","jne"},{"!=","je"},{">","jbe"},{"<","jae"},{">=","jb"},{"<=","ja"}};
        if (isf) {
            str mv = t.n == 8 ? "movq" : "movd", x = t.n == 8 ? "d" : "s", reg = A(t.n);
            emit({mv + " " + reg + ", %xmm1", "movq " + a + ", %rax", mv + " " + reg + ", %xmm0",
                  "ucomis" + x + " %xmm1, %xmm0"});
            str yes = fresh();
            emit("jp " + (flag == "fo" ? yes : no));
            emit(us.at(rel) + " " + no);
            label(yes);
        } else {
            bool u = flag == "u";
            extend(t.n, !u);
            emit({"movq %rax, %rcx", "movq " + a + ", %rax"});
            extend(t.n, !u);
            emit({"cmpq %rcx, %rax", (u ? us : sg).at(rel) + " " + no});
        }
        depth--;
    }

    // ---- expressions (section 6)
    Type typ(const Expr &e) {
        switch (e.k) {
        case E::Int: case E::Flt: return NOTYPE;
        case E::Chr: return W1;
        case E::Uchr: return W2;
        case E::Str: return W8;
        case E::Mem: return e.t;
        case E::Name: {
            if (e.s == "Sys.Indicators") return W4;
            if (visible.count(e.s)) return locals.at(e.s).first;
            SysConst s;
            if (sysconst(e.s, s)) return s.t;
            if (globals.count(e.s) || imports.count(e.s)) return W8;
            fail(e.line, "'" + e.s + "' is undefined (locals must be declared before use)");
        }
        case E::Not: return typ(*e.kids[0]);
        case E::Bin: { Type t = typ(*e.kids[0]); return t ? t : typ(*e.kids[1]); }
        case E::Prim: break;
        }
        Type to; bool u;
        if (isCast(e.s, to, u)) return to;
        size_t want = 1;
        for (const char *two : {"scalef", "truncf", "roundf"}) if (!e.s.compare(0, 6, two)) want = 2;
        if (e.kids.size() != want) fail(e.line, "wrong number of arguments to " + e.s);
        if (!e.s.compare(0, 5, "signf")) return NOTYPE;
        Type t = typ(*e.kids[0]);
        if (!e.s.compare(0, 9, "exponentf")) return t ? Type{'w', t.n} : NOTYPE;
        return t;
    }

    void extend(int n, bool sg) {
        if (n == 1) emit(sg ? "movsbq %al, %rax" : "movzbl %al, %eax");
        else if (n == 2) emit(sg ? "movswq %ax, %rax" : "movzwl %ax, %eax");
        else if (n == 4) emit(sg ? "movslq %eax, %rax" : "movl %eax, %eax");
    }
    void raise(int bit) { emit("orl $" + N(bit) + ", " + IND); }

    static void leaves(const Expr &e, std::vector<const Expr *> &v) {
        if (e.k == E::Bin || e.k == E::Not) for (auto &k : e.kids) leaves(*k, v);
        else v.push_back(&e);
    }
    Type deflt(const Expr &e) {
        std::vector<const Expr *> ls;
        leaves(e, ls);
        for (auto x : ls) {
            str base, flags;
            if (x->k == E::Flt) return F8;
            // intpartf(-7.75) and the like are floats even with no context
            if (x->k == E::Prim && isFloatPrim(x->s, base, flags) && base != "signf" && base != "exponentf")
                return F8;
        }
        for (auto x : ls)
            if (x->k == E::Int && !(x->v >= -((Int)1 << 31) && x->v < ((Int)1 << 32))) return W8;
        return W4;
    }
    void intconst(Int v, Type t, int line) {
        int b = 8 * t.n;
        if (!(v >= -((Int)1 << (b-1)) && v < ((Int)1 << b)))
            fail(line, "constant does not fit in " + tname(t));
        emit("movabsq $" + N((int64_t)(uint64_t)v) + ", %rax");
    }

    // evaluate into rax (floats as raw bits); returns the type
    Type value(const Expr &e, Type want) {
        Type t = typ(e);
        if (!t) t = want ? want : deflt(e);
        if (want && t != want)
            fail(e.line, "expected " + tname(want) + ", found " + tname(t) + " (C-- has no implicit conversions)");
        switch (e.k) {
        case E::Int: case E::Chr: case E::Uchr:
            if (t.k != 'w') fail(e.line, "integer constant used where a float is needed");
            intconst(e.v, t, e.line);
            break;
        case E::Flt:
            if (t.k != 'f') fail(e.line, "float constant used where a word is needed");
            emit("movabsq $" + std::to_string(fbits(e.f, t.n)) + ", %rax");
            break;
        case E::Str: emit("leaq " + addString(e.codes, e.width) + "(%rip), %rax"); break;
        case E::Mem: {
            value(*e.kids[0], W8);
            static const char *ld[] = {"movzbl (%rax), %eax","movzwl (%rax), %eax",
                                       "movl (%rax), %eax","movq (%rax), %rax"};
            emit(ld[ix(t.n)]);
            break;
        }
        case E::Name: {
            SysConst s;
            if (e.s == "Sys.Indicators") emit("movl " + IND + ", %eax");
            else if (visible.count(e.s)) emit("movq " + slot(e.s) + ", %rax");
            else if (sysconst(e.s, s)) {
                if (t.k == 'f') emit("movabsq $" + std::to_string(fbits(s.f, t.n)) + ", %rax");
                else intconst(s.v, t, e.line);
            } else if (imports.count(e.s)) emit("movq " + e.s + "@GOTPCREL(%rip), %rax");
            else emit("leaq " + sym(e.s) + "(%rip), %rax");
            break;
        }
        case E::Not:
            if (t.k != 'w') fail(e.line, "~ needs a word");
            value(*e.kids[0], t);
            emit("notq %rax");
            break;
        case E::Bin: binop(e, t); break;
        case E::Prim: prim(e, t); break;
        }
        return t;
    }

    void binop(const Expr &e, Type t) {
        const str &op = e.s, &flag = e.flag;
        int n = t.n;
        bool isf = flag.find('f') != str::npos;
        if (isf != (t.k == 'f') || (isf && !(op == "+" || op == "-" || op == "*" || op == "/")))
            fail(e.line, "operator '" + op + flag + "' cannot be applied to " + tname(t));
        value(*e.kids[0], t);
        str a = push();
        value(*e.kids[1], t);
        bool trap = flag.find('t') != str::npos;
        if (isf) {
            str mv = n == 8 ? "movq" : "movd", x = n == 8 ? "d" : "s";
            str mn = op == "+" ? "add" : op == "-" ? "sub" : op == "*" ? "mul" : "div";
            emit({mv + " " + A(n) + ", %xmm1", "movq " + a + ", %rax", mv + " " + A(n) + ", %xmm0"});
            int mode = flag.back() == 'z' ? 3 : flag.back() == 'n' ? 1 : flag.back() == 'p' ? 2 : 0;
            if (trap || mode) {
                uint32_t clear = ~(0x6000u | (trap ? 0x3fu : 0u));
                emit({"stmxcsr -4(%rsp)", "movl -4(%rsp), %ecx", "andl $" + std::to_string(clear) + ", %ecx",
                      "orl $" + N(mode << 13) + ", %ecx", "movl %ecx, -8(%rsp)", "ldmxcsr -8(%rsp)"});
            }
            emit(mn + "s" + x + " %xmm1, %xmm0");
            if (trap || mode) emit({"stmxcsr -12(%rsp)", "ldmxcsr -4(%rsp)"});
            if (trap) {
                const std::pair<int, int> map[] = {{0x08, X_FOVER}, {0x10, X_UNDER}, {0x20, X_INEXACT},
                    {0x04, X_DIVZ | X_UNDEF}, {0x01, X_INVALID | X_UNDEF}};
                for (auto &m : map) {
                    str skip = fresh();
                    emit({"testl $" + N(m.first) + ", -12(%rsp)", "jz " + skip});
                    raise(m.second);
                    label(skip);
                }
            }
            emit(mv + " %xmm0, " + A(n));
            depth--;
            return;
        }
        emit({"movq %rax, %rcx", "movq " + a + ", %rax"});
        depth--;
        bool u = flag.find('u') != str::npos;
        str sf = SUF(n), ok = fresh();
        if (op == "+" || op == "-") {
            emit((op == "+" ? "add" : "sub") + sf + " " + C(n) + ", " + A(n));
            if (trap) { emit((u ? "jnc " : "jno ") + ok); raise(X_IOVER); }
        } else if (op == "*") {
            emit((u ? "mul" : "imul") + sf + " " + C(n));
            if (flag.find('h') != str::npos) emit(n == 1 ? "shrl $8, %eax" : "movq %rdx, %rax");
            else if (trap) { emit("jno " + ok); raise(X_IOVER); }
        } else if (op == "/" || op == "%") {
            extend(n, !u);
            emit({"movq %rax, %r8", "movq %rcx, %rax"});
            extend(n, !u);
            emit({"movq %rax, %rcx", "movq %r8, %rax"});
            str zero = fresh();
            str done = fresh();
            str neg1 = fresh();
            emit({"testq %rcx, %rcx", "jz " + zero});
            if (u) emit({"xorl %edx, %edx", "divq %rcx"});
            else   // quotient is rounded toward minus infinity (sections 6.7.3, 6.7.4)
                emit({"cmpq $-1, %rcx", "je " + neg1, "cqto", "idivq %rcx", "testq %rdx, %rdx",
                      "jz " + done, "movq %rdx, %r8", "xorq %rcx, %r8", "jns " + done,
                      "decq %rax", "addq %rcx, %rdx"});
            emit("jmp " + done);
            label(neg1);   // idiv would fault on MinSigned / -1
            emit({"xorl %edx, %edx", "neg" + sf + " " + A(n)});
            if (trap && op == "/") { emit("jno " + done); raise(X_IOVER); }
            emit("jmp " + done);
            label(zero);
            emit({"xorl %eax, %eax", "xorl %edx, %edx"});
            if (trap) raise(X_UNDEF);
            label(done);
            if (op == "%") emit("movq %rdx, %rax");
        } else if (op == "&" || op == "|" || op == "^") {
            emit(str(op == "&" ? "and" : op == "|" ? "or" : "xor") + "q %rcx, %rax");
        } else {
            bool arith = op == ">>" && u;   // manual: >> is logical, >>u is arithmetic
            emit({"movq %rax, %r8", "movq %rcx, %rax"});
            extend(n, false);
            emit({"movq %rax, %rcx", "movq %r8, %rax"});
            extend(n, arith);
            str big = fresh();
            str done = fresh();
            str ins = op == "<<" ? "shlq" : arith ? "sarq" : "shrq";
            emit({"cmpq $" + N(8*n) + ", %rcx", "jae " + big, ins + " %cl, %rax", "jmp " + done});
            label(big);
            emit(arith ? "sarq $63, %rax" : "xorl %eax, %eax");
            label(done);
        }
        label(ok);
    }

    void prim(const Expr &e, Type t) {
        const str &name = e.s;
        const Expr &x = *e.kids.at(0);
        Type to; bool uns;
        if (isCast(name, to, uns)) {
            if (e.kids.size() != 1) fail(e.line, "a cast takes one argument");
            Type src = typ(x);
            if (!src) {
                if (x.k == E::Flt || deflt(x).k == 'f') fail(e.line, name + " takes a word argument");
                if (to.k == 'w') { value(x, t); return; }   // a plain constant takes the target type
                src = deflt(x);
            }
            if (src.k != 'w')
                fail(e.line, name + " takes a word argument (the manual defines no float conversion)");
            value(x, src);
            if (t.k == 'f') {
                extend(src.n, true);
                emit({str("cvtsi2") + (t.n == 8 ? "sd" : "ss") + "q %rax, %xmm0", "movq %xmm0, %rax"});
            } else if (t.n > src.n) extend(src.n, !uns);
            else if (t.n < src.n && !lowNarrow)
                emit("shrq $" + N(8 * (src.n - t.n)) + ", %rax");   // section 6.6.1: high-order bits
            return;
        }
        str op; bool trap;
        if (isIntPrim(name, op, trap)) {
            if (t.k != 'w') fail(e.line, name + " takes a word");
            value(x, t);
            int n = t.n;
            str done = fresh();
            if (op == "sign") {
                extend(n, true);
                emit({"xorl %ecx, %ecx", "xorl %edx, %edx", "testq %rax, %rax", "setg %cl", "setl %dl",
                      "subq %rdx, %rcx", "movq %rcx, %rax"});
            } else {
                if (op == "abs") emit({"test" + SUF(n) + " " + A(n) + ", " + A(n), "jns " + done});
                emit("neg" + SUF(n) + " " + A(n));
                if (trap) { emit("jno " + done); raise(X_IOVER); }
            }
            label(done);
            return;
        }
        str base, flags;
        isFloatPrim(name, base, flags);
        Type ft = typ(x);
        if (!ft) {   // constant argument: take its size from the context
            bool sized = (t.k == 'f' && base != "signf") || (base == "exponentf" && t.n >= 4);
            ft = sized ? Type{'f', t.n} : F8;
        }
        if (ft.k != 'f') fail(e.line, name + " takes a float");
        int n = ft.n;
        if (base == "signf") { if (t.k != 'w') fail(e.line, "signf yields a word"); }
        else if (base == "exponentf") { if (t != Type{'w', n}) fail(e.line, name + " yields word" + N(n)); }
        else if (t != ft) fail(e.line, name + " yields " + tname(ft));
        value(x, ft);
        if (base == "negf" || base == "absf") {
            emit(str(base == "negf" ? "btcq" : "btrq") + " $" + N(8*n - 1) + ", %rax");
            return;
        }
        str a = push();
        if (e.kids.size() == 2) {
            Type it = typ(*e.kids[1]);
            if (!it) it = Type{'w', n};
            if (it.k != 'w') fail(e.line, "the second argument of " + name + " is a word");
            value(*e.kids[1], it);
            extend(it.n, true);
            emit("movq %rax, %rsi");
        } else emit("xorl %esi, %esi");
        char m = flags.empty() ? 0 : flags.back();
        int mode = m == 'z' ? 3 : m == 'n' ? 1 : m == 'p' ? 2 : 0;
        static const std::map<str, int> id = {{"signf",0},{"exponentf",1},{"fractionf",2},{"scalef",3},
            {"succf",4},{"predf",5},{"ulpf",6},{"truncf",7},{"roundf",8},{"intpartf",9},{"fractpartf",10}};
        emit({"movq " + a + ", %rdi", "movl $" + N(n) + ", %edx", "movl $" + N(mode) + ", %ecx",
              "movl $" + N(flags.find('t') != str::npos) + ", %r8d", "movl $" + N(id.at(base)) + ", %r9d",
              "call cmm_fprim"});
        depth--;
    }

public:
    Compiler(const std::vector<Pal> &pals, bool lowNarrow) : pals(pals), lowNarrow(lowNarrow) {
        for (auto &x : pals) {
            if (x.k == Pal::Import) imports.insert(x.names.begin(), x.names.end());
            if (x.k == Pal::Export) exports.insert(x.names.begin(), x.names.end());
        }
        for (auto &x : pals) {
            if (x.k == Pal::Data) collect(x.data);
            else if (x.k == Pal::Procedure) {
                define(x.proc->name, x.proc->line);
                procs[x.proc->name] = x.proc.get();
                collect(x.proc->data);
            }
        }
        for (auto &n : exports)
            if (!globals.count(n)) throw CmmError{"exported name '" + n + "' is not a procedure or data label here"};
    }
    str run() {
        for (auto &x : pals) {
            if (x.k == Pal::Data) { emit({".data", ".balign 16"}); datablock(x.data); }
            else if (x.k == Pal::Procedure) proc(*x.proc);
        }
        emit(".data");
        for (size_t i = 0; i < strings.size(); i++) {
            emit(".balign 2");
            label(strings[i].label);
            auto &c = strings[i].codes;
            if (c.empty()) continue;
            str l = strings[i].width == 1 ? ".byte " : ".2byte ";
            for (size_t k = 0; k < c.size(); k++) l += (k ? "," : "") + std::to_string(c[k]);
            emit(l);
        }
        emit(".section .note.GNU-stack,\"\",@progbits");
        str all;
        for (auto &l : out) all += l + "\n";
        return all;
    }
};
}  // namespace gen
