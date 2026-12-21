// C-- Language Specification 2.0 (CVS revision 1.128), core language, x86-64
#pragma once
#include <algorithm>
#include <functional>
#include <iostream>
#include <memory>
#include "lexer.hpp"

namespace v2 {
using str = std::string;
inline str N(long long v) { return std::to_string(v); }

// ---------------------------------------------------------------- lexer
enum class T { Name, Int, Flt, Chr, Str, Prim, Op, Eof };
struct Tok { T k; str s; int line; };

inline std::vector<Tok> lex(const str &s) {
    std::vector<Tok> out;
    size_t i = 0, n = s.size(); int line = 1;
    auto at = [&](size_t k) { return k < n ? s[k] : '\0'; };
    auto nameStart = [](char c) { return isA(c) || c == '$' || c == '@' || c == '.'; };
    auto nameChar = [&](size_t k) {
        char c = at(k);
        return isA(c) || isD(c) || c == '$' || c == '@' || (c == '.' && at(k + 1) != '.');
    };
    while (i < n) {
        char c = s[i]; size_t j = i + 1; T k = T::Op;
        if (isS(c)) { line += c == '\n'; i++; continue; }
        if (c == '#') { while (i < n && s[i] != '\n') i++; continue; }  // line renumbering
        if (c == '/' && at(i+1) == '/') { while (i < n && s[i] != '\n') i++; continue; }
        if (c == '/' && at(i+1) == '*') {
            size_t e = s.find("*/", i + 2);
            if (e == str::npos) fail(line, "unterminated comment");
            line += std::count(s.begin() + i, s.begin() + e, '\n'); i = e + 2; continue;
        }
        if (isD(c)) {
            while (isD(at(j))) j++;
            k = T::Int;
            if (c == '0' && (at(i+1) | 32) == 'x') { j = i + 2; while (isX(at(j))) j++; }
            else {
                if (at(j) == '.' && isD(at(j+1))) { k = T::Flt; j++; while (isD(at(j))) j++; }
                if ((at(j) | 32) == 'e' && (isD(at(j+1)) || ((at(j+1) == '+' || at(j+1) == '-') && isD(at(j+2))))) {
                    k = T::Flt; j += 2; while (isD(at(j))) j++;
                }
                if (k == T::Int && (at(j) | 32) == 'u') j++;
            }
        } else if (nameStart(c) && !(c == '.' && at(i+1) == '.')) {
            while (nameChar(j)) j++;
            k = T::Name;
        } else if (c == '"' || c == '\'') {
            while (j < n && s[j] != c) {
                size_t l = charLen(s, j);
                if (!l) fail(line, "unterminated literal");
                j += l;
            }
            if (j >= n) fail(line, "unterminated literal");
            j++; k = c == '"' ? T::Str : T::Chr;
        } else if (c == '%' && isA(at(i+1))) {
            while (isA(at(j)) || isD(at(j))) j++;
            k = T::Prim;
        } else {
            str two = s.substr(i, 2);
            if (two == "==" || two == "!=" || two == ">=" || two == "<=" || two == "<<" || two == ">>" ||
                two == "::" || two == ".." || two == "%%") j = i + 2;
            else if (!c || !std::strchr("-+*/%&|^~=<>(){}[],;:`", c)) fail(line, "bad character");
        }
        out.push_back({k, s.substr(i, j - i), line});
        i = j;
    }
    out.push_back({T::Eof, "<eof>", line});
    return out;
}

inline bool isBits(const str &s, int &w) {
    if (s.compare(0, 4, "bits") || s.size() < 5 || s.find_first_not_of("0123456789", 4) != str::npos) return false;
    w = s.size() > 7 ? 9999 : std::stoi(s.substr(4));
    return true;
}
// true when a source file is written for version 2.0 rather than the 1998 manual
inline bool looksLike2(const str &src) {
    try {
        auto t = lex(src);
        for (size_t i = 0; i + 1 < t.size(); i++) {
            int w;
            if (t[i].k != T::Name) continue;
            if (isBits(t[i].s, w) || t[i].s == "section" || t[i].s == "target") return true;
            if (t[i].s == "foreign" && t[i+1].k == T::Str) return true;
        }
    } catch (const CmmError &) {}
    return false;
}

// ---------------------------------------------------------------- syntax tree
// A type is a width in bits; 0 means bool.
enum class X { Lit, Name, Mem, Prim };
struct Expr {
    X k; int line; int w = 32;
    uint64_t v = 0;
    str s;                                     // name or primitive
    std::vector<std::shared_ptr<Expr>> a;
};
using E = std::shared_ptr<Expr>;
struct Actual { str kind; E e; };
struct Var { str kind, name; int w; };
struct Stmt;
using Block = std::vector<std::shared_ptr<Stmt>>;
struct Arm { std::vector<std::pair<E, E>> ranges; Block body; };
struct Stmt {
    enum K { If, Switch, Assign, Call, Jump, Return, Label, Goto } k; int line;
    E e;                                       // condition, scrutinee or target
    Block body, els;
    std::vector<Arm> arms;
    std::vector<E> lhs, rhs;
    std::vector<Var> results;                  // names (and kinds) receiving a call
    std::vector<Actual> args;
    str conv;
};
struct Datum { enum K { Label, Align, Cells } k; int line; str name; int w = 8; E count; bool init = false; std::vector<E> vals; };
struct Proc {
    str conv, name; int line;
    std::vector<Var> formals, locals;
    std::vector<Datum> stack;
    std::map<str, E> consts;
    std::set<str> labels;
    Block body;
};
struct Unit {
    std::map<str, str> imports, exports;       // local name -> external name
    std::map<str, E> consts;
    std::vector<Var> globals;
    std::vector<std::pair<str, std::vector<Datum>>> sections;
    std::vector<std::pair<str, std::shared_ptr<Proc>>> procs;   // section, procedure
    bool byteorder = false;
    int wordsize = 32;
};

// ---------------------------------------------------------------- parser
class Parser {
    std::vector<Tok> t; size_t i = 0; int depth = 0;
    std::map<str, int> types;
    std::set<str> localNames;
    Proc *cur = nullptr;
    Unit u;
    const Tok &peek(size_t k = 0) const { return t[std::min(i + k, t.size() - 1)]; }
    int line() const { return peek().line; }
    Tok next() { Tok r = peek(); i++; return r; }
    bool at(const char *s, size_t k = 0) const { return peek(k).s == s && peek(k).k != T::Str; }
    bool accept(const char *s) { if (!at(s)) return false; i++; return true; }
    void expect(const char *s) { if (!accept(s)) fail(line(), str("expected '") + s + "' but found '" + peek().s + "'"); }
    bool isType(const str &s) const { int w; return isBits(s, w) || types.count(s); }
    static bool reserved(const str &s) {
        static const std::set<str> r = {"aborts","align","aligned","also","as","big","byteorder","case","const",
            "continuation","cut","cuts","else","equal","export","foreign","goto","if","import","in","invariant",
            "invisible","jump","little","memsize","pragma","reads","register","return","returns","section",
            "semi","span","stackdata","switch","target","targets","to","typedef","unicode","unwinds","writes"};
        return r.count(s);
    }
    str name() {
        Tok x = next();
        if (x.k != T::Name || reserved(x.s) || isType(x.s)) fail(x.line, "expected a name, found '" + x.s + "'");
        return x.s;
    }
    int type() {
        Tok x = next(); int w;
        if (types.count(x.s)) return types[x.s];
        if (!isBits(x.s, w)) fail(x.line, "expected a type, found '" + x.s + "'");
        if (w != 1 && w != 2 && w != 8 && w != 16 && w != 32 && w != 64) fail(x.line, x.s + " is not supported");
        return w;
    }
    str string() {
        Tok x = next();
        if (x.k != T::Str) fail(x.line, "expected a string");
        return x.s.substr(1, x.s.size() - 2);
    }
    str optKind() { return peek().k == T::Str ? string() : ""; }
    str conv() {
        if (!accept("foreign")) return "";
        int ln = line();
        str c = string();
        if (c == "C--") return "";
        if (c == "paranoid C") return "C";   // caller keeps nothing in callee-saved registers
        if (c != "C") fail(ln, "unsupported calling convention \"" + c + "\"");
        return c;
    }
    E mk(X k, int ln) { auto e = std::make_shared<Expr>(); e->k = k; e->line = ln; return e; }
    E prim(const str &n, int ln, std::vector<E> a) { E e = mk(X::Prim, ln); e->s = n; e->a = std::move(a); return e; }
    struct Nest { int &d; Nest(int &d, int l) : d(d) { if (++d > 800) fail(l, "nesting too deep"); } ~Nest() { --d; } };

    E expr(int level = 0) {
        static const std::vector<std::map<str, str>> ops = {
            {{"==","eq"},{"!=","ne"},{">=","geu"},{">","gtu"},{"<=","leu"},{"<","ltu"}},
            {{"|","or"}}, {{"^","xor"}}, {{"&","and"}}, {{">>","shrl"},{"<<","shl"}},
            {{"-","sub"},{"+","add"}}, {{"/","divu"},{"*","mul"},{"%","modu"}}};
        if (level == 0) {                     // `name` has the lowest precedence
            Nest g(depth, line());
            E l = expr(1);
            if (!at("`")) return l;
            int ln = next().line;
            str op = next().s;
            expect("`");
            E r = expr(1);
            if (at("`")) fail(line(), "backquoted operators need parentheses to combine");
            return prim(op, ln, {l, r});
        }
        if (level == (int)ops.size() + 1) return unary();
        E l = expr(level + 1);
        for (int chain = 0; peek().k == T::Op && ops[level-1].count(peek().s); chain++) {
            if (chain > 2000) fail(line(), "expression too long");
            Tok op = next();
            l = prim(ops[level-1].at(op.s), op.line, {l, expr(level + 1)});
            if (level == 1 && peek().k == T::Op && ops[0].count(peek().s)) fail(line(), "comparisons do not chain");
        }
        return l;
    }
    E unary() {
        Nest g(depth, line());
        int ln = line();
        if (accept("~")) return prim("com", ln, {unary()});
        if (at("-")) {
            next();
            if (peek().k == T::Int) return literal(next(), true);
            return prim("neg", ln, {unary()});
        }
        return primary();
    }
    E literal(const Tok &x, bool neg) {
        E e = mk(X::Lit, x.line);
        bool uns = false; int base = 10; size_t p = 0; str d = x.s;
        if (x.k == T::Int) {
            if (d.back() == 'u' || d.back() == 'U') uns = true, d.pop_back();
            if (d.size() > 1 && (d[1] | 32) == 'x') base = 16, p = 2, uns = true;
            else if (d.size() > 1 && d[0] == '0') base = 8, uns = true;
            if (p == d.size()) fail(x.line, "bad integer literal " + x.s);
            unsigned __int128 v = 0;
            for (; p < d.size(); p++) {
                int c = isD(d[p]) ? d[p] - '0' : (d[p] | 32) - 'a' + 10;
                if (c >= base) fail(x.line, "bad integer literal " + x.s);
                v = v * base + c;
                if (v > UINT64_MAX) fail(x.line, "integer literal too large");
            }
            e->v = (uint64_t)v;
        }
        double f = x.k == T::Flt ? std::stod(x.s) : 0;
        e->w = x.k == T::Chr ? 8 : u.wordsize;
        if (x.k == T::Chr) {
            auto c = decode(x.s.substr(1, x.s.size() - 2), x.line);
            if (c.size() != 1) fail(x.line, "a character literal holds one character");
            e->v = c[0];
        }
        if (accept("::")) e->w = type();
        if (x.k == T::Flt) {
            if (neg) f = -f;
            if (e->w == 64) std::memcpy(&e->v, &f, 8);
            else if (e->w == 32) { float g = (float)f; uint32_t r; std::memcpy(&r, &g, 4); e->v = r; }
            else fail(x.line, "a floating-point literal is bits32 or bits64");
            return e;
        }
        uint64_t mask = e->w == 64 ? ~0ULL : (1ULL << e->w) - 1, half = 1ULL << (e->w - 1);
        bool fits = neg ? e->v <= half : uns || x.k == T::Chr ? e->v <= mask : e->v < half;
        if (!fits) fail(x.line, "literal does not fit in bits" + N(e->w));
        if (neg) e->v = (0 - e->v) & mask;
        return e;
    }
    E primary() {
        Tok x = next();
        if (x.k == T::Int || x.k == T::Flt || x.k == T::Chr) return literal(x, false);
        if (x.s == "(" && x.k == T::Op) { E e = expr(); expect(")"); return e; }
        if (x.k == T::Prim) {
            std::vector<E> a;
            if (accept("(")) {
                while (!at(")")) { optKind(); a.push_back(expr()); if (!accept(",")) break; }
                expect(")");
            }
            return prim(x.s.substr(1), x.line, a);
        }
        if (x.k == T::Name && isType(x.s) && at("[")) {
            i--;
            E e = mk(X::Mem, x.line);
            e->w = type();
            if (e->w < 8) fail(x.line, "memory is addressed in whole bytes");
            expect("[");
            e->a.push_back(expr());
            while (!accept("]")) {             // alignment and aliasing assertions
                if (accept("aligned")) next();
                else if (accept("in")) { do name(); while (accept(",")); }
                else expect("]");
            }
            return e;
        }
        if (x.k == T::Name && !reserved(x.s) && !isType(x.s)) { E e = mk(X::Name, x.line); e->s = x.s; return e; }
        fail(x.line, "unexpected '" + x.s + "' in expression");
    }

    // declarations shared by the top level and procedure bodies
    bool declaration() {
        if (accept("target")) {
            while (!accept(";")) {
                Tok x = next();
                if (x.s == "byteorder") {
                    Tok v = next();
                    if (v.s != "little") fail(v.line, "x86-64 is byteorder little");
                    u.byteorder = true;
                } else if (x.s == "memsize" || x.s == "pointersize" || x.s == "wordsize") {
                    Tok v = next();
                    int val = v.k == T::Int && v.s.size() < 4 ? std::stoi(v.s) : 0;
                    if (x.s == "memsize" && val != 8) fail(v.line, "only memsize 8 is supported");
                    if (x.s == "pointersize" && val != 64) fail(v.line, "this compiler targets pointersize 64");
                    if (x.s == "wordsize") {
                        if (val != 32 && val != 64) fail(v.line, "wordsize must be 32 or 64");
                        u.wordsize = val;
                    }
                } else fail(x.line, "unknown target property " + x.s);
            }
            return true;
        }
        if (at("import") || at("export")) {
            bool imp = next().s == "import";
            do {
                if (at(";")) break;
                if (imp) {
                    str ext;
                    if (peek().k == T::Str) { ext = string(); expect("as"); }
                    else if (isType(peek().s)) type();
                    int ln = line(); str n = name();
                    if (!u.imports.emplace(n, ext.empty() ? n : ext).second && u.imports[n] != (ext.empty() ? n : ext))
                        fail(ln, "conflicting imports of " + n);
                } else {
                    str n = name();
                    u.exports[n] = accept("as") ? string() : n;
                }
            } while (accept(","));
            expect(";");
            return true;
        }
        if (accept("const")) {
            int ln = line(), w = 0;
            if (isType(peek().s)) w = type();
            str n = name();
            expect("=");
            E e = expr();
            if (w) e = prim("$typed" + N(w), ln, {e});
            expect(";");
            auto &m = cur ? cur->consts : u.consts;
            if (!m.emplace(n, e).second) fail(ln, n + " is declared twice");
            return true;
        }
        if (accept("typedef")) {
            int w = type();
            do { str n = next().s; types[n] = w; } while (accept(","));
            expect(";");
            return true;
        }
        if (at("pragma")) fail(line(), "pragma is not supported");
        size_t save = i;
        accept("invariant");
        str kind = optKind();
        if (isType(peek().s) && peek(1).k == T::Name && !reserved(peek(1).s)) {
            int w = type();
            do {
                if (at(";")) break;
                int ln = line(); str n = name();
                if (at("=")) fail(ln, "naming a hardware register is not supported");
                if (cur) {
                    if (!kind.empty()) fail(ln, "a local register cannot have a kind");
                    if (!localNames.insert(n).second) fail(ln, n + " is declared twice");
                    cur->locals.push_back({"", n, w});
                } else u.globals.push_back({kind, n, w});
            } while (accept(","));
            expect(";");
            return true;
        }
        i = save;
        return false;
    }

    Datum datum() {
        Datum d; d.line = line();
        if (accept("align")) {
            d.k = Datum::Align;
            d.count = expr();
        } else if (isType(peek().s)) {
            d.k = Datum::Cells;
            d.w = type();
            if (d.w < 8) fail(d.line, "data cells are whole bytes");
            bool sized = accept("[");
            if (sized) { if (!at("]")) d.count = expr(); expect("]"); }
            if (accept("{")) {
                d.init = true;
                while (!at("}")) { d.vals.push_back(expr()); if (!accept(",")) break; }
                expect("}");
            } else if (peek().k == T::Str) {
                if (d.w != 8 || !sized) fail(d.line, "a string initialises bits8[]");
                d.init = true;
                for (auto c : decode(string(), d.line)) {
                    if (c > 255) fail(d.line, "character does not fit in bits8");
                    E e = mk(X::Lit, d.line); e->w = 8; e->v = c; d.vals.push_back(e);
                }
            } else if (sized && !d.count) fail(d.line, "[] needs an initialiser");
        } else {
            d.k = Datum::Label;
            d.name = name();
            expect(":");
            return d;
        }
        expect(";");
        return d;
    }

    Block block() {
        Nest g(depth, line());
        expect("{");
        Block b;
        while (!accept("}")) statement(b);
        return b;
    }
    void actuals(std::vector<Actual> &out) {
        expect("(");
        while (!at(")")) { str k = optKind(); out.push_back({k, expr()}); if (!accept(",")) break; }
        expect(")");
    }
    void annotations(bool &) {
        for (;;) {
            if (accept("targets")) { do name(); while (accept(",")); }
            else if (accept("never")) expect("returns");
            else if (accept("also")) {
                if (!accept("aborts")) fail(line(), "continuations (also cuts/unwinds/returns to) are not supported");
                accept(",");
            } else if (accept("reads") || accept("writes")) { while (peek().k == T::Name && !at(";")) { next(); accept(","); } }
            else return;
        }
    }

    void statement(Block &b) {
        if (declaration()) return;
        int ln = line();
        if (accept(";")) return;
        if (at("{")) { for (auto &s : block()) b.push_back(s); return; }
        if (accept("stackdata")) {
            expect("{");
            while (!accept("}")) {
                Datum d = datum();
                if (d.init) fail(d.line, "stackdata cannot be initialised");
                if (d.k == Datum::Label && !localNames.insert(d.name).second) fail(d.line, d.name + " is declared twice");
                cur->stack.push_back(d);
            }
            return;
        }
        if (at("span") || at("continuation") || at("cut")) fail(ln, "'" + peek().s + "' is not supported by this compiler");
        auto s = std::make_shared<Stmt>(); s->line = ln;
        bool dummy;
        if (accept("if")) {
            s->k = Stmt::If;
            s->e = expr();
            s->body = block();
            if (accept("else")) s->els = block();
        } else if (accept("switch")) {
            s->k = Stmt::Switch;
            if (accept("[")) { expr(); expect(".."); expr(); expect("]"); }
            s->e = expr();
            expect("{");
            while (!accept("}")) {
                expect("case");
                Arm a;
                do {
                    if (at(":")) break;
                    E lo = expr(), hi = accept("..") ? expr() : lo;
                    a.ranges.push_back({lo, hi});
                } while (accept(","));
                expect(":");
                a.body = block();
                s->arms.push_back(a);
            }
        } else if (accept("goto")) {
            s->k = Stmt::Goto;
            s->e = expr();
            if (accept("targets")) { do s->results.push_back({"", name(), 0}); while (accept(",")); }
            expect(";");
        } else {
            str c = conv();
            s->conv = c;
            if (accept("jump")) {
                s->k = Stmt::Jump;
                s->e = expr();
                if (at("(")) actuals(s->args);
                annotations(dummy);
                expect(";");
            } else if (accept("return")) {
                s->k = Stmt::Return;
                if (at("<")) fail(ln, "return <i/n> (alternate continuations) is not supported");
                if (at("(")) actuals(s->args);
                expect(";");
            } else if (c.empty() && peek().k == T::Name && at(":", 1)) {
                s->k = Stmt::Label;
                str n = name(); next();
                if (!cur->labels.insert(n).second) fail(ln, "label " + n + " defined twice");
                s->e = mk(X::Name, ln); s->e->s = n;
            } else {
                // find out whether a list of names (with kinds) precedes '='
                size_t j = 0;
                for (;;) {
                    if (peek(j).k == T::Str) j++;
                    if (peek(j).k == T::Name && at(",", j + 1)) j += 2; else break;
                }
                bool names = peek(j).k == T::Name && at("=", j + 1);
                std::vector<Var> kn;
                if (names) {
                    do { str k = optKind(); E e = mk(X::Name, line()); e->s = name(); s->lhs.push_back(e); kn.push_back({k, e->s, 0}); }
                    while (accept(","));
                } else s->lhs.push_back(expr());
                while (!names && accept(",")) s->lhs.push_back(expr());
                if (accept("=")) {
                    if (!c.empty()) fail(ln, "the convention goes after '=': x = foreign \"C\" f(...)");
                    if (at("%%")) fail(ln, "%% primitives are not supported");
                    str c2 = conv();
                    E first = expr();
                    if (at("(")) {
                        if (!names && !kn.size()) fail(ln, "call results must be register names");
                        s->k = Stmt::Call; s->conv = c2; s->e = first; s->results = kn; s->lhs.clear();
                        actuals(s->args);
                        annotations(dummy);
                    } else {
                        if (!c2.empty()) fail(ln, "expected a procedure call");
                        s->k = Stmt::Assign; s->rhs.push_back(first);
                        while (accept(",") && !at(";")) s->rhs.push_back(expr());
                        for (auto &l : s->lhs) if (l->k != X::Name && l->k != X::Mem) fail(ln, "cannot assign to that");
                        if (s->lhs.size() != s->rhs.size()) fail(ln, "the two sides of '=' differ in length");
                    }
                } else {
                    if (s->lhs.size() != 1 || !at("(")) fail(ln, "not a statement");
                    s->k = Stmt::Call; s->e = s->lhs[0]; s->lhs.clear();
                    actuals(s->args);
                    annotations(dummy);
                }
                expect(";");
            }
        }
        b.push_back(s);
    }

    static bool terminates(const Block &b) {
        if (b.empty()) return false;
        const Stmt &s = *b.back();
        if (s.k == Stmt::Return || s.k == Stmt::Jump || s.k == Stmt::Goto) return true;
        if (s.k == Stmt::If) return terminates(s.body) && terminates(s.els);
        if (s.k == Stmt::Switch) {
            for (auto &a : s.arms) if (!terminates(a.body)) return false;
            return !s.arms.empty();
        }
        return false;
    }

    void procedure(const str &section) {
        auto p = std::make_shared<Proc>();
        p->line = line();
        p->conv = conv();
        p->name = name();
        cur = p.get(); localNames.clear();
        expect("(");
        while (!at(")")) {
            str k = optKind(); accept("invariant");
            int w = type();
            str n = name();
            if (!localNames.insert(n).second) fail(line(), n + " is declared twice");
            p->formals.push_back({k, n, w});
            if (!accept(",")) break;
        }
        expect(")");
        p->body = block();
        cur = nullptr;
        if (!terminates(p->body)) fail(p->line, "control can fall off the end of " + p->name);
        u.procs.push_back({section, p});
    }

    void toplevel(const str &section) {
        if (declaration()) return;
        if (accept("section")) {
            str n = string();
            expect("{");
            while (!accept("}")) toplevel(n);
            return;
        }
        if (at("span")) fail(line(), "span is not supported by this compiler");
        // a procedure is [conv] name (
        if (at("foreign") || (peek().k == T::Name && at("(", 1))) { procedure(section.empty() ? "text" : section); return; }
        if (section.empty()) fail(line(), "data must be inside a section");
        if (u.sections.empty() || u.sections.back().first != section) u.sections.push_back({section, {}});
        u.sections.back().second.push_back(datum());
    }

public:
    explicit Parser(std::vector<Tok> toks) : t(std::move(toks)) {}
    Unit unit() {
        // the word size decides the type of plain literals, so read it first
        for (size_t k = 0; k + 1 < t.size(); k++) if (t[k].s == "wordsize" && t[k+1].s == "64") u.wordsize = 64;
        while (peek().k != T::Eof) toplevel("");
        if (!u.byteorder) std::cerr << "warning: no byte order given (section 4.7 requires one); assuming little\n";
        return u;
    }
};
}  // namespace v2
