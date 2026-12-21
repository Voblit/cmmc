// Abstract syntax and recursive-descent parser (manual figures 1 and 2)
#pragma once
#include <algorithm>
#include <cstdlib>
#include <memory>
#include "lexer.hpp"

using Int = __int128;
struct Type {
    char k; int n;   // k: 'w' word, 'f' float, 0 = context-typed constant
    explicit operator bool() const { return k != 0; }
    bool operator==(const Type &o) const { return k == o.k && n == o.n; }
    bool operator!=(const Type &o) const { return !(*this == o); }
};
const Type NOTYPE{0, 0}, W1{'w', 1}, W2{'w', 2}, W4{'w', 4}, W8{'w', 8}, F8{'f', 8};
inline std::string tname(Type t) { return (t.k == 'w' ? "word" : "float") + std::to_string(t.n); }

enum class E { Int, Flt, Chr, Uchr, Str, Mem, Name, Not, Bin, Prim };
struct Expr {
    E k; int line;
    Int v = 0; double f = 0;
    std::string s, flag;
    std::vector<uint32_t> codes; int width = 1;
    Type t = NOTYPE;
    std::vector<std::shared_ptr<Expr>> kids;
    int height = 1;
};
using ExprP = std::shared_ptr<Expr>;

enum class S { Block, Decl, Assign, Store, If, Switch, Label, Goto, Return, Jump, Call };
struct Stmt;
using Block = std::vector<std::shared_ptr<Stmt>>;
struct Arm { std::vector<Int> vals; Block body; };
struct Stmt {
    S k; int line;
    std::string name, rel, flag, conv;
    std::vector<std::string> names;
    Type t = NOTYPE;
    ExprP a, b;                 // operands / target / address and value
    std::vector<ExprP> args;
    Block body, els;            // block or then-branch; else or default
    std::vector<Arm> arms;
};

struct Item {
    enum { Align, Label, Datum } k; int line;
    Int align = 0, count = 0;
    std::string name;
    Type t = NOTYPE;
    bool hasInit = false;
    std::vector<ExprP> init;
};
struct Proc {
    std::string name, conv; int line;
    std::vector<std::pair<Type, std::string>> args;
    bool hasData = false;
    std::vector<Item> data;
    Block body;
};
struct Pal {
    enum { Data, Import, Export, Procedure } k; int line = 0;
    std::vector<Item> data;
    std::vector<std::string> names;
    std::shared_ptr<Proc> proc;
};

inline bool isType(const std::string &s) {
    return s == "word1" || s == "word2" || s == "word4" || s == "word8" || s == "float4" || s == "float8";
}
inline Type mktype(const std::string &s) { return {s[0] == 'w' ? 'w' : 'f', s.back() - '0'}; }
inline bool isReserved(const std::string &s) {
    static const std::set<std::string> r = {"data","import","export","foreign","if","else","switch",
        "goto","jump","return","skip","align","default"};
    return r.count(s);
}

// word4, word4u, float8, float8t
inline bool isCast(const std::string &n, Type &to, bool &uns) {
    std::string base = n;
    uns = false;
    if (!n.empty() && (n.back() == 'u' || n.back() == 't')) base.pop_back();
    if (!isType(base)) return false;
    if (base != n && n.back() != (base[0] == 'w' ? 'u' : 't')) return false;
    to = mktype(base);
    uns = base != n && n.back() == 'u';
    return true;
}
inline bool isIntPrim(const std::string &n, std::string &op, bool &trap) {
    for (std::string o : {"neg", "abs", "sign"})
        if (n == o || n == o + "t") { op = o; trap = n != o; return true; }
    return false;
}
inline bool isFloatPrim(const std::string &n, std::string &base, std::string &flags) {
    static const char *names[] = {"negf","absf","signf","exponentf","fractionf","scalef","succf",
        "predf","ulpf","truncf","roundf","intpartf","fractpartf"};
    for (std::string b : names) {
        if (n.compare(0, b.size(), b)) continue;
        std::string f = n.substr(b.size());
        bool ok = f.empty();
        if (b == "exponentf" || b == "succf" || b == "predf" || b == "ulpf") ok = ok || f == "t";
        if (b == "scalef" || b == "roundf")
            for (const char *x : {"t","z","n","p","tz","tn","tp"}) ok = ok || f == x;
        if (ok) { base = b; flags = f; return true; }
    }
    return false;
}
inline bool isPrim(const std::string &n) {
    Type t; bool u; std::string a, b;
    return isCast(n, t, u) || isIntPrim(n, a, u) || isFloatPrim(n, a, b);
}

class Parser {
    std::vector<Token> t;
    size_t i = 0;
    int depth = 0;
    struct Nest {
        int &d;
        Nest(int &d, int line) : d(d) { if (++d > 1000) fail(line, "nesting too deep"); }
        ~Nest() { --d; }
    };
    const Token &peek(size_t k = 0) const { return t[std::min(i + k, t.size() - 1)]; }
    int line() const { return peek().line; }
    Token next() { Token r = peek(); i++; return r; }
    bool at(const char *s, size_t k = 0) const {
        const Token &x = peek(k);
        return x.text == s && (x.kind == Tk::Op || x.kind == Tk::Name || x.kind == Tk::Dots);
    }
    bool accept(const char *s) { if (!at(s)) return false; i++; return true; }
    void expect(const char *s) {
        if (!at(s)) fail(line(), std::string("expected '") + s + "' but found '" + peek().text + "'");
        i++;
    }
    std::string name() {
        Token x = next();
        if (x.kind != Tk::Name || isReserved(x.text) || isType(x.text))
            fail(x.line, "expected a name, found '" + x.text + "'");
        return x.text;
    }
    std::vector<ExprP> exprList(const char *close) {
        std::vector<ExprP> out;
        if (!at(close)) { out.push_back(expr()); while (accept(",")) out.push_back(expr()); }
        return out;
    }
    std::vector<ExprP> args() {
        expect("(");
        auto a = exprList(")");
        expect(")");
        return a;
    }
    std::string conv() {
        if (!accept("foreign")) return "";
        std::string k = next().text;
        if (k != "C" && k != "Pascal") fail(line(), "unknown calling convention '" + k + "'");
        return k;
    }
    ExprP mk(E k, int ln) { auto e = std::make_shared<Expr>(); e->k = k; e->line = ln; return e; }
    void adopt(ExprP &e, ExprP kid) {
        e->height = std::max(e->height, kid->height + 1);
        if (e->height > 3000) fail(e->line, "nesting too deep");
        e->kids.push_back(std::move(kid));
    }

    std::shared_ptr<Proc> proc() {
        auto p = std::make_shared<Proc>();
        p->line = line();
        p->conv = conv();
        p->name = name();
        expect("(");
        if (!at(")")) {
            do {
                std::string ty = next().text;
                if (!isType(ty)) fail(line(), "expected a type, found '" + ty + "'");
                p->args.push_back({mktype(ty), name()});
            } while (accept(","));
        }
        expect(")");
        if (at("data")) { p->hasData = true; p->data = data(); }
        p->body = block();
        return p;
    }

    std::vector<Item> data() {
        expect("data");
        expect("{");
        std::vector<Item> items;
        while (!accept("}")) {
            Item it;
            it.line = line();
            std::string s = peek().text;
            bool alignN = s.size() > 5 && !s.compare(0, 5, "align") &&
                          s.find_first_not_of("0123456789", 5) == std::string::npos;
            if (accept("align")) { it.k = Item::Align; it.align = sconst(); }
            else if (alignN) {
                next(); it.k = Item::Align;
                it.align = std::strtoll(s.c_str() + 5, nullptr, 10);
            } else if (isType(s)) {
                next();
                it.k = Item::Datum;
                it.t = mktype(s);
                bool brackets = accept("["), counted = false;
                if (brackets) {
                    if (!at("]")) { it.count = sconst(); counted = true; }
                    expect("]");
                }
                if (accept("{")) { it.hasInit = true; it.init = exprList("}"); expect("}"); }
                else if (peek().kind == Tk::Str || at("unicode")) {
                    bool wide = at("unicode");
                    if (it.t != (wide ? W2 : W1) || !brackets || counted)
                        fail(it.line, "string abbreviation must be word1[]\"..\" or word2[]unicode(\"..\")");
                    ExprP e = primary();
                    if (e->k != E::Str) fail(it.line, "expected a string");
                    it.hasInit = true;
                    for (auto c : e->codes) { auto x = mk(E::Int, it.line); x->v = c; it.init.push_back(x); }
                }
                Int ni = it.init.size();
                if (brackets && !counted) {
                    if (!it.hasInit) fail(it.line, "[] needs an initialiser");
                    it.count = ni;
                } else if (!brackets) {
                    // section 4.2 allows one value; the manual's "word4{31415, 4711}" lists two
                    it.count = ni ? ni : 1;
                }
                if (it.hasInit && (ni > it.count || (it.count && !ni)))
                    fail(it.line, "wrong number of initialisers");
                if (it.count > (1 << 28)) fail(it.line, "datum too large");
            } else {
                it.k = Item::Label;
                it.name = name();
                expect(":");
                items.push_back(it);
                continue;
            }
            items.push_back(it);
            if (!at("}")) expect(";");
        }
        return items;
    }

    Int sconst() {
        int ln = line();
        bool neg = accept("-");
        ExprP e = primary();
        if (e->k != E::Int && e->k != E::Chr) fail(ln, "expected an integer or character constant");
        return neg ? -e->v : e->v;
    }

    Block block() {
        Nest g(depth, line());
        expect("{");
        Block out;
        while (!accept("}")) out.push_back(stmt());
        return out;
    }

    std::shared_ptr<Stmt> stmt() {
        auto s = std::make_shared<Stmt>();
        int ln = s->line = line();
        Token x = peek();
        if (at("{")) { s->k = S::Block; s->body = block(); return s; }
        if (accept("skip")) { expect(";"); s->k = S::Block; return s; }
        if (x.kind == Tk::Name && isType(x.text) && peek(1).kind == Tk::Name) {
            next();
            s->k = S::Decl; s->t = mktype(x.text);
            do s->names.push_back(name()); while (accept(","));
            expect(";");
            return s;
        }
        if (accept("if")) {
            s->k = S::If;
            s->a = expr();
            static const std::set<std::string> rels = {"==","!=",">","<",">=","<="};
            if (rels.count(peek().text)) {
                Token r = next();
                s->rel = r.text; s->flag = r.flag;
                s->b = expr();
            } else {  // section 6.5 writes "if Sys.Indicators & Sys.IntegerOverflow {"
                s->rel = "!=";
                s->b = mk(E::Int, ln);
            }
            s->body = block();
            if (accept("else")) s->els = block();
            return s;
        }
        if (accept("switch")) {
            s->k = S::Switch;
            if (accept("[")) { sconst(); expect(".."); sconst(); expect("]"); }  // hint only
            s->a = expr();
            expect("{");
            bool hasDefault = false;
            while (!accept("}")) {
                if (accept("default")) {
                    if (hasDefault) fail(line(), "two default branches");
                    hasDefault = true;
                    expect(":");
                    s->els = block();
                } else {
                    Arm a;
                    do a.vals.push_back(sconst()); while (accept(","));
                    expect(":");
                    a.body = block();
                    s->arms.push_back(a);
                }
            }
            return s;
        }
        if (accept("goto")) { s->k = S::Goto; s->name = name(); expect(";"); return s; }
        if (accept("jump")) { s->k = S::Jump; s->a = expr(); s->args = args(); expect(";"); return s; }
        s->conv = conv();
        if (accept("return")) { s->k = S::Return; s->args = args(); expect(";"); return s; }
        if (x.kind == Tk::Name && at(":", 1) && s->conv.empty()) {
            s->k = S::Label; s->name = name(); next();
            return s;
        }
        // assignment, memory write or call
        size_t j = 0;
        while (peek(j).kind == Tk::Name && at(",", j + 1)) j += 2;
        if (peek(j).kind == Tk::Name && at("=", j + 1)) {
            do s->names.push_back(name()); while (accept(","));
            expect("=");
            ExprP e;
            if (!s->conv.empty() && peek().kind == Tk::Name && isPrim(peek().text) && at("(", 1)) {
                e = mk(E::Name, ln); e->s = next().text;
            } else e = expr();
            if (at("(")) { s->k = S::Call; s->a = e; s->args = args(); expect(";"); return s; }
            if (s->names.size() != 1 || !s->conv.empty()) fail(ln, "expected a procedure call");
            expect(";");
            s->k = S::Assign; s->name = s->names[0]; s->a = e;
            return s;
        }
        ExprP e;
        if (x.kind == Tk::Name && isPrim(x.text) && at("(", 1) && !s->conv.empty()) {
            next(); e = mk(E::Name, ln); e->s = x.text;
        } else e = expr();
        if (at("(")) { s->k = S::Call; s->a = e; s->args = args(); expect(";"); return s; }
        if (e->k == E::Mem && accept("=") && s->conv.empty()) {
            s->k = S::Store; s->t = e->t; s->a = e->kids[0]; s->b = expr();
            expect(";");
            return s;
        }
        fail(ln, "not a statement");
    }

    ExprP expr(int level = 0) {
        static const std::vector<std::set<std::string>> prec = {
            {"|"}, {"^"}, {"&"}, {"<<", ">>"}, {"+", "-"}, {"*", "/", "%"}};
        if (level == (int)prec.size()) return unary();
        ExprP e = expr(level + 1);
        while (peek().kind == Tk::Op && prec[level].count(peek().text)) {
            Token op = next();
            ExprP b = mk(E::Bin, op.line);
            b->s = op.text; b->flag = op.flag;
            adopt(b, e);
            adopt(b, expr(level + 1));
            e = b;
        }
        return e;
    }
    ExprP unary() {
        Nest g(depth, line());
        int ln = line();
        if (accept("~")) { ExprP e = mk(E::Not, ln); adopt(e, unary()); return e; }
        if (at("-") && (peek(1).kind == Tk::Int || peek(1).kind == Tk::Float)) {
            next();
            ExprP e = primary();
            e->v = -e->v; e->f = -e->f; e->line = ln;
            return e;
        }
        return primary();
    }
    ExprP primary() {
        Token x = next();
        int ln = x.line;
        const std::string &s = x.text;
        if (x.kind == Tk::Int) {
            std::string d = s.substr(0, s.find_first_of("uUlL"));
            int base = 10, p = 0;
            if (d.size() > 1 && (d[1] | 32) == 'x') base = 16, p = 2;
            else if (d.size() > 1 && d[0] == '0') base = 8;
            ExprP e = mk(E::Int, ln);
            for (; p < (int)d.size(); p++) {
                int c = isD(d[p]) ? d[p] - '0' : (d[p] | 32) - 'a' + 10;
                if (c >= base) fail(ln, "bad integer constant " + s);
                e->v = e->v * base + c;
                if (e->v > (Int)UINT64_MAX) fail(ln, "integer constant too large " + s);
            }
            return e;
        }
        if (x.kind == Tk::Float) { ExprP e = mk(E::Flt, ln); e->f = std::strtod(s.c_str(), nullptr); return e; }
        if (x.kind == Tk::Chr) {
            auto c = decode(s.substr(1, s.size() - 2), ln);
            if (c.size() != 1 || c[0] > 255) fail(ln, "character constant must be one 8-bit character");
            ExprP e = mk(E::Chr, ln); e->v = c[0]; return e;
        }
        if (x.kind == Tk::Str) {
            ExprP e = mk(E::Str, ln); e->codes = decode(s.substr(1, s.size() - 2), ln); return e;
        }
        if (s == "(") { ExprP e = expr(); expect(")"); return e; }
        if (x.kind == Tk::Name) {
            if (s == "unicode" && accept("(")) {
                Token y = next();
                if (y.kind != Tk::Chr && y.kind != Tk::Str) fail(ln, "unicode() takes a character or string constant");
                auto codes = decode(y.text.substr(1, y.text.size() - 2), ln);
                expect(")");
                for (auto c : codes) if (c > 0xffff) fail(ln, "character does not fit in word2");
                if (y.kind == Tk::Str) { ExprP e = mk(E::Str, ln); e->codes = codes; e->width = 2; return e; }
                if (codes.empty()) fail(ln, "empty character constant");
                ExprP e = mk(E::Uchr, ln); e->v = codes[0]; return e;
            }
            if (isType(s) && (at("[") || at("{"))) {
                if (accept("{")) {
                    std::string a = next().text;
                    if (a == "align") sconst();
                    else if (a != "align1" && a != "align2" && a != "align4" && a != "align8" && a != "align16")
                        fail(ln, "expected {alignN}");
                    expect("}");
                }
                expect("[");
                ExprP e = mk(E::Mem, ln); e->t = mktype(s);
                adopt(e, expr());
                expect("]");
                return e;
            }
            if (isPrim(s) && at("(")) {
                ExprP e = mk(E::Prim, ln); e->s = s;
                for (auto &a : args()) adopt(e, a);
                return e;
            }
            if (!isReserved(s) && !isType(s)) { ExprP e = mk(E::Name, ln); e->s = s; return e; }
        }
        fail(ln, "unexpected '" + s + "' in expression");
    }

public:
    explicit Parser(std::vector<Token> toks) : t(std::move(toks)) {}
    std::vector<Pal> program() {
        std::vector<Pal> pals;
        while (peek().kind != Tk::Eof) {
            Pal p;
            p.line = line();
            if (at("data")) { p.k = Pal::Data; p.data = data(); }
            else if (at("import") || at("export")) {
                p.k = next().text == "import" ? Pal::Import : Pal::Export;
                do p.names.push_back(name()); while (accept(","));
                expect(";");
            } else { p.k = Pal::Procedure; p.proc = proc(); }
            pals.push_back(std::move(p));
        }
        return pals;
    }
};
