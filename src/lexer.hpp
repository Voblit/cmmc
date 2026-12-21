// Lexical analysis (manual sections 2.2, 2.3, 2.6)
#pragma once
#include <cstdint>
#include <cstring>
#include <map>
#include <set>
#include <string>
#include <vector>

struct CmmError { std::string msg; };
[[noreturn]] inline void fail(int line, const std::string &m) {
    throw CmmError{"line " + std::to_string(line) + ": " + m};
}

enum class Tk { Float, Int, Dots, Name, Chr, Str, Op, Eof };
struct Token { Tk kind; std::string text; int line; std::string flag; };

inline bool isD(char c) { return c >= '0' && c <= '9'; }
inline bool isA(char c) { return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_'; }
inline bool isX(char c) { return isD(c) || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F'); }
inline bool isS(char c) { return c && std::strchr(" \t\n\r\f\v", c); }

// length of one (possibly escaped) character starting at s[i], 0 if none
inline size_t charLen(const std::string &s, size_t i) {
    if (i >= s.size() || s[i] == '\n') return 0;
    if (s[i] != '\\') return 1;
    if (i + 1 >= s.size() || s[i + 1] == '\n') return 0;
    char c = s[i + 1];
    size_t j = i + 2;
    if (c == 'x') { while (j < s.size() && isX(s[j])) j++; return j - i; }
    if (c == 'u' && j + 4 <= s.size() && isX(s[j]) && isX(s[j+1]) && isX(s[j+2]) && isX(s[j+3])) return 6;
    if (c >= '0' && c <= '7') {
        while (j < s.size() && j < i + 4 && s[j] >= '0' && s[j] <= '7') j++;
        return j - i;
    }
    return 2;
}

inline std::vector<uint32_t> decode(const std::string &b, int line) {
    static const std::map<char, int> esc = {{'n',10},{'t',9},{'r',13},{'a',7},{'b',8},{'f',12},
        {'v',11},{'\\',92},{'\'',39},{'"',34},{'?',63}};
    std::vector<uint32_t> out;
    for (size_t i = 0; i < b.size();) {
        size_t n = charLen(b, i);
        if (!n) fail(line, "bad character constant");
        if (b[i] != '\\') out.push_back((unsigned char)b[i]);
        else {
            char c = b[i + 1];
            if ((c == 'x' || c == 'u') && n > 2) {
                unsigned long long v = 0;
                for (size_t j = i + 2; j < i + n; j++) {
                    v = v * 16 + (isD(b[j]) ? b[j] - '0' : (b[j] | 32) - 'a' + 10);
                    if (v > 0xffff) fail(line, "escape out of range");
                }
                out.push_back(v);
            } else if (c >= '0' && c <= '7') out.push_back(std::stoi(b.substr(i + 1, n - 1), nullptr, 8));
            else if (esc.count(c)) out.push_back(esc.at(c));
            else fail(line, "unknown escape " + b.substr(i, n));
        }
        i += n;
    }
    return out;
}

inline const std::set<std::string> *opFlags(const std::string &op) {
    static std::map<std::string, std::set<std::string>> m;
    if (m.empty()) {
        std::set<std::string> fl = {"f","fz","fn","fp","ft","ftz","ftn","ftp","u","t","ut"};
        m["+"] = m["-"] = m["/"] = m["*"] = fl;
        m["*"].insert({"h", "uh"});
        m["%"] = {"t"};
        m[">>"] = {"u"};
        for (auto r : {"==","!=",">","<",">=","<="}) m[r] = {"u","f","fo"};
    }
    auto it = m.find(op);
    return it == m.end() ? nullptr : &it->second;
}

inline std::vector<Token> lex(const std::string &s) {
    std::vector<Token> out;
    size_t i = 0, n = s.size();
    int line = 1;
    auto at = [&](size_t k) -> char { return k < n ? s[k] : '\0'; };
    auto digits = [&](size_t k) { while (isD(at(k))) k++; return k; };
    auto exponent = [&](size_t k) -> size_t {   // end of exponent, or k if none
        if ((at(k) | 32) != 'e') return k;
        size_t j = k + 1;
        if (at(j) == '+' || at(j) == '-') j++;
        return isD(at(j)) ? digits(j) : k;
    };
    while (i < n) {
        size_t j = i;
        char c = s[i];
        Tk kind = Tk::Op;
        bool skip = false;
        if (isS(c)) { while (isS(at(j))) j++; skip = true; }
        else if (c == '/' && at(i + 1) == '*') {
            size_t e = s.find("*/", i + 2);
            if (e == std::string::npos) fail(line, "unterminated comment");
            j = e + 2; skip = true;
        } else if (isD(c) || (c == '.' && isD(at(i + 1)))) {
            size_t k = digits(i);
            bool isFloat = false;
            if (at(k) == '.' && at(k + 1) != '.') { k = exponent(digits(k + 1)); isFloat = true; }
            else if (exponent(k) != k) { k = exponent(k); isFloat = true; }
            if (isFloat) {
                if (at(k) && std::strchr("fFlL", at(k))) k++;
                kind = Tk::Float;
            } else {
                if (c == '0' && (at(i + 1) | 32) == 'x' && isX(at(i + 2))) {
                    k = i + 2; while (isX(at(k))) k++;
                }
                while (at(k) && std::strchr("uUlL", at(k))) k++;
                kind = Tk::Int;
            }
            j = k;
        } else if (c == '.' && at(i + 1) == '.') { j = i + 2; kind = Tk::Dots; }
        else if (isA(c) || c == '.') {
            j = i + 1;
            while (isA(at(j)) || isD(at(j)) || (at(j) == '.' && at(j + 1) != '.')) j++;
            kind = Tk::Name;
        } else if (c == '\'') {
            size_t l = at(i + 1) == '\'' ? 0 : charLen(s, i + 1);
            if (!l || at(i + 1 + l) != '\'') fail(line, "bad character constant");
            j = i + l + 2; kind = Tk::Chr;
        } else if (c == '"') {
            j = i + 1;
            while (j < n && s[j] != '"') {
                size_t l = charLen(s, j);
                if (!l) fail(line, "unterminated string");
                j += l;
            }
            if (j >= n) fail(line, "unterminated string");
            j++; kind = Tk::Str;
        } else {
            std::string two = s.substr(i, 2);
            if (two == "==" || two == "!=" || two == ">=" || two == "<=" || two == "<<" || two == ">>") j = i + 2;
            else if (std::strchr("-+*/%&|^~=<>(){}[],;:", c) && c) j = i + 1;
            else fail(line, "bad character or constant");
        }
        std::string text = s.substr(i, j - i), flag;
        i = j;
        if (!skip) {
            if (kind == Tk::Op) if (auto set = opFlags(text)) {
                size_t k = i;
                while (at(k) >= 'a' && at(k) <= 'z') k++;
                if (k > i && !(isA(at(k)) || isD(at(k)) || at(k) == '.')) {
                    size_t a = k;
                    while (isS(at(a))) a++;
                    char d = at(a);
                    bool operand = isA(d) || isD(d) || (d && std::strchr(".'\"(~", d)) || (d == '-' && isD(at(a + 1)));
                    std::string f = s.substr(i, k - i);
                    if (operand && set->count(f)) { flag = f; i = k; }
                }
            }
            out.push_back({kind, text, line, flag});
        }
        for (char ch : text) line += ch == '\n';
    }
    out.push_back({Tk::Eof, "<eof>", line, ""});
    return out;
}
