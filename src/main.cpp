// cmmc: compiler for C-- (1998 manual and Specification 2.0), x86-64 Linux
#include <cerrno>
#include <cstdio>
#include <fstream>
#include <sstream>
#include <sys/wait.h>
#include <unistd.h>
#include "codegen.hpp"
#include "v2gen.hpp"
#include "runtime.inc"

using std::string;

static const char *USAGE =
    "usage: cmmc [options] file.c-- [more .c-- .c .s .o files]\n"
    "  -o FILE       output file (default a.out)\n"
    "  -S            stop after writing assembly\n"
    "  -c            write one object file (runtime included)\n"
    "  --low-narrow  narrowing casts keep the LOW bits (the manual says high)\n"
    "  --std=1998    force the 1998 manual's language\n"
    "  --std=2.0     force Specification 2.0 (default: detected per file)\n"
    "  --version     print the version\n";

static int run(const std::vector<string> &cmd) {
    std::vector<char *> argv;
    for (auto &c : cmd) argv.push_back(const_cast<char *>(c.c_str()));
    argv.push_back(nullptr);
    pid_t pid = fork();
    if (pid == 0) {
        execvp(argv[0], argv.data());
        std::fprintf(stderr, "cmmc: cannot run %s (is it installed?)\n", argv[0]);
        _exit(127);
    }
    int st = 0;
    if (pid < 0 || waitpid(pid, &st, 0) < 0) return 1;
    return WIFEXITED(st) ? WEXITSTATUS(st) : 1;
}

struct TempDir {
    string path;
    std::vector<string> files;
    TempDir() {
        const char *t = getenv("TMPDIR");
        string p = string(t && *t ? t : "/tmp") + "/cmmcXXXXXX";
        if (!mkdtemp(&p[0])) throw CmmError{"cannot create a temporary directory"};
        path = p;
    }
    string file(const string &n) { files.push_back(path + "/" + n); return files.back(); }
    ~TempDir() { for (auto &f : files) unlink(f.c_str()); rmdir(path.c_str()); }
};

static void writeFile(const string &path, const string &text) {
    std::ofstream o(path, std::ios::binary);
    o << text;
    o.close();
    if (!o) throw CmmError{"cannot write " + path};
}

static string stem(const string &f) {
    size_t dot = f.rfind('.');
    return dot == string::npos ? f : f.substr(0, dot);
}
static bool endsWith(const string &s, const string &e) {
    return s.size() >= e.size() && !s.compare(s.size() - e.size(), e.size(), e);
}

int main(int argc, char **argv) {
    std::vector<string> cmm, other;
    string output;
    bool S = false, c = false, low = false;
    int dialect = 0;
    for (int i = 1; i < argc; i++) {
        string a = argv[i];
        if (a == "-o" && i + 1 < argc) output = argv[++i];
        else if (a == "-S") S = true;
        else if (a == "-c") c = true;
        else if (a == "--low-narrow") low = true;
        else if (a == "--std=1998") dialect = 1;
        else if (a == "--std=2.0") dialect = 2;
        else if (a == "--version") { std::puts("cmmc 2.0"); return 0; }
        else if (a == "-h" || a == "--help") { std::fputs(USAGE, stdout); return 0; }
        else if (a.size() > 1 && a[0] == '-') { std::fprintf(stderr, "cmmc: bad option %s\n%s", a.c_str(), USAGE); return 2; }
        else (endsWith(a, ".c--") || endsWith(a, ".cmm") ? cmm : other).push_back(a);
    }
    if (cmm.empty() || ((S || c) && (cmm.size() != 1 || !other.empty()))) {
        std::fprintf(stderr, "cmmc: need a C-- source; -S and -c take exactly one input\n%s", USAGE);
        return 2;
    }
    string current;
    try {
        TempDir tmp;
        std::vector<string> asmFiles;
        for (size_t i = 0; i < cmm.size(); i++) {
            current = cmm[i];
            std::ifstream in(current, std::ios::binary);
            if (!in) throw CmmError{"cannot open file"};
            std::stringstream ss;
            ss << in.rdbuf();
            string text;
            if (dialect == 2 || (!dialect && v2::looksLike2(ss.str()))) text = v2::compile(ss.str());
            else {
                Parser parser(lex(ss.str()));
                auto pals = parser.program();
                text = gen::Compiler(pals, low).run();
            }
            string path = S ? (output.empty() ? stem(current) + ".s" : output)
                            : tmp.file("m" + std::to_string(i) + ".s");
            writeFile(path, text);
            asmFiles.push_back(path);
        }
        current.clear();
        if (S) return 0;
        string rt = tmp.file("rt.c");
        writeFile(rt, RUNTIME);
        std::vector<string> cc = {"gcc", "-O1", "-frounding-math", "-fno-pie"};
        auto with = [&](std::vector<string> extra) {
            auto v = cc;
            v.insert(v.end(), extra.begin(), extra.end());
            return v;
        };
        if (c) {
            string out = output.empty() ? stem(cmm[0]) + ".o" : output;
            string rto = tmp.file("rt.o"), obj = tmp.file("m.o");
            if (run(with({"-fcommon", "-c", rt, "-o", rto}))) return 1;
            // weaken the runtime so several -c objects can be linked together
            if (run({"objcopy", "--weaken", rto})) return 1;
            if (run({"gcc", "-c", asmFiles[0], "-o", obj})) return 1;
            return run({"ld", "-r", obj, rto, "-o", out});
        }
        std::vector<string> link = {"-no-pie"};
        link.insert(link.end(), asmFiles.begin(), asmFiles.end());
        link.push_back(rt);
        link.insert(link.end(), other.begin(), other.end());
        link.insert(link.end(), {"-lm", "-o", output.empty() ? "a.out" : output});
        return run(with(link));
    } catch (const CmmError &e) {
        std::fprintf(stderr, "%s%serror: %s\n", current.c_str(), current.empty() ? "cmmc: " : ": ", e.msg.c_str());
    } catch (const std::exception &e) {
        std::fprintf(stderr, "cmmc: error: %s\n", e.what());
    }
    return 1;
}
