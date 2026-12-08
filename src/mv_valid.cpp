// Safe sets (MAS zones, part C): validity of candidate adjustment sets over a
// multiverse. A set S is valid for a model m iff it is a valid adjustment set
// for the total effect of X on Y (src/mv_graph.cpp, valid_adjustment_set) in
// EVERY completion of m (an unknown edge is resolved both ways, as the engine does for
// the MAS of a partial model). A set with a node that is absent from m, or
// unobserved, is never valid.
//
// Method. The pattern of a model is the bit vector over the candidates of the
// sets that are valid for it. Patterns are interned; the pattern of a partial
// model is the AND (meet) of the patterns of its two branches on the first
// unknown edge, memoised per (block, code) exactly like the class recursion of
// the engine; a resolved model gets its pattern from one graph evaluation per
// candidate. Validity of S in a resolved graph depends only on S, on whether S
// meets Dpcp(X, Y), and on the subgraph of the proper back-door graph induced by
// its ancestral set An(X u Y u S) (see report / mv_graph.h); that subgraph and S
// are the key of a validity cache shared by all models and blocks.
//
// Exact mode runs over the members of the engine (product or explicit), sampled
// mode over the drawn (block, code) pairs. Symbolic mode counts canonical models
// (a depth-first search over the edges of a block in decreasing time order; an
// edge whose head lies outside PossAn(X u Y u S*) is irrelevant for all candidates
// S inside S*, the union of the candidates present in the block) with 128-bit
// multiplicities; the proof is in the Z2 report and the test file.
//
// R-callable (all internal):
//   mv_valid_run_(engine, cands, usable, use_sample, sblock, slo, shi, want_member)
//   mv_valid_sym_(engine, cands, usable, max_terminals)
// `cands`: list of integer vectors of 1-based registry nodes; `usable`: logical per candidate
// (FALSE: contains an unobserved node, never valid).
#include <cpp11.hpp>

#include "mv_engine.h"

using namespace mvq;

namespace {

struct Patterns {
  std::vector<std::vector<u64>> v;
  std::unordered_map<std::vector<u64>, int, VecHash> idx;
  std::unordered_map<u64, int> meets;
  size_t W = 1;
  void init(size_t w) {
    W = w;
    v.clear();
    idx.clear();
    meets.clear();
    intern(std::vector<u64>(W, 0));   // id 0: the empty pattern
  }
  int intern(std::vector<u64>&& p) {
    auto it = idx.find(p);
    if (it != idx.end()) return it->second;
    int id = static_cast<int>(v.size());
    idx.emplace(p, id);
    v.push_back(std::move(p));
    return id;
  }
  int meet(int a, int b) {
    if (a == b) return a;
    if (a == 0 || b == 0) return 0;
    if (a > b) std::swap(a, b);
    const u64 key = (static_cast<u64>(a) << 32) | static_cast<u64>(b);
    auto it = meets.find(key);
    if (it != meets.end()) return it->second;
    std::vector<u64> r(W);
    for (size_t i = 0; i < W; ++i) r[i] = v[static_cast<size_t>(a)][i] & v[static_cast<size_t>(b)][i];
    int id = intern(std::move(r));
    meets.emplace(key, id);
    return id;
  }
};

struct ValidCtx {
  Engine& e;
  int C = 0;
  std::vector<u64> cmask;
  std::vector<uint8_t> usable;
  Patterns pat;
  std::vector<int> elig;                             // per block: pattern of the candidates that can be valid there
  std::vector<std::vector<uint32_t>> dmemo;          // dense per-block memo (pattern id + 1; 0 = unset)
  std::vector<std::unordered_map<u64, uint32_t>> hmemo;
  std::vector<uint8_t> is_dense;
  std::unordered_map<std::vector<u64>, uint8_t, VecHash> vcache;
  std::vector<u64> key;
  double n_eval = 0, n_hits = 0, n_graphs = 0;
  static constexpr size_t kCacheMax = 8000000;
  // the validity cache is also capped by approximate bytes (keys grow with the ancestral set)
  static constexpr size_t kCacheBytes = size_t(1) << 30;
  size_t vbytes = 0;
  // dense per-block memos share one budget (entries); blocks beyond it use the hash memo
  static constexpr size_t kDenseBudget = size_t(1) << 26;
  size_t dense_used = 0;

  ValidCtx(Engine& e_, const cpp11::list& cands, const cpp11::logicals& use) : e(e_) {
    C = static_cast<int>(cands.size());
    if (use.size() != cands.size()) throw std::runtime_error("usable must have one entry per candidate");
    for (R_xlen_t i = 0; i < cands.size(); ++i) {
      cpp11::integers s(cands[i]);
      u64 m = 0;
      for (int v : s) m |= bit(index0(v, static_cast<size_t>(e.V), "candidate node"));
      if (m & (bit(e.x) | bit(e.y))) throw std::runtime_error("a candidate contains the exposure or the outcome");
      cmask.push_back(m);
      usable.push_back(use[i] ? 1 : 0);
    }
    pat.init(static_cast<size_t>((C + 63) / 64 > 0 ? (C + 63) / 64 : 1));
    for (const Block& B : e.blocks) {
      std::vector<u64> p(pat.W, 0);
      for (int c = 0; c < C; ++c)
        if (usable[static_cast<size_t>(c)] && (cmask[static_cast<size_t>(c)] & ~B.mask) == 0)
          p[static_cast<size_t>(c) >> 6] |= bit(c & 63);
      elig.push_back(pat.intern(std::move(p)));
    }
    dmemo.resize(e.blocks.size());
    hmemo.resize(e.blocks.size());
    for (const Block& B : e.blocks) is_dense.push_back(B.size <= (1ULL << 22) ? 1 : 0);
  }

  // pattern of a resolved graph, for the candidates in `el`
  int graph_pattern(const theory::Graph& g, int el) {
    if (el == 0) return 0;
    n_graphs += 1;
    theory::AdjustmentContext ctx = theory::adjustment_context(g, e.x, e.y);
    std::vector<u64> p(pat.W, 0);
    bool any = false;
    const std::vector<u64>& ev = pat.v[static_cast<size_t>(el)];
    for (size_t w = 0; w < pat.W; ++w) {
      u64 bits = ev[w];
      while (bits) {
        const int c = static_cast<int>(w * 64) + __builtin_ctzll(bits);
        bits &= bits - 1;
        const u64 S = cmask[static_cast<size_t>(c)];
        if (S & ctx.dpcp) continue;
        const u64 A = theory::adjustment_ancestors(ctx, S);
        key.clear();
        key.push_back(S);
        key.push_back(A);
        for (u64 m = A; m;) {
          const int v = __builtin_ctzll(m);
          m &= m - 1;
          key.push_back(ctx.pa[static_cast<size_t>(v)]);
          key.push_back(ctx.bi[static_cast<size_t>(v)] & A);
        }
        bool ok;
        auto it = vcache.find(key);
        if (it != vcache.end()) {
          n_hits += 1;
          ok = it->second != 0;
        } else {
          n_eval += 1;
          ok = theory::adjustment_separated(ctx, S, A);
          const size_t kb = key.size() * sizeof(u64) + 64;
          if (vcache.size() >= kCacheMax || vbytes + kb > kCacheBytes) {
            vcache.clear();
            vbytes = 0;
          }
          vcache.emplace(key, ok ? 1 : 0);
          vbytes += kb;
        }
        if (ok) {
          p[w] |= bit(c & 63);
          any = true;
        }
      }
    }
    if (!any) return 0;
    return pat.intern(std::move(p));
  }

  // ------------------------------------------------ exact / sampled recursion
  uint32_t memo_get(size_t b, u64 code) {
    if (is_dense[b] && dmemo[b].empty()) {
      const size_t sz = static_cast<size_t>(e.blocks[b].size);
      if (dense_used + sz <= kDenseBudget) {
        dmemo[b].assign(sz, 0u);
        dense_used += sz;
      } else {
        is_dense[b] = 0;                  // budget spent: this block uses the hash memo
      }
    }
    if (is_dense[b]) return dmemo[b][code];
    auto it = hmemo[b].find(code);
    return it == hmemo[b].end() ? 0u : it->second;
  }
  void memo_set(size_t b, u64 code, uint32_t v) {
    if (is_dense[b]) dmemo[b][code] = v;
    else hmemo[b][code] = v;
  }

  int pattern_of(int bi, u64 code) {
    const size_t b = static_cast<size_t>(bi);
    const Block& B = e.blocks[b];
    if (code >= B.size) throw std::runtime_error("code outside the closure of its block");
    uint32_t m = memo_get(b, code);
    if (m) return static_cast<int>(m) - 1;
    int pid;
    if (elig[b] == 0) {
      pid = 0;
    } else {
      const int u = e.first_unknown(B, code);
      if (u < 0) {
        theory::Graph g;
        e.build_graph(B, code, g);
        pid = graph_pattern(g, elig[b]);
      } else {
        const u64 st = B.stride[static_cast<size_t>(u)];
        pid = pattern_of(bi, code + st);
        if (pid != 0) pid = pat.meet(pid, pattern_of(bi, code + 2 * st));
      }
    }
    memo_set(b, code, static_cast<uint32_t>(pid) + 1);
    return pid;
  }
};

// group bookkeeping: groups in order of first appearance, counts and status tallies
struct Groups {
  int E;
  std::vector<int> gmap;                 // pattern id -> group, -1 unseen
  std::vector<int> pid_of;               // group -> pattern id
  std::vector<double> n;
  std::vector<std::vector<double>> tally;   // group -> E * 3 (unknown, one, two)
  explicit Groups(int E_) : E(E_) {}
  int group(int pid) {
    if (static_cast<size_t>(pid) >= gmap.size()) gmap.resize(static_cast<size_t>(pid) + 1, -1);
    int& g = gmap[static_cast<size_t>(pid)];
    if (g < 0) {
      g = static_cast<int>(pid_of.size());
      pid_of.push_back(pid);
      n.push_back(0);
      tally.emplace_back(static_cast<size_t>(E) * 3, 0.0);
    }
    return g;
  }
};

cpp11::writable::list pack_result(const ValidCtx& ctx, const Groups& G, const std::vector<int>& member_group,
                                  bool want_member) {
  using namespace cpp11::literals;
  const size_t Gn = G.pid_of.size(), E = static_cast<size_t>(G.E), C = static_cast<size_t>(ctx.C);
  cpp11::writable::doubles n(static_cast<R_xlen_t>(Gn));
  cpp11::writable::logicals covers(static_cast<R_xlen_t>(Gn * C));
  cpp11::writable::doubles status(static_cast<R_xlen_t>(Gn * E * 4));
  for (size_t g = 0; g < Gn; ++g) {
    n[static_cast<R_xlen_t>(g)] = G.n[g];
    const std::vector<u64>& p = ctx.pat.v[static_cast<size_t>(G.pid_of[g])];
    for (size_t c = 0; c < C; ++c) covers[static_cast<R_xlen_t>(g + Gn * c)] = ((p[c >> 6] >> (c & 63)) & 1ULL) != 0;
    for (size_t k = 0; k < E; ++k) {
      double s = 0;
      for (size_t t = 0; t < 3; ++t) {
        const double v = G.tally[g][k * 3 + t];
        status[static_cast<R_xlen_t>(g + Gn * (k + E * t))] = v;
        s += v;
      }
      status[static_cast<R_xlen_t>(g + Gn * (k + E * 3))] = G.n[g] - s;
    }
  }
  cpp11::writable::list out({"n"_nm = n, "covers"_nm = covers, "status"_nm = status,
                             "n_groups"_nm = static_cast<int>(Gn),
                             "n_patterns"_nm = static_cast<double>(ctx.pat.v.size()),
                             "n_graphs"_nm = ctx.n_graphs, "n_eval"_nm = ctx.n_eval, "n_hits"_nm = ctx.n_hits});
  if (want_member) {
    cpp11::writable::integers mg(static_cast<R_xlen_t>(member_group.size()));
    for (size_t i = 0; i < member_group.size(); ++i) mg[static_cast<R_xlen_t>(i)] = member_group[i] + 1;
    out.push_back({"member_group"_nm = mg});
  }
  return out;
}

// tally the statuses of one member of block b with code
inline void tally_member(const Engine& e, const Block& B, u64 code, std::vector<double>& t) {
  for (size_t i = 0; i < B.edges.size(); ++i) {
    const int st = Engine::status_of(B.kind[i], e.digit_at(B, i, code));
    t[static_cast<size_t>(B.edges[i]) * 3 + static_cast<size_t>(st)] += 1;
  }
}

}  // namespace

// Exact mode (members of the engine) or sampled mode (the drawn (block, code) pairs, one
// entry per draw; counts are numbers of draws).
[[cpp11::register]]
cpp11::list mv_valid_run_(SEXP ptr, cpp11::list cands, cpp11::logicals usable, bool use_sample,
                          cpp11::integers sblock, cpp11::doubles slo, cpp11::doubles shi, bool want_member) {
  Engine& e = get_numeric_engine(ptr);
  ValidCtx ctx(e, cands, usable);
  Groups G(e.E);
  std::vector<int> mg;
  auto feed = [&](int b, u64 code) {
    const int pid = ctx.pattern_of(b, code);
    const int g = G.group(pid);
    G.n[static_cast<size_t>(g)] += 1;
    tally_member(e, e.blocks[static_cast<size_t>(b)], code, G.tally[static_cast<size_t>(g)]);
    if (want_member) mg.push_back(g);
  };
  if (use_sample) {
    if (sblock.size() != slo.size() || sblock.size() != shi.size())
      throw std::runtime_error("block, code_lo and code_hi must have equal length");
    for (R_xlen_t i = 0; i < sblock.size(); ++i) {
      const int b = index0(sblock[i], e.blocks.size(), "block");
      const u64 code = (checked_u64(shi[i], 4294967296.0, "code_hi") << 32) | checked_u64(slo[i], 4294967296.0, "code_lo");
      feed(b, code);
      if ((i & 0xFFF) == 0xFFF) cpp11::check_user_interrupt();
    }
  } else {
    if (want_member) mg.reserve(static_cast<size_t>(e.N));
    e.for_each_member([&](u64, int b, u64 code) { feed(b, code); });
  }
  return pack_result(ctx, G, mg, want_member);
}

// ------------------------------------------------------------------ symbolic
#ifdef MV_HAVE_INT128
namespace {

std::string u128_to_string(u128 v) {
  if (v == 0) return "0";
  std::string s;
  while (v > 0) {
    s.push_back(static_cast<char>('0' + static_cast<int>(v % 10)));
    v /= 10;
  }
  std::reverse(s.begin(), s.end());
  return s;
}

inline u128 mulc(u128 a, u128 b) {
  u128 r;
  if (__builtin_mul_overflow(a, b, &r)) throw std::runtime_error("a model count exceeds 2^128");
  return r;
}
inline u128 addc(u128 a, u128 b) {
  u128 r;
  if (__builtin_add_overflow(a, b, &r)) throw std::runtime_error("a model count exceeds 2^128");
  return r;
}

struct SStep {
  int type;   // 0 assign edge a, 1 node a is done
  int a;
};

// Plan of one block for the relevance search (statuses: 0 unknown, 1 causal / present, 2 non-causal / absent)
struct SPlan {
  int m = 0;
  u64 mask = 0, base = 0;   // base = X u Y u (union of the candidates inside the block)
  std::vector<int> src, tgt;
  std::vector<uint8_t> dir, init;
  std::vector<std::vector<uint8_t>> list;
  std::vector<int> dedges, bedges;
  std::vector<std::vector<int>> out;
  std::vector<SStep> steps;
};

SPlan make_splan(const Engine& e, const Block& B, u64 cand_union) {
  SPlan P;
  P.m = static_cast<int>(B.edges.size());
  P.mask = B.mask;
  P.base = bit(e.x) | bit(e.y) | cand_union;
  P.out.assign(static_cast<size_t>(e.V), {});
  for (int i = 0; i < P.m; ++i) {
    const size_t ui = static_cast<size_t>(i);
    const int ed = B.edges[ui];
    P.src.push_back(e.esrc[static_cast<size_t>(ed)]);
    P.tgt.push_back(e.etgt[static_cast<size_t>(ed)]);
    P.dir.push_back(e.edir[static_cast<size_t>(ed)] ? 1 : 0);
    std::vector<uint8_t> l;
    uint8_t ini = 0;
    switch (B.kind[ui]) {
      case K_FIXED: l.push_back(1); ini = 1; break;
      case K_INELIG: l.push_back(2); ini = 2; break;
      case K_ELIG: for (uint8_t d : B.lists[ui]) l.push_back(d); break;
      default: for (uint8_t d : B.lists[ui]) l.push_back(static_cast<uint8_t>(d + 1)); break;
    }
    P.init.push_back(ini);
    P.list.push_back(std::move(l));
    if (P.dir.back()) {
      P.dedges.push_back(i);
      P.out[static_cast<size_t>(P.src.back())].push_back(i);
    } else {
      P.bedges.push_back(i);
    }
  }
  std::vector<int> nodes;
  for (int v = 0; v < e.V; ++v)
    if ((B.mask >> v) & 1ULL) nodes.push_back(v);
  std::stable_sort(nodes.begin(), nodes.end(), [&](int a, int b) {
    return B.time[static_cast<size_t>(a)] > B.time[static_cast<size_t>(b)];
  });
  std::vector<int> rank(static_cast<size_t>(e.V), 0);
  for (size_t r = 0; r < nodes.size(); ++r) rank[static_cast<size_t>(nodes[r])] = static_cast<int>(r);
  std::vector<std::vector<int>> bi_at(nodes.size());
  for (int i : P.bedges) {
    const size_t ui = static_cast<size_t>(i);
    if (B.kind[ui] != K_BI) continue;
    bi_at[static_cast<size_t>(std::max(rank[static_cast<size_t>(P.src[ui])], rank[static_cast<size_t>(P.tgt[ui])]))].push_back(i);
  }
  for (size_t r = 0; r < nodes.size(); ++r) {
    const int v = nodes[r];
    for (int i : P.out[static_cast<size_t>(v)])
      if (B.kind[static_cast<size_t>(i)] == K_ELIG) P.steps.push_back(SStep{0, i});
    P.steps.push_back(SStep{1, v});
    for (int i : bi_at[r]) P.steps.push_back(SStep{0, i});
  }
  if (P.steps.size() > 4000) throw std::runtime_error("a block has too many edges for the symbolic search");
  return P;
}

// PossAn_S(m): smallest set containing X, Y and the candidates and closed under "u -> w with status c or u and w in the set"
inline u64 poss_an_s(const SPlan& P, const uint8_t* st) {
  u64 A = P.base;
  for (bool ch = true; ch;) {
    ch = false;
    for (int i : P.dedges) {
      const size_t ui = static_cast<size_t>(i);
      if (st[i] != 2 && ((A >> P.tgt[ui]) & 1ULL) && !((A >> P.src[ui]) & 1ULL)) {
        A |= bit(P.src[ui]);
        ch = true;
      }
    }
  }
  return A;
}

// canon_S(m): every directed edge whose head, and every bidirected edge with an end, outside PossAn_S becomes n
inline void canon_s(const SPlan& P, uint8_t* st) {
  const u64 A = poss_an_s(P, st);
  for (int i : P.dedges) {
    const size_t ui = static_cast<size_t>(i);
    if (st[i] != 2 && !((A >> P.tgt[ui]) & 1ULL)) st[i] = 2;
  }
  for (int i : P.bedges) {
    const size_t ui = static_cast<size_t>(i);
    if (st[i] != 2 && !(((A >> P.src[ui]) & 1ULL) && ((A >> P.tgt[ui]) & 1ULL))) st[i] = 2;
  }
}

struct SymRun {
  ValidCtx& ctx;
  Engine& e;
  std::unordered_map<std::string, int> memo;
  std::vector<std::vector<u128>> tally;   // per pattern id: E * 3
  std::vector<u128> n;                    // per pattern id
  std::vector<int> first_seen;            // pattern ids in order of first appearance
  double terminals = 0;
  double limit;
  unsigned long long pv_tick = 0;
  explicit SymRun(ValidCtx& c, double lim) : ctx(c), e(c.e), limit(lim) {}

  int pattern_vec(const SPlan& P, int el, std::vector<uint8_t> st) {
    canon_s(P, st.data());
    std::string key;
    key.reserve(8 + static_cast<size_t>(P.m));
    key.append(reinterpret_cast<const char*>(&P.mask), 8);
    key.append(reinterpret_cast<const char*>(st.data()), static_cast<size_t>(P.m));
    auto it = memo.find(key);
    if (it != memo.end()) return it->second;
    if ((++pv_tick & 0xFFFF) == 0) cpp11::check_user_interrupt();
    if (static_cast<double>(memo.size()) > 8.0 * limit)  // completions of partial models: generous guard
      throw std::runtime_error("symbolic safe-set counting exceeded symbolic_limit (canonical models and their "
                               "completions); use mode = \"sampled\" or fewer candidates");
    int pid;
    int u = -1;
    for (int i = 0; i < P.m; ++i)
      if (st[static_cast<size_t>(i)] == 0) { u = i; break; }
    if (el == 0) {
      pid = 0;
    } else if (u < 0) {
      theory::Graph g;
      g.n = e.V;
      g.pa.assign(static_cast<size_t>(e.V), 0);
      g.bi.assign(static_cast<size_t>(e.V), 0);
      for (int i = 0; i < P.m; ++i) {
        if (st[static_cast<size_t>(i)] != 1) continue;
        const size_t ui = static_cast<size_t>(i);
        if (P.dir[ui]) {
          g.pa[static_cast<size_t>(P.tgt[ui])] |= bit(P.src[ui]);
        } else {
          g.bi[static_cast<size_t>(P.tgt[ui])] |= bit(P.src[ui]);
          g.bi[static_cast<size_t>(P.src[ui])] |= bit(P.tgt[ui]);
        }
      }
      pid = ctx.graph_pattern(g, el);
    } else {
      std::vector<uint8_t> a = st, b = st;
      a[static_cast<size_t>(u)] = 1;
      b[static_cast<size_t>(u)] = 2;
      pid = pattern_vec(P, el, std::move(a));
      if (pid != 0) pid = ctx.pat.meet(pid, pattern_vec(P, el, std::move(b)));
    }
    memo.emplace(std::move(key), pid);
    return pid;
  }

  // depth-first search over the canonical models of one block
  struct Dfs {
    SymRun& R;
    const SPlan& P;
    const Block& B;
    int el;
    std::vector<uint8_t> st;
    std::vector<uint8_t> collapsed;
    std::vector<u64> poss_saved;
    u64 poss;
    u64 tick = 0;
    Dfs(SymRun& r, const SPlan& p, const Block& b, int el_)
        : R(r), P(p), B(b), el(el_), st(p.init), collapsed(static_cast<size_t>(p.m), 0),
          poss_saved(p.steps.size() + 1, 0), poss(p.base) {}

    void leaf(u128 mult) {
      R.terminals += 1;
      if (R.terminals > R.limit)
        throw std::runtime_error("symbolic safe-set counting needs more than " +
                                 std::to_string(static_cast<long long>(R.limit)) +
                                 " canonical models (symbolic_limit); use mode = \"sampled\" or a shorter list of candidates");
      if ((++tick & 0xFFFF) == 0) cpp11::check_user_interrupt();
      const int pid = R.pattern_vec(P, el, st);
      if (static_cast<size_t>(pid) >= R.n.size()) {
        R.n.resize(static_cast<size_t>(pid) + 1, 0);
        R.tally.resize(static_cast<size_t>(pid) + 1);
      }
      if (R.tally[static_cast<size_t>(pid)].empty()) {
        R.tally[static_cast<size_t>(pid)].assign(static_cast<size_t>(R.e.E) * 3, 0);
        R.first_seen.push_back(pid);
      }
      R.n[static_cast<size_t>(pid)] = addc(R.n[static_cast<size_t>(pid)], mult);
      std::vector<u128>& t = R.tally[static_cast<size_t>(pid)];
      for (int i = 0; i < P.m; ++i) {
        const size_t ui = static_cast<size_t>(i);
        const size_t base = static_cast<size_t>(B.edges[ui]) * 3;
        if (collapsed[ui]) {
          // an irrelevant edge takes every status of its list equally often
          const u128 share = mult / static_cast<u128>(P.list[ui].size());
          for (uint8_t s : P.list[ui]) t[base + s] = addc(t[base + s], share);
        } else {
          t[base + st[ui]] = addc(t[base + st[ui]], mult);
        }
      }
    }

    void rec(size_t pos, u128 mult) {
      if (pos == P.steps.size()) { leaf(mult); return; }
      const SStep s = P.steps[pos];
      if (s.type == 1) {
        poss_saved[pos] = poss;
        if (!((poss >> s.a) & 1ULL)) {
          for (int i : P.out[static_cast<size_t>(s.a)]) {
            if (st[static_cast<size_t>(i)] != 2 && ((poss >> P.tgt[static_cast<size_t>(i)]) & 1ULL)) {
              poss |= bit(s.a);
              break;
            }
          }
        }
        rec(pos + 1, mult);
        poss = poss_saved[pos];
        return;
      }
      const size_t i = static_cast<size_t>(s.a);
      const auto& L = P.list[i];
      const bool relevant = P.dir[i] ? (((poss >> P.tgt[i]) & 1ULL) != 0)
                                     : ((((poss >> P.tgt[i]) & 1ULL) != 0) && (((poss >> P.src[i]) & 1ULL) != 0));
      if (!relevant) {
        st[i] = 2;
        collapsed[i] = 1;
        rec(pos + 1, mulc(mult, static_cast<u128>(L.size())));
        collapsed[i] = 0;
        return;
      }
      for (uint8_t v : L) {
        st[i] = v;
        rec(pos + 1, mult);
      }
      st[i] = P.init[i];
    }
  };
};

}  // namespace
#endif

[[cpp11::register]]
cpp11::list mv_valid_sym_(SEXP ptr, cpp11::list cands, cpp11::logicals usable, double max_terminals) {
#ifndef MV_HAVE_INT128
  (void)ptr; (void)cands; (void)usable; (void)max_terminals;
  throw std::runtime_error("symbolic mode needs 128-bit integers, which this compiler does not provide");
#else
  using namespace cpp11::literals;
  Engine& e = get_engine(ptr);
  if (!e.symbolic) throw std::runtime_error("not a symbolic engine");
  ValidCtx ctx(e, cands, usable);
  SymRun R(ctx, max_terminals);
  u128 total = 0;
  for (size_t b = 0; b < e.blocks.size(); ++b) {
    const Block& B = e.blocks[b];
    u64 un = 0;
    const std::vector<u64>& ev = ctx.pat.v[static_cast<size_t>(ctx.elig[b])];
    for (int c = 0; c < ctx.C; ++c)
      if ((ev[static_cast<size_t>(c) >> 6] >> (c & 63)) & 1ULL) un |= ctx.cmask[static_cast<size_t>(c)];
    SPlan P = make_splan(e, B, un);
    SymRun::Dfs d(R, P, B, ctx.elig[b]);
    u128 before = 0;
    for (const u128& v : R.n) before = addc(before, v);
    d.rec(0, 1);
    u128 after = 0;
    for (const u128& v : R.n) after = addc(after, v);
    if (after - before != e.sym_block_n[b]) throw std::runtime_error("internal: terminal multiplicities do not add up to the block size");
    total = addc(total, e.sym_block_n[b]);
  }
  // groups in order of first appearance
  const size_t Gn = R.first_seen.size(), E = static_cast<size_t>(e.E), C = static_cast<size_t>(ctx.C);
  cpp11::writable::doubles n(static_cast<R_xlen_t>(Gn));
  cpp11::writable::strings n_exact;
  cpp11::writable::logicals covers(static_cast<R_xlen_t>(Gn * C));
  cpp11::writable::doubles status(static_cast<R_xlen_t>(Gn * E * 4));
  for (size_t g = 0; g < Gn; ++g) {
    const size_t pid = static_cast<size_t>(R.first_seen[g]);
    n[static_cast<R_xlen_t>(g)] = static_cast<double>(R.n[pid]);
    n_exact.push_back(u128_to_string(R.n[pid]));
    const std::vector<u64>& p = ctx.pat.v[pid];
    for (size_t c = 0; c < C; ++c) covers[static_cast<R_xlen_t>(g + Gn * c)] = ((p[c >> 6] >> (c & 63)) & 1ULL) != 0;
    for (size_t k = 0; k < E; ++k) {
      u128 s = 0;
      for (size_t t = 0; t < 3; ++t) {
        const u128 v = R.tally[pid][k * 3 + t];
        status[static_cast<R_xlen_t>(g + Gn * (k + E * t))] = static_cast<double>(v);
        s += v;
      }
      status[static_cast<R_xlen_t>(g + Gn * (k + E * 3))] = static_cast<double>(R.n[pid] - s);
    }
  }
  return cpp11::writable::list({"n"_nm = n, "n_exact"_nm = n_exact, "covers"_nm = covers, "status"_nm = status,
                                "n_groups"_nm = static_cast<int>(Gn), "terminals"_nm = R.terminals,
                                "n_models_exact"_nm = u128_to_string(total)});
#endif
}
