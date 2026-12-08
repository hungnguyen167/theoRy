// theoRy symbolic mode (Phase 4): exact class counts and exact crux of a product
// multiverse without listing its models. Method and proofs:
// docs/internal/0312-phase4-report.md ("Method"), plan: 0312-phase4-plan.md.
//
// A product multiverse is a list of blocks; inside a block every applicable edge
// ranges independently over its status list. The class of a model (profile:
// MAS collection, identified flag, node set) is unchanged when every
// *irrelevant* edge is set to non-causal / absent. A directed edge u -> w is
// irrelevant when w cannot reach X or Y along edges that are causal or unknown
// (w not in PossAn) and it is statically id-irrelevant (Plan::idirr: it cannot
// take part in a collider path X *-> W1 <-> ... <-> Wk <-* Y of any model of the
// block, see id_irrelevance()); a bidirected edge is irrelevant when one end is
// outside PossAn and it is statically id-irrelevant (relevance lemma, refined
// rule). canon(m) is that model. Counting canonical models, with the
// multiplicity of the members that map to them, gives the exact class counts
// n_k. The canonical models are enumerated by a depth-first search over the
// nodes from the latest to the earliest time: every directed edge points
// forward in time, so when the edges out of node u are assigned, PossAn of all
// their targets is known (a bidirected edge is assigned after both its ends are
// done); an irrelevant edge is not branched on (its status is fixed to
// non-causal and the multiplicity is multiplied by the size of its status list).
//
// The search runs over several *universes* at once (the model itself and its
// resolved versions in a crux): an edge is collapsed only if it is irrelevant
// in every universe, so the pairs (class before, class after) come out exactly.
//
// Models are status vectors (0 unknown, 1 causal / present, 2 non-causal /
// absent, one byte per applicable edge), not u64 codes: blocks may have far more
// than 39 edges. Classes are interned in the ordinary Engine (mv_engine.h).
// Counts are exact 128-bit integers (error above 2^128); dyad counts are long
// double (exact below 2^64).
//
// R-callable (internal), the engine pointer is the usual Engine with
// symbolic = true:
//   mvs_new_(reg, bl_present, bl_time, nblocks, edge_digits, bi_digits)
//   mvs_run_(e)                    baseline counting; list(n_models, n_models_exact, terminals, ...)
//   mvs_class_n_exact_(e)          exact class counts as strings
//   mvs_compat_(e)                 list(mas, identified) compatible dyads
//   mvs_crux_(e, ks, ts, group, n_groups, global, joint, metric, want_counts,
//             want_aux, base_sum, sim_method, exact_limit, pair_budget)
//                                  same result list as mvc_crux_
//   mvs_canon_codes_ / mvs_class_codes_   test helpers (codes of small blocks)
//
// The mode needs 128-bit integers (unsigned __int128, GCC / Clang on 64-bit targets). Where the
// compiler has none (MV_HAVE_INT128 undefined) every entry point stops with an R error.
#include <cpp11.hpp>

#include <algorithm>
#include <array>
#include <cmath>
#include <cstring>
#include <map>
#include <memory>
#include <string>
#include <unordered_map>
#include <vector>

#include "mv_engine.h"

using namespace mvq;

#ifdef MV_HAVE_INT128

namespace {

inline u128 mul_chk(u128 a, u128 b) {
  u128 r;
  if (__builtin_mul_overflow(a, b, &r)) throw std::runtime_error("a model count exceeds 2^128");
  return r;
}
inline u128 add_chk(u128 a, u128 b) {
  u128 r;
  if (__builtin_add_overflow(a, b, &r)) throw std::runtime_error("a model count exceeds 2^128");
  return r;
}
std::string u128_str(u128 v) {
  if (v == 0) return "0";
  std::string s;
  while (v > 0) {
    s.push_back(static_cast<char>('0' + static_cast<int>(v % 10)));
    v /= 10;
  }
  std::reverse(s.begin(), s.end());
  return s;
}
inline double to_d(u128 v) { return static_cast<double>(v); }

// Sum of products of counts (ordered dyads): exact in 128 bits while it fits; beyond 2^128 (class counts
// of astronomically large multiverses) the value is the compensated double sum of the same terms,
// accumulated in a fixed order, so the result does not depend on the platform.
struct DyadAcc {
  u128 ex = 0;
  bool ok = true;
  Sum ap;
  void add(u128 a, u128 b, int times = 1) {
    ap.add(static_cast<double>(times) * to_d(a) * to_d(b));
    if (!ok) return;
    u128 p;
    for (int t = 0; t < times; ++t)
      if (__builtin_mul_overflow(a, b, &p) || __builtin_add_overflow(ex, p, &ex)) { ok = false; return; }
  }
  double value() const { return ok ? to_d(ex) : ap.value(); }
};

// the largest number of universes of one search (pre universe + accumulators of a chunk)
constexpr int kMaxUniverses = 64;
constexpr size_t kCruxChunk = 24;   // accumulators per search
static_assert(kCruxChunk + 1 <= static_cast<size_t>(kMaxUniverses), "a crux chunk must fit the universes of one search");
// deepest recursion of the search (one level per step; each level is a small stack frame)
constexpr size_t kMaxSteps = 4000;   // x ~160 byte frames = about 640 KB of stack at most

// ------------------------------------------------------------------ plan
struct Step {
  int type;  // 0 assign edge a, 1 node a is done
  int a;
};

struct Plan {
  int m = 0;
  u64 mask = 0, z = 0;
  std::vector<int> reg, src, tgt;
  std::vector<uint8_t> kind, dir, init;
  std::vector<std::vector<uint8_t>> list;   // member statuses per edge
  std::vector<int> dedges;                  // directed local edges
  std::vector<std::vector<int>> out;        // per node: directed local edges leaving it
  std::vector<int> bedges;                  // bidirected local edges
  std::vector<uint8_t> idirr;               // static: the edge cannot change the identified flag (see id_irrelevance)
  std::vector<Step> steps;
  u128 n = 1;
};


// Static identification relevance (refined rule; report 1.2). S = the edges that can be causal or present in some
// universe of the block: every edge except the time-ineligible free ones (the status lists of the user are ignored,
// so that resolved universes of a crux stay inside S). By Prop. 2 the identified flag of any model whose edges lie in
// S depends only on X -> Y, X <-> Y and the collider paths X *-> W1 <-> ... <-> Wk <-* Y through the bidirected
// components D of S on Z = P \ {X, Y}. Call D "hit by X" ("by Y") when S has X -> w or X <-> w (Y -> w, Y <-> w), w in D.
// A component hit by both is "live". An edge is id-irrelevant (idirr = 1) when it cannot take part in a collider path
// of any model within S: a directed edge u -> w with u not in {X, Y}; an arrow X/Y -> w, X/Y <-> w with w in Z whose
// component is not live; a bidirected edge between nodes of Z whose component is not live. X -> Y, Y -> X, X <-> Y
// are never irrelevant.
void id_irrelevance(const Engine& e, Plan& P) {
  const int x = e.x, y = e.y, V = e.V;
  std::vector<u64> adj(static_cast<size_t>(V), 0);
  auto poss = [&](size_t i) { return P.kind[i] != K_INELIG; };
  const u64 zmask = P.mask & ~(bit(x) | bit(y));
  for (int i : P.bedges) {
    const size_t ui = static_cast<size_t>(i);
    const int a = P.src[ui], b = P.tgt[ui];
    if (!poss(ui) || ((zmask >> a) & 1ULL) == 0 || ((zmask >> b) & 1ULL) == 0) continue;
    adj[static_cast<size_t>(a)] |= bit(b);
    adj[static_cast<size_t>(b)] |= bit(a);
  }
  std::vector<u64> comp(static_cast<size_t>(V), 0);   // component mask of every node of Z
  for (int v = 0; v < V; ++v) {
    if (((zmask >> v) & 1ULL) == 0) continue;
    u64 c = bit(v), fr = bit(v);
    while (fr) {
      int w = __builtin_ctzll(fr);
      fr &= fr - 1;
      u64 nw = adj[static_cast<size_t>(w)] & ~c;
      c |= nw;
      fr |= nw;
    }
    comp[static_cast<size_t>(v)] = c;
  }
  u64 hx = 0, hy = 0;   // nodes of Z that receive an arrowhead from X (Y)
  auto arrow = [&](size_t i, int u, int w) {   // S-edge i gives w an arrowhead from u
    if (!poss(i) || ((zmask >> w) & 1ULL) == 0) return;
    if (u == x) hx |= bit(w);
    else if (u == y) hy |= bit(w);
  };
  for (int i = 0; i < P.m; ++i) {
    const size_t ui = static_cast<size_t>(i);
    if (P.dir[ui]) arrow(ui, P.src[ui], P.tgt[ui]);
    else { arrow(ui, P.src[ui], P.tgt[ui]); arrow(ui, P.tgt[ui], P.src[ui]); }
  }
  auto live = [&](int w) {
    const u64 c = comp[static_cast<size_t>(w)];
    return (c & hx) != 0 && (c & hy) != 0;
  };
  P.idirr.assign(static_cast<size_t>(P.m), 0);
  for (int i = 0; i < P.m; ++i) {
    const size_t ui = static_cast<size_t>(i);
    const int a = P.src[ui], b = P.tgt[ui];
    const bool az = ((zmask >> a) & 1ULL) != 0, bz = ((zmask >> b) & 1ULL) != 0;
    uint8_t irr = 0;
    if (P.dir[ui]) {
      if (a != x && a != y) irr = 1;
      else if (bz) irr = !live(b);
    } else if (az && bz) {
      irr = !live(a);
    } else if (az != bz) {   // X <-> w or Y <-> w (an end in {X, Y}); X <-> Y has neither end in Z
      const int w = az ? a : b, o = az ? b : a;
      if (o == x || o == y) irr = !live(w);
    }
    P.idirr[ui] = irr;
  }
}

Plan make_plan(const Engine& e, const Block& B) {
  Plan P;
  P.m = static_cast<int>(B.edges.size());
  P.mask = B.mask;
  P.z = B.z_mask;
  P.out.assign(static_cast<size_t>(e.V), {});
  for (int i = 0; i < P.m; ++i) {
    const size_t ui = static_cast<size_t>(i);
    int ed = B.edges[ui];
    P.reg.push_back(ed);
    P.src.push_back(e.esrc[static_cast<size_t>(ed)]);
    P.tgt.push_back(e.etgt[static_cast<size_t>(ed)]);
    P.kind.push_back(B.kind[ui]);
    P.dir.push_back(e.edir[static_cast<size_t>(ed)]);
    std::vector<uint8_t> l;
    uint8_t ini = 0;
    switch (B.kind[ui]) {
      case K_FIXED: l.push_back(1); ini = 1; break;
      case K_INELIG: l.push_back(2); ini = 2; break;
      case K_ELIG: for (uint8_t d : B.lists[ui]) l.push_back(d); break;
      default: for (uint8_t d : B.lists[ui]) l.push_back(static_cast<uint8_t>(d + 1)); break;
    }
    P.init.push_back(ini);
    P.n = mul_chk(P.n, static_cast<u128>(l.size()));
    P.list.push_back(std::move(l));
    if (P.dir.back()) {
      P.dedges.push_back(i);
      P.out[static_cast<size_t>(P.src.back())].push_back(i);
    } else {
      P.bedges.push_back(i);
    }
  }
  id_irrelevance(e, P);
  std::vector<int> nodes;
  for (int v = 0; v < e.V; ++v)
    if ((B.mask >> v) & 1ULL) nodes.push_back(v);
  std::stable_sort(nodes.begin(), nodes.end(), [&](int a, int b) {
    return B.time[static_cast<size_t>(a)] > B.time[static_cast<size_t>(b)];
  });
  // steps: for every node (latest time first) the free edges leaving it, then "node done"; a bidirected edge
  // is assigned right after the later-processed of its two ends is done (PossAn of both ends is then known)
  std::vector<int> rank(static_cast<size_t>(e.V), 0);
  for (size_t r = 0; r < nodes.size(); ++r) rank[static_cast<size_t>(nodes[r])] = static_cast<int>(r);
  std::vector<std::vector<int>> bi_at(nodes.size());
  for (int i : P.bedges) {
    const size_t ui = static_cast<size_t>(i);
    if (P.kind[ui] != K_BI) continue;
    bi_at[static_cast<size_t>(std::max(rank[static_cast<size_t>(P.src[ui])], rank[static_cast<size_t>(P.tgt[ui])]))].push_back(i);
  }
  for (size_t r = 0; r < nodes.size(); ++r) {
    const int v = nodes[r];
    for (int i : P.out[static_cast<size_t>(v)])
      if (P.kind[static_cast<size_t>(i)] == K_ELIG) P.steps.push_back(Step{0, i});
    P.steps.push_back(Step{1, v});
    for (int i : bi_at[r]) P.steps.push_back(Step{0, i});
  }
  if (P.steps.size() > kMaxSteps) throw std::runtime_error("a block has too many edges for the symbolic search");
  return P;
}

// ------------------------------------------------------ canonical vectors
inline u64 poss_an(const Plan& P, const uint8_t* st, int x, int y) {
  u64 A = bit(x) | bit(y);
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

// canon(m): every directed edge u -> w with w not in PossAn, and every bidirected edge with an end outside PossAn,
// that is statically id-irrelevant (Plan::idirr) is set to non-causal / absent
inline void canonicalise(const Plan& P, uint8_t* st, int x, int y) {
  const u64 A = poss_an(P, st, x, y);
  for (int i : P.dedges) {
    const size_t ui = static_cast<size_t>(i);
    if (st[i] != 2 && !((A >> P.tgt[ui]) & 1ULL) && P.idirr[ui]) st[i] = 2;
  }
  for (int i : P.bedges) {
    const size_t ui = static_cast<size_t>(i);
    if (st[i] != 2 && !(((A >> P.src[ui]) & 1ULL) && ((A >> P.tgt[ui]) & 1ULL)) && P.idirr[ui]) st[i] = 2;
  }
}

int pick_unknown(const Plan& P, const std::vector<uint8_t>& st) {
  for (int i = 0; i < P.m; ++i)
    if (st[static_cast<size_t>(i)] == 0) return i;
  return -1;
}

// class of any status vector (profile of a partial model by the recursion of spec 5.3
// on canonical vectors; memoised on the canonical vector)
int sym_class(Engine& e, const Plan& P, std::vector<uint8_t> st) {
  canonicalise(P, st.data(), e.x, e.y);
  std::string key;
  key.reserve(8 + static_cast<size_t>(P.m));
  key.append(reinterpret_cast<const char*>(&P.mask), 8);
  key.append(reinterpret_cast<const char*>(st.data()), static_cast<size_t>(P.m));
  auto it = e.sym_memo.find(key);
  if (it != e.sym_memo.end()) return it->second;
  int cid;
  int u = pick_unknown(P, st);
  if (u < 0) {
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
    cid = e.resolved_class_graph(g, P.z);
  } else {
    std::vector<uint8_t> a = st, b = st;
    a[static_cast<size_t>(u)] = 1;
    b[static_cast<size_t>(u)] = 2;
    int c1 = sym_class(e, P, std::move(a));
    int c2 = sym_class(e, P, std::move(b));
    cid = e.meet_class(c1, c2);
  }
  e.sym_memo.emplace(std::move(key), cid);
  return cid;
}

// ------------------------------------------------------------------ search
// One depth-first search over a block with U universes. Universe uu has the member
// statuses everywhere except at the K edges, where map[(uu * J + j) * 3 + s] gives
// the status of K edge j when the member has status s. Inactive universes are skipped.
template <class F>
struct Dfs {
  Engine& e;
  const Plan& P;
  int U, J;
  const std::vector<uint8_t>& map;
  const std::vector<uint8_t>& active;
  F& leaf;
  std::vector<int> kidx;                       // per local edge: K index or -1
  std::vector<std::vector<uint8_t>> st;
  std::vector<u64> poss;
  std::vector<int> cls;
  std::vector<u64> saved;                      // PossAn of every universe, one row per recursion level (heap, not stack)
  double terminals = 0;
  u64 tick = 0;

  Dfs(Engine& e_, const Plan& P_, int U_, int J_, const std::vector<int>& kloc, const std::vector<uint8_t>& map_,
      const std::vector<uint8_t>& active_, F& leaf_)
      : e(e_), P(P_), U(U_), J(J_), map(map_), active(active_), leaf(leaf_) {
    if (U < 1 || U > kMaxUniverses) throw std::runtime_error("internal: too many universes in one search");
    saved.assign((P.steps.size() + 1) * static_cast<size_t>(U), 0);
    kidx.assign(static_cast<size_t>(P.m), -1);
    for (size_t j = 0; j < kloc.size(); ++j) kidx[static_cast<size_t>(kloc[j])] = static_cast<int>(j);
    st.assign(static_cast<size_t>(U), P.init);
    poss.assign(static_cast<size_t>(U), bit(e.x) | bit(e.y));
    cls.assign(static_cast<size_t>(U), -1);
  }

  void run() { rec(0, 1); }

  void do_leaf(u128 mult) {
    terminals += 1;
    if ((++tick & 0xFFFF) == 0) cpp11::check_user_interrupt();
    for (int uu = 0; uu < U; ++uu) {
      const size_t su = static_cast<size_t>(uu);
      if (!active[su]) { cls[su] = -1; continue; }
      int found = -1;
      for (int vv = 0; vv < uu && found < 0; ++vv)
        if (active[static_cast<size_t>(vv)] && std::memcmp(st[su].data(), st[static_cast<size_t>(vv)].data(), static_cast<size_t>(P.m)) == 0)
          found = cls[static_cast<size_t>(vv)];
      cls[su] = found >= 0 ? found : sym_class(e, P, st[su]);
    }
    leaf(mult, cls.data());
  }

  void rec(size_t pos, u128 mult) {
    if (pos == P.steps.size()) { do_leaf(mult); return; }
    const Step s = P.steps[pos];
    if (s.type == 1) {
      const size_t node = static_cast<size_t>(s.a);
      u64* sv = &saved[pos * static_cast<size_t>(U)];
      for (int uu = 0; uu < U; ++uu) {
        const size_t su = static_cast<size_t>(uu);
        sv[su] = poss[su];
        if (!active[su] || ((poss[su] >> s.a) & 1ULL)) continue;
        for (int i : P.out[node]) {
          if (st[su][static_cast<size_t>(i)] != 2 && ((poss[su] >> P.tgt[static_cast<size_t>(i)]) & 1ULL)) {
            poss[su] |= bit(s.a);
            break;
          }
        }
      }
      rec(pos + 1, mult);
      for (int uu = 0; uu < U; ++uu) poss[static_cast<size_t>(uu)] = sv[static_cast<size_t>(uu)];
      return;
    }
    const size_t i = static_cast<size_t>(s.a);
    const auto& L = P.list[i];
    const int j = kidx[i];
    if (j >= 0) {
      for (uint8_t v : L) {
        for (int uu = 0; uu < U; ++uu) {
          const size_t su = static_cast<size_t>(uu);
          if (!active[su]) continue;
          st[su][i] = j >= 0 ? map[(su * static_cast<size_t>(J) + static_cast<size_t>(j)) * 3 + v] : v;
        }
        rec(pos + 1, mult);
      }
      return;
    }
    // (free eligible directed edge or bidirected edge, not resolved by the crux)
    bool relevant = !P.idirr[i];
    for (int uu = 0; uu < U && !relevant; ++uu) {
      if (!active[static_cast<size_t>(uu)]) continue;
      const u64 pa = poss[static_cast<size_t>(uu)];
      if (P.dir[i] ? ((pa >> P.tgt[i]) & 1ULL) != 0 : (((pa >> P.tgt[i]) & 1ULL) && ((pa >> P.src[i]) & 1ULL))) relevant = true;
    }
    if (!relevant) {
      for (int uu = 0; uu < U; ++uu) st[static_cast<size_t>(uu)][i] = 2;
      rec(pos + 1, mul_chk(mult, static_cast<u128>(L.size())));
      return;
    }
    for (uint8_t v : L) {
      for (int uu = 0; uu < U; ++uu) st[static_cast<size_t>(uu)][i] = v;
      rec(pos + 1, mult);
    }
  }
};

// ---------------------------------------------------------------- baseline
void build_blocks_lists(Engine& e, cpp11::integers edge_digits, cpp11::integers bi_digits) {
  std::vector<uint8_t> el, bl;
  for (int d : edge_digits) {
    if (d < 0 || d > 2) throw std::runtime_error("edge digits must be 0, 1 or 2");
    el.push_back(static_cast<uint8_t>(d));
  }
  for (int d : bi_digits) {
    if (d < 0 || d > 1) throw std::runtime_error("bidirected digits must be 0 or 1");
    bl.push_back(static_cast<uint8_t>(d));
  }
  if (el.empty() || bl.empty()) throw std::runtime_error("status lists must be non-empty");
  e.sym_block_n.clear();
  u128 total = 0;
  for (Block& blk : e.blocks) {
    u128 nm = 1;
    blk.lists.clear();
    for (size_t i = 0; i < blk.edges.size(); ++i) {
      u128 len = 1;
      switch (blk.kind[i]) {
        case K_ELIG: blk.lists.push_back(el); len = el.size(); break;
        case K_BI: blk.lists.push_back(bl); len = bl.size(); break;
        default: blk.lists.push_back(std::vector<uint8_t>{0}); break;
      }
      nm = mul_chk(nm, len);
    }
    blk.n_members = nm > static_cast<u128>(kTwo63) ? kTwo63 : static_cast<u64>(nm);
    e.sym_block_n.push_back(nm);
    total = add_chk(total, nm);
  }
  e.sym_N = total;
  e.N = total > static_cast<u128>(kTwo63) ? kTwo63 : static_cast<u64>(total);
}

void sym_baseline(Engine& e) {
  if (e.ran) return;
  auto& bc = e.sym_block_cls;
  bc.assign(e.blocks.size(), {});
  std::vector<u128> cnt;
  double terminals = 0;
  for (size_t b = 0; b < e.blocks.size(); ++b) {
    Plan P = make_plan(e, e.blocks[b]);
    std::vector<uint8_t> map, active(1, 1);
    std::vector<u128>& mine = bc[b];
    u128 seen = 0;
    auto leaf = [&](u128 mult, const int* cls) {
      const size_t c = static_cast<size_t>(cls[0]);
      if (c >= mine.size()) mine.resize(c + 1, 0);
      mine[c] = add_chk(mine[c], mult);
      seen = add_chk(seen, mult);
    };
    Dfs<decltype(leaf)> d(e, P, 1, 0, std::vector<int>(), map, active, leaf);
    d.run();
    terminals += d.terminals;
    if (seen != e.sym_block_n[b]) throw std::runtime_error("internal: terminal multiplicities do not add up to the block size");
    if (mine.size() > cnt.size()) cnt.resize(mine.size(), 0);
    for (size_t c = 0; c < mine.size(); ++c) cnt[c] = add_chk(cnt[c], mine[c]);
  }
  cnt.resize(e.classes.size(), 0);
  e.sym_n = cnt;
  e.class_n.assign(e.classes.size(), 0.0);
  for (size_t c = 0; c < cnt.size(); ++c) e.class_n[c] = to_d(cnt[c]);
  e.sym_terminals = terminals;
  e.ran = true;
}

// ------------------------------------------------------- class-count measures
struct SMasF {
  Engine* e;
  std::unordered_map<u64, uint8_t> memo;
  bool operator()(int a, int b) {
    if (a == b) return !e->mas_sets[static_cast<size_t>(a)].empty();
    if (a > b) std::swap(a, b);
    u64 key = (static_cast<u64>(a) << 32) | static_cast<u64>(b);
    auto it = memo.find(key);
    if (it != memo.end()) return it->second != 0;
    const auto& A = e->mas_sets[static_cast<size_t>(a)];
    const auto& B = e->mas_sets[static_cast<size_t>(b)];
    bool f = false;
    size_t i = 0, j = 0;
    while (i < A.size() && j < B.size()) {
      if (A[i] == B[j]) { f = true; break; }
      if (A[i] < B[j]) ++i; else ++j;
    }
    memo.emplace(key, f ? 1 : 0);
    return f;
  }
};

// compatible ordered dyads from class counts (spec 6.2)
double dyads_mas(Engine& e, SMasF& f, const std::vector<u128>& cn) {
  std::map<int, u128> by;
  for (size_t c = 0; c < cn.size(); ++c)
    if (cn[c] > 0) by[e.classes[c].mas] += cn[c];   // a sum of class counts: at most the model count
  std::vector<int> ids;
  std::vector<u128> cnt;
  for (const auto& kv : by) { ids.push_back(kv.first); cnt.push_back(kv.second); }
  DyadAcc d;
  for (size_t a = 0; a < ids.size(); ++a) {
    for (size_t b = a; b < ids.size(); ++b) {
      if (!f(ids[a], ids[b])) continue;
      if (a == b) d.add(cnt[a], cnt[a] - 1);
      else d.add(cnt[a], cnt[b], 2);
    }
    if ((a & 0xFF) == 0xFF) cpp11::check_user_interrupt();
  }
  return d.value();
}

double dyads_ident(Engine& e, const std::vector<u128>& cn) {
  std::map<u64, u128> by;
  for (size_t c = 0; c < cn.size(); ++c)
    if (cn[c] > 0 && e.classes[c].ident) by[e.classes[c].z] += cn[c];
  DyadAcc d;
  for (const auto& kv : by) d.add(kv.second, kv.second - 1);
  return d.value();
}

Engine& sym_engine(SEXP ptr) {
  Engine& e = get_engine(ptr);
  if (!e.symbolic) throw std::runtime_error("not a symbolic engine");
  return e;
}

}  // namespace

#endif  // MV_HAVE_INT128

namespace {
[[noreturn, maybe_unused]] void no_int128() {
  throw std::runtime_error("the symbolic mode needs 128-bit integers, which this build's compiler does not provide; use mode = \"exact\" or \"sampled\"");
}
}  // namespace

// =========================================================================== R API
[[cpp11::register]]
SEXP mvs_new_(cpp11::list reg, cpp11::integers bl_present, cpp11::integers bl_time, int nblocks,
              cpp11::integers edge_digits, cpp11::integers bi_digits) {
#ifndef MV_HAVE_INT128
  (void)reg; (void)bl_present; (void)bl_time; (void)nblocks; (void)edge_digits; (void)bi_digits;
  no_int128();
#else
  std::unique_ptr<Engine> e(new Engine());
  parse_registry(*e, reg);
  e->symbolic = true;
  e->product = true;
  if (nblocks == NA_INTEGER || nblocks < 1) throw std::runtime_error("a multiverse needs at least one block");
  const size_t B = static_cast<size_t>(nblocks);
  const size_t V = static_cast<size_t>(e->V);
  if (bl_present.size() != static_cast<R_xlen_t>(B * V) || bl_time.size() != static_cast<R_xlen_t>(B * V))
    throw std::runtime_error("block matrices have the wrong size");
  e->blocks.resize(B);
  for (size_t b = 0; b < B; ++b) {
    u64 mask = 0;
    std::vector<int> time(V, -1);
    for (size_t v = 0; v < V; ++v) {
      if (bl_present[static_cast<R_xlen_t>(b + v * B)] != 0) {
        mask |= bit(static_cast<int>(v));
        int t = bl_time[static_cast<R_xlen_t>(b + v * B)];
        if (t == NA_INTEGER) throw std::runtime_error("present node without time in a block");
        time[v] = t;
      }
    }
    if (!((mask >> e->x) & 1ULL) || !((mask >> e->y) & 1ULL))
      throw std::runtime_error("exposure and outcome must be present in every block");
    e->make_block(e->blocks[b], mask, time);
    e->blocks[b].dense = false;
  }
  build_blocks_lists(*e, edge_digits, bi_digits);
  cpp11::external_pointer<Engine> p(e.release());
  return tag_pointer(p, engine_tag());
#endif
}

[[cpp11::register]]
cpp11::list mvs_run_(SEXP ptr) {
#ifndef MV_HAVE_INT128
  (void)ptr;
  no_int128();
#else
  Engine& e = sym_engine(ptr);
  sym_baseline(e);
  size_t present = 0;
  for (const u128& n : e.sym_n) if (n > 0) ++present;
  using namespace cpp11::literals;
  return cpp11::writable::list({"n_models"_nm = to_d(e.sym_N), "n_models_exact"_nm = u128_str(e.sym_N),
                                "terminals"_nm = e.sym_terminals,
                                "n_classes"_nm = static_cast<double>(present),
                                "n_classes_all"_nm = static_cast<double>(e.classes.size()),
                                "n_memo"_nm = static_cast<double>(e.sym_memo.size()),
                                "n_mas_computations"_nm = e.n_mas_computations,
                                "n_mas_cache_hits"_nm = e.n_mas_hits});
#endif
}

[[cpp11::register]]
cpp11::strings mvs_class_n_exact_(SEXP ptr) {
#ifndef MV_HAVE_INT128
  (void)ptr;
  no_int128();
#else
  Engine& e = sym_engine(ptr);
  sym_baseline(e);
  cpp11::writable::strings out;
  for (size_t c = 0; c < e.classes.size(); ++c)
    out.push_back(u128_str(c < e.sym_n.size() ? e.sym_n[c] : 0));
  return out;
#endif
}

[[cpp11::register]]
cpp11::list mvs_compat_(SEXP ptr) {
#ifndef MV_HAVE_INT128
  (void)ptr;
  no_int128();
#else
  Engine& e = sym_engine(ptr);
  sym_baseline(e);
  SMasF f{&e, {}};
  const double dm = dyads_mas(e, f, e.sym_n), di = dyads_ident(e, e.sym_n);
  using namespace cpp11::literals;
  return cpp11::writable::list({"mas"_nm = dm, "identified"_nm = di});
#endif
}

[[cpp11::register]]
cpp11::list mvs_stats_(SEXP ptr) {
#ifndef MV_HAVE_INT128
  (void)ptr;
  no_int128();
#else
  Engine& e = sym_engine(ptr);
  using namespace cpp11::literals;
  return cpp11::writable::list({"terminals"_nm = e.sym_terminals, "crux_terminals"_nm = e.sym_crux_terminals,
                                "n_memo"_nm = static_cast<double>(e.sym_memo.size()),
                                "n_classes_all"_nm = static_cast<double>(e.classes.size()),
                                "n_mas_collections"_nm = static_cast<double>(e.mas_sets.size())});
#endif
}

// ------------------------------------------------------------- test helpers
#ifdef MV_HAVE_INT128
namespace {
void decode_status(const Engine& e, const Block& B, u64 code, std::vector<uint8_t>& st) {
  st.assign(B.edges.size(), 0);
  for (size_t i = 0; i < B.edges.size(); ++i) {
    unsigned d = e.digit_at(B, i, code);
    st[i] = static_cast<uint8_t>(B.kind[i] == K_BI ? d + 1 : Engine::status_of(B.kind[i], d));
  }
}
}  // namespace
#endif

[[cpp11::register]]
cpp11::doubles mvs_canon_codes_(SEXP ptr, int block, cpp11::doubles codes) {
#ifndef MV_HAVE_INT128
  (void)ptr; (void)block; (void)codes;
  no_int128();
#else
  Engine& e = get_engine(ptr);
  const Block& B = e.blocks[static_cast<size_t>(index0(block, e.blocks.size(), "block"))];
  Plan P = make_plan(e, B);
  cpp11::writable::doubles out(codes.size());
  std::vector<uint8_t> st;
  for (R_xlen_t k = 0; k < codes.size(); ++k) {
    const u64 code = checked_u64(codes[k], kTwo53, "code");
    if (code >= B.size) throw std::runtime_error("code outside the closure");
    decode_status(e, B, code, st);
    canonicalise(P, st.data(), e.x, e.y);
    u64 c = 0;
    for (size_t i = 0; i < B.edges.size(); ++i) {
      unsigned d = B.kind[i] == K_BI ? static_cast<unsigned>(st[i] - 1) : (B.kind[i] == K_ELIG ? st[i] : 0u);
      c += d * B.stride[i];
    }
    out[k] = static_cast<double>(c);
  }
  return out;
#endif
}

[[cpp11::register]]
cpp11::integers mvs_class_codes_(SEXP ptr, int block, cpp11::doubles codes) {
#ifndef MV_HAVE_INT128
  (void)ptr; (void)block; (void)codes;
  no_int128();
#else
  Engine& e = get_engine(ptr);
  const Block& B = e.blocks[static_cast<size_t>(index0(block, e.blocks.size(), "block"))];
  Plan P = make_plan(e, B);
  cpp11::writable::integers out(codes.size());
  std::vector<uint8_t> st;
  for (R_xlen_t k = 0; k < codes.size(); ++k) {
    const u64 code = checked_u64(codes[k], kTwo53, "code");
    if (code >= B.size) throw std::runtime_error("code outside the closure");
    decode_status(e, B, code, st);
    out[k] = sym_class(e, P, st);
  }
  return out;
#endif
}

// ============================================================================
// Crux (spec 7; plan 4B). One accumulator = (edges K, target statuses t). Accumulators with
// the same K are run together as universes of one search per block. Counts that do not need
// classes (forced, changed, pruned, post model count, auxiliary models) are products of
// status-list sizes and are computed per block in closed form.
// ============================================================================
#ifdef MV_HAVE_INT128
namespace {

struct SAcc {
  std::vector<int> k;   // registry edge (0-based)
  std::vector<int> t;   // 1 causal / present, 2 non-causal / absent
  int group = 0;
  u128 forced = 0, pruned = 0, changed = 0, aux = 0;
  bool feasible = true;
  std::vector<u128> post;                          // post class counts
  std::unordered_map<u64, u128> joint;             // (pre << 32 | post) -> models
};

// post class counts do not depend on the metric: they are kept per engine and (mode, edges, targets),
// so the second metric of a crux costs no search
// (the cache lives in the Engine, Engine::sym_crux_cache, and is freed with it)
using CachedAcc = Engine::CachedAcc;
std::string acc_key(const SAcc& A, bool global, bool joint) {
  std::string k = global ? "g" : "m";
  k += joint ? "j" : "s";
  for (size_t j = 0; j < A.k.size(); ++j) k += std::to_string(A.k[j]) + ":" + std::to_string(A.t[j]) + ";";
  return k;
}

}  // namespace
#endif

[[cpp11::register]]
cpp11::list mvs_crux_(SEXP ptr, cpp11::list ks, cpp11::list ts, cpp11::integers group, int n_groups,
                      bool global, bool joint, std::string metric, bool want_counts, bool want_aux,
                      double base_sum, std::string sim_method, double exact_limit, double pair_budget) {
#ifndef MV_HAVE_INT128
  (void)ptr; (void)ks; (void)ts; (void)group; (void)n_groups; (void)global; (void)joint; (void)metric; (void)want_counts; (void)want_aux; (void)base_sum; (void)sim_method; (void)exact_limit; (void)pair_budget;
  no_int128();
#else
  (void)base_sum; (void)sim_method; (void)exact_limit; (void)pair_budget;
  Engine& e = sym_engine(ptr);
  const size_t nacc = static_cast<size_t>(ks.size());
  if (static_cast<size_t>(ts.size()) != nacc || static_cast<size_t>(group.size()) != nacc)
    throw std::runtime_error("ks, ts and group must have the same length");
  const bool sim = metric == "similarity";
  const bool is_mas = metric == "mas";
  if (!sim && !is_mas && metric != "identified") throw std::runtime_error("unknown metric");
  const bool marginal = !global;
  const size_t nb = e.blocks.size();
  sym_baseline(e);
  const u128 N = e.sym_N;

  std::vector<SAcc> all(nacc);
  for (size_t a = 0; a < nacc; ++a) {
    cpp11::integers k(ks[static_cast<R_xlen_t>(a)]), t(ts[static_cast<R_xlen_t>(a)]);
    if (k.size() != t.size() || k.size() == 0) throw std::runtime_error("bad accumulator");
    for (int j = 0; j < k.size(); ++j) {
      if (k[j] < 1 || k[j] > e.E) throw std::runtime_error("edge index out of range");
      if (t[j] != 1 && t[j] != 2) throw std::runtime_error("target status must be 1 or 2");
      if (e.efixed[static_cast<size_t>(k[j] - 1)]) throw std::runtime_error("a fixed edge cannot be resolved");
      all[a].k.push_back(k[j] - 1);
      all[a].t.push_back(t[j]);
    }
    all[a].group = group[static_cast<R_xlen_t>(a)];
  }
  std::vector<Plan> plans;
  for (size_t b = 0; b < nb; ++b) plans.push_back(make_plan(e, e.blocks[b]));

  // local position of every accumulator edge in every block (-1: not applicable)
  auto locate = [&](size_t b, int ed) {
    const Block& B = e.blocks[b];
    for (size_t i = 0; i < B.edges.size(); ++i) if (B.edges[i] == ed) return static_cast<int>(i);
    return -1;
  };
  // block-level counts
  std::vector<std::vector<uint8_t>> blk_pruned(nacc, std::vector<uint8_t>(nb, 0));
  std::vector<double> r_aux(static_cast<size_t>(std::max(n_groups, 0)), 0.0);
  std::vector<u128> aux_acc(r_aux.size(), 0);
  for (size_t a = 0; a < nacc; ++a) {
    SAcc& A = all[a];
    for (size_t b = 0; b < nb; ++b) {
      const Plan& P = plans[b];
      u128 lprod = 1, keep = 1;
      bool prune = false, applic = false;
      bool sibling_out = false;
      for (size_t j = 0; j < A.k.size(); ++j) {
        int i = locate(b, A.k[j]);
        if (i < 0) continue;
        applic = true;
        const size_t ui = static_cast<size_t>(i);
        const auto& L = P.list[ui];
        int aff = 0;
        bool tin = false;
        for (uint8_t s : L) {
          if (marginal ? s == 0 : s != A.t[j]) ++aff;
          if (s == A.t[j]) tin = true;
        }
        if (A.t[j] == 1 && P.dir[ui] && P.kind[ui] == K_INELIG && (global || aff > 0)) prune = true;
        if (P.kind[ui] != K_INELIG && P.kind[ui] != K_FIXED && !tin) sibling_out = true;
        keep = mul_chk(keep, static_cast<u128>(L.size() - static_cast<size_t>(aff)));
        lprod = mul_chk(lprod, static_cast<u128>(L.size()));
      }
      if (!applic) continue;
      const u128 nother = P.n / lprod;
      const u128 forced_b = P.n - mul_chk(nother, keep);
      A.forced = add_chk(A.forced, forced_b);
      if (prune) {
        A.pruned = add_chk(A.pruned, P.n);
        blk_pruned[a][b] = 1;
      } else {
        A.changed = add_chk(A.changed, forced_b);
        if (want_aux && forced_b > 0 && sibling_out && A.k.size() == 1) {
          const size_t g = static_cast<size_t>(A.group);
          if (g >= 1 && g <= aux_acc.size()) aux_acc[g - 1] = add_chk(aux_acc[g - 1], nother);
        }
      }
    }
    if (joint && marginal && A.pruned > 0) A.feasible = false;
  }
  for (size_t g = 0; g < aux_acc.size(); ++g) r_aux[g] = to_d(aux_acc[g]);

  // class counts of the post collections (causal metrics)
  if (!sim) {
    const size_t CH = kCruxChunk;   // accumulators per search (+ the pre universe)
    size_t start = 0;
    while (start < nacc) {
      // consecutive accumulators with the same edge set
      size_t end = start + 1;
      while (end < nacc && end - start < CH && all[end].k == all[start].k) ++end;
      const size_t na = end - start;
      {
        // all accumulators of the run cached (with joint counts if needed)? then no search
        auto& cc = e.sym_crux_cache;
        bool all_cached = true;
        for (size_t a = start; a < end && all_cached; ++a) {
          auto it = cc.find(acc_key(all[a], global, joint));
          all_cached = it != cc.end() && (!want_counts || it->second.has_joint);
        }
        if (all_cached) {
          for (size_t a = start; a < end; ++a) {
            const CachedAcc& c = cc[acc_key(all[a], global, joint)];
            all[a].post = c.post;
            if (want_counts) all[a].joint = c.joint;
          }
          start = end;
          continue;
        }
      }
      const int J = static_cast<int>(all[start].k.size());
      const int U = static_cast<int>(na) + (want_counts ? 1 : 0);
      const int u0 = want_counts ? 1 : 0;   // universe of accumulator a is u0 + a
      for (size_t b = 0; b < nb; ++b) {
        const Plan& P = plans[b];
        std::vector<uint8_t> active(static_cast<size_t>(U), 0);
        std::vector<uint8_t> map(static_cast<size_t>(U * J * 3), 0);
        std::vector<int> kloc;
        std::vector<int> jpos;   // K edge j -> local edge or -1
        for (int j = 0; j < J; ++j) jpos.push_back(locate(b, all[start].k[static_cast<size_t>(j)]));
        bool any_active = false;
        for (int uu = 0; uu < U; ++uu) {
          const size_t su = static_cast<size_t>(uu);
          const bool pre = want_counts && uu == 0;
          const size_t a = start + (pre ? 0 : static_cast<size_t>(uu - u0));
          if (!pre && (blk_pruned[a][b] || !all[a].feasible)) continue;   // pruned in this block
          active[su] = 1;
          any_active = true;
          for (int j = 0; j < J; ++j) {
            for (int s = 0; s < 3; ++s) {
              uint8_t out = static_cast<uint8_t>(s);
              if (!pre && jpos[static_cast<size_t>(j)] >= 0) {
                int t = all[a].t[static_cast<size_t>(j)];
                if (marginal ? s == 0 : s != t) out = static_cast<uint8_t>(t);
              }
              map[(su * static_cast<size_t>(J) + static_cast<size_t>(j)) * 3 + static_cast<size_t>(s)] = out;
            }
          }
        }
        if (!any_active) continue;
        bool applic = false;
        for (int j = 0; j < J; ++j) {
          int i = jpos[static_cast<size_t>(j)];
          if (i < 0) continue;
          applic = true;
          if (P.kind[static_cast<size_t>(i)] == K_ELIG || P.kind[static_cast<size_t>(i)] == K_BI) kloc.push_back(i);
        }
        if (!applic) {
          // the edge set does not occur in this block: post = pre
          const auto& bc = e.sym_block_cls[b];
          for (int uu = 0; uu < U; ++uu) {
            if (!active[static_cast<size_t>(uu)] || (want_counts && uu == 0)) continue;
            SAcc& A = all[start + static_cast<size_t>(uu - u0)];
            if (A.post.size() < bc.size()) A.post.resize(bc.size(), 0);
            for (size_t c = 0; c < bc.size(); ++c) {
              if (bc[c] == 0) continue;
              A.post[c] = add_chk(A.post[c], bc[c]);
              if (want_counts) {
                u64 key = (static_cast<u64>(c) << 32) | static_cast<u64>(c);
                A.joint[key] = add_chk(A.joint[key], bc[c]);
              }
            }
          }
          continue;
        }
        // K edges that are neither eligible nor bidirected do not branch; their maps only matter for
        // pruning (handled above). Remap the map table to the kloc order.
        std::vector<uint8_t> map2(static_cast<size_t>(U) * kloc.size() * 3, 0);
        {
          size_t q = 0;
          for (int j = 0; j < J; ++j) {
            int i = jpos[static_cast<size_t>(j)];
            if (i < 0) continue;
            if (!(P.kind[static_cast<size_t>(i)] == K_ELIG || P.kind[static_cast<size_t>(i)] == K_BI)) continue;
            for (int uu = 0; uu < U; ++uu)
              for (int s = 0; s < 3; ++s)
                map2[(static_cast<size_t>(uu) * kloc.size() + q) * 3 + static_cast<size_t>(s)] =
                    map[(static_cast<size_t>(uu) * static_cast<size_t>(J) + static_cast<size_t>(j)) * 3 + static_cast<size_t>(s)];
            ++q;
          }
        }
        auto leaf = [&](u128 mult, const int* cls) {
          for (size_t a = 0; a < na; ++a) {
            const int c = cls[static_cast<size_t>(u0) + a];
            if (c < 0) continue;
            SAcc& A = all[start + a];
            if (static_cast<size_t>(c) >= A.post.size()) A.post.resize(static_cast<size_t>(c) + 1, 0);
            A.post[static_cast<size_t>(c)] = add_chk(A.post[static_cast<size_t>(c)], mult);
            if (want_counts) {
              u64 key = (static_cast<u64>(cls[0]) << 32) | static_cast<u64>(c);
              A.joint[key] = add_chk(A.joint[key], mult);
            }
          }
        };
        Dfs<decltype(leaf)> d(e, P, U, static_cast<int>(kloc.size()), kloc, map2, active, leaf);
        d.run();
        e.sym_crux_terminals += d.terminals;
      }
      {
        auto& cc = e.sym_crux_cache;
        if (cc.size() > 100000) cc.clear();   // bounded: a crux over thousands of edge sets
        for (size_t a = start; a < end; ++a) {
          CachedAcc& c = cc[acc_key(all[a], global, joint)];
          c.post = all[a].post;
          c.joint = all[a].joint;
          c.has_joint = want_counts;
        }
      }
      start = end;
    }
  }

  // ------------------------------------------------------------ finish
  SMasF masf{&e, {}};
  auto fcls = [&](int c1, int c2) -> bool {
    const ClassRec& a = e.classes[static_cast<size_t>(c1)];
    const ClassRec& b = e.classes[static_cast<size_t>(c2)];
    if (is_mas) return masf(a.mas, b.mas);
    return a.ident && b.ident && a.z == b.z;
  };
  CFWeights base_w;
  if (sim) base_w = default_cf_weights(e);

  std::vector<double> r_forced(nacc, 0), r_pruned(nacc, 0), r_changed(nacc, 0), r_np(nacc, 0),
      r_stat(nacc, NA_REAL), r_imp(nacc, 0), r_wor(nacc, 0);
  std::vector<int> r_feas(nacc, 0), r_insuf(nacc, 0);
  for (size_t a = 0; a < nacc; ++a) {
    SAcc& A = all[a];
    r_forced[a] = to_d(A.forced);
    r_pruned[a] = to_d(A.pruned);
    const u128 Np = N - A.pruned;
    r_np[a] = to_d(Np);
    if (!A.feasible) continue;
    if (Np < 2) { r_insuf[a] = 1; continue; }
    r_feas[a] = 1;
    r_changed[a] = to_d(A.changed);
    cpp11::check_user_interrupt();
    if (!sim) {
      u128 tot = 0;
      for (const u128& c : A.post) tot = add_chk(tot, c);
      if (tot != Np) throw std::runtime_error("internal: post class counts do not add up to the post model count");
      r_stat[a] = is_mas ? dyads_mas(e, masf, A.post) : dyads_ident(e, A.post);
      if (want_counts) {
        struct G { int a, b; u128 n; bool moved; };
        std::vector<G> gs;
        for (const auto& kv : A.joint)
          gs.push_back(G{static_cast<int>(kv.first >> 32), static_cast<int>(kv.first & 0xFFFFFFFFULL), kv.second,
                         static_cast<int>(kv.first >> 32) != static_cast<int>(kv.first & 0xFFFFFFFFULL)});
        // fixed order (the hash map's order is not portable), so that the double fallback is reproducible
        std::sort(gs.begin(), gs.end(), [](const G& l, const G& r) {
          return l.a != r.a ? l.a < r.a : (l.b != r.b ? l.b < r.b : false);
        });
        DyadAcc imp, wor;
        for (size_t g = 0; g < gs.size(); ++g) {
          for (size_t h = 0; h < gs.size(); ++h) {
            if (!gs[g].moved && !gs[h].moved) continue;
            const u128 wa = gs[g].n, wb = g == h ? gs[g].n - 1 : gs[h].n;
            if (wa == 0 || wb == 0) continue;
            bool fpre = fcls(gs[g].a, gs[h].a), fpost = fcls(gs[g].b, gs[h].b);
            if (fpost && !fpre) imp.add(wa, wb);
            if (!fpost && fpre) wor.add(wa, wb);
          }
          if ((g & 0x3F) == 0) cpp11::check_user_interrupt();
        }
        r_imp[a] = imp.value();
        r_wor[a] = wor.value();
      }
      continue;
    }
    // similarity: closed form with modified weights; pair counts are not available
    if (want_counts) { r_imp[a] = NA_REAL; r_wor[a] = NA_REAL; }
    CFWeights wt = base_w;
    for (size_t b = 0; b < nb; ++b) {
      const Block& B = e.blocks[b];
      for (size_t j = 0; j < A.k.size(); ++j) {
        int ed = A.k[j];
        size_t i = 0;
        for (; i < B.edges.size(); ++i) if (B.edges[i] == ed) break;
        if (i == B.edges.size()) continue;
        auto& w = wt[b][i];
        int t = A.t[j];
        if (marginal) {
          w[static_cast<size_t>(t)] += w[0];
          w[0] = 0;
        } else if (t == 1 && e.edir[static_cast<size_t>(ed)] && B.kind[i] == K_INELIG) {
          w = std::array<double, 3>{0, 0, 0};
        } else {
          double s = w[0] + w[1] + w[2];
          w = std::array<double, 3>{0, 0, 0};
          w[static_cast<size_t>(t)] = s;
        }
      }
    }
    std::array<double, 2> cfr = closed_form(e, wt);
    if (std::fabs(cfr[1] - to_d(Np)) > 1e-9 * std::max(1.0, to_d(Np)) + 0.5)
      throw std::runtime_error("internal: closed-form model count differs from the post count");
    r_stat[a] = cfr[0];
  }

  using namespace cpp11::literals;
  cpp11::writable::logicals feas(static_cast<R_xlen_t>(nacc)), insuf(static_cast<R_xlen_t>(nacc));
  cpp11::writable::doubles forced(static_cast<R_xlen_t>(nacc)), pruned(static_cast<R_xlen_t>(nacc)),
      changed(static_cast<R_xlen_t>(nacc)), np(static_cast<R_xlen_t>(nacc)), stat(static_cast<R_xlen_t>(nacc)),
      imp(static_cast<R_xlen_t>(nacc)), wor(static_cast<R_xlen_t>(nacc)), aux(static_cast<R_xlen_t>(r_aux.size()));
  for (size_t a = 0; a < nacc; ++a) {
    R_xlen_t i = static_cast<R_xlen_t>(a);
    feas[i] = r_feas[a] != 0; insuf[i] = r_insuf[a] != 0;
    forced[i] = r_forced[a]; pruned[i] = r_pruned[a]; changed[i] = r_changed[a]; np[i] = r_np[a];
    stat[i] = r_stat[a]; imp[i] = r_imp[a]; wor[i] = r_wor[a];
  }
  for (size_t g = 0; g < r_aux.size(); ++g) aux[static_cast<R_xlen_t>(g)] = r_aux[g];
  return cpp11::writable::list({"feasible"_nm = feas, "insufficient"_nm = insuf, "forced"_nm = forced,
                                "pruned"_nm = pruned, "changed"_nm = changed, "post_n"_nm = np,
                                "post_stat"_nm = stat, "improved"_nm = imp, "worsened"_nm = wor,
                                "aux"_nm = aux});
#endif
}

// ============================================================================
// Class counts with one edge pinned to a status (MAS zones, zone crux; R/mv_zones.R).
// For registry edge `edge` (1-based) returns the class counts of the members in which the edge has
// status 0 (unknown), 1 (causal / present), 2 (non-causal / absent) and of the members in which it
// does not apply (an end point absent): list(n = list(4 double vectors), exact = list(4 string
// vectors)), indexed by engine class id. The four vectors add up to the baseline class counts
// (checked here). Blocks where the edge does not apply, or has a single status, are read off the
// baseline; in the other blocks one search per status runs with the status list of the edge cut
// down to that status (the relevance lemma holds for any status lists).
// ============================================================================
[[cpp11::register]]
cpp11::list mvs_pin_counts_(SEXP ptr, int edge) {
#ifndef MV_HAVE_INT128
  (void)ptr; (void)edge;
  no_int128();
#else
  Engine& e = sym_engine(ptr);
  sym_baseline(e);
  if (edge < 1 || edge > e.E) throw std::runtime_error("edge index out of range");
  const int ed = edge - 1;
  const size_t nb = e.blocks.size();
  std::vector<std::vector<u128>> bk(4);
  auto addv = [&](std::vector<u128>& dst, const std::vector<u128>& src) {
    if (src.size() > dst.size()) dst.resize(src.size(), 0);
    for (size_t c = 0; c < src.size(); ++c) dst[c] = add_chk(dst[c], src[c]);
  };
  for (size_t b = 0; b < nb; ++b) {
    const Block& B = e.blocks[b];
    size_t i = 0;
    for (; i < B.edges.size(); ++i) if (B.edges[i] == ed) break;
    if (i == B.edges.size()) { addv(bk[3], e.sym_block_cls[b]); continue; }
    Plan P = make_plan(e, B);
    const std::vector<uint8_t> L = P.list[i];
    if (L.size() == 1) { addv(bk[L[0]], e.sym_block_cls[b]); continue; }
    for (uint8_t s : L) {
      Plan Q = P;
      Q.list[i] = std::vector<uint8_t>{s};
      Q.n = P.n / static_cast<u128>(L.size());
      std::vector<uint8_t> map, active(1, 1);
      std::vector<u128> mine;
      u128 seen = 0;
      auto leaf = [&](u128 mult, const int* cls) {
        const size_t c = static_cast<size_t>(cls[0]);
        if (c >= mine.size()) mine.resize(c + 1, 0);
        mine[c] = add_chk(mine[c], mult);
        seen = add_chk(seen, mult);
      };
      Dfs<decltype(leaf)> d(e, Q, 1, 0, std::vector<int>(), map, active, leaf);
      d.run();
      if (seen != Q.n) throw std::runtime_error("internal: pinned multiplicities do not add up to the block size");
      addv(bk[s], mine);
    }
  }
  const size_t nc = e.classes.size();
  for (auto& v : bk) v.resize(nc, 0);
  for (size_t c = 0; c < nc; ++c) {
    u128 tot = 0;
    for (int k = 0; k < 4; ++k) tot = add_chk(tot, bk[static_cast<size_t>(k)][c]);
    if (tot != (c < e.sym_n.size() ? e.sym_n[c] : 0))
      throw std::runtime_error("internal: pinned class counts do not add up to the class count");
  }
  cpp11::writable::list num, exa;
  for (int k = 0; k < 4; ++k) {
    cpp11::writable::doubles dv(static_cast<R_xlen_t>(nc));
    cpp11::writable::strings sv;
    for (size_t c = 0; c < nc; ++c) {
      dv[static_cast<R_xlen_t>(c)] = to_d(bk[static_cast<size_t>(k)][c]);
      sv.push_back(u128_str(bk[static_cast<size_t>(k)][c]));
    }
    num.push_back(dv);
    exa.push_back(sv);
  }
  using namespace cpp11::literals;
  return cpp11::writable::list({"n"_nm = num, "exact"_nm = exa});
#endif
}
