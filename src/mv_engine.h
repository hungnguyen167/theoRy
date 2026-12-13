// Shared definitions of the multiverse engine (split from mv_engine.cpp in Phase 4 so that
// src/mv_symbolic.cpp can use the engine). Header comment of the engine: mv_engine.cpp.
#ifndef THEORY_MV_ENGINE_H
#define THEORY_MV_ENGINE_H
#include <cpp11.hpp>

#include <algorithm>
#include <array>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <limits>
#include <map>
#include <memory>
#include <random>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <vector>

#include "mv_graph.h"
#include "mv_util.h"

namespace mvq {

using u64 = uint64_t;

// 128-bit integers (GCC / Clang on 64-bit targets). Exact class counts of the symbolic mode and
// the exact dyad sums need them; without them the symbolic mode reports an error and the dyad
// sums fall back to long double.
#ifdef __SIZEOF_INT128__
#define MV_HAVE_INT128 1
__extension__ typedef unsigned __int128 u128;
__extension__ typedef __int128 i128;
using wide = u128;    // exact non-negative count / sum of counts
using swide = i128;   // exact signed count
#else
using wide = long double;
using swide = long double;
#endif

inline u64 bit(int i) { return 1ULL << i; }
inline int popcnt(u64 x) { return popcount64(x); }

// 64 x 64 -> 128 bit product (portable)
inline void mul64(u64 a, u64 b, u64& hi, u64& lo) {
#ifdef MV_HAVE_INT128
  u128 m = static_cast<u128>(a) * b;
  lo = static_cast<u64>(m);
  hi = static_cast<u64>(m >> 64);
#else
  const u64 a0 = a & 0xFFFFFFFFULL, a1 = a >> 32, b0 = b & 0xFFFFFFFFULL, b1 = b >> 32;
  const u64 p00 = a0 * b0, p01 = a0 * b1, p10 = a1 * b0, p11 = a1 * b1;
  const u64 mid = (p00 >> 32) + (p01 & 0xFFFFFFFFULL) + (p10 & 0xFFFFFFFFULL);
  lo = (p00 & 0xFFFFFFFFULL) | (mid << 32);
  hi = p11 + (p01 >> 32) + (p10 >> 32) + (mid >> 32);
#endif
}

// double -> u64 of a finite, integer-valued number in [0, limit); throws otherwise
inline u64 checked_u64(double d, double limit, const char* what) {
  if (!std::isfinite(d) || d < 0 || d >= limit || d != std::floor(d))
    throw std::runtime_error(std::string(what) + " must be a non-negative whole number below " +
                             std::to_string(static_cast<u64>(limit)));
  return static_cast<u64>(d);
}

// 1-based R index -> 0-based, with the NA check first (NA_INTEGER - 1 would overflow)
inline int index0(int v, size_t n, const char* what) {
  if (v == NA_INTEGER || v < 1 || static_cast<size_t>(v) > n)
    throw std::runtime_error(std::string(what) + " out of range");
  return v - 1;
}

inline void interrupt_tick() { cpp11::check_user_interrupt(); }

constexpr double kTwo53 = 9007199254740992.0;
constexpr u64 kTwo63 = 1ULL << 63;
constexpr uint32_t kReached = 0x80000000u;
constexpr uint32_t kMember = 0x40000000u;
constexpr uint32_t kIdMask = 0x3FFFFFFFu;

struct VecHash {
  size_t operator()(const std::vector<u64>& v) const {
    u64 h = 1469598103934665603ULL;
    for (u64 x : v) {
      h ^= x + 0x9e3779b97f4a7c15ULL + (h << 6) + (h >> 2);
      h *= 1099511628211ULL;
    }
    return static_cast<size_t>(h);
  }
};

struct ClassKey {
  int mas;
  bool ident;
  u64 z;
  bool operator==(const ClassKey& o) const { return mas == o.mas && ident == o.ident && z == o.z; }
};
struct ClassKeyHash {
  size_t operator()(const ClassKey& k) const {
    u64 h = static_cast<u64>(k.mas) * 0x9e3779b97f4a7c15ULL;
    h ^= k.z + 0x7f4a7c15ULL + (h << 6) + (h >> 2);
    h ^= static_cast<u64>(k.ident) + 0x51ed27ULL + (h << 6) + (h >> 2);
    return static_cast<size_t>(h);
  }
};

enum Kind : uint8_t { K_FIXED = 0, K_INELIG = 1, K_ELIG = 2, K_BI = 3 };

struct Block {
  u64 mask = 0;
  std::vector<int> time;           // per registry node, -1 when absent
  std::vector<int> edges;          // applicable registry edge indices
  std::vector<uint8_t> kind;
  std::vector<uint8_t> radix;
  std::vector<u64> stride;
  u64 size = 1;                    // closure size
  u64 z_mask = 0;
  // product members
  std::vector<std::vector<uint8_t>> lists;  // digits per applicable edge
  u64 n_members = 0;
  u64 offset = 0;
  // memo
  bool dense = false;
  std::vector<uint32_t> dmem;
  std::unordered_map<u64, uint32_t> hmem;
  // packed claims (similarity)
  std::vector<int> claim_nodes;
};

struct ClassRec {
  int mas;
  bool ident;
  u64 z;
};

struct Engine {
  // registry
  int V = 0;
  std::vector<std::string> names;
  int E = 0;
  std::vector<int> esrc, etgt;
  std::vector<uint8_t> edir, efixed;
  int x = 0, y = 0;

  std::vector<Block> blocks;
  bool product = false;
  std::vector<u64> excluded;       // sorted, 0-based global positions
  u64 N = 0;
  std::vector<uint32_t> mem_block; // explicit
  std::vector<u64> mem_code;
  bool want_dense = false;

  // MAS interning and caches
  std::vector<std::vector<u64>> mas_sets;
  std::unordered_map<std::vector<u64>, int, VecHash> mas_index;
  std::unordered_map<std::vector<u64>, int, VecHash> mas_cache;
  std::unordered_map<u64, int> meet_memo;      // MAS id pair -> MAS id
  // classes
  std::vector<ClassRec> classes;
  std::unordered_map<ClassKey, int, ClassKeyHash> class_index;
  std::unordered_map<u64, int> cmeet_memo;     // class pair -> class

  // PHASE 4 (symbolic mode, src/mv_symbolic.cpp): the engine holds a product
  // description whose members are never enumerated; class counts are exact
  // 128-bit integers (class_n holds their double approximation).
  bool symbolic = false;
  double sym_terminals = 0;                  // terminal canonical states of the baseline run
  double sym_crux_terminals = 0;             // terminal states of all crux searches so far
  std::unordered_map<std::string, int> sym_memo;  // canonical status vector (+ node mask) -> class id
#ifdef MV_HAVE_INT128
  std::vector<u128> sym_n;      // members per class (index = class id)
  u128 sym_N = 0;               // number of members
  std::vector<u128> sym_block_n;  // members per block
  std::vector<std::vector<u128>> sym_block_cls;  // class counts per block
  // post class counts of crux accumulators, per (mode, edges, targets): the second metric of a crux
  // costs no search. Owned by the engine, so it is freed with it.
  struct CachedAcc {
    std::vector<u128> post;
    std::unordered_map<u64, u128> joint;
    bool has_joint = false;
  };
  std::unordered_map<std::string, CachedAcc> sym_crux_cache;
#endif

  // run state
  bool ran = false;
  std::vector<double> class_n;
  std::vector<u64> class_cnt;      // exact members per class (class_n is its double image)
  u64 n_res_reached = 0, n_res_members = 0;

  // counters
  double n_mas_computations = 0, n_mas_hits = 0, n_meets = 0, memo_size = 0;

  // packed claims
  bool packed = false;
  int NT = 0, Wk = 0, We = 0, W = 0;
  std::vector<u64> pk;
  std::vector<int> pk_size;

  // ---------------------------------------------------------------- blocks
  void make_block(Block& b, u64 mask, const std::vector<int>& time) const {
    b.mask = mask;
    b.time = time;
    b.z_mask = mask & ~(bit(x) | bit(y));
    for (int e = 0; e < E; ++e) {
      if (!((mask >> esrc[e]) & 1ULL) || !((mask >> etgt[e]) & 1ULL)) continue;
      uint8_t k, r;
      if (efixed[e]) {
        if (edir[e] && !(time[esrc[e]] < time[etgt[e]]))
          throw std::runtime_error("a fixed directed edge runs against time in a block");
        k = K_FIXED; r = 1;
      } else if (!edir[e]) {
        k = K_BI; r = 2;
      } else if (time[esrc[e]] < time[etgt[e]]) {
        k = K_ELIG; r = 3;
      } else {
        k = K_INELIG; r = 1;
      }
      b.edges.push_back(e);
      b.kind.push_back(k);
      b.radix.push_back(r);
    }
    size_t m = b.edges.size();
    b.stride.assign(m, 1);
    u64 sz = 1;
    for (size_t i = m; i-- > 0;) {
      b.stride[i] = sz;
      if (sz > kTwo63 / b.radix[i]) {
        // PHASE 4 (symbolic mode): closures beyond 2^63 are allowed, codes are never used; size saturates
        if (!symbolic) throw std::runtime_error("closure size of a block exceeds 2^63");
        sz = kTwo63;
        continue;
      }
      sz *= b.radix[i];
    }
    b.size = sz;
  }

  // status 0 unknown, 1 causal / present, 2 non-causal / absent
  static inline int status_of(uint8_t kind, unsigned digit) {
    switch (kind) {
      case K_FIXED: return 1;
      case K_INELIG: return 2;
      case K_ELIG: return static_cast<int>(digit);
      default: return digit == 0 ? 1 : 2;
    }
  }
  inline unsigned digit_at(const Block& b, size_t i, u64 code) const {
    return static_cast<unsigned>((code / b.stride[i]) % b.radix[i]);
  }

  int first_unknown(const Block& b, u64 code) const {
    for (size_t i = 0; i < b.edges.size(); ++i)
      if (b.kind[i] == K_ELIG && digit_at(b, i, code) == 0) return static_cast<int>(i);
    return -1;
  }

  // ----------------------------------------------------------------- memo
  uint32_t memo_get(Block& b, u64 code) {
    if (b.dense) {
      if (b.dmem.empty()) b.dmem.assign(b.size, 0u);
      return b.dmem[code];
    }
    auto it = b.hmem.find(code);
    return it == b.hmem.end() ? 0u : it->second;
  }
  void memo_set(Block& b, u64 code, uint32_t v) {
    uint32_t& slot = b.dense ? b.dmem[code] : b.hmem[code];
    if (slot == 0u) memo_size += 1;
    slot = v;
  }

  // ------------------------------------------------------------------ MAS
  int intern_mas(std::vector<u64>&& s) {
    auto it = mas_index.find(s);
    if (it != mas_index.end()) return it->second;
    int id = static_cast<int>(mas_sets.size());
    mas_index.emplace(s, id);
    mas_sets.push_back(std::move(s));
    return id;
  }
  int meet_mas(int a, int b) {
    if (a == b) return a;
    if (a > b) std::swap(a, b);
    u64 key = (static_cast<u64>(a) << 32) | static_cast<u64>(b);
    auto it = meet_memo.find(key);
    if (it != meet_memo.end()) return it->second;
    std::vector<u64> r;
    std::set_intersection(mas_sets[a].begin(), mas_sets[a].end(), mas_sets[b].begin(),
                          mas_sets[b].end(), std::back_inserter(r));
    int id = intern_mas(std::move(r));
    meet_memo.emplace(key, id);
    n_meets += 1;
    return id;
  }
  int intern_class(int mas, bool ident, u64 z) {
    ClassKey k{mas, ident, z};
    auto it = class_index.find(k);
    if (it != class_index.end()) return it->second;
    int id = static_cast<int>(classes.size());
    classes.push_back(ClassRec{mas, ident, z});
    class_index.emplace(k, id);
    return id;
  }
  int meet_class(int c1, int c2) {
    if (c1 == c2) return c1;
    int a = std::min(c1, c2), b = std::max(c1, c2);
    u64 key = (static_cast<u64>(a) << 32) | static_cast<u64>(b);
    auto it = cmeet_memo.find(key);
    if (it != cmeet_memo.end()) return it->second;
    ClassRec ra = classes[a], rb = classes[b];
    int m = meet_mas(ra.mas, rb.mas);
    int c = intern_class(m, ra.ident && rb.ident, ra.z);
    cmeet_memo.emplace(key, c);
    return c;
  }

  void build_graph(const Block& b, u64 code, theory::Graph& g) const {
    g.n = V;
    g.pa.assign(V, 0);
    g.bi.assign(V, 0);
    for (size_t i = 0; i < b.edges.size(); ++i) {
      int st = status_of(b.kind[i], digit_at(b, i, code));
      if (st != 1) continue;
      int e = b.edges[i];
      if (edir[e]) {
        g.pa[etgt[e]] |= bit(esrc[e]);
      } else {
        g.bi[etgt[e]] |= bit(esrc[e]);
        g.bi[esrc[e]] |= bit(etgt[e]);
      }
    }
  }

  int resolved_class(const Block& b, u64 code) {
    theory::Graph g;
    build_graph(b, code, g);
    return resolved_class_graph(g, b.z_mask);
  }

  // class of a resolved graph with node set Z (Phase 4: also used by the
  // symbolic mode, whose models are digit vectors rather than u64 codes)
  int resolved_class_graph(const theory::Graph& g, u64 z_mask) {
    bool ident = theory::identified_flag(g, x, y);
    u64 anc = theory::ancestors(g, bit(x) | bit(y));
    std::vector<u64> key;
    key.reserve(1 + 2 * static_cast<size_t>(popcnt(anc)));
    key.push_back(anc);
    for (int v = 0; v < V; ++v)
      if ((anc >> v) & 1ULL) key.push_back(g.pa[v]);
    for (int v = 0; v < V; ++v)
      if ((anc >> v) & 1ULL) key.push_back(g.bi[v] & anc);
    int mid;
    auto it = mas_cache.find(key);
    if (it != mas_cache.end()) {
      n_mas_hits += 1;
      mid = it->second;
    } else {
      theory::Graph r;
      r.n = V;
      r.pa.assign(V, 0);
      r.bi.assign(V, 0);
      for (int v = 0; v < V; ++v)
        if ((anc >> v) & 1ULL) {
          r.pa[v] = g.pa[v];
          r.bi[v] = g.bi[v] & anc;
        }
      theory::Limits lim;
      lim.tick = &interrupt_tick;
      std::vector<u64> sets = theory::minimal_adjustment_sets(r, x, y, lim);
      std::sort(sets.begin(), sets.end());
      sets.erase(std::unique(sets.begin(), sets.end()), sets.end());
      mid = intern_mas(std::move(sets));
      mas_cache.emplace(std::move(key), mid);
      n_mas_computations += 1;
    }
    return intern_class(mid, ident, z_mask);
  }

  // class of (block, code); `track` marks the reached completion closure.
  int cls(int bi, u64 code, bool track) {
    Block& B = blocks[static_cast<size_t>(bi)];
    if (code >= B.size) throw std::runtime_error("code outside the closure of its block");
    uint32_t m = memo_get(B, code);
    if (m && (!track || (m & kReached))) return static_cast<int>(m & kIdMask) - 1;
    int u = first_unknown(B, code);
    int cid;
    if (u < 0) {
      cid = m ? static_cast<int>(m & kIdMask) - 1 : resolved_class(B, code);
      if (track) ++n_res_reached;
    } else {
      u64 st = B.stride[static_cast<size_t>(u)];
      int c1 = cls(bi, code + st, track);
      int c2 = cls(bi, code + 2 * st, track);
      cid = m ? static_cast<int>(m & kIdMask) - 1 : meet_class(c1, c2);
    }
    uint32_t flags = (m & (kReached | kMember)) | (track ? kReached : 0u);
    memo_set(B, code, static_cast<uint32_t>(cid + 1) | flags);
    return cid;
  }

  void mark_member(int bi, u64 code) {
    Block& B = blocks[static_cast<size_t>(bi)];
    uint32_t m = memo_get(B, code);
    if (!(m & kMember)) {
      memo_set(B, code, m | kMember);
      if (first_unknown(B, code) < 0) ++n_res_members;
    }
  }

  // --------------------------------------------------------- enumeration
  template <class F>
  void for_each_member(F&& f) {
    u64 idx = 0;
    if (!product) {
      for (u64 i = 0; i < N; ++i) {
        f(idx++, static_cast<int>(mem_block[i]), mem_code[i]);
        if ((i & 0x1FFFF) == 0x1FFFF) cpp11::check_user_interrupt();
      }
      return;
    }
    size_t ex = 0;
    u64 counter = 0;
    for (size_t bi = 0; bi < blocks.size(); ++bi) {
      const Block& B = blocks[bi];
      size_t m = B.edges.size();
      std::vector<size_t> pos(m, 0);
      u64 code = 0;
      for (size_t i = 0; i < m; ++i) code += B.lists[i][0] * B.stride[i];
      for (u64 j = 0; j < B.n_members; ++j) {
        u64 g = B.offset + j;
        while (ex < excluded.size() && excluded[ex] < g) ++ex;
        bool skip = ex < excluded.size() && excluded[ex] == g;
        if (!skip) f(idx++, static_cast<int>(bi), code);
        if ((++counter & 0x1FFFF) == 0) cpp11::check_user_interrupt();
        // advance odometer (last edge fastest)
        for (size_t i = m; i-- > 0;) {
          const auto& L = B.lists[i];
          if (L.size() == 1) continue;
          code -= L[pos[i]] * B.stride[i];
          if (++pos[i] == L.size()) {
            pos[i] = 0;
            code += L[0] * B.stride[i];
          } else {
            code += L[pos[i]] * B.stride[i];
            break;
          }
        }
      }
    }
  }

  void run() {
    if (ran) return;
    class_n.assign(classes.size(), 0.0);
    std::vector<u64> counts;
    for_each_member([&](u64, int b, u64 code) {
      int c = cls(b, code, true);
      mark_member(b, code);
      if (static_cast<size_t>(c) >= counts.size()) counts.resize(static_cast<size_t>(c) + 1, 0);
      counts[static_cast<size_t>(c)] += 1;   // exact: at most N < 2^63 members
    });
    counts.resize(classes.size(), 0);
    class_cnt = counts;
    class_n.assign(counts.size(), 0.0);
    for (size_t c = 0; c < counts.size(); ++c) class_n[c] = static_cast<double>(counts[c]);
    ran = true;
  }

  // ------------------------------------------------------------ similarity
  bool laid_out = false;
  void ensure_layout() {
    if (laid_out) return;
    std::map<std::pair<int, int>, int> nt;
    for (auto& B : blocks) {
      B.claim_nodes.clear();
      for (int v = 0; v < V; ++v)
        if ((B.mask >> v) & 1ULL) {
          auto key = std::make_pair(v, B.time[static_cast<size_t>(v)]);
          auto it = nt.find(key);
          if (it == nt.end()) it = nt.emplace(key, static_cast<int>(nt.size())).first;
          B.claim_nodes.push_back(it->second);
        }
    }
    NT = static_cast<int>(nt.size());
    Wk = (NT + 2 * E + 63) / 64;
    We = (E + 63) / 64;
    if (Wk == 0) Wk = 1;
    if (We == 0) We = 1;
    W = Wk + 2 * We;
    laid_out = true;
  }

  void ensure_pack() {
    if (packed) return;
    ensure_layout();
    pk.assign(static_cast<size_t>(N) * static_cast<size_t>(W), 0);
    pk_size.assign(static_cast<size_t>(N), 0);
    for_each_member([&](u64 i, int b, u64 code) {
      u64* out = &pk[static_cast<size_t>(i) * static_cast<size_t>(W)];
      pack_into(b, code, out);
      int s = 0;
      for (int w = 0; w < Wk; ++w) s += popcnt(out[w]);
      pk_size[static_cast<size_t>(i)] = s;
    });
    packed = true;
  }

  // layout: K (node claims, causal bits, non-causal bits) | U (unknown) | A (applicable)
  void pack_into(int bi, u64 code, u64* out) const {
    const Block& B = blocks[static_cast<size_t>(bi)];
    std::fill(out, out + W, 0ULL);
    for (int c : B.claim_nodes) out[c >> 6] |= bit(c & 63);
    u64* U = out + Wk;
    u64* A = out + Wk + We;
    for (size_t i = 0; i < B.edges.size(); ++i) {
      int e = B.edges[i];
      A[e >> 6] |= bit(e & 63);
      int st = status_of(B.kind[i], digit_at(B, i, code));
      if (st == 1) {
        int c = NT + e;
        out[c >> 6] |= bit(c & 63);
      } else if (st == 2) {
        int c = NT + E + e;
        out[c >> 6] |= bit(c & 63);
      } else {
        U[e >> 6] |= bit(e & 63);
      }
    }
  }

  inline double sim_pair(const u64* a, int sa, const u64* b, int sb) const {
    int shared = 0;
    for (int w = 0; w < Wk; ++w) shared += popcnt(a[w] & b[w]);
    int d = 0;
    const u64* Ua = a + Wk;
    const u64* Aa = a + Wk + We;
    const u64* Ub = b + Wk;
    const u64* Ab = b + Wk + We;
    for (int w = 0; w < We; ++w) d += popcnt(Ua[w] & ~Ab[w]) + popcnt(Ub[w] & ~Aa[w]);
    int den = sa + sb - shared + d;
    return den == 0 ? 1.0 : static_cast<double>(shared) / static_cast<double>(den);
  }
};

// External pointers carry a type tag (an interned symbol), so that a pointer of another kind, or any
// other SEXP, is never reinterpreted as an Engine / Sample / claim table.
inline SEXP engine_tag() { return Rf_install("theoRy_engine"); }

inline void* tagged_ptr(SEXP ptr, SEXP tag, const char* what) {
  if (TYPEOF(ptr) != EXTPTRSXP || R_ExternalPtrTag(ptr) != tag)
    throw std::runtime_error(std::string("not a ") + what + " object");
  void* p = R_ExternalPtrAddr(ptr);
  if (!p) throw std::runtime_error(std::string(what) + " pointer is not valid (was it saved and reloaded?)");
  return p;
}

inline SEXP tag_pointer(SEXP ptr, SEXP tag) {
  R_SetExternalPtrTag(ptr, tag);
  return ptr;
}

inline Engine& get_engine(SEXP ptr) {
  return *static_cast<Engine*>(tagged_ptr(ptr, engine_tag(), "engine"));
}

// engine of the enumerating entry points: a symbolic engine never lists its models
inline Engine& get_numeric_engine(SEXP ptr) {
  Engine& e = get_engine(ptr);
  if (e.symbolic)
    throw std::runtime_error("this operation lists individual models and is not available for a symbolic multiverse");
  return e;
}

inline void parse_registry(Engine& e, cpp11::list reg) {
  const int V = cpp11::as_cpp<int>(reg["V"]);
  if (V == NA_INTEGER || V < 2 || V > 64) throw std::runtime_error("a multiverse needs 2 to 64 nodes");
  e.V = V;
  cpp11::strings nm(reg["names"]);
  if (nm.size() != V) throw std::runtime_error("the registry needs exactly one name per node");
  for (R_xlen_t i = 0; i < nm.size(); ++i) e.names.push_back(std::string(nm[i]));
  cpp11::integers src(reg["src"]), tgt(reg["tgt"]), dir(reg["directed"]), fx(reg["fixed"]);
  if (src.size() != tgt.size() || src.size() != dir.size() || src.size() != fx.size())
    throw std::runtime_error("registry edge vectors (src, tgt, directed, fixed) must have equal length");
  if (src.size() > 1000000) throw std::runtime_error("too many registry edges");
  e.E = static_cast<int>(src.size());
  for (int i = 0; i < e.E; ++i) {
    if (src[i] == NA_INTEGER || tgt[i] == NA_INTEGER || dir[i] == NA_INTEGER || fx[i] == NA_INTEGER)
      throw std::runtime_error("registry edges must not contain NA");
    const int s = src[i] - 1, t = tgt[i] - 1;
    if (s < 0 || t < 0 || s >= V || t >= V) throw std::runtime_error("edge endpoint out of range");
    if (s == t) throw std::runtime_error("an edge must join two different nodes");
    e.esrc.push_back(s);
    e.etgt.push_back(t);
    e.edir.push_back(dir[i] != 0);
    e.efixed.push_back(fx[i] != 0);
  }
  const int xr = cpp11::as_cpp<int>(reg["x"]), yr = cpp11::as_cpp<int>(reg["y"]);
  if (xr == NA_INTEGER || yr == NA_INTEGER || xr < 1 || yr < 1 || xr > V || yr > V)
    throw std::runtime_error("exposure and outcome must be nodes of the registry");
  if (xr == yr) throw std::runtime_error("exposure and outcome must be different nodes");
  e.x = xr - 1;
  e.y = yr - 1;
}
struct CFBlock {
  u64 mask;
  const std::vector<int>* time;
  const std::vector<int>* edges;
  std::vector<std::array<double, 3>> p;  // probabilities per applicable edge
  double n;
};

// per block, per applicable edge: weights of the statuses (unknown, causal,
// non-causal); present / absent of a bidirected edge sit in columns 1 / 2
using CFWeights = std::vector<std::vector<std::array<double, 3>>>;

// weights of the collection's own status lists
inline CFWeights default_cf_weights(const Engine& e) {
  CFWeights W(e.blocks.size());
  for (size_t b = 0; b < e.blocks.size(); ++b) {
    const Block& B = e.blocks[b];
    size_t m = B.edges.size();
    W[b].assign(m, std::array<double, 3>{0, 0, 0});
    for (size_t i = 0; i < m; ++i)
      for (uint8_t d : B.lists[i]) {
        if (B.kind[i] == K_ELIG) W[b][i][d] += 1;
        else if (B.kind[i] == K_BI) W[b][i][1 + d] += 1;
        else W[b][i][B.kind[i] == K_FIXED ? 1 : 2] += 1;
      }
  }
  return W;
}

// closed form (spec 4.3): {sum over ordered distinct pairs, number of models}
inline std::array<double, 2> closed_form(Engine& e, const CFWeights& wts) {
  const size_t nb = e.blocks.size();
  std::vector<CFBlock> cf;
  double N = 0;
  for (size_t b = 0; b < nb; ++b) {
    const Block& B = e.blocks[b];
    size_t m = B.edges.size();
    const auto& wt = wts[b];
    CFBlock c;
    c.mask = B.mask;
    c.time = &B.time;
    c.edges = &B.edges;
    c.n = 1;
    c.p.resize(m);
    for (size_t i = 0; i < m; ++i) {
      double s = wt[i][0] + wt[i][1] + wt[i][2];
      if (std::isnan(wt[i][0]) || std::isnan(wt[i][1]) || std::isnan(wt[i][2]))
        throw std::runtime_error("weights must not be NaN or NA");
      if (!std::isfinite(s)) throw std::runtime_error("weights must be finite");
      if (s < 0 || wt[i][0] < 0 || wt[i][1] < 0 || wt[i][2] < 0) throw std::runtime_error("negative weight");
      c.n *= s;
      for (size_t k = 0; k < 3; ++k) c.p[i][k] = s > 0 ? wt[i][k] / s : 0.0;
    }
    if (c.n > 0) {
      N += c.n;
      cf.push_back(std::move(c));
    }
  }
  if (N <= 0) throw std::runtime_error("empty collection");
  Sum eall;
  u64 npairs = 0;
  std::vector<double> cur, nxt;
  for (size_t b = 0; b < cf.size(); ++b) {
    for (size_t c = b; c < cf.size(); ++c) {
      const CFBlock& A = cf[b];
      const CFBlock& C = cf[c];
      int s = 0, t = 0;
      u64 both = A.mask & C.mask;
      for (int v = 0; v < e.V; ++v)
        if ((both >> v) & 1ULL) {
          if ((*A.time)[static_cast<size_t>(v)] == (*C.time)[static_cast<size_t>(v)]) ++s; else ++t;
        }
      int base_union = popcnt(A.mask | C.mask) + t;
      // merge applicable edge lists
      std::vector<std::array<double, 4>> g;
      size_t i = 0, j = 0;
      int one_sided = 0;
      while (i < A.edges->size() || j < C.edges->size()) {
        if (j == C.edges->size() || (i < A.edges->size() && (*A.edges)[i] < (*C.edges)[j])) { ++one_sided; ++i; }
        else if (i == A.edges->size() || (*C.edges)[j] < (*A.edges)[i]) { ++one_sided; ++j; }
        else {
          const auto& p = A.p[i];
          const auto& q = C.p[j];
          g.push_back({p[1] * q[1] + p[2] * q[2],
                       p[0] * (q[1] + q[2]) + (p[1] + p[2]) * q[0],
                       p[1] * q[2] + p[2] * q[1],
                       p[0] * q[0]});
          ++i; ++j;
        }
      }
      size_t m = g.size();
      // one interrupt check per block pair when a pair is expensive, else every 256 pairs
      if (m >= 16 || (++npairs & 0xFF) == 0) cpp11::check_user_interrupt();
      size_t Wd = 2 * m + 1;
      cur.assign((m + 1) * Wd, 0.0);
      cur[0] = 1.0;
      for (size_t k = 0; k < m; ++k) {
        nxt.assign((m + 1) * Wd, 0.0);
        for (size_t ii = 0; ii <= k; ++ii)
          for (size_t jj = 0; jj <= 2 * k; ++jj) {
            double v = cur[ii * Wd + jj];
            if (v == 0.0) continue;
            nxt[(ii + 1) * Wd + jj + 1] += v * g[k][0];
            nxt[ii * Wd + jj + 1] += v * g[k][1];
            nxt[ii * Wd + jj + 2] += v * g[k][2];
            nxt[ii * Wd + jj] += v * g[k][3];
          }
        cur.swap(nxt);
        if (m >= 64) cpp11::check_user_interrupt();
      }
      double Eb = 0;
      for (size_t ii = 0; ii <= m; ++ii)
        for (size_t jj = 0; jj <= 2 * m; ++jj) {
          double v = cur[ii * Wd + jj];
          if (v == 0.0) continue;
          double num = static_cast<double>(s) + static_cast<double>(ii);
          double den = static_cast<double>(base_union + one_sided) + static_cast<double>(jj);
          Eb += v * (den == 0.0 ? 1.0 : num / den);
        }
      const double wgt = (A.n / N) * (C.n / N);
      eall.add((b == c ? 1.0 : 2.0) * wgt * Eb);
    }
  }
  // sum over ordered distinct pairs = N^2 E_all - N
  double sum = N * N * eall.value() - N;
  return std::array<double, 2>{sum, N};
}

// Exact counts of improved / worsened ordered pairs of distinct models for the resolution of ONE edge
// (marginal or global) of a product collection, without enumerating pairs. Positions are paired (self
// pairs included: identical copies keep similarity 1, so they never count). The similarity of a pair
// is (s + i) / (u + j) where the other edges contribute the polynomial coefficients (i, j) and the
// resolved edge a status pair (pre) and its image (post). Counts are integers carried in doubles.
// Blocks whose e-claims are all pruned (global, causal, time-blocked) do not take part. Pairs where e
// is applicable in at most one model do not change (one-sided claims ignore the status).
inline std::array<double, 2> closed_counts(Engine& e, const CFWeights& wts, int ed, int t, bool global,
                                           double tol = 1e-12) {
  const size_t nb = e.blocks.size();
  struct CB { size_t b; int pos; };
  std::vector<CB> bl;
  std::vector<std::array<int, 3>> fmap(nb, std::array<int, 3>{-1, -1, -1});
  for (size_t b = 0; b < nb; ++b) {
    const Block& B = e.blocks[b];
    int pos = -1;
    for (size_t i = 0; i < B.edges.size(); ++i)
      if (B.edges[i] == ed) { pos = static_cast<int>(i); break; }
    if (pos < 0) continue;
    double n = 1;
    for (const auto& w : wts[b]) n *= w[0] + w[1] + w[2];
    if (n <= 0) continue;
    if (global) {
      if (t == 1 && e.edir[static_cast<size_t>(ed)] && B.kind[static_cast<size_t>(pos)] == K_INELIG) continue;
      fmap[b] = {t, t, t};
    } else {
      fmap[b] = {t, 1, 2};
    }
    bl.push_back(CB{b, pos});
  }
  auto cl = [](int a, int b, int& sh, int& un) {
    if (a == 0 && b == 0) { sh = 0; un = 0; }
    else if (a == 0 || b == 0) { sh = 0; un = 1; }
    else if (a == b) { sh = 1; un = 1; }
    else { sh = 0; un = 2; }
  };
  double imp = 0, wor = 0;
  std::vector<double> cur, nxt;
  struct SP { double w; int ds0, du0, ds1, du1; };
  for (size_t x = 0; x < bl.size(); ++x) {
    for (size_t y = x; y < bl.size(); ++y) {
      const size_t b = bl[x].b, c = bl[y].b;
      const Block& A = e.blocks[b];
      const Block& C = e.blocks[c];
      const auto& wa = wts[b];
      const auto& wc = wts[c];
      int s = 0, tt = 0;
      u64 both = A.mask & C.mask;
      for (int v = 0; v < e.V; ++v)
        if ((both >> v) & 1ULL) {
          if (A.time[static_cast<size_t>(v)] == C.time[static_cast<size_t>(v)]) ++s; else ++tt;
        }
      const int base_union = popcnt(A.mask | C.mask) + tt;
      std::vector<std::array<double, 4>> g;
      double mult = 1;
      int one_sided = 0;
      size_t i = 0, j = 0;
      while (i < A.edges.size() || j < C.edges.size()) {
        if (j == C.edges.size() || (i < A.edges.size() && A.edges[i] < C.edges[j])) {
          mult *= wa[i][0] + wa[i][1] + wa[i][2]; ++one_sided; ++i;
        } else if (i == A.edges.size() || C.edges[j] < A.edges[i]) {
          mult *= wc[j][0] + wc[j][1] + wc[j][2]; ++one_sided; ++j;
        } else {
          if (static_cast<int>(i) != bl[x].pos || static_cast<int>(j) != bl[y].pos) {
            const auto& p = wa[i];
            const auto& q = wc[j];
            g.push_back({p[1] * q[1] + p[2] * q[2],
                         p[0] * (q[1] + q[2]) + (p[1] + p[2]) * q[0],
                         p[1] * q[2] + p[2] * q[1],
                         p[0] * q[0]});
          }
          ++i; ++j;
        }
      }
      const size_t m = g.size();
      cpp11::check_user_interrupt();
      const size_t Wd = 2 * m + 1;
      cur.assign((m + 1) * Wd, 0.0);
      cur[0] = 1.0;
      for (size_t k = 0; k < m; ++k) {
        nxt.assign((m + 1) * Wd, 0.0);
        for (size_t ii = 0; ii <= k; ++ii)
          for (size_t jj = 0; jj <= 2 * k; ++jj) {
            double v = cur[ii * Wd + jj];
            if (v == 0.0) continue;
            nxt[(ii + 1) * Wd + jj + 1] += v * g[k][0];
            nxt[ii * Wd + jj + 1] += v * g[k][1];
            nxt[ii * Wd + jj + 2] += v * g[k][2];
            nxt[ii * Wd + jj] += v * g[k][3];
          }
        cur.swap(nxt);
      }
      std::vector<SP> sps;
      for (int sa = 0; sa < 3; ++sa)
        for (int sc = 0; sc < 3; ++sc) {
          const double w = wa[static_cast<size_t>(bl[x].pos)][static_cast<size_t>(sa)] *
                           wc[static_cast<size_t>(bl[y].pos)][static_cast<size_t>(sc)];
          if (w == 0) continue;
          SP p{w, 0, 0, 0, 0};
          cl(sa, sc, p.ds0, p.du0);
          cl(fmap[b][static_cast<size_t>(sa)], fmap[c][static_cast<size_t>(sc)], p.ds1, p.du1);
          if (p.ds0 != p.ds1 || p.du0 != p.du1) sps.push_back(p);
        }
      const double fac = (b == c ? 1.0 : 2.0) * mult;
      for (const SP& p : sps)
        for (size_t ii = 0; ii <= m; ++ii)
          for (size_t jj = 0; jj <= 2 * m; ++jj) {
            double v = cur[ii * Wd + jj];
            if (v == 0.0) continue;
            const double num = static_cast<double>(s) + static_cast<double>(ii);
            const double den = static_cast<double>(base_union + one_sided) + static_cast<double>(jj);
            const double d0 = den + p.du0, d1 = den + p.du1;
            const double sb = d0 == 0.0 ? 1.0 : (num + p.ds0) / d0;
            const double sq = d1 == 0.0 ? 1.0 : (num + p.ds1) / d1;
            if (sq > sb + tol) imp += fac * v * p.w;
            else if (sq < sb - tol) wor += fac * v * p.w;
          }
    }
  }
  return std::array<double, 2>{std::round(imp), std::round(wor)};
}
}  // namespace mvq
#endif
