// Exact k-nearest neighbours by Jaccard distance on the claim table
// (Phase 5, WP 5B). Own packed claim vectors; independent of the engine.
//
// A model is (present, timing, status). Claims (spec 4.1): "v present at time
// t" for every node and observed time, "e causal", "e non-causal" per edge;
// unknown edges make no claim. Similarity (spec 4.2):
//   sim = |K & K'| / (|K| + |K'| - |K & K'| + d),   sim = 1 if the denominator is 0,
//   d = |U & ~A'| + |U' & ~A|  (unknown in one, not applicable in the other).
// Distance = 1 - sim. O(N^2 W) popcounts, O(N k) memory, no N x N storage.
//
// R-callable (internal):
//   cl_pack_(present, timing, status, N, V, E)   packed claim table (pointer);
//        matrices are column-major integer vectors; timing NA for absent
//        nodes; status NA = not applicable, 0 unknown, 1 causal/present,
//        2 non-causal/absent
//   cl_knn_(p, k)        list(idx, dist, smin, smax): N x k matrices, column 1
//        is the model itself (distance 0), the others by increasing distance;
//        ties broken by smaller index. smin / smax: extreme similarity over
//        all pairs of distinct models.
//   cl_sim_row_(p, i)    similarity of model i (1-based) to every model
//   cl_sim_subset_(p, rows)  list(sum, rowsum): sum over ordered distinct
//        pairs among the rows, and per row the sum over the other rows
#include <cpp11.hpp>

#include <algorithm>
#include <cstdint>
#include <map>
#include <memory>
#include <queue>
#include <stdexcept>
#include <utility>
#include <vector>

#include "mv_util.h"

namespace {

using u64 = uint64_t;
inline int pc(u64 x) { return mvq::popcount64(x); }

struct Claims {
  size_t N = 0, WK = 0, WE = 0;
  std::vector<u64> K, U, NA;   // claims, unknown edges, not-applicable edges
  std::vector<int> ksz;

  inline double sim(size_t i, size_t j) const {
    const u64* ki = &K[i * WK];
    const u64* kj = &K[j * WK];
    int sh = 0;
    for (size_t w = 0; w < WK; ++w) sh += pc(ki[w] & kj[w]);
    const u64* ui = &U[i * WE];
    const u64* uj = &U[j * WE];
    const u64* ni = &NA[i * WE];
    const u64* nj = &NA[j * WE];
    int d = 0;
    for (size_t w = 0; w < WE; ++w) d += pc(ui[w] & nj[w]) + pc(uj[w] & ni[w]);
    int den = ksz[i] + ksz[j] - sh + d;
    return den == 0 ? 1.0 : static_cast<double>(sh) / static_cast<double>(den);
  }
};

struct Nb {
  double sim;
  int idx;
};
// a is better than b: higher similarity, then smaller index
inline bool better(const Nb& a, const Nb& b) {
  return a.sim > b.sim || (a.sim == b.sim && a.idx < b.idx);
}
struct WorstOnTop {
  bool operator()(const Nb& a, const Nb& b) const { return better(a, b); }
};
using Heap = std::priority_queue<Nb, std::vector<Nb>, WorstOnTop>;

SEXP claims_tag() { return Rf_install("theoRy_claims"); }

Claims& get_claims(SEXP p) {
  if (TYPEOF(p) != EXTPTRSXP || R_ExternalPtrTag(p) != claims_tag())
    throw std::runtime_error("not a claim table object");
  void* a = R_ExternalPtrAddr(p);
  if (!a) throw std::runtime_error("claim table pointer is not valid (was it saved and reloaded?)");
  return *static_cast<Claims*>(a);
}

void knn_loop(const Claims& c, std::vector<Heap>& heaps, size_t kn, double& smin, double& smax) {
  const size_t N = c.N;
  std::vector<double> thr(N, -1.0);   // similarity of the worst kept neighbour (-1: heap not full)
  auto offer = [&](size_t a, double s, int who) {
    if (s < thr[a]) return;
    Nb nb{s, who};
    Heap& h = heaps[a];
    if (h.size() < kn) {
      h.push(nb);
    } else if (better(nb, h.top())) {
      h.pop();
      h.push(nb);
    } else {
      return;
    }
    if (h.size() == kn) thr[a] = h.top().sim;
  };
  for (size_t i = 0; i < N; ++i) {
    if ((i & 255) == 0) cpp11::check_user_interrupt();
    for (size_t j = i + 1; j < N; ++j) {
      double s = c.sim(i, j);
      if (s < smin) smin = s;
      if (s > smax) smax = s;
      if (kn == 0) continue;
      offer(i, s, static_cast<int>(j));
      offer(j, s, static_cast<int>(i));
    }
  }
}

}  // namespace

[[cpp11::register]]
SEXP cl_pack_(cpp11::integers present, cpp11::integers timing, cpp11::integers status,
              int N, int V, int E) {
  if (N == NA_INTEGER || V == NA_INTEGER || E == NA_INTEGER || N < 0 || V < 0 || E < 0)
    throw std::runtime_error("negative or missing dimension");
  if (present.size() != static_cast<R_xlen_t>(N) * V || timing.size() != present.size() ||
      status.size() != static_cast<R_xlen_t>(N) * E)
    throw std::runtime_error("matrix size does not match N, V, E");
  for (R_xlen_t i = 0; i < status.size(); ++i) {
    const int s = status[i];
    if (s != NA_INTEGER && s != 0 && s != 1 && s != 2)
      throw std::runtime_error("status must be NA (not applicable), 0 (unknown), 1 (causal / present) or 2 (non-causal / absent)");
  }
  std::unique_ptr<Claims> c(new Claims());
  c->N = static_cast<size_t>(N);
  // distinct observed times per node
  std::vector<std::map<int, size_t>> tmap(static_cast<size_t>(V));
  size_t nbits = 0;
  for (int j = 0; j < V; ++j)
    for (int i = 0; i < N; ++i) {
      R_xlen_t ix = i + static_cast<R_xlen_t>(N) * j;
      if (present[ix] == 1 && timing[ix] != NA_INTEGER) {
        auto& m = tmap[static_cast<size_t>(j)];
        if (m.find(timing[ix]) == m.end()) m.emplace(timing[ix], 0);
      }
    }
  for (int j = 0; j < V; ++j)
    for (auto& kv : tmap[static_cast<size_t>(j)]) kv.second = nbits++;
  const size_t edge0 = nbits;
  nbits += 2 * static_cast<size_t>(E);
  c->WK = std::max<size_t>(1, (nbits + 63) / 64);
  c->WE = std::max<size_t>(1, (static_cast<size_t>(E) + 63) / 64);
  c->K.assign(c->N * c->WK, 0);
  c->U.assign(c->N * c->WE, 0);
  c->NA.assign(c->N * c->WE, 0);
  c->ksz.assign(c->N, 0);
  for (int i = 0; i < N; ++i) {
    u64* k = &c->K[static_cast<size_t>(i) * c->WK];
    u64* u = &c->U[static_cast<size_t>(i) * c->WE];
    u64* na = &c->NA[static_cast<size_t>(i) * c->WE];
    for (int j = 0; j < V; ++j) {
      R_xlen_t ix = i + static_cast<R_xlen_t>(N) * j;
      if (present[ix] == 1 && timing[ix] != NA_INTEGER) {
        size_t b = tmap[static_cast<size_t>(j)][timing[ix]];
        k[b / 64] |= 1ULL << (b % 64);
      }
    }
    for (int e = 0; e < E; ++e) {
      int s = status[i + static_cast<R_xlen_t>(N) * e];
      if (s == NA_INTEGER) {
        na[e / 64] |= 1ULL << (e % 64);
      } else if (s == 0) {
        u[e / 64] |= 1ULL << (e % 64);
      } else if (s == 1 || s == 2) {
        size_t b = edge0 + 2 * static_cast<size_t>(e) + (s == 2 ? 1 : 0);
        k[b / 64] |= 1ULL << (b % 64);
      }
    }
    int sz = 0;
    for (size_t w = 0; w < c->WK; ++w) sz += pc(k[w]);
    c->ksz[static_cast<size_t>(i)] = sz;
  }
  cpp11::external_pointer<Claims> p(c.release());
  R_SetExternalPtrTag(p, claims_tag());
  return p;
}

[[cpp11::register]]
cpp11::list cl_knn_(SEXP ptr, int k) {
  Claims& c = get_claims(ptr);
  const size_t N = c.N;
  if (k < 1) throw std::runtime_error("k must be at least 1");
  const size_t kk = std::min<size_t>(static_cast<size_t>(k), N);
  const size_t kn = kk - 1;   // neighbours besides the model itself
  std::vector<Heap> heaps(N);
  double smin = 2.0, smax = -1.0;
  knn_loop(c, heaps, kn, smin, smax);
  cpp11::writable::integers idx(static_cast<R_xlen_t>(N * kk));
  cpp11::writable::doubles dist(static_cast<R_xlen_t>(N * kk));
  std::vector<Nb> tmp;
  for (size_t i = 0; i < N; ++i) {
    tmp.clear();
    Heap& h = heaps[i];
    while (!h.empty()) { tmp.push_back(h.top()); h.pop(); }
    std::reverse(tmp.begin(), tmp.end());   // worst first -> best first
    idx[static_cast<R_xlen_t>(i)] = static_cast<int>(i) + 1;
    dist[static_cast<R_xlen_t>(i)] = 0.0;
    for (size_t t = 0; t < tmp.size(); ++t) {
      idx[static_cast<R_xlen_t>(i + N * (t + 1))] = tmp[t].idx + 1;
      dist[static_cast<R_xlen_t>(i + N * (t + 1))] = 1.0 - tmp[t].sim;
    }
  }
  using namespace cpp11::literals;
  cpp11::writable::list out({"idx"_nm = cpp11::as_sexp(idx), "dist"_nm = cpp11::as_sexp(dist),
                             "smin"_nm = cpp11::as_sexp(N > 1 ? smin : NA_REAL),
                             "smax"_nm = cpp11::as_sexp(N > 1 ? smax : NA_REAL)});
  return out;
}

[[cpp11::register]]
cpp11::doubles cl_sim_row_(SEXP ptr, int i) {
  Claims& c = get_claims(ptr);
  if (i < 1 || static_cast<size_t>(i) > c.N) throw std::runtime_error("model index out of range");
  cpp11::writable::doubles out(static_cast<R_xlen_t>(c.N));
  for (size_t j = 0; j < c.N; ++j)
    out[static_cast<R_xlen_t>(j)] = (j == static_cast<size_t>(i - 1)) ? 1.0 : c.sim(static_cast<size_t>(i - 1), j);
  return out;
}

[[cpp11::register]]
cpp11::list cl_sim_subset_(SEXP ptr, cpp11::integers rows) {
  Claims& c = get_claims(ptr);
  const size_t n = static_cast<size_t>(rows.size());
  std::vector<size_t> r(n);
  for (size_t a = 0; a < n; ++a) {
    if (rows[static_cast<R_xlen_t>(a)] < 1 || static_cast<size_t>(rows[static_cast<R_xlen_t>(a)]) > c.N)
      throw std::runtime_error("row index out of range");
    r[a] = static_cast<size_t>(rows[static_cast<R_xlen_t>(a)] - 1);
  }
  std::vector<mvq::Sum> rs(n);
  mvq::Sum tot;
  for (size_t a = 0; a < n; ++a) {
    if ((a & 255) == 0) cpp11::check_user_interrupt();
    for (size_t b = a + 1; b < n; ++b) {
      double s = c.sim(r[a], r[b]);
      rs[a].add(s);
      rs[b].add(s);
      tot.add(2.0 * s);
    }
  }
  cpp11::writable::doubles rowsum(static_cast<R_xlen_t>(n));
  for (size_t a = 0; a < n; ++a) rowsum[static_cast<R_xlen_t>(a)] = rs[a].value();
  using namespace cpp11::literals;
  cpp11::writable::list out({"sum"_nm = cpp11::as_sexp(tot.value()),
                             "rowsum"_nm = cpp11::as_sexp(rowsum)});
  return out;
}
