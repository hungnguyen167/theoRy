// cpp11 wrappers around theory::Graph routines. Internal; 1-based node indices.
#include <cpp11.hpp>

#include "mv_graph.h"

namespace {

theory::Graph make_graph(int n, const cpp11::integers& from, const cpp11::integers& to,
                         const cpp11::integers& bfrom, const cpp11::integers& bto) {
  if (n < 0 || n > 64) cpp11::stop("at most 64 nodes are supported");
  if (from.size() != to.size() || bfrom.size() != bto.size())
    cpp11::stop("edge vectors must have equal length");
  theory::Graph g;
  g.n = n;
  g.pa.assign(n, 0);
  g.bi.assign(n, 0);
  auto chk = [n](int v) {
    if (v == NA_INTEGER || v < 1 || v > n) cpp11::stop("node index out of range");
    return v - 1;
  };
  for (R_xlen_t i = 0; i < from.size(); ++i) {
    int u = chk(from[i]), v = chk(to[i]);
    g.pa[v] |= 1ULL << u;
  }
  for (R_xlen_t i = 0; i < bfrom.size(); ++i) {
    int u = chk(bfrom[i]), v = chk(bto[i]);
    g.bi[u] |= 1ULL << v;
    g.bi[v] |= 1ULL << u;
  }
  return g;
}

// interrupt hook of the minimal-separator listing (called every few thousand steps)
void interrupt_tick() { cpp11::check_user_interrupt(); }

int node_arg(int v, int n) {
  if (v == NA_INTEGER || v < 1 || v > n) cpp11::stop("node index out of range");
  return v - 1;
}

cpp11::writable::integers mask_to_index(uint64_t m) {
  cpp11::writable::integers r;
  for (int i = 0; i < 64; ++i)
    if ((m >> i) & 1ULL) r.push_back(i + 1);
  return r;
}

}  // namespace

// n nodes; directed edges from -> to and bidirected edges bfrom <-> bto, all
// 1-based. Returns a list of integer vectors (1-based nodes of each minimal
// adjustment set); an empty list means no set exists, list(integer(0)) means
// the empty set suffices.
[[cpp11::register]]
cpp11::list mv_native_mas_(int n, cpp11::integers from, cpp11::integers to,
                           cpp11::integers bfrom, cpp11::integers bto, int x, int y) {
  theory::Graph g = make_graph(n, from, to, bfrom, bto);
  const int xi = node_arg(x, n), yi = node_arg(y, n);
  theory::Limits lim;
  lim.tick = &interrupt_tick;
  std::vector<uint64_t> sets = theory::minimal_adjustment_sets(g, xi, yi, lim);
  cpp11::writable::list out;
  for (uint64_t s : sets) out.push_back(mask_to_index(s));
  return out;
}

[[cpp11::register]]
bool mv_native_identified_(int n, cpp11::integers from, cpp11::integers to,
                           cpp11::integers bfrom, cpp11::integers bto, int x, int y) {
  theory::Graph g = make_graph(n, from, to, bfrom, bto);
  return theory::identified_flag(g, node_arg(x, n), node_arg(y, n));
}

// Ancestral closure of the 1-based nodes `of`; returns sorted 1-based indices.
[[cpp11::register]]
cpp11::integers mv_native_ancestors_(int n, cpp11::integers from, cpp11::integers to,
                                     cpp11::integers of) {
  cpp11::integers none;
  theory::Graph g = make_graph(n, from, to, none, none);
  uint64_t m = 0;
  for (int v : of) {
    m |= 1ULL << node_arg(v, n);
  }
  return mask_to_index(theory::ancestors(g, m));
}

// Validity of the node set `z` (1-based) as an adjustment set for the total
// effect of x on y (generalised adjustment criterion); test wrapper.
[[cpp11::register]]
bool mv_native_valid_set_(int n, cpp11::integers from, cpp11::integers to,
                          cpp11::integers bfrom, cpp11::integers bto, int x, int y,
                          cpp11::integers z) {
  theory::Graph g = make_graph(n, from, to, bfrom, bto);
  uint64_t m = 0;
  for (int v : z) m |= 1ULL << node_arg(v, n);
  return theory::valid_adjustment_set(g, node_arg(x, n), node_arg(y, n), m);
}
