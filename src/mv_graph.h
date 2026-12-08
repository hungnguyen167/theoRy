// Graph routines for causal multiverses: minimal adjustment sets, the
// identified flag, ancestral closure. Nodes are bits of a uint64_t mask.
#ifndef THEORY_MV_GRAPH_H
#define THEORY_MV_GRAPH_H

#include <cstdint>
#include <vector>

namespace theory {

// n nodes (n <= 64); pa[v] = mask of parents of v (directed edges u -> v);
// bi[v] = mask of nodes joined to v by a bidirected edge (symmetric).
struct Graph {
  int n;
  std::vector<uint64_t> pa;
  std::vector<uint64_t> bi;
};

// Work control of the minimal-separator listing (worst case exponential in the
// number of nodes). The listing counts recursion steps; every `tick_every`
// steps it calls `tick` (if set; the R-facing wrappers pass an interrupt check)
// and it throws std::runtime_error when `max_steps` is exceeded.
struct Limits {
  uint64_t max_steps = 100000000ULL;   // 1e8 recursion steps
  uint64_t tick_every = 4096;
  void (*tick)() = nullptr;
};

// Minimal adjustment sets for the total effect of x on y, equal to
// dagitty::adjustmentSets(type = "minimal", effect = "total") with
// bidirected edges as unobserved common causes. Sorted ascending by mask.
// Empty vector: no adjustment set exists. {0}: the empty set suffices.
std::vector<uint64_t> minimal_adjustment_sets(const Graph& g, int x, int y,
                                              const Limits& limits = Limits());

// Identified flag, spec Prop. 2 (collider-path condition).
bool identified_flag(const Graph& g, int x, int y);

// Ancestral closure of `of` along directed edges (includes `of`).
uint64_t ancestors(const Graph& g, uint64_t of);

// Validity of an adjustment set for the total effect of x on y (generalised
// adjustment criterion of Shpitser, VanderWeele & Robins 2010 and Perkovic et al.
// 2015/2018; bidirected edges are latent common causes): z contains no node of
// Dpcp(x, y) (descendants of the nodes on proper causal paths) and x, y are
// m-separated by z in the proper back-door graph. Equal to
// dagitty::isAdjustmentSet(type = "total"), including its conventions that a
// conditioned x separates trivially and a conditioned y is a target, not a
// blocker. The graph must be a DAG / ADMG (acyclic directed part).
bool valid_adjustment_set(const Graph& g, int x, int y, uint64_t z);

// The same test split for many sets z on one graph: the parts that do not
// depend on z (Dpcp, proper back-door graph) are computed once.
struct AdjustmentContext {
  int x = 0, y = 0;
  int n = 0;
  uint64_t dpcp = 0;               // forbidden nodes
  std::vector<uint64_t> pa, bi;    // proper back-door graph
};
AdjustmentContext adjustment_context(const Graph& g, int x, int y);
// Ancestors of {x, y} u z in the proper back-door graph (the set the separation
// test depends on; validity of z is a function of z, this set and the subgraph
// of the proper back-door graph induced by it).
uint64_t adjustment_ancestors(const AdjustmentContext& c, uint64_t z);
// m-separation of x and y given z in the proper back-door graph, on its
// ancestral subgraph `anc` = adjustment_ancestors(c, z). Does not test Dpcp.
bool adjustment_separated(const AdjustmentContext& c, uint64_t z, uint64_t anc);

}  // namespace theory

#endif
