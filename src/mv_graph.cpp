// Minimal adjustment sets via the proper back-door graph and minimal
// separators of the moralised ancestral graph (van der Zander, Liskiewicz &
// Textor 2014, 2019; Richardson 2003 for the augmented graph of ADMGs;
// listing of minimal separators in the spirit of Takata 2010).
#include "mv_graph.h"

#include <algorithm>
#include <stdexcept>
#include <string>

namespace theory {

namespace {

inline int lowbit_index(uint64_t m) {
  int i = 0;
  while (!((m >> i) & 1ULL)) ++i;
  return i;
}

inline uint64_t bit(int i) { return 1ULL << i; }

void check_graph(const Graph& g, int x, int y) {
  if (g.n < 0 || g.n > 64) throw std::invalid_argument("at most 64 nodes are supported");
  if (static_cast<int>(g.pa.size()) != g.n || static_cast<int>(g.bi.size()) != g.n)
    throw std::invalid_argument("pa and bi must have length n");
  if (x < 0 || y < 0 || x >= g.n || y >= g.n || x == y)
    throw std::invalid_argument("x and y must be distinct nodes of the graph");
  if (g.n < 64) {
    const uint64_t outside = ~((1ULL << g.n) - 1);
    for (int v = 0; v < g.n; ++v)
      if ((g.pa[v] | g.bi[v]) & outside) throw std::invalid_argument("edge endpoint outside the node set");
  }
}

uint64_t ancestors_of(const std::vector<uint64_t>& pa, uint64_t of) {
  uint64_t anc = of, frontier = of;
  while (frontier) {
    uint64_t next = 0;
    uint64_t f = frontier;
    while (f) {
      int v = lowbit_index(f);
      f &= f - 1;
      next |= pa[v];
    }
    frontier = next & ~anc;
    anc |= next;
  }
  return anc;
}

uint64_t descendants_of(const std::vector<uint64_t>& ch, uint64_t of) {
  return ancestors_of(ch, of);
}

// Nodes reachable from `start` in the undirected graph `adj`, never entering
// `blocked` (start itself is always included).
uint64_t reach(const std::vector<uint64_t>& adj, int start, uint64_t blocked) {
  uint64_t seen = bit(start), frontier = seen;
  while (frontier) {
    uint64_t next = 0;
    uint64_t f = frontier;
    while (f) {
      int v = lowbit_index(f);
      f &= f - 1;
      next |= adj[v];
    }
    next &= ~seen & ~blocked;
    seen |= next;
    frontier = next;
  }
  return seen;
}

struct Lister {
  const std::vector<uint64_t>& adj;
  int x, y;
  std::vector<uint64_t> out;
  const Limits& lim;
  uint64_t steps = 0;

  Lister(const std::vector<uint64_t>& a, int x_, int y_, const Limits& l) : adj(a), x(x_), y(y_), lim(l) {}

  // All minimal x-y separators Z with I <= Z <= R.
  void run(uint64_t I, uint64_t R) {
    if (++steps > lim.max_steps)
      throw std::runtime_error(
          "the search for minimal adjustment sets exceeded its work limit (" + std::to_string(lim.max_steps) +
          " steps); the graph is too dense for exact enumeration");
    if (lim.tick && steps % lim.tick_every == 0) lim.tick();
    uint64_t cx = reach(adj, x, I);
    if (!(cx & bit(y))) {
      // I separates; the only candidate is I itself, kept if every node is needed.
      uint64_t cy = reach(adj, y, I);
      uint64_t w = I;
      while (w) {
        int v = lowbit_index(w);
        w &= w - 1;
        if (!(adj[v] & cx) || !(adj[v] & cy)) return;
      }
      out.push_back(I);
      return;
    }
    // I does not separate: more nodes must come from R \ I. A node can lie in a
    // minimal separator only if it has a neighbour in the component of x after
    // removing I (that component only shrinks as nodes are added); others are
    // dropped from R.
    uint64_t cand = 0;
    uint64_t rest = R & ~I;
    while (rest) {
      int v = lowbit_index(rest);
      rest &= rest - 1;
      if (adj[v] & cx) cand |= bit(v);
    }
    R = I | cand;
    if (reach(adj, x, R) & bit(y)) return;  // R does not separate
    uint64_t pick = R & ~I;
    if (!pick) return;
    int v = lowbit_index(pick);
    run(I | bit(v), R);
    run(I, R & ~bit(v));
  }
};

}  // namespace

uint64_t ancestors(const Graph& g, uint64_t of) {
  if (g.n < 0 || g.n > 64) throw std::invalid_argument("at most 64 nodes are supported");
  if (static_cast<int>(g.pa.size()) != g.n) throw std::invalid_argument("pa must have length n");
  return ancestors_of(g.pa, of);
}

bool identified_flag(const Graph& g, int x, int y) {
  check_graph(g, x, y);
  if (!(g.pa[y] & bit(x))) return false;
  if (g.bi[x] & bit(y)) return false;
  uint64_t others = (g.n == 64 ? ~0ULL : (bit(g.n) - 1)) & ~bit(x) & ~bit(y);
  if (!others) return true;
  std::vector<uint64_t> ch(g.n, 0);
  for (int v = 0; v < g.n; ++v) {
    uint64_t p = g.pa[v];
    while (p) {
      int u = lowbit_index(p);
      p &= p - 1;
      ch[u] |= bit(v);
    }
  }
  // Bidirected components among the other nodes.
  std::vector<uint64_t> badj(g.n, 0);
  for (int v = 0; v < g.n; ++v) badj[v] = g.bi[v] & others;
  std::vector<uint64_t> comp(g.n, 0);
  uint64_t left = others;
  while (left) {
    int s = lowbit_index(left);
    uint64_t c = reach(badj, s, 0);
    uint64_t m = c;
    while (m) {
      int v = lowbit_index(m);
      m &= m - 1;
      comp[v] = c;
    }
    left &= ~c;
  }
  auto heads = [&](int v) {
    uint64_t h = (ch[v] | g.bi[v]) & others, r = 0;
    while (h) {
      int u = lowbit_index(h);
      h &= h - 1;
      r |= comp[u];
    }
    return r;
  };
  return (heads(x) & heads(y)) == 0;
}

AdjustmentContext adjustment_context(const Graph& g, int x, int y) {
  check_graph(g, x, y);
  std::vector<uint64_t> ch(g.n, 0);
  for (int v = 0; v < g.n; ++v) {
    uint64_t p = g.pa[v];
    while (p) {
      int u = lowbit_index(p);
      p &= p - 1;
      ch[u] |= bit(v);
    }
  }
  AdjustmentContext c;
  c.x = x;
  c.y = y;
  c.n = g.n;
  uint64_t anc_y = ancestors_of(g.pa, bit(y));
  uint64_t dec_x = descendants_of(ch, bit(x)) & ~bit(x);
  uint64_t causal = dec_x & anc_y;   // nodes on proper causal paths (y included when x is its ancestor)
  c.dpcp = causal ? descendants_of(ch, causal) : 0;
  c.pa = g.pa;
  c.bi = g.bi;
  uint64_t first = ch[x] & causal;   // heads of the first edges of causal paths
  while (first) {
    int k = lowbit_index(first);
    first &= first - 1;
    c.pa[k] &= ~bit(x);
  }
  return c;
}

uint64_t adjustment_ancestors(const AdjustmentContext& c, uint64_t z) {
  return ancestors_of(c.pa, bit(c.x) | bit(c.y) | z);
}

bool adjustment_separated(const AdjustmentContext& c, uint64_t z, uint64_t A) {
  // dagitty convention: a conditioned exposure separates trivially
  if (z & bit(c.x)) return true;
  std::vector<uint64_t> adj(c.n, 0);
  std::vector<uint64_t> badj(c.n, 0);
  uint64_t left = A;
  for (uint64_t m = A; m;) {
    int v = lowbit_index(m);
    m &= m - 1;
    badj[v] = c.bi[v] & A;
  }
  while (left) {
    int s = lowbit_index(left);
    uint64_t d = reach(badj, s, 0);
    uint64_t nb = d;
    uint64_t m = d;
    while (m) {
      int v = lowbit_index(m);
      m &= m - 1;
      nb |= c.pa[v];
    }
    nb &= A;
    uint64_t t = nb;
    while (t) {
      int v = lowbit_index(t);
      t &= t - 1;
      adj[v] |= nb & ~bit(v);
    }
    left &= ~d;
  }
  // a conditioned outcome is the target of the search, not a blocker
  return !(reach(adj, c.x, z & ~bit(c.y)) & bit(c.y));
}

bool valid_adjustment_set(const Graph& g, int x, int y, uint64_t z) {
  check_graph(g, x, y);
  if (g.n < 64 && (z >> g.n)) throw std::invalid_argument("z contains a node outside the graph");
  AdjustmentContext c = adjustment_context(g, x, y);
  if (z & c.dpcp) return false;
  return adjustment_separated(c, z, adjustment_ancestors(c, z));
}

std::vector<uint64_t> minimal_adjustment_sets(const Graph& g, int x, int y, const Limits& limits) {
  check_graph(g, x, y);
  const uint64_t all = (g.n == 64 ? ~0ULL : (bit(g.n) - 1));
  std::vector<uint64_t> ch(g.n, 0);
  for (int v = 0; v < g.n; ++v) {
    uint64_t p = g.pa[v];
    while (p) {
      int u = lowbit_index(p);
      p &= p - 1;
      ch[u] |= bit(v);
    }
  }
  // Nodes on causal paths from x to y (excluding x), their descendants (Dpcp),
  // and the proper back-door graph (first edges of causal paths removed).
  uint64_t anc_y = ancestors_of(g.pa, bit(y));
  uint64_t dec_x = descendants_of(ch, bit(x)) & ~bit(x);
  uint64_t causal = dec_x & anc_y;
  uint64_t dpcp = causal ? descendants_of(ch, causal) : 0;
  std::vector<uint64_t> pa = g.pa;
  uint64_t first = ch[x] & causal;
  while (first) {
    int c = lowbit_index(first);
    first &= first - 1;
    pa[c] &= ~bit(x);
  }
  uint64_t A = ancestors_of(pa, bit(x) | bit(y));
  // Augmented (moral) graph of the ancestral subgraph.
  std::vector<uint64_t> adj(g.n, 0);
  auto clique = [&](uint64_t m) {
    uint64_t t = m;
    while (t) {
      int v = lowbit_index(t);
      t &= t - 1;
      adj[v] |= m & ~bit(v);
    }
  };
  std::vector<uint64_t> badj(g.n, 0);
  for (int v = 0; v < g.n; ++v) badj[v] = g.bi[v] & A;
  uint64_t left = A;
  while (left) {
    int s = lowbit_index(left);
    uint64_t d = reach(badj, s, 0);
    uint64_t nb = d;
    uint64_t m = d;
    while (m) {
      int v = lowbit_index(m);
      m &= m - 1;
      nb |= pa[v];
    }
    clique(nb & A);
    left &= ~d;
  }
  if (adj[x] & bit(y)) return {};
  uint64_t R = A & all & ~dpcp & ~bit(x) & ~bit(y);
  if (reach(adj, x, R) & bit(y)) return {};
  Lister L(adj, x, y, limits);
  L.run(0, R);
  std::sort(L.out.begin(), L.out.end());
  return L.out;
}

}  // namespace theory
