// theoRy multiverse engine core (Phase 3, WP C).
//
// One engine for every collection. A model is (block, code):
//   * a block = (present-node mask, timing of the present nodes, the
//     applicable edges = registry edges with both endpoints present);
//   * every applicable edge has a *closure* status set:
//       free directed, time-eligible   {unknown, causal, non-causal}  radix 3
//       free directed, time-ineligible {non-causal}                  radix 1
//       free bidirected                {present, absent}             radix 2
//       fixed                          {causal}                      radix 1
//     (digit values: unknown 0, causal 1, non-causal 2; present 0, absent 1);
//   * code = mixed-radix number over the closure digits of the block, the
//     first applicable edge (registry order) being the most significant.
// Profiles, completions and crux siblings live in this closure space, so they
// always exist even when they are not in the collection (auxiliary models:
// computed, not counted; spec section 8).
//
// A collection says which codes of which blocks are members:
//   * product:  every code whose digits lie in the user's status lists
//               (edge_digits, bi_digits), minus an exclusion list of global
//               member positions (0-based positions in the full product);
//   * explicit: one (block, code) per model row, from the Phase 2 matrices.
//
// Profile of a model = (MAS collection id, identified, Z mask). MAS
// collections are interned (sorted vector of node masks -> int id); MAS of a
// resolved graph is cached by the ancestral subgraph of {X, Y} (spec Prop. 5);
// partial models use the recursion of spec 5.3 (meet of the two branches of
// the first unknown edge); identified is the AND of the branches (= Prop. 3).
// A class = interned (MAS id, identified, Z mask).
//
// Strategies for the per-(block, code) memo: dense (uint32 array over the
// whole closure of a block, used when the total closure size <= dense_limit
// (and <= kDenseMax = 5e8 entries = 2 GB) and the collection is a product) or
// hash (unordered_map, on demand).
//
// Similarity: exact streamed sums over packed claim bit vectors (never an
// N x N matrix) and the closed form of spec 4.3 with the timing claim.
//
// R-callable functions (all internal; blocks are 1-based, codes are doubles,
// class ids are 0-based engine ids unless stated otherwise):
//   mvc_new_product_(reg, bl_present, bl_time, nblocks, edge_digits, bi_digits,
//                    excluded, dense_limit, strategy)          -> engine
//   mvc_new_explicit_(reg, present, timing, status, nrow,
//                     dense_limit, strategy)                   -> engine
//     reg = list(V, names, src, tgt, directed, fixed, x, y) (1-based nodes);
//     matrices are passed column-major as integer vectors; bl_time / timing
//     use NA for absent nodes; status uses NA for not applicable and
//     0 unknown / 1 causal or present / 2 non-causal or absent.
//   mvc_n_models_(e)                    number of members (double)
//   mvc_blocks_(e)                      list(size, n_members, offset, dense)
//   mvc_run_(e)                         classify all members (idempotent);
//                                       returns the stats list
//   mvc_class_of_(e)                    int per member (0-based class id)
//   mvc_classes_(e)                     list(mas, identified, z, n)
//   mvc_mas_(e, ids)                    MAS collections as lists of 1-based
//                                       node index vectors (ids 0-based)
//   mvc_profile_(e, block, code)        0-based class id, vectorised, lazy
//   mvc_decode_(e, block, code)         int status per registry edge (NA =
//                                       not applicable), one code
//   mvc_encode_(e, block, status)       inverse of decode (double)
//   mvc_member_codes_(e)                list(block, code) per member
//   mvc_compat_(e)                      list(mas, identified) dyad counts
//   mvc_sim_exact_(e)                   sum of similarity over ordered
//                                       distinct member pairs (streamed)
//   mvc_sim_row_(e, block, code)        sum over all members of sim(member,
//                                       reference); includes the self term 1
//                                       when the reference is a member
//   mvc_sim_subset_(e, rows)            sum over ordered distinct pairs among
//                                       the given members (1-based rows)
//   mvc_sim_closed_(e, w)               closed form (spec 4.3) of the sum over
//                                       ordered distinct pairs; w = list() for
//                                       the collection's own status lists, or
//                                       one numeric (m_b x 3) weight matrix
//                                       per block (columns unknown, causal,
//                                       non-causal; weights may be 0 or 2)
//   mvc_stats_(e)                       counters
//   Sampled mode (end of file): mvc_sample_draw_, mvc_sample_new_,
//   mvc_sample_classes_, mvc_sample_decode_, mvc_sample_candidates_,
//   mvc_sample_branch_, mvc_sample_sim_, mvc_sample_sim_post_
#include <cpp11.hpp>
#include "mv_engine.h"

using namespace mvq;

namespace {

void choose_strategy(Engine& e, double dense_limit, const std::string& strategy) {
  double total = 0;
  for (const auto& b : e.blocks) total += static_cast<double>(b.size);
  // memory cap of the dense memo: 5e8 uint32 entries (2 GB), whatever dense_limit says
  constexpr double kDenseMax = 5e8;
  bool dense;
  if (strategy == "dense") dense = true;
  else if (strategy == "hash") dense = false;
  else if (strategy == "auto") dense = e.product && total <= std::min(dense_limit, kDenseMax);
  else throw std::runtime_error("strategy must be auto, dense or hash");
  if (dense && total > kDenseMax)
    throw std::runtime_error("closure too large for the dense strategy (more than 5e8 entries); use strategy = \"hash\"");
  for (auto& b : e.blocks) b.dense = dense;
  e.want_dense = dense;
}

}  // namespace

[[cpp11::register]]
SEXP mvc_new_product_(cpp11::list reg, cpp11::integers bl_present, cpp11::integers bl_time,
                      int nblocks, cpp11::integers edge_digits, cpp11::integers bi_digits,
                      cpp11::doubles excluded, double dense_limit, std::string strategy) {
  std::unique_ptr<Engine> e(new Engine());
  parse_registry(*e, reg);
  e->product = true;
  if (nblocks == NA_INTEGER || nblocks < 1) throw std::runtime_error("a multiverse needs at least one block");
  const size_t B = static_cast<size_t>(nblocks);
  const size_t V = static_cast<size_t>(e->V);
  if (bl_present.size() != static_cast<R_xlen_t>(B * V) || bl_time.size() != static_cast<R_xlen_t>(B * V))
    throw std::runtime_error("block matrices have the wrong size");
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
  u64 total = 0;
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
    Block& blk = e->blocks[b];
    e->make_block(blk, mask, time);
    u64 nm = 1;
    for (size_t i = 0; i < blk.edges.size(); ++i) {
      u64 len = 1;
      switch (blk.kind[i]) {
        case K_ELIG: blk.lists.push_back(el); len = el.size(); break;
        case K_BI: blk.lists.push_back(bl); len = bl.size(); break;
        default: blk.lists.push_back(std::vector<uint8_t>{0}); break;
      }
      if (nm > kTwo63 / len) throw std::runtime_error("a block has 2^63 or more models");
      nm *= len;
    }
    blk.n_members = nm;
    blk.offset = total;
    if (total > kTwo63 - nm) throw std::runtime_error("the collection has 2^63 or more models");
    total += nm;
  }
  std::vector<u64> ex;
  for (double d : excluded) {
    if (!(d >= 1) || d > static_cast<double>(total) || d >= kTwo53 || d != std::floor(d))
      throw std::runtime_error("excluded position out of range");
    ex.push_back(static_cast<u64>(d) - 1);
  }
  std::sort(ex.begin(), ex.end());
  ex.erase(std::unique(ex.begin(), ex.end()), ex.end());
  e->excluded = ex;
  e->N = total - static_cast<u64>(ex.size());
  choose_strategy(*e, dense_limit, strategy);
  cpp11::external_pointer<Engine> p(e.release());
  return tag_pointer(p, engine_tag());
}

[[cpp11::register]]
SEXP mvc_new_explicit_(cpp11::list reg, cpp11::integers present, cpp11::integers timing,
                       cpp11::integers status, int nrow, double dense_limit, std::string strategy) {
  std::unique_ptr<Engine> e(new Engine());
  parse_registry(*e, reg);
  e->product = false;
  if (nrow == NA_INTEGER || nrow < 0) throw std::runtime_error("nrow must be a non-negative integer");
  const size_t N = static_cast<size_t>(nrow), V = static_cast<size_t>(e->V),
               E = static_cast<size_t>(e->E);
  if (present.size() != static_cast<R_xlen_t>(N * V) || timing.size() != static_cast<R_xlen_t>(N * V) ||
      status.size() != static_cast<R_xlen_t>(N * E))
    throw std::runtime_error("model matrices have the wrong size");
  std::map<std::vector<int>, uint32_t> bmap;
  e->mem_block.resize(N);
  e->mem_code.resize(N);
  for (size_t i = 0; i < N; ++i) {
    std::vector<int> time(V, -1);
    u64 mask = 0;
    for (size_t v = 0; v < V; ++v) {
      if (present[static_cast<R_xlen_t>(i + v * N)] != 0) {
        mask |= bit(static_cast<int>(v));
        int t = timing[static_cast<R_xlen_t>(i + v * N)];
        if (t == NA_INTEGER) throw std::runtime_error("present node without time");
        time[v] = t;
      }
    }
    if (!((mask >> e->x) & 1ULL) || !((mask >> e->y) & 1ULL))
      throw std::runtime_error("exposure and outcome must be present in every model");
    auto it = bmap.find(time);
    if (it == bmap.end()) {
      it = bmap.emplace(time, static_cast<uint32_t>(e->blocks.size())).first;
      e->blocks.emplace_back();
      e->make_block(e->blocks.back(), mask, time);
    }
    const Block& blk = e->blocks[it->second];
    u64 code = 0;
    for (size_t k = 0; k < blk.edges.size(); ++k) {
      int st = status[static_cast<R_xlen_t>(i + static_cast<size_t>(blk.edges[k]) * N)];
      if (st == NA_INTEGER) throw std::runtime_error("missing status for an applicable edge");
      unsigned d = 0;
      switch (blk.kind[k]) {
        case K_FIXED:
          if (st != 1) throw std::runtime_error("a fixed edge must be causal");
          break;
        case K_INELIG:
          if (st != 2) throw std::runtime_error("a time-ineligible edge must be non-causal");
          break;
        case K_ELIG:
          if (st < 0 || st > 2) throw std::runtime_error("bad edge status");
          d = static_cast<unsigned>(st);
          break;
        default:
          if (st != 1 && st != 2) throw std::runtime_error("a bidirected edge is present or absent");
          d = st == 1 ? 0u : 1u;
      }
      code += d * blk.stride[k];
    }
    e->mem_block[i] = it->second;
    e->mem_code[i] = code;
  }
  e->N = N;
  choose_strategy(*e, dense_limit, strategy);
  cpp11::external_pointer<Engine> p(e.release());
  return tag_pointer(p, engine_tag());
}

[[cpp11::register]]
double mvc_n_models_(SEXP ptr) { return static_cast<double>(get_engine(ptr).N); }

[[cpp11::register]]
cpp11::list mvc_blocks_(SEXP ptr) {
  Engine& e = get_engine(ptr);
  size_t B = e.blocks.size();
  cpp11::writable::doubles size(B), nm(B), off(B);
  cpp11::writable::integers ne(B);
  for (size_t b = 0; b < B; ++b) {
    size[static_cast<R_xlen_t>(b)] = static_cast<double>(e.blocks[b].size);
    nm[static_cast<R_xlen_t>(b)] = static_cast<double>(e.blocks[b].n_members);
    off[static_cast<R_xlen_t>(b)] = static_cast<double>(e.blocks[b].offset);
    ne[static_cast<R_xlen_t>(b)] = static_cast<int>(e.blocks[b].edges.size());
  }
  using namespace cpp11::literals;
  return cpp11::writable::list({"size"_nm = size, "n_members"_nm = nm, "offset"_nm = off,
                                "n_edges"_nm = ne, "dense"_nm = e.want_dense});
}

[[cpp11::register]]
cpp11::list mvc_run_(SEXP ptr) {
  Engine& e = get_numeric_engine(ptr);
  e.run();
  using namespace cpp11::literals;
  return cpp11::writable::list(
      {"n_models"_nm = static_cast<double>(e.N),
       "n_auxiliary"_nm = static_cast<double>(e.n_res_reached - e.n_res_members)});
}

[[cpp11::register]]
cpp11::integers mvc_class_of_(SEXP ptr) {
  Engine& e = get_numeric_engine(ptr);
  if (e.N >= 2147483647ULL) throw std::runtime_error("too many models for a per-model class vector");
  cpp11::writable::integers out(static_cast<R_xlen_t>(e.N));
  e.for_each_member([&](u64 i, int b, u64 code) { out[static_cast<R_xlen_t>(i)] = e.cls(b, code, false); });
  return out;
}

[[cpp11::register]]
cpp11::list mvc_classes_(SEXP ptr) {
  Engine& e = get_engine(ptr);
  size_t K = e.classes.size();
  cpp11::writable::integers mas(K);
  cpp11::writable::logicals id(K);
  cpp11::writable::strings z(K);
  cpp11::writable::doubles n(K);
  std::vector<int> ord(static_cast<size_t>(e.V));
  for (int v = 0; v < e.V; ++v) ord[static_cast<size_t>(v)] = v;
  std::sort(ord.begin(), ord.end(), [&](int a, int b) { return e.names[static_cast<size_t>(a)] < e.names[static_cast<size_t>(b)]; });
  for (size_t k = 0; k < K; ++k) {
    R_xlen_t i = static_cast<R_xlen_t>(k);
    mas[i] = e.classes[k].mas;
    id[i] = e.classes[k].ident;
    std::string s;
    for (int v : ord)
      if ((e.classes[k].z >> v) & 1ULL) {
        if (!s.empty()) s += ",";
        s += e.names[static_cast<size_t>(v)];
      }
    z[i] = s;
    n[i] = k < e.class_n.size() ? e.class_n[k] : 0.0;
  }
  using namespace cpp11::literals;
  return cpp11::writable::list({"mas"_nm = mas, "identified"_nm = id, "z"_nm = z, "n"_nm = n});
}

[[cpp11::register]]
cpp11::list mvc_mas_(SEXP ptr, cpp11::integers ids) {
  Engine& e = get_engine(ptr);
  cpp11::writable::list out;
  for (int id : ids) {
    if (id < 0 || static_cast<size_t>(id) >= e.mas_sets.size()) throw std::runtime_error("unknown MAS id");
    cpp11::writable::list sets;
    for (u64 s : e.mas_sets[static_cast<size_t>(id)]) {
      cpp11::writable::integers v;
      for (int i = 0; i < e.V; ++i)
        if ((s >> i) & 1ULL) v.push_back(i + 1);
      sets.push_back(v);
    }
    out.push_back(sets);
  }
  return out;
}

[[cpp11::register]]
cpp11::integers mvc_profile_(SEXP ptr, cpp11::integers block, cpp11::doubles code) {
  Engine& e = get_numeric_engine(ptr);
  if (block.size() != code.size()) throw std::runtime_error("block and code must have equal length");
  cpp11::writable::integers out(block.size());
  for (R_xlen_t i = 0; i < block.size(); ++i) {
    const int b = index0(block[i], e.blocks.size(), "block");
    out[i] = e.cls(b, checked_u64(code[i], kTwo53, "code"), false);
    if ((i & 0xFFFF) == 0xFFFF) cpp11::check_user_interrupt();
  }
  return out;
}

[[cpp11::register]]
cpp11::integers mvc_decode_(SEXP ptr, int block, double code) {
  Engine& e = get_engine(ptr);
  const int b = index0(block, e.blocks.size(), "block");
  const Block& B = e.blocks[static_cast<size_t>(b)];
  const u64 cd = checked_u64(code, kTwo53, "code");
  if (cd >= B.size) throw std::runtime_error("code outside the closure");
  cpp11::writable::integers out(e.E);
  for (int i = 0; i < e.E; ++i) out[i] = NA_INTEGER;
  for (size_t i = 0; i < B.edges.size(); ++i)
    out[B.edges[i]] = Engine::status_of(B.kind[i], e.digit_at(B, i, cd));
  return out;
}

[[cpp11::register]]
double mvc_encode_(SEXP ptr, int block, cpp11::integers status) {
  Engine& e = get_engine(ptr);
  const int b = index0(block, e.blocks.size(), "block");
  const Block& B = e.blocks[static_cast<size_t>(b)];
  if (status.size() != e.E) throw std::runtime_error("status must have one entry per registry edge");
  u64 code = 0;
  for (size_t k = 0; k < B.edges.size(); ++k) {
    int st = status[B.edges[k]];
    if (st == NA_INTEGER) throw std::runtime_error("missing status for an applicable edge");
    unsigned d = 0;
    switch (B.kind[k]) {
      case K_FIXED: if (st != 1) throw std::runtime_error("fixed edge must be causal"); break;
      case K_INELIG: if (st != 2) throw std::runtime_error("ineligible edge must be non-causal"); break;
      case K_ELIG:
        if (st < 0 || st > 2) throw std::runtime_error("bad status");
        d = static_cast<unsigned>(st);
        break;
      default:
        if (st != 1 && st != 2) throw std::runtime_error("bad bidirected status");
        d = st == 1 ? 0u : 1u;
    }
    code += d * B.stride[k];
  }
  return static_cast<double>(code);
}

[[cpp11::register]]
cpp11::list mvc_member_codes_(SEXP ptr) {
  Engine& e = get_numeric_engine(ptr);
  if (e.N >= 2147483647ULL) throw std::runtime_error("too many models");
  cpp11::writable::integers b(static_cast<R_xlen_t>(e.N));
  cpp11::writable::doubles c(static_cast<R_xlen_t>(e.N));
  e.for_each_member([&](u64 i, int blk, u64 code) {
    b[static_cast<R_xlen_t>(i)] = blk + 1;
    c[static_cast<R_xlen_t>(i)] = static_cast<double>(code);
  });
  using namespace cpp11::literals;
  return cpp11::writable::list({"block"_nm = b, "code"_nm = c});
}

[[cpp11::register]]
cpp11::list mvc_compat_(SEXP ptr) {
  Engine& e = get_numeric_engine(ptr);
  e.run();
  // exact integer counts (wide = unsigned 128-bit where available); converted to double at the end
  std::map<int, wide> nm;
  std::map<u64, wide> nz;
  for (size_t k = 0; k < e.classes.size(); ++k) {
    const u64 n = k < e.class_cnt.size() ? e.class_cnt[k] : 0;
    if (n == 0) continue;
    nm[e.classes[k].mas] += static_cast<wide>(n);
    if (e.classes[k].ident) {
      // Z mask identifies the node set
      nz[e.classes[k].z] += static_cast<wide>(n);
    }
  }
  std::vector<int> ids;
  std::vector<wide> cnt;
  for (const auto& kv : nm) {
    ids.push_back(kv.first);
    cnt.push_back(kv.second);
  }
  size_t K = ids.size();
  wide dm = 0;
  for (size_t a = 0; a < K; ++a) {
    const auto& A = e.mas_sets[static_cast<size_t>(ids[a])];
    for (size_t b = a; b < K; ++b) {
      const auto& B = e.mas_sets[static_cast<size_t>(ids[b])];
      bool f;
      if (a == b) {
        f = !A.empty();
      } else {
        f = false;
        size_t i = 0, j = 0;
        while (i < A.size() && j < B.size()) {
          if (A[i] == B[j]) { f = true; break; }
          if (A[i] < B[j]) ++i; else ++j;
        }
      }
      if (!f) continue;
      if (a == b) dm += cnt[a] * cnt[a] - cnt[a];
      else dm += 2 * cnt[a] * cnt[b];
    }
    if ((a & 0xFF) == 0xFF) cpp11::check_user_interrupt();
  }
  wide di = 0;
  for (const auto& kv : nz) di += kv.second * (kv.second - 1);
  using namespace cpp11::literals;
  return cpp11::writable::list({"mas"_nm = static_cast<double>(dm), "identified"_nm = static_cast<double>(di),
                                "n_mas_collections"_nm = static_cast<int>(K)});
}

[[cpp11::register]]
double mvc_sim_exact_(SEXP ptr) {
  Engine& e = get_numeric_engine(ptr);
  e.ensure_pack();
  const size_t N = static_cast<size_t>(e.N), W = static_cast<size_t>(e.W);
  Sum total;
  for (size_t i = 0; i < N; ++i) {
    const u64* a = &e.pk[i * W];
    int sa = e.pk_size[i];
    double row = 0;   // plain double (fixed order, IEEE): deterministic, the row sums are short
    for (size_t j = i + 1; j < N; ++j) row += e.sim_pair(a, sa, &e.pk[j * W], e.pk_size[j]);
    total.add(row);
    if ((i & 0xFF) == 0) cpp11::check_user_interrupt();
  }
  return 2 * total.value();
}

[[cpp11::register]]
double mvc_sim_row_(SEXP ptr, int block, double code) {
  Engine& e = get_numeric_engine(ptr);
  e.ensure_pack();
  const int b = index0(block, e.blocks.size(), "block");
  const u64 cd = checked_u64(code, kTwo53, "code");
  if (cd >= e.blocks[static_cast<size_t>(b)].size) throw std::runtime_error("code outside the closure");
  std::vector<u64> ref(static_cast<size_t>(e.W));
  e.pack_into(b, cd, ref.data());
  int sr = 0;
  for (int w = 0; w < e.Wk; ++w) sr += popcnt(ref[static_cast<size_t>(w)]);
  const size_t N = static_cast<size_t>(e.N), W = static_cast<size_t>(e.W);
  Sum total;
  for (size_t i = 0; i < N; ++i) {
    total.add(e.sim_pair(ref.data(), sr, &e.pk[i * W], e.pk_size[i]));
    if ((i & 0xFFFF) == 0xFFFF) cpp11::check_user_interrupt();
  }
  return total.value();
}

[[cpp11::register]]
double mvc_sim_subset_(SEXP ptr, cpp11::integers rows) {
  Engine& e = get_numeric_engine(ptr);
  e.ensure_pack();
  const size_t W = static_cast<size_t>(e.W);
  std::vector<size_t> r;
  for (int v : rows) {
    if (v == NA_INTEGER || v < 1 || static_cast<u64>(v) > e.N) throw std::runtime_error("row out of range");
    r.push_back(static_cast<size_t>(v - 1));
  }
  Sum total;
  for (size_t i = 0; i < r.size(); ++i) {
    const u64* a = &e.pk[r[i] * W];
    double row = 0;
    for (size_t j = i + 1; j < r.size(); ++j) row += e.sim_pair(a, e.pk_size[r[i]], &e.pk[r[j] * W], e.pk_size[r[j]]);
    total.add(row);
    if ((i & 0xFF) == 0) cpp11::check_user_interrupt();
  }
  return 2 * total.value();
}


[[cpp11::register]]
cpp11::doubles mvc_sim_closed_(SEXP ptr, cpp11::list w) {
  Engine& e = get_engine(ptr);
  if (!e.product) throw std::runtime_error("the closed form needs a product collection");
  if (!e.excluded.empty() && w.size() == 0)
    throw std::runtime_error("the closed form does not apply with excluded models");
  const size_t nb = e.blocks.size();
  const bool custom = w.size() > 0;
  if (custom && static_cast<size_t>(w.size()) != nb) throw std::runtime_error("w must have one matrix per block");
  CFWeights wts = default_cf_weights(e);
  if (custom) {
    for (size_t b = 0; b < nb; ++b) {
      size_t m = e.blocks[b].edges.size();
      cpp11::doubles M(w[static_cast<R_xlen_t>(b)]);
      if (static_cast<size_t>(M.size()) != 3 * m) throw std::runtime_error("weight matrix has the wrong size");
      for (size_t i = 0; i < m; ++i)
        for (size_t c = 0; c < 3; ++c) wts[b][i][c] = M[static_cast<R_xlen_t>(i + m * c)];
    }
  }
  std::array<double, 2> r = closed_form(e, wts);
  cpp11::writable::doubles out(2);
  out[0] = r[0];
  out[1] = r[1];
  return out;
}


[[cpp11::register]]
cpp11::list mvc_stats_(SEXP ptr) {
  Engine& e = get_engine(ptr);
  using namespace cpp11::literals;
  double closure = 0;
  for (const auto& b : e.blocks) closure += static_cast<double>(b.size);
  return cpp11::writable::list(
      {"n_models"_nm = static_cast<double>(e.N), "n_blocks"_nm = static_cast<double>(e.blocks.size()),
       "closure_size"_nm = closure, "dense"_nm = e.want_dense,
       "n_mas_computations"_nm = e.n_mas_computations, "n_mas_cache_hits"_nm = e.n_mas_hits,
       "n_mas_collections"_nm = static_cast<double>(e.mas_sets.size()),
       "n_meets"_nm = e.n_meets, "memo_size"_nm = e.memo_size,
       "n_classes"_nm = static_cast<double>(e.classes.size()),
       "n_auxiliary"_nm = e.ran ? static_cast<double>(e.n_res_reached - e.n_res_members) : NA_REAL});
}

// ============================================================================
// Crux (Delta U) by class counts (Phase 3, WP D; docs/internal/0312-phase3-engine.md)
//
//   mvc_crux_candidates_(e, global)   which registry edges are candidates
//   mvc_crux_(e, ks, ts, group, n_groups, global, joint, metric, want_counts,
//             want_aux, base_sum, sim_method, exact_limit, pair_budget)
//     One accumulator per (set of edges ks, target statuses ts) in a single
//     pass over the members per chunk of accumulators. ks are 1-based registry
//     edge indices, ts 1 (causal / present) or 2 (non-causal / absent).
//     Resolution (R reference: .crux_remap): an edge is remapped in a model
//     where it is applicable and (marginal) unknown / (global) not already t;
//     a causal target of a time-ineligible directed edge prunes the model
//     (marginal: only if it would be remapped; joint marginal: infeasible).
//     Post class of a remapped model = class_of(block, sibling code).
//     Causal metrics: counts per (pre, post) class group, post compatible
//     dyads incrementally from the class-count changes, improved / worsened by
//     group counting (only moved groups can change a pair). Similarity: closed
//     form with modified weights for product collections without exclusions,
//     otherwise the exact change of the sum over the pairs that involve a
//     changed or pruned model.
// ============================================================================

namespace {

struct PairHash {
  size_t operator()(const std::pair<uint32_t, u64>& k) const {
    u64 h = k.second * 0x9e3779b97f4a7c15ULL;
    h ^= (static_cast<u64>(k.first) + 0x7f4a7c15ULL) + (h << 6) + (h >> 2);
    return static_cast<size_t>(h);
  }
};

struct MemberIndex {
  std::vector<std::vector<uint8_t>> allowed;            // per block, per edge: bit mask of listed digits
  std::vector<std::vector<std::array<int, 3>>> rank;    // position of a digit in the list
  std::vector<std::vector<u64>> mult;
  std::vector<std::pair<uint32_t, u64>> keys;           // explicit: sorted (block, code)

  void build(const Engine& e) {
    if (e.product) {
      size_t nb = e.blocks.size();
      allowed.assign(nb, {});
      rank.assign(nb, {});
      mult.assign(nb, {});
      for (size_t b = 0; b < nb; ++b) {
        const Block& B = e.blocks[b];
        size_t m = B.edges.size();
        allowed[b].assign(m, 0);
        rank[b].assign(m, std::array<int, 3>{-1, -1, -1});
        mult[b].assign(m, 1);
        u64 mu = 1;
        for (size_t i = m; i-- > 0;) {
          mult[b][i] = mu;
          for (size_t r = 0; r < B.lists[i].size(); ++r) {
            allowed[b][i] = static_cast<uint8_t>(allowed[b][i] | (1u << B.lists[i][r]));
            rank[b][i][B.lists[i][r]] = static_cast<int>(r);
          }
          mu *= B.lists[i].size();
        }
      }
    } else {
      keys.resize(e.N);
      for (u64 i = 0; i < e.N; ++i) keys[i] = std::make_pair(e.mem_block[i], e.mem_code[i]);
      std::sort(keys.begin(), keys.end());
      keys.erase(std::unique(keys.begin(), keys.end()), keys.end());
    }
  }

  bool is_member(const Engine& e, int b, u64 code) const {
    if (!e.product) return std::binary_search(keys.begin(), keys.end(), std::make_pair(static_cast<uint32_t>(b), code));
    const Block& B = e.blocks[static_cast<size_t>(b)];
    u64 g = 0;
    for (size_t i = 0; i < B.edges.size(); ++i) {
      unsigned d = e.digit_at(B, i, code);
      if (!((allowed[static_cast<size_t>(b)][i] >> d) & 1u)) return false;
      g += static_cast<u64>(rank[static_cast<size_t>(b)][i][d]) * mult[static_cast<size_t>(b)][i];
    }
    if (e.excluded.empty()) return true;
    return !std::binary_search(e.excluded.begin(), e.excluded.end(), B.offset + g);
  }
};

struct CruxAcc {
  std::vector<int> k;   // registry edge (0-based)
  std::vector<int> t;   // target status 1 or 2
  int group = 0;
  u64 forced = 0, pruned = 0, changed = 0;
  std::unordered_map<u64, u64> moved;      // (pre << 32 | post) class -> models, pre != post
  std::unordered_map<int, u64> pcls;       // pruned models per pre class
  std::vector<uint32_t> cidx, cblock, pidx;
  std::vector<u64> cnew;
};

struct MasF {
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

}  // namespace

[[cpp11::register]]
cpp11::logicals mvc_crux_candidates_(SEXP ptr, bool global) {
  Engine& e = get_engine(ptr);
  std::vector<uint8_t> ok(static_cast<size_t>(e.E), 0);
  if (e.product && e.excluded.empty()) {
    for (const Block& B : e.blocks)
      for (size_t i = 0; i < B.edges.size(); ++i) {
        int ed = B.edges[i];
        if (global) {
          if (!e.efixed[static_cast<size_t>(ed)]) ok[static_cast<size_t>(ed)] = 1;
        } else if (B.kind[i] == K_ELIG) {
          for (uint8_t d : B.lists[i])
            if (d == 0) ok[static_cast<size_t>(ed)] = 1;
        }
      }
  } else {
    e.for_each_member([&](u64, int b, u64 code) {
      const Block& B = e.blocks[static_cast<size_t>(b)];
      for (size_t i = 0; i < B.edges.size(); ++i) {
        int ed = B.edges[i];
        if (global) {
          if (!e.efixed[static_cast<size_t>(ed)]) ok[static_cast<size_t>(ed)] = 1;
        } else if (B.kind[i] == K_ELIG && e.digit_at(B, i, code) == 0) {
          ok[static_cast<size_t>(ed)] = 1;
        }
      }
    });
  }
  cpp11::writable::logicals out(e.E);
  for (int i = 0; i < e.E; ++i) out[i] = ok[static_cast<size_t>(i)] != 0;
  return out;
}

[[cpp11::register]]
cpp11::list mvc_crux_(SEXP ptr, cpp11::list ks, cpp11::list ts, cpp11::integers group, int n_groups,
                      bool global, bool joint, std::string metric, bool want_counts, bool want_aux,
                      double base_sum, std::string sim_method, double exact_limit,
                      double pair_budget) {
  Engine& e = get_numeric_engine(ptr);
  const size_t nacc = static_cast<size_t>(ks.size());
  if (static_cast<size_t>(ts.size()) != nacc || static_cast<size_t>(group.size()) != nacc)
    throw std::runtime_error("ks, ts and group must have the same length");
  const bool sim = metric == "similarity";
  const bool is_mas = metric == "mas";
  if (!sim && !is_mas && metric != "identified") throw std::runtime_error("unknown metric");
  const u64 N = e.N;
  const bool marginal = !global;
  const size_t nb = e.blocks.size();

  // similarity strategy
  const bool closed_ok = e.product && e.excluded.empty();
  bool mean_closed = false, mean_exact = false, pairs_ok = false;
  if (sim) {
    if (sim_method == "auto") { mean_closed = closed_ok; mean_exact = !closed_ok; }
    else if (sim_method == "closed") {
      if (!closed_ok) throw std::runtime_error("the closed form needs a product collection without exclusions");
      mean_closed = true;
    } else if (sim_method == "exact") mean_exact = true;
    else throw std::runtime_error("sim_method must be auto, closed or exact");
    pairs_ok = static_cast<double>(N) <= exact_limit;
    if (mean_exact && !pairs_ok)
      throw std::runtime_error("exact similarity over " + std::to_string(N) + " models exceeds the limit; "
                               "sampling is not available yet");
  }
  // improved / worsened counts of single-edge resolutions come from the closed form (no pair loop)
  bool counts_closed = sim && mean_closed && want_counts && pairs_ok;
  for (size_t a = 0; a < nacc && counts_closed; ++a) counts_closed = ks[static_cast<R_xlen_t>(a)] != R_NilValue &&
      cpp11::integers(ks[static_cast<R_xlen_t>(a)]).size() == 1;
  const bool need_pairs = sim && (mean_exact || (want_counts && pairs_ok && !counts_closed));
  if (need_pairs) e.ensure_pack();
  if (!sim) e.run();

  MemberIndex mi;
  if (want_aux) mi.build(e);
  const bool fast_member = e.product && e.excluded.empty();

  // accumulators
  std::vector<CruxAcc> all(nacc);
  size_t maxJ = 1;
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
    maxJ = std::max(maxJ, static_cast<size_t>(k.size()));
    all[a].group = group[static_cast<R_xlen_t>(a)];
  }

  // result columns
  std::vector<double> r_forced(nacc, 0), r_pruned(nacc, 0), r_changed(nacc, 0), r_np(nacc, 0),
      r_stat(nacc, NA_REAL), r_imp(nacc, 0), r_wor(nacc, 0);
  std::vector<int> r_feas(nacc, 0), r_insuf(nacc, 0);
  std::vector<double> r_aux(static_cast<size_t>(std::max(n_groups, 0)), 0.0);

  // baseline aggregates (causal metrics)
  MasF masf{&e, {}};
  // all counts are exact integers (wide / swide: 128 bit where available), the sums do not depend on
  // the iteration order of the hash maps; converted to double only for the result
  std::unordered_map<int, wide> M;       // MAS id -> models
  std::unordered_map<u64, wide> Zn;      // Z mask -> identified models
  std::unordered_map<int, wide> Rm;      // MAS id -> sum_m' M[m'] f(m, m')
  std::vector<int> active;               // classes with models
  wide dm_base = 0, di_base = 0;
  auto class_n = [&](int c) -> u64 {
    return static_cast<size_t>(c) < e.class_cnt.size() ? e.class_cnt[static_cast<size_t>(c)] : 0;
  };
  if (!sim) {
    for (size_t c = 0; c < e.classes.size(); ++c) {
      const u64 n = class_n(static_cast<int>(c));
      if (n == 0) continue;
      active.push_back(static_cast<int>(c));
      M[e.classes[c].mas] += static_cast<wide>(n);
      if (e.classes[c].ident) Zn[e.classes[c].z] += static_cast<wide>(n);
    }
    if (is_mas) {
      for (const auto& a : M) {
        wide row = 0;
        for (const auto& b : M)
          if (masf(a.first, b.first)) row += b.second;
        Rm[a.first] = row;
        dm_base += a.second * row;
        if (masf(a.first, a.first)) dm_base -= a.second;
        cpp11::check_user_interrupt();
      }
    } else {
      for (const auto& z : Zn) di_base += z.second * (z.second - 1);
    }
  }
  auto Rof = [&](int m) -> wide {
    auto it = Rm.find(m);
    if (it != Rm.end()) return it->second;
    wide row = 0;
    for (const auto& b : M)
      if (masf(m, b.first)) row += b.second;
    Rm[m] = row;
    return row;
  };
  auto fcls = [&](int c1, int c2) -> bool {
    const ClassRec& a = e.classes[static_cast<size_t>(c1)];
    const ClassRec& b = e.classes[static_cast<size_t>(c2)];
    if (is_mas) return masf(a.mas, b.mas);
    return a.ident && b.ident && a.z == b.z;
  };

  // closed-form baseline weights
  CFWeights base_w;
  if (sim && mean_closed) base_w = default_cf_weights(e);

  std::vector<uint8_t> state;
  if (need_pairs) state.assign(static_cast<size_t>(N), 0);
  const size_t CH = need_pairs ? 16 : 256;

  // Auxiliary models are counted per group: the union over the accumulators of a group. A group may be
  // split between two chunks (its set is kept until the group is complete), but its accumulators must
  // be consecutive.
  if (want_aux) {
    std::unordered_set<int> closed;
    for (size_t a = 0; a < nacc; ++a) {
      if (a > 0 && all[a].group != all[a - 1].group && !closed.insert(all[a - 1].group).second)
        throw std::runtime_error("accumulators of one group must be consecutive");
    }
    if (nacc > 0 && closed.count(all[nacc - 1].group))
      throw std::runtime_error("accumulators of one group must be consecutive");
  }
  std::unordered_map<int, std::unordered_set<std::pair<uint32_t, u64>, PairHash>> aux_sets;

  size_t start = 0;
  while (start < nacc) {
    const size_t end = std::min(nacc, start + CH);   // never larger than CH
    const size_t na = end - start;

    // position of every accumulator edge in every block
    std::vector<int> apos(nb * na * maxJ, -1);
    for (size_t b = 0; b < nb; ++b) {
      const Block& B = e.blocks[b];
      for (size_t a = 0; a < na; ++a)
        for (size_t j = 0; j < all[start + a].k.size(); ++j) {
          int ed = all[start + a].k[j];
          for (size_t i = 0; i < B.edges.size(); ++i)
            if (B.edges[i] == ed) { apos[(b * na + a) * maxJ + j] = static_cast<int>(i); break; }
        }
    }

    e.for_each_member([&](u64 idx, int b, u64 code) {
      const Block& B = e.blocks[static_cast<size_t>(b)];
      int pre = -1;
      for (size_t a = 0; a < na; ++a) {
        CruxAcc& A = all[start + a];
        const int* ap = &apos[(static_cast<size_t>(b) * na + a) * maxJ];
        bool aff_any = false, prn = false;
        long long delta = 0;
        for (size_t j = 0; j < A.k.size(); ++j) {
          int i = ap[j];
          if (i < 0) continue;
          const size_t ui = static_cast<size_t>(i);
          unsigned dig = e.digit_at(B, ui, code);
          uint8_t kind = B.kind[ui];
          int st = Engine::status_of(kind, dig);
          int t = A.t[j];
          bool aff = marginal ? st == 0 : st != t;
          if (t == 1 && e.edir[static_cast<size_t>(A.k[j])] && kind == K_INELIG && (global || aff)) prn = true;
          if (aff) {
            aff_any = true;
            int nd = kind == K_ELIG ? t : (kind == K_BI ? t - 1 : static_cast<int>(dig));
            delta += static_cast<long long>(nd - static_cast<int>(dig)) * static_cast<long long>(B.stride[ui]);
          }
        }
        if (aff_any) A.forced += 1;
        if (prn) {
          A.pruned += 1;
          if (!sim) {
            if (pre < 0) pre = e.cls(b, code, false);
            A.pcls[pre] += 1;
          } else if (need_pairs) {
            A.pidx.push_back(static_cast<uint32_t>(idx));
          }
          continue;
        }
        if (!aff_any) continue;
        A.changed += 1;
        u64 nc = static_cast<u64>(static_cast<long long>(code) + delta);
        if (want_aux) {
          bool mem;
          if (fast_member) {
            mem = true;
            for (size_t j = 0; j < A.k.size() && mem; ++j) {
              int i = ap[j];
              if (i < 0) continue;
              mem = ((mi.allowed[static_cast<size_t>(b)][static_cast<size_t>(i)] >>
                      e.digit_at(B, static_cast<size_t>(i), nc)) & 1u) != 0;
            }
          } else {
            mem = mi.is_member(e, b, nc);
          }
          if (!mem) aux_sets[A.group].insert(std::make_pair(static_cast<uint32_t>(b), nc));
        }
        if (!sim) {
          if (pre < 0) pre = e.cls(b, code, false);
          int post = e.cls(b, nc, false);
          if (post != pre) A.moved[(static_cast<u64>(pre) << 32) | static_cast<u64>(post)] += 1;
        } else if (need_pairs) {
          A.cidx.push_back(static_cast<uint32_t>(idx));
          A.cblock.push_back(static_cast<uint32_t>(b));
          A.cnew.push_back(nc);
        }
      }
    });

    // groups completed by this chunk: record the union size and release the set
    for (auto it = aux_sets.begin(); it != aux_sets.end();) {
      const bool open = end < nacc && all[end].group == it->first && all[end - 1].group == it->first;
      if (open) { ++it; continue; }
      if (it->first >= 1 && static_cast<size_t>(it->first) <= r_aux.size())
        r_aux[static_cast<size_t>(it->first) - 1] = static_cast<double>(it->second.size());
      it = aux_sets.erase(it);
    }

    // finish accumulators
    for (size_t a = 0; a < na; ++a) {
      CruxAcc& A = all[start + a];
      const size_t ai = start + a;
      r_forced[ai] = static_cast<double>(A.forced);
      r_pruned[ai] = static_cast<double>(A.pruned);
      const double Np = static_cast<double>(N - A.pruned);
      r_np[ai] = Np;
      if (joint && marginal && A.pruned > 0) continue;   // infeasible assignment
      if (Np < 2) { r_insuf[ai] = 1; continue; }
      r_feas[ai] = 1;
      r_changed[ai] = static_cast<double>(A.changed);
      cpp11::check_user_interrupt();

      if (!sim) {
        std::unordered_map<int, swide> dc, outc;
        for (const auto& kv : A.moved) {
          int pa = static_cast<int>(kv.first >> 32), pb = static_cast<int>(kv.first & 0xFFFFFFFFULL);
          const swide n = static_cast<swide>(kv.second);
          dc[pa] -= n; dc[pb] += n; outc[pa] += n;
        }
        for (const auto& kv : A.pcls) {
          const swide n = static_cast<swide>(kv.second);
          dc[kv.first] -= n; outc[kv.first] += n;
        }
        if (is_mas) {
          std::unordered_map<int, swide> dM;
          for (const auto& kv : dc) dM[e.classes[static_cast<size_t>(kv.first)].mas] += kv.second;
          swide dm = static_cast<swide>(dm_base);
          for (const auto& x : dM) {
            if (x.second == 0) continue;
            dm += 2 * x.second * static_cast<swide>(Rof(x.first));
            if (masf(x.first, x.first)) dm -= x.second;
            for (const auto& y : dM)
              if (y.second != 0 && masf(x.first, y.first)) dm += x.second * y.second;
          }
          r_stat[ai] = static_cast<double>(dm);
        } else {
          std::unordered_map<u64, swide> dZ;
          for (const auto& kv : dc)
            if (e.classes[static_cast<size_t>(kv.first)].ident) dZ[e.classes[static_cast<size_t>(kv.first)].z] += kv.second;
          swide di = static_cast<swide>(di_base);
          for (const auto& x : dZ) {
            auto it = Zn.find(x.first);
            const swide zn = it == Zn.end() ? 0 : static_cast<swide>(it->second);
            di += (zn + x.second) * (zn + x.second - 1) - zn * (zn - 1);
          }
          r_stat[ai] = static_cast<double>(di);
        }
        if (want_counts) {
          struct G { int a, b; swide n; };
          std::vector<G> mv;
          for (const auto& kv : A.moved)
            mv.push_back(G{static_cast<int>(kv.first >> 32), static_cast<int>(kv.first & 0xFFFFFFFFULL),
                           static_cast<swide>(kv.second)});
          std::vector<std::pair<int, swide>> same;
          for (int c : active) {
            swide ns = static_cast<swide>(class_n(c));
            auto it = outc.find(c);
            if (it != outc.end()) ns -= it->second;
            if (ns > 0) same.push_back(std::make_pair(c, ns));
          }
          swide imp = 0, wor = 0;
          for (size_t g = 0; g < mv.size(); ++g) {
            for (size_t h = 0; h < mv.size(); ++h) {
              swide w = g == h ? mv[g].n * (mv[g].n - 1) : mv[g].n * mv[h].n;
              if (w == 0) continue;
              bool fpre = fcls(mv[g].a, mv[h].a), fpost = fcls(mv[g].b, mv[h].b);
              if (fpost && !fpre) imp += w;
              if (!fpost && fpre) wor += w;
            }
            for (const auto& s : same) {
              swide w = 2 * mv[g].n * s.second;
              bool fpre = fcls(mv[g].a, s.first), fpost = fcls(mv[g].b, s.first);
              if (fpost && !fpre) imp += w;
              if (!fpost && fpre) wor += w;
            }
            cpp11::check_user_interrupt();
          }
          r_imp[ai] = static_cast<double>(imp);
          r_wor[ai] = static_cast<double>(wor);
        }
        continue;
      }

      // ---------------------------------------------------- similarity
      Sum base_touch, post_touch;
      u64 imp = 0, wor = 0;
      const bool do_pairs = need_pairs && (mean_exact || static_cast<double>(A.cidx.size()) * static_cast<double>(N) <= pair_budget);
      if (do_pairs) {
        const size_t W = static_cast<size_t>(e.W);
        const size_t C = A.cidx.size();
        std::vector<u64> ppk(C * W);
        std::vector<int> psz(C);
        for (size_t c = 0; c < C; ++c) {
          u64* out = &ppk[c * W];
          e.pack_into(static_cast<int>(A.cblock[c]), A.cnew[c], out);
          int s = 0;
          for (int w = 0; w < e.Wk; ++w) s += popcnt(out[w]);
          psz[c] = s;
        }
        for (size_t c = 0; c < C; ++c) state[A.cidx[c]] = 1;
        for (uint32_t p : A.pidx) state[p] = 2;
        std::unordered_map<uint32_t, size_t> cmap;
        for (size_t c = 0; c < C; ++c) cmap[A.cidx[c]] = c;
        const size_t Nn = static_cast<size_t>(N);
        for (size_t c = 0; c < C; ++c) {
          const u64* qa = &e.pk[static_cast<size_t>(A.cidx[c]) * W];
          const int qs = e.pk_size[A.cidx[c]];
          const u64* qp = &ppk[c * W];
          for (size_t j = 0; j < Nn; ++j) {
            if (j == A.cidx[c]) continue;
            uint8_t sj = state[j];
            const u64* ja = &e.pk[j * W];
            double sb = e.sim_pair(qa, qs, ja, e.pk_size[j]);
            if (sj == 2) { base_touch.add(2.0 * sb); continue; }
            double sp;
            if (sj == 1) {
              if (j < A.cidx[c]) continue;
              size_t cj = cmap[static_cast<uint32_t>(j)];
              sp = e.sim_pair(qp, psz[c], &ppk[cj * W], psz[cj]);
            } else {
              sp = e.sim_pair(qp, psz[c], ja, e.pk_size[j]);
            }
            base_touch.add(2.0 * sb);
            post_touch.add(2.0 * sp);
            if (sp > sb + 1e-12) imp += 2;
            else if (sp < sb - 1e-12) wor += 2;
          }
          if ((c & 0x3F) == 0) cpp11::check_user_interrupt();
        }
        for (size_t pi = 0; pi < A.pidx.size(); ++pi) {
          const size_t p = A.pidx[pi];
          const u64* pa = &e.pk[p * W];
          for (size_t j = 0; j < Nn; ++j) {
            if (j == p || state[j] == 1) continue;
            if (state[j] == 2 && j < p) continue;
            base_touch.add(2.0 * e.sim_pair(pa, e.pk_size[p], &e.pk[j * W], e.pk_size[j]));
          }
          if ((pi & 0x3F) == 0) cpp11::check_user_interrupt();
        }
        for (size_t c = 0; c < C; ++c) state[A.cidx[c]] = 0;
        for (uint32_t p : A.pidx) state[p] = 0;
      }
      if (want_counts) {
        if (counts_closed) {
          std::array<double, 2> cc = closed_counts(e, base_w, A.k[0], A.t[0], !marginal);
          r_imp[ai] = cc[0]; r_wor[ai] = cc[1];
        }
        else if (do_pairs) { r_imp[ai] = static_cast<double>(imp); r_wor[ai] = static_cast<double>(wor); }
        else { r_imp[ai] = NA_REAL; r_wor[ai] = NA_REAL; }
      }
      if (mean_exact) {
        r_stat[ai] = base_sum - base_touch.value() + post_touch.value();
      } else {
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
        if (std::fabs(cfr[1] - Np) > 0.5) throw std::runtime_error("internal: closed-form model count differs from the post count");
        r_stat[ai] = cfr[0];
      }
    }
    // free per-chunk memory
    for (size_t a = 0; a < na; ++a) {
      CruxAcc& A = all[start + a];
      std::unordered_map<u64, u64>().swap(A.moved);
      std::unordered_map<int, u64>().swap(A.pcls);
      std::vector<uint32_t>().swap(A.cidx); std::vector<uint32_t>().swap(A.cblock);
      std::vector<uint32_t>().swap(A.pidx); std::vector<u64>().swap(A.cnew);
    }
    start = end;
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
}

// ============================================================================
// Sampled mode (Phase 3, WP E; docs/internal/0312-phase3-engine.md)
//
//   mvc_sample_draw_(e, n, seed1, seed2, replace)
//        n uniform members of a product collection: a member index j is drawn
//        uniformly in [0, N) (u64, N < 2^63; exclusions are skipped by index
//        arithmetic), then decoded into (block, digits) through the status
//        lists and re-encoded as the closure code (u64, returned as two
//        doubles code_lo, code_hi = 32-bit halves, exact for any block).
//        Without replacement: rejection against a hash set (n <= N / 2) or
//        Floyd's algorithm (n > N / 2), then shuffled. Generator: mt19937_64
//        seeded by seed_seq{seed1, seed2}; bounded integers by Lemire's
//        method (implementation independent), so a seed gives the same draws
//        on every platform.
//   mvc_sample_new_(e, block, code_lo, code_hi)  sample object (holds e)
//   mvc_sample_classes_(s)   pre class of every draw (0-based engine id)
//   mvc_sample_decode_(s)    n x E integer matrix of statuses (NA = n/a)
//   mvc_sample_candidates_(e, global)  candidate edges from the status lists
//   mvc_sample_branch_(s, ks, ts, global)  resolution of the edges ks (1-based)
//        to ts (1 causal / present, 2 non-causal / absent) on every draw, same
//        rule as mvc_crux_: list(post class (-1 pruned), forced, kept, changed)
//   mvc_sample_sim_(s), mvc_sample_sim_post_(s, ks, ts, global)
//        U-statistic of the similarity over ordered pairs of distinct draws
//        (pairs of the same model skipped): list(est, loo, n_pairs, n_used);
//        loo = delete-one-draw values (jackknife); O(n^2 W) popcounts.
// ============================================================================

namespace {

struct Rng {
  std::mt19937_64 g;
  Rng(int a, int b) {
    std::seed_seq sq{static_cast<uint32_t>(a), static_cast<uint32_t>(b), 0x9e3779b9u, 0x85ebca6bu};
    g.seed(sq);
  }
  u64 below(u64 bound) {  // uniform in [0, bound), bound > 0 (Lemire; 64 x 64 -> 128 bit product)
    u64 hi, l;
    mul64(g(), bound, hi, l);
    if (l < bound) {
      u64 t = (0 - bound) % bound;
      while (l < t) mul64(g(), bound, hi, l);
    }
    return hi;
  }
};

// member index (0-based among the members) -> (block, closure code)
void member_at(const Engine& e, u64 j, int& bi, u64& code) {
  u64 g = j;
  for (u64 ex : e.excluded) {
    if (ex <= g) ++g; else break;
  }
  size_t lo = 0, hi = e.blocks.size();
  while (hi - lo > 1) {
    size_t mid = (lo + hi) / 2;
    if (e.blocks[mid].offset <= g) lo = mid; else hi = mid;
  }
  const Block& B = e.blocks[lo];
  u64 r = g - B.offset;
  code = 0;
  for (size_t i = B.edges.size(); i-- > 0;) {
    u64 L = B.lists[i].size();
    code += static_cast<u64>(B.lists[i][r % L]) * B.stride[i];
    r /= L;
  }
  bi = static_cast<int>(lo);
}

struct SimRes {
  double est = NA_REAL;
  double n_pairs = 0;
  std::vector<double> loo;
};

struct Sample {
  cpp11::external_pointer<Engine> keep;
  Engine* e = nullptr;
  std::vector<int> block;
  std::vector<u64> code;
  std::vector<uint32_t> mid;
  bool distinct = true;
  bool have_pre = false;
  std::vector<int> pre_cls;
  bool have_pk = false;
  std::vector<u64> pk;
  std::vector<int> pksz;
  bool have_sim = false;
  SimRes sim;
  explicit Sample(SEXP p) : keep(p) {}
};

SEXP sample_tag() { return Rf_install("theoRy_sample"); }

Sample& get_sample(SEXP ptr) {
  return *static_cast<Sample*>(tagged_ptr(ptr, sample_tag(), "sample"));
}

const std::vector<int>& sample_pre(Sample& s) {
  if (!s.have_pre) {
    s.pre_cls.resize(s.block.size());
    for (size_t i = 0; i < s.block.size(); ++i) {
      s.pre_cls[i] = s.e->cls(s.block[i], s.code[i], false);
      if ((i & 0xFFF) == 0xFFF) cpp11::check_user_interrupt();
    }
    s.have_pre = true;
  }
  return s.pre_cls;
}

void sample_pack(Sample& s) {
  if (s.have_pk) return;
  Engine& e = *s.e;
  e.ensure_layout();
  size_t n = s.block.size(), W = static_cast<size_t>(e.W);
  s.pk.assign(n * W, 0);
  s.pksz.assign(n, 0);
  for (size_t i = 0; i < n; ++i) {
    u64* out = &s.pk[i * W];
    e.pack_into(s.block[i], s.code[i], out);
    int c = 0;
    for (int w = 0; w < e.Wk; ++w) c += popcnt(out[w]);
    s.pksz[i] = c;
  }
  s.have_pk = true;
}

// Pair loop of one row.
void sim_row_loop(const Engine& e, const u64* pk, const int* sz, const uint8_t* use,
                            const uint32_t* mid, bool distinct, size_t n, size_t i, double* rs,
                            double* dd, double& row_out, u64& cnt_out) {
  const size_t W = static_cast<size_t>(e.W);
  const u64* a = pk + i * W;
  const int sa = sz[i];
  double row = 0;
  u64 cnt = 0;
  for (size_t j = i + 1; j < n; ++j) {
    if (!use[j]) continue;
    if (!distinct && mid[i] == mid[j]) continue;
    double v = e.sim_pair(a, sa, pk + j * W, sz[j]);
    row += v;
    cnt += 1;
    rs[j] += v;
    dd[j] += 1;
  }
  row_out = row;
  cnt_out = cnt;
}

// U-statistic of the similarity over ordered pairs of used draws with distinct
// models; delete-one-draw values for the jackknife.
SimRes sim_ustat(Engine& e, const std::vector<u64>& pk, const std::vector<int>& sz,
                 const std::vector<uint8_t>& use, const std::vector<uint32_t>& mid, bool distinct) {
  const size_t n = use.size();
  std::vector<double> rs(n, 0.0), dd(n, 0.0);
  Sum num;
  u64 den = 0;   // number of pairs, exact
  for (size_t i = 0; i < n; ++i) {
    if (!use[i]) continue;
    double row;
    u64 cnt;
    sim_row_loop(e, pk.data(), sz.data(), use.data(), mid.data(), distinct, n, i, rs.data(), dd.data(),
                 row, cnt);
    rs[i] += row;
    dd[i] += static_cast<double>(cnt);
    num.add(row);
    den += cnt;
    if ((i & 0x3F) == 0x3F) cpp11::check_user_interrupt();
  }
  SimRes r;
  r.loo.assign(n, NA_REAL);
  const double numv = 2 * num.value();
  den *= 2;
  r.n_pairs = static_cast<double>(den);
  r.est = den > 0 ? numv / static_cast<double>(den) : NA_REAL;
  for (size_t i = 0; i < n; ++i) {
    if (!use[i]) {
      r.loo[i] = r.est;
      continue;
    }
    const double d = static_cast<double>(den) - 2 * dd[i];
    r.loo[i] = d > 0 ? (numv - 2 * rs[i]) / d : NA_REAL;
  }
  return r;
}

struct BranchRes {
  std::vector<int> post;       // class after the resolution, -1 pruned
  std::vector<uint8_t> forced, kept, changed;
  std::vector<u64> ncode;
};

BranchRes sample_branch(Sample& s, const cpp11::integers& ks, const cpp11::integers& ts, bool global) {
  Engine& e = *s.e;
  const size_t n = s.block.size(), na = static_cast<size_t>(ks.size());
  if (ts.size() != ks.size() || na == 0) throw std::runtime_error("ks and ts must have equal, positive length");
  std::vector<int> k(na), t(na);
  for (size_t j = 0; j < na; ++j) {
    k[j] = index0(ks[static_cast<R_xlen_t>(j)], static_cast<size_t>(e.E), "edge index");
    t[j] = ts[static_cast<R_xlen_t>(j)];
    if (t[j] != 1 && t[j] != 2) throw std::runtime_error("target status must be 1 or 2");
    if (e.efixed[static_cast<size_t>(k[j])]) throw std::runtime_error("a fixed edge cannot be resolved");
  }
  const std::vector<int>& pre = sample_pre(s);
  std::vector<std::vector<int>> apos(e.blocks.size());
  for (size_t b = 0; b < e.blocks.size(); ++b) {
    apos[b].assign(na, -1);
    const Block& B = e.blocks[b];
    for (size_t j = 0; j < na; ++j)
      for (size_t i = 0; i < B.edges.size(); ++i)
        if (B.edges[i] == k[j]) { apos[b][j] = static_cast<int>(i); break; }
  }
  BranchRes r;
  r.post.assign(n, -1);
  r.forced.assign(n, 0);
  r.kept.assign(n, 1);
  r.changed.assign(n, 0);
  r.ncode.assign(n, 0);
  for (size_t d = 0; d < n; ++d) {
    const int b = s.block[d];
    const Block& B = e.blocks[static_cast<size_t>(b)];
    const u64 code = s.code[d];
    bool aff_any = false, prn = false;
    u64 nc = code;
    for (size_t j = 0; j < na; ++j) {
      int i = apos[static_cast<size_t>(b)][j];
      if (i < 0) continue;
      const size_t ui = static_cast<size_t>(i);
      unsigned dig = e.digit_at(B, ui, code);
      uint8_t kind = B.kind[ui];
      int st = Engine::status_of(kind, dig);
      bool aff = global ? st != t[j] : st == 0;
      if (t[j] == 1 && e.edir[static_cast<size_t>(k[j])] && kind == K_INELIG && (!global ? aff : true)) prn = true;
      if (aff) {
        aff_any = true;
        unsigned nd = kind == K_ELIG ? static_cast<unsigned>(t[j])
                                     : (kind == K_BI ? static_cast<unsigned>(t[j] - 1) : dig);
        if (nd >= dig) nc += static_cast<u64>(nd - dig) * B.stride[ui];
        else nc -= static_cast<u64>(dig - nd) * B.stride[ui];
      }
    }
    r.forced[d] = aff_any;
    if (prn) {
      r.kept[d] = 0;
      continue;
    }
    r.ncode[d] = nc;
    if (!aff_any) {
      r.post[d] = pre[d];
      continue;
    }
    r.changed[d] = 1;
    r.post[d] = e.cls(b, nc, false);
    if ((d & 0xFFF) == 0xFFF) cpp11::check_user_interrupt();
  }
  return r;
}

cpp11::writable::list sim_list(const SimRes& r, double n_used) {
  using namespace cpp11::literals;
  cpp11::writable::doubles loo(static_cast<R_xlen_t>(r.loo.size()));
  for (size_t i = 0; i < r.loo.size(); ++i) loo[static_cast<R_xlen_t>(i)] = r.loo[i];
  return cpp11::writable::list({"est"_nm = r.est, "loo"_nm = loo, "n_pairs"_nm = r.n_pairs, "n_used"_nm = n_used});
}

}  // namespace

[[cpp11::register]]
cpp11::list mvc_sample_draw_(SEXP ptr, double n, int seed1, int seed2, bool replace) {
  Engine& e = get_numeric_engine(ptr);
  if (!e.product) throw std::runtime_error("sampling needs a product collection");
  if (!(n >= 1) || n > 2147483647.0 || n != std::floor(n)) throw std::runtime_error("n must be a whole number between 1 and 2^31 - 1");
  const u64 nn = static_cast<u64>(n);
  const u64 N = e.N;
  if (N == 0) throw std::runtime_error("the collection is empty");
  if (!replace && nn > N) throw std::runtime_error("n exceeds the number of models (sampling without replacement)");
  Rng rng(seed1, seed2);
  std::vector<u64> js;
  js.reserve(static_cast<size_t>(nn));
  if (replace) {
    for (u64 i = 0; i < nn; ++i) js.push_back(rng.below(N));
  } else if (nn * 2 > N) {
    std::unordered_set<u64> seen;
    seen.reserve(static_cast<size_t>(nn) * 2);
    for (u64 jj = N - nn; jj < N; ++jj) {
      u64 t = rng.below(jj + 1);
      if (!seen.insert(t).second) seen.insert(jj);
      if ((jj & 0xFFFF) == 0xFFFF) cpp11::check_user_interrupt();
    }
    js.assign(seen.begin(), seen.end());
    std::sort(js.begin(), js.end());
    for (size_t i = js.size(); i > 1; --i) std::swap(js[i - 1], js[static_cast<size_t>(rng.below(i))]);
  } else {
    std::unordered_set<u64> seen;
    seen.reserve(static_cast<size_t>(nn) * 2);
    while (js.size() < nn) {
      u64 t = rng.below(N);
      if (seen.insert(t).second) js.push_back(t);
      if ((js.size() & 0xFFFF) == 0xFFFF) cpp11::check_user_interrupt();
    }
  }
  cpp11::writable::integers blk(static_cast<R_xlen_t>(nn));
  cpp11::writable::doubles lo(static_cast<R_xlen_t>(nn)), hi(static_cast<R_xlen_t>(nn));
  for (u64 i = 0; i < nn; ++i) {
    int b;
    u64 code;
    member_at(e, js[static_cast<size_t>(i)], b, code);
    blk[static_cast<R_xlen_t>(i)] = b + 1;
    lo[static_cast<R_xlen_t>(i)] = static_cast<double>(code & 0xFFFFFFFFULL);
    hi[static_cast<R_xlen_t>(i)] = static_cast<double>(code >> 32);
  }
  using namespace cpp11::literals;
  return cpp11::writable::list({"block"_nm = blk, "code_lo"_nm = lo, "code_hi"_nm = hi});
}

[[cpp11::register]]
SEXP mvc_sample_new_(SEXP eptr, cpp11::integers block, cpp11::doubles code_lo, cpp11::doubles code_hi) {
  Engine& e = get_numeric_engine(eptr);
  if (block.size() != code_lo.size() || block.size() != code_hi.size())
    throw std::runtime_error("block, code_lo and code_hi must have equal length");
  std::unique_ptr<Sample> s(new Sample(eptr));
  s->e = &e;
  const size_t n = static_cast<size_t>(block.size());
  std::map<std::pair<int, u64>, uint32_t> ids;
  for (size_t i = 0; i < n; ++i) {
    const int b = index0(block[static_cast<R_xlen_t>(i)], e.blocks.size(), "block");
    // codes travel as two 32-bit halves (exact doubles); both must be whole numbers in [0, 2^32)
    const u64 code = (checked_u64(code_hi[static_cast<R_xlen_t>(i)], 4294967296.0, "code_hi") << 32) |
                     checked_u64(code_lo[static_cast<R_xlen_t>(i)], 4294967296.0, "code_lo");
    if (code >= e.blocks[static_cast<size_t>(b)].size) throw std::runtime_error("code outside the closure of its block");
    s->block.push_back(b);
    s->code.push_back(code);
    auto it = ids.emplace(std::make_pair(b, code), static_cast<uint32_t>(ids.size())).first;
    s->mid.push_back(it->second);
  }
  s->distinct = ids.size() == n;
  cpp11::external_pointer<Sample> p(s.release());
  return tag_pointer(p, sample_tag());
}

[[cpp11::register]]
cpp11::integers mvc_sample_model_ids_(SEXP sptr) {
  Sample& s = get_sample(sptr);
  cpp11::writable::integers out(static_cast<R_xlen_t>(s.mid.size()));
  for (size_t i = 0; i < s.mid.size(); ++i) out[static_cast<R_xlen_t>(i)] = static_cast<int>(s.mid[i]) + 1;
  return out;
}

[[cpp11::register]]
cpp11::integers mvc_sample_classes_(SEXP sptr) {
  Sample& s = get_sample(sptr);
  const std::vector<int>& c = sample_pre(s);
  cpp11::writable::integers out(static_cast<R_xlen_t>(c.size()));
  for (size_t i = 0; i < c.size(); ++i) out[static_cast<R_xlen_t>(i)] = c[i];
  return out;
}

[[cpp11::register]]
cpp11::integers mvc_sample_decode_(SEXP sptr) {
  Sample& s = get_sample(sptr);
  Engine& e = *s.e;
  const size_t n = s.block.size(), E = static_cast<size_t>(e.E);
  cpp11::writable::integers out(static_cast<R_xlen_t>(n * E));
  for (size_t i = 0; i < n * E; ++i) out[static_cast<R_xlen_t>(i)] = NA_INTEGER;
  for (size_t d = 0; d < n; ++d) {
    const Block& B = e.blocks[static_cast<size_t>(s.block[d])];
    for (size_t i = 0; i < B.edges.size(); ++i)
      out[static_cast<R_xlen_t>(d + n * static_cast<size_t>(B.edges[i]))] =
          Engine::status_of(B.kind[i], e.digit_at(B, i, s.code[d]));
  }
  return out;
}

[[cpp11::register]]
cpp11::logicals mvc_sample_candidates_(SEXP eptr, bool global) {
  Engine& e = get_engine(eptr);
  std::vector<uint8_t> ok(static_cast<size_t>(e.E), 0);
  for (const Block& B : e.blocks)
    for (size_t i = 0; i < B.edges.size(); ++i) {
      int ed = B.edges[i];
      if (global) {
        if (!e.efixed[static_cast<size_t>(ed)]) ok[static_cast<size_t>(ed)] = 1;
      } else if (B.kind[i] == K_ELIG) {
        for (uint8_t d : B.lists[i])
          if (d == 0) ok[static_cast<size_t>(ed)] = 1;
      }
    }
  cpp11::writable::logicals out(e.E);
  for (int i = 0; i < e.E; ++i) out[i] = ok[static_cast<size_t>(i)] != 0;
  return out;
}

[[cpp11::register]]
cpp11::list mvc_sample_branch_(SEXP sptr, cpp11::integers ks, cpp11::integers ts, bool global) {
  Sample& s = get_sample(sptr);
  BranchRes r = sample_branch(s, ks, ts, global);
  const R_xlen_t n = static_cast<R_xlen_t>(r.post.size());
  cpp11::writable::integers post(n);
  cpp11::writable::logicals forced(n), kept(n), changed(n);
  for (R_xlen_t i = 0; i < n; ++i) {
    size_t u = static_cast<size_t>(i);
    post[i] = r.post[u];
    forced[i] = r.forced[u] != 0;
    kept[i] = r.kept[u] != 0;
    changed[i] = r.changed[u] != 0;
  }
  using namespace cpp11::literals;
  return cpp11::writable::list({"post"_nm = post, "forced"_nm = forced, "kept"_nm = kept, "changed"_nm = changed});
}

[[cpp11::register]]
cpp11::list mvc_sample_sim_(SEXP sptr) {
  Sample& s = get_sample(sptr);
  if (!s.have_sim) {
    sample_pack(s);
    std::vector<uint8_t> use(s.block.size(), 1);
    s.sim = sim_ustat(*s.e, s.pk, s.pksz, use, s.mid, s.distinct);
    s.have_sim = true;
  }
  return sim_list(s.sim, static_cast<double>(s.block.size()));
}

[[cpp11::register]]
cpp11::list mvc_sample_sim_post_(SEXP sptr, cpp11::integers ks, cpp11::integers ts, bool global) {
  Sample& s = get_sample(sptr);
  Engine& e = *s.e;
  BranchRes r = sample_branch(s, ks, ts, global);
  sample_pack(s);
  const size_t n = s.block.size(), W = static_cast<size_t>(e.W);
  std::vector<u64> pk = s.pk;
  std::vector<int> sz = s.pksz;
  double nk = 0;
  for (size_t d = 0; d < n; ++d) {
    if (!r.kept[d]) continue;
    nk += 1;
    if (!r.changed[d]) continue;
    u64* out = &pk[d * W];
    e.pack_into(s.block[d], r.ncode[d], out);
    int c = 0;
    for (int w = 0; w < e.Wk; ++w) c += popcnt(out[w]);
    sz[d] = c;
  }
  SimRes res = sim_ustat(e, pk, sz, r.kept, s.mid, s.distinct);
  return sim_list(res, nk);
}


// Single-threaded dense product A %*% B (skips zero entries of A). Used instead
// of BLAS so that sampled estimators never spawn BLAS threads (CPU > elapsed).
[[cpp11::register]]
cpp11::writable::doubles_matrix<> mvc_matmul_(cpp11::doubles_matrix<> A, cpp11::doubles_matrix<> B) {
  const R_xlen_t n = A.nrow(), k = A.ncol(), m = B.ncol();
  if (B.nrow() != k) cpp11::stop("non-conformable matrices");
  cpp11::writable::doubles_matrix<> C(n, m);
  for (R_xlen_t j = 0; j < m; ++j)
    for (R_xlen_t i = 0; i < n; ++i) C(i, j) = 0.0;
  for (R_xlen_t l = 0; l < k; ++l) {
    for (R_xlen_t i = 0; i < n; ++i) {
      const double a = A(i, l);
      if (a == 0.0) continue;
      for (R_xlen_t j = 0; j < m; ++j) C(i, j) += a * B(l, j);
    }
  }
  return C;
}
