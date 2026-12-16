// ============================================================ //
// Tool:         flood
// Description:  R binding for the flood-response event losses of the C core (pdm_core.h)
// Flode Module: reach.hydro
// Author:       reach.hydro contributors
// Created:      2026-12-15
// Modified:     2026-12-15 - Bind pdm_flood_losses
// Tier:         1
// Inputs:       The simulated and observed flow, the catalogue's windows as 1-based positions
// Outputs:      An n_events x 5 matrix of component losses
// Dependencies: cpp11 (header only, build time); pdm_core
// ============================================================ //
//
// The arithmetic lives in pdm_core.c. R/flood_response_objective.R keeps the R reference
// implementation the tests compare this against.

#include <cpp11.hpp>

#include <vector>

#include "pdm_core.h"

using cpp11::doubles;
using cpp11::integers;

namespace {

// Windows as a compressed row: 1-based R positions (a list of integer vectors) to the core's
// offsets and 0-based indices.
void windows_in(const cpp11::list& windows, std::vector<int64_t>& off, std::vector<int64_t>& idx) {
  off.assign(windows.size() + 1, 0);
  for (R_xlen_t e = 0; e < windows.size(); ++e) {
    integers w(windows[e]);
    off[e + 1] = off[e] + w.size();
    for (int j = 0; j < w.size(); ++j) idx.push_back(static_cast<int64_t>(w[j]) - 1);
  }
}

}  // namespace

[[cpp11::register]]
cpp11::writable::doubles_matrix<> flood_losses(doubles sim, doubles observed, doubles events,
                                              doubles par, cpp11::list base, cpp11::list peak,
                                              cpp11::list shape, cpp11::list vol) {
  const R_xlen_t k = base.size();
  // The parameter vector: 12 values were the original layout (the timing option and its outer cap
  // came later), so an older caller's par is padded with "capped".
  std::vector<double> par_in(par.begin(), par.end());
  if (par_in.size() < 13) par_in.resize(13, 0.0);
  std::vector<int64_t> bo, bi, po, pi, so, si, vo, vi;
  windows_in(base, bo, bi);
  windows_in(peak, po, pi);
  windows_in(shape, so, si);
  windows_in(vol, vo, vi);
  // Events arrive as a k x 9 column-major R matrix; the core wants rows.
  std::vector<double> ev(9 * k);
  for (R_xlen_t i = 0; i < k; ++i)
    for (R_xlen_t j = 0; j < 9; ++j) ev[9 * i + j] = events[i + j * k];
  std::vector<double> out(5 * k);
  std::vector<char> msg(512, '\0');
  int32_t code = pdm_flood_losses(REAL(sim), REAL(observed), sim.size(), k, ev.data(), par_in.data(),
                                  bo.data(), bi.data(), po.data(), pi.data(), so.data(), si.data(),
                                  vo.data(), vi.data(), out.data(), msg.data(),
                                  static_cast<int64_t>(msg.size()));
  if (code != PDM_OK) cpp11::stop("%s", msg.data());
  cpp11::writable::doubles_matrix<> res(k, 5);
  for (R_xlen_t i = 0; i < k; ++i)
    for (R_xlen_t j = 0; j < 5; ++j) res(i, j) = out[5 * i + j];
  return res;
}
