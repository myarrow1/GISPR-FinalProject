// Connectivity index (Night Reach Index) for the connectivity tab.
// Compiled from scripts/10_reach_index.R with Rcpp::sourceCpp().
//
// For an origin hub h and a sample time t, a rider who turns up at h at t can reach
// destination hub x if a vehicle gets them to x by t + budget:
//   - directly: board a vehicle at one of h's stops (departing at or after t) and get
//     off at a stop of x;
//   - with one transfer: get off at a stop, make one of step 05's feasible transfers
//     (it carries a bitmask of the transfer settings it meets) and get off at x.
// Each reached hub keeps a bitmask: all bits when reached directly, else the OR of the
// masks of the transfers that reach it. So one pass gives every transfer setting:
// for setting s, X(s) counts the hubs not reached directly whose mask has bit s.
//
// Stop events are rows sorted by run, then stop sequence. Indexes are 0-based.
// Results are summed over the samples of each hour and divided by their number.

#include <Rcpp.h>
#include <algorithm>
#include <vector>
using namespace Rcpp;

// ev_*:        stop events: run, hub (-1 if none), arrival, departure, whether riders
//              may get off there (ev_alight)
// tr_start:    transfers from event j are tr_to / tr_mask[tr_start[j] .. tr_start[j+1]-1]
// ob_start:    boarding events of hub h are ob_ev[ob_start[h] .. ob_start[h+1]-1],
//              sorted by departure time
// samples:     sample times; sample i belongs to hour i / samples_per_hour
// Returns direct (hubs x hours) and transfer (hubs x hours x settings) averages.
// [[Rcpp::export]]
List reach_index(IntegerVector ev_run, IntegerVector ev_hub, IntegerVector ev_arr,
                 IntegerVector ev_dep, LogicalVector ev_alight,
                 IntegerVector tr_start, IntegerVector tr_to, IntegerVector tr_mask,
                 IntegerVector ob_start, IntegerVector ob_ev,
                 int n_hubs, IntegerVector samples, int samples_per_hour, int budget_s,
                 int n_settings) {
  const int n_ev = ev_run.size();
  const int n_samples = samples.size();
  const int n_hours = n_samples / samples_per_hour;
  const int full = (n_settings >= 31) ? -1 : ((1 << n_settings) - 1);

  NumericMatrix direct(n_hubs, n_hours);
  NumericVector transfer(n_hubs * n_hours * n_settings);
  transfer.attr("dim") = IntegerVector::create(n_hubs, n_hours, n_settings);

  std::vector<int> hub_stamp(n_hubs, -1), hub_mask(n_hubs, 0);
  std::vector<int> ev_stamp(n_ev, -1), ev_mask(n_ev, 0);
  std::vector<int> touched;
  std::vector<int> x_count(n_settings);
  int stamp = 0;

  for (int h = 0; h < n_hubs; h++) {
    const int b0 = ob_start[h], b1 = ob_start[h + 1];
    if (b0 == b1) continue;
    for (int i = 0; i < n_samples; i++, stamp++) {
      const int t = samples[i], deadline = t + budget_s;
      touched.clear();
      // First boarding departing at or after t
      int b = b0;
      { int lo = b0, hi = b1;
        while (lo < hi) { int mid = (lo + hi) / 2; if (ev_dep[ob_ev[mid]] < t) lo = mid + 1; else hi = mid; }
        b = lo; }
      for (; b < b1 && ev_dep[ob_ev[b]] < deadline; b++) {
        const int e = ob_ev[b], r = ev_run[e];
        for (int j = e + 1; j < n_ev && ev_run[j] == r && ev_arr[j] <= deadline; j++) {
          if (!ev_alight[j]) continue;
          const int x = ev_hub[j];
          if (x >= 0 && x != h) {
            if (hub_stamp[x] != stamp) { hub_stamp[x] = stamp; hub_mask[x] = 0; touched.push_back(x); }
            hub_mask[x] = full;
          }
          // One transfer from here
          for (int f = tr_start[j]; f < tr_start[j + 1]; f++) {
            const int k = tr_to[f];
            if (ev_dep[k] >= deadline) continue;
            const int seen = (ev_stamp[k] == stamp) ? ev_mask[k] : 0;
            const int add = tr_mask[f] & ~seen;
            if (add == 0) continue;
            ev_stamp[k] = stamp; ev_mask[k] = seen | add;
            const int r2 = ev_run[k];
            for (int q = k + 1; q < n_ev && ev_run[q] == r2 && ev_arr[q] <= deadline; q++) {
              if (!ev_alight[q]) continue;
              const int y = ev_hub[q];
              if (y < 0 || y == h) continue;
              if (hub_stamp[y] != stamp) { hub_stamp[y] = stamp; hub_mask[y] = 0; touched.push_back(y); }
              hub_mask[y] |= add;
            }
          }
        }
      }
      // Count this sample
      int d = 0;
      std::fill(x_count.begin(), x_count.end(), 0);
      for (int y : touched) {
        const int m = hub_mask[y];
        if (m == full) { d++; continue; }
        for (int s = 0; s < n_settings; s++) if (m & (1 << s)) x_count[s]++;
      }
      const int hr = i / samples_per_hour;
      direct(h, hr) += d;
      for (int s = 0; s < n_settings; s++)
        transfer[h + n_hubs * (hr + n_hours * s)] += x_count[s];
    }
  }
  for (int k = 0; k < direct.size(); k++) direct[k] /= samples_per_hour;
  for (int k = 0; k < transfer.size(); k++) transfer[k] /= samples_per_hour;
  return List::create(Named("direct") = direct, Named("transfer") = transfer);
}
