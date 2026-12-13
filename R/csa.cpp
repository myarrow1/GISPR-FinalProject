// Earliest-arrival transit search (Connection Scan Algorithm) for the travel-time tab,
// limited to trips that use at most max_vehicles vehicles (max_vehicles - 1 transfers).
// Compiled from scripts/09_travel_times.R with Rcpp::sourceCpp().
//
// The timetable is a list of connections: one vehicle going from one stop to the next,
// sorted by departure time. For a rider leaving the origin stops at time t, the scan
// goes through the connections in order and keeps, for every stop and every number of
// vehicles used so far (v):
//   arr[v][s]   the earliest time the v-th vehicle drops the rider at s
//   ready[v][s] the earliest time the rider, having used v vehicles, can board at s
// Boarding at the origin needs no buffer (ready[0] = t at the origin stops). After the
// v-th vehicle drops the rider at stop s, they can board vehicle v + 1 at any stop s2
// listed as a footpath of s (s itself included) from arr[v][s] + the footpath's time,
// which is buffer + walk + Link extra: the same rule as the map's transfers. Staying on
// the same vehicle needs no buffer. Arrivals on the last allowed vehicle are not
// carried on to another vehicle.
//
// Stops, trips and destination points are 0-based integer indexes. Times are seconds
// on the night clock.

#include <Rcpp.h>
#include <algorithm>
#include <vector>
#include <limits>
using namespace Rcpp;

// conn_*:       connections, sorted by conn_dep_t
// fp_start:     footpaths of stop s are fp_to / fp_time[fp_start[s] .. fp_start[s+1] - 1]
// dest_of:      destination point of each stop, or -1
// origins:      origin stops (one origin point)
// dep_times:    departure times to search from
// max_tt:       longest time searched (wait + trip); later arrivals count as no trip
// max_vehicles: most vehicles a trip may use (2 = at most one transfer)
// Returns travel times and vehicles used, one row per departure time and one column
// per destination point (NA where there is no trip).
// [[Rcpp::export]]
List csa_point(IntegerVector conn_dep_stop, IntegerVector conn_arr_stop,
               IntegerVector conn_dep_t, IntegerVector conn_arr_t, IntegerVector conn_trip,
               int n_stops, int n_trips,
               IntegerVector fp_start, IntegerVector fp_to, IntegerVector fp_time,
               IntegerVector dest_of, int n_dest,
               IntegerVector origins, IntegerVector dep_times, int max_tt, int max_vehicles) {
  const int INF = std::numeric_limits<int>::max();
  const int n_conn = conn_dep_t.size();
  const int n_t = dep_times.size();
  const int V = max_vehicles;

  IntegerMatrix travel(n_t, n_dest);
  IntegerMatrix vehicles(n_t, n_dest);
  std::fill(travel.begin(), travel.end(), NA_INTEGER);
  std::fill(vehicles.begin(), vehicles.end(), NA_INTEGER);

  // ready[v * n_stops + s], v = 0 .. V - 1;  arr[v * n_stops + s], v = 1 .. V
  std::vector<int> ready(V * n_stops), arr((V + 1) * n_stops);
  std::vector<int> trip_vehicles(n_trips);   // fewest vehicles used when riding this trip; INF = not on it
  std::vector<int> best(n_dest), best_vehicles(n_dest);

  for (int i = 0; i < n_t; i++) {
    const int t = dep_times[i];
    const int t_end = t + max_tt;
    std::fill(ready.begin(), ready.end(), INF);
    std::fill(arr.begin(), arr.end(), INF);
    std::fill(trip_vehicles.begin(), trip_vehicles.end(), INF);
    std::fill(best.begin(), best.end(), INF);
    for (int k = 0; k < origins.size(); k++) ready[origins[k]] = t;

    // First connection departing at or after t
    int c = std::lower_bound(conn_dep_t.begin(), conn_dep_t.end(), t) - conn_dep_t.begin();
    for (; c < n_conn && conn_dep_t[c] <= t_end; c++) {
      const int trip = conn_trip[c];
      const int s = conn_dep_stop[c];
      // Board here with the fewest vehicles used so far, if that beats how the rider is on it
      for (int v = 0; v < V && v + 1 < trip_vehicles[trip]; v++) {
        if (ready[v * n_stops + s] <= conn_dep_t[c]) { trip_vehicles[trip] = v + 1; break; }
      }
      const int nv = trip_vehicles[trip];
      if (nv == INF) continue;

      const int a = conn_arr_t[c];
      const int s2 = conn_arr_stop[c];
      if (a > t_end || a >= arr[nv * n_stops + s2]) continue;
      arr[nv * n_stops + s2] = a;
      const int d = dest_of[s2];
      if (d >= 0 && (a < best[d] || (a == best[d] && nv < best_vehicles[d]))) {
        best[d] = a; best_vehicles[d] = nv;
      }
      if (nv < V) {
        for (int f = fp_start[s2]; f < fp_start[s2 + 1]; f++) {
          const int r = a + fp_time[f];
          int &rd = ready[nv * n_stops + fp_to[f]];
          if (r < rd) rd = r;
        }
      }
    }

    for (int d = 0; d < n_dest; d++) {
      if (best[d] < INF) {
        travel(i, d) = best[d] - t;
        vehicles(i, d) = best_vehicles[d];
      }
    }
  }
  return List::create(Named("travel") = travel, Named("vehicles") = vehicles);
}
