/******************************************************************************
* Regression tests for WinUI desktop coordinates and monitor-relative placement.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_geometry.hpp"
#include <cstdio>
#include <string>
#include <vector>

using namespace winui_geometry;

struct display { std::string device; point origin; int dpi; };

static bool
at (const char* scenario, point actual, point expected) {
  if (actual.x == expected.x && actual.y == expected.y) return true;
  std::fprintf (stderr, "%s: expected (%d,%d), got (%d,%d)\n", scenario,
                expected.x, expected.y, actual.x, actual.y);
  return false;
}

int
main () {
  std::vector<display> original {
    {"laptop", {0, 0}, 96}, {"external", {1920, -300}, 192}
  };
  const point client= {2200, 100};
  const auto& source= original[1];
  point offset= monitor_offset (client, source.origin, source.dpi);
  if (!at ("save on 200% monitor", offset, {140, 200})) return 1;
  auto saved= restore (original, source.device, offset, client);
  if (saved.monitor_index != 1 ||
      !at ("reopen from 100% primary", saved.screen_position (source.origin, source.dpi), client))
    return 1;

  std::vector<display> swapped {
    {"external", {-2560, 120}, 144}, {"laptop", {0, 0}, 96}
  };
  auto moved= restore (swapped, source.device, offset, client);
  if (moved.monitor_index != 0) return 1;
  auto& destination= swapped[moved.monitor_index];
  if (!at ("rearranged 150% monitor", moved.screen_position (destination.origin, destination.dpi),
           {-2350, 420})) return 1;

  swapped.erase (swapped.begin ());
  auto missing= restore (swapped, source.device, offset, client);
  if (missing.monitor_index >= 0 ||
      !at ("removed monitor uses desktop point", missing.screen_position ({0, 0}, 144), client))
    return 1;
  frame smaller= {-1280, 40, 1280, 680};
  frame oversized= {-2500, -300, 1920, 1080};
  auto fit= constrain (oversized, smaller, missing.fit_size);
  if (fit.x != -1280 || fit.y != 40 || fit.width != 1280 || fit.height != 680) return 1;
  auto explicit_size= constrain (oversized, smaller, false);
  if (explicit_size.width != 1920 || explicit_size.height != 1080) return 1;

  // Desktop positions use fixed system DPI, independent of the source HWND.
  // Widget offsets use its DPI and may be negative at window or monitor edges.
  for (int dpi: {96, 120, 144, 168, 192}) {
    for (int px: {-3840, -1, 0, 1, 2200, 3839}) {
      int units= scale (px, dpi, 96*256);
      if (scale (units, 96*256, dpi) != px) return 1;
    }
    point origin= {-1920, -200};
    point crossing= {origin.x-scale (16, 96, dpi), origin.y+scale (24, 96, dpi)};
    if (!at ("window crossing a monitor boundary", monitor_offset (crossing, origin, dpi),
             {-16, 24})) return 1;
  }
  return 0;
}
