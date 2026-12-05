/******************************************************************************
* Window placement in a desktop with independently scaled displays.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include <algorithm>
#include <cstddef>
#include <cstdint>

namespace winui_geometry {
struct point { int x, y; };
struct frame { int x, y, width, height; };

inline frame constrain (frame box, frame work, bool fit_size) {
  if (fit_size) {
    box.width= std::min (box.width, work.width);
    box.height= std::min (box.height, work.height);
  }
  box.x= std::max (work.x, std::min (box.x, work.x+work.width-box.width));
  box.y= std::max (work.y, std::min (box.y, work.y+work.height-box.height));
  return box;
}

inline int scale (int value, int from, int to) {
  std::int64_t n= std::int64_t (value) * to;
  return int ((n + (n < 0 ? -(from/2) : from/2)) / from);
}

inline point monitor_offset (point client, point origin, int dpi) {
  return {scale (client.x-origin.x, dpi, 96), scale (client.y-origin.y, dpi, 96)};
}

struct placement {
  int monitor_index; // -1 selects the monitor nearest the absolute desktop point
  point position;
  bool fit_size= false;

  point screen_position (point monitor_origin, int dpi) const {
    if (monitor_index < 0) return position;
    return {monitor_origin.x + scale (position.x, 96, dpi),
            monitor_origin.y + scale (position.y, 96, dpi)};
  }
};

template<typename Displays, typename Device>
placement restore (const Displays& displays, const Device& device,
                   point offset, point absolute) {
  for (std::size_t i=0; i<displays.size (); ++i)
    if (displays[i].device == device) return {int (i), offset, true};
  return {-1, absolute, true};
}
}
