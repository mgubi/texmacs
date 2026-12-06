/******************************************************************************
* Print the editor's PDF through the selected Windows printer.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/

#include "winui_pdf.hpp"
#include <commdlg.h>
#include <winrt/Windows.Foundation.h>
#include <algorithm>
#include <climits>
#include <cmath>
#include <future>
#include "winui_print.hpp"

namespace {
using namespace winrt::Windows::Data::Pdf;

struct printer_dialog: PRINTDLGW {
  printer_dialog (): PRINTDLGW {} { lStructSize= sizeof (PRINTDLGW); }
  ~printer_dialog () {
    if (hDC) DeleteDC (hDC);
    if (hDevMode) GlobalFree (hDevMode);
    if (hDevNames) GlobalFree (hDevNames);
  }
};

bool print_page (HDC dc, PdfPage const& page) {
  auto size= page.Size ();
  int dpi_x= GetDeviceCaps (dc, LOGPIXELSX), dpi_y= GetDeviceCaps (dc, LOGPIXELSY);
  int paper_w= GetDeviceCaps (dc, PHYSICALWIDTH), paper_h= GetDeviceCaps (dc, PHYSICALHEIGHT);
  if (size.Width <= 0 || size.Height <= 0 || dpi_x <= 0 || dpi_y <= 0 ||
      paper_w <= 0 || paper_h <= 0) return false;
  // Place the document at its physical size, shrinking only for a smaller
  // sheet. The printer DC starts at the first printable pixel.
  double fit= std::min (1.0, std::min (96.0 * paper_w / (dpi_x * size.Width),
                                       96.0 * paper_h / (dpi_y * size.Height)));
  int width= (int) std::lround (size.Width * fit * dpi_x / 96.0);
  int height= (int) std::lround (size.Height * fit * dpi_y / 96.0);
  int x= (paper_w - width)/2 - GetDeviceCaps (dc, PHYSICALOFFSETX);
  int y= (paper_h - height)/2 - GetDeviceCaps (dc, PHYSICALOFFSETY);
  // Bound one raster at a time, including for large-format printers.
  double scale= std::min ({300.0 * fit / 96.0, width / (double) size.Width,
                           height / (double) size.Height,
                           std::sqrt (16000000.0 / size.Width / size.Height)});
  UINT raster_w= (UINT) std::max (1L, std::lround (scale * size.Width));
  UINT raster_h= (UINT) std::max (1L, std::lround (scale * size.Height));
  auto pixels= winui_pdf::render (page, raster_w, raster_h);
  BITMAPINFO bitmap {};
  auto& header= bitmap.bmiHeader;
  header.biSize= sizeof (header);
  header.biWidth= pixels.width;
  header.biHeight= -(LONG) pixels.height;
  header.biPlanes= 1;
  header.biBitCount= 32;
  header.biCompression= BI_RGB;
  if (StartPage (dc) <= 0) return false;
  SetStretchBltMode (dc, HALFTONE);
  SetBrushOrgEx (dc, 0, 0, NULL);
  int lines= StretchDIBits (dc, x, y, width, height, 0, 0, header.biWidth,
                -header.biHeight, pixels.bgra.data (), &bitmap, DIB_RGB_COLORS, SRCCOPY);
  return lines > 0 && EndPage (dc) > 0;
}

bool print_job (PdfDocument const& pdf, HDC dc, std::wstring const& title,
                UINT first, UINT last, const wchar_t* output) {
  winui_pdf::apartment apartment;
  DOCINFOW info {};
  info.cbSize= sizeof (info);
  info.lpszDocName= title.c_str ();
  info.lpszOutput= output;
  if (StartDocW (dc, &info) <= 0) return false;
  try {
    for (UINT i= first; i <= last; ++i) {
      auto page= pdf.GetPage (i-1);
      if (!print_page (dc, page)) { AbortDoc (dc); return false; }
      page.Close ();
    }
    return EndDoc (dc) > 0;
  }
  catch (...) { AbortDoc (dc); throw; }
}
}

// 1 printed, 0 cancelled, -1 failed. The caller owns the temporary PDF
// until this returns. WinRT waits run on an MTA, the dialog on the UI STA.
int
winui_print_dialog (HWND owner, std::wstring const& file, std::wstring const& title) {
  try {
    auto pdf= std::async (std::launch::async, [&file] {
      winui_pdf::apartment apartment;
      return winui_pdf::open (file);
    }).get ();
    UINT pages= pdf.PageCount ();
    if (!pages) return -1;
    printer_dialog dialog;
    dialog.hwndOwner= owner;
    dialog.Flags= PD_RETURNDC | PD_NOSELECTION | PD_USEDEVMODECOPIESANDCOLLATE;
    dialog.nMinPage= dialog.nFromPage= 1;
    dialog.nMaxPage= dialog.nToPage= (WORD) std::min (pages, (UINT) USHRT_MAX);
    dialog.nCopies= 1;
    if (!PrintDlgW (&dialog)) return CommDlgExtendedError ()? -1: 0;
    UINT first= dialog.Flags & PD_PAGENUMS? dialog.nFromPage: 1;
    UINT last= dialog.Flags & PD_PAGENUMS? dialog.nToPage: pages;
    if (!first || last < first || last > pages) return -1;
    return std::async (std::launch::async, [&] {
      return print_job (pdf, dialog.hDC, title, first, last,
                        dialog.Flags & PD_PRINTTOFILE? L"FILE:": NULL);
    }).get ()? 1: -1;
  }
  catch (winrt::hresult_error const&) { return -1; }
  catch (std::exception const&) { return -1; }
}
