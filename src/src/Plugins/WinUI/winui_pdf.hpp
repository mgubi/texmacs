/******************************************************************************
* PDF loading for WinUI pictures and the Windows printer.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once

#include "winrt_includes.hpp"
#include <shcore.h>
#include <winrt/Windows.Foundation.h>
#include <winrt/Windows.Data.Pdf.h>
#include <winrt/Windows.Storage.h>
#include <winrt/Windows.Storage.Streams.h>
#include <vector>

namespace winui_pdf {
  struct apartment {
    apartment () { winrt::init_apartment (winrt::apartment_type::multi_threaded); }
    ~apartment () { winrt::uninit_apartment (); }
  };

  inline winrt::Windows::Data::Pdf::PdfDocument
  open (const std::wstring& path) {
    using namespace winrt::Windows::Storage;
    using Streams::IRandomAccessStream;
    IRandomAccessStream stream {nullptr};
    winrt::check_hresult (CreateRandomAccessStreamOnFile (path.c_str (),
      DWORD (FileAccessMode::Read), winrt::guid_of<IRandomAccessStream> (),
      winrt::put_abi (stream)));
    return winrt::Windows::Data::Pdf::PdfDocument::LoadFromStreamAsync (stream).get ();
  }

  struct bitmap {
    unsigned width, height;
    std::vector<uint8_t> bgra;
  };

  bitmap render (winrt::Windows::Data::Pdf::PdfPage const& page,
                 unsigned width, unsigned height);
}
