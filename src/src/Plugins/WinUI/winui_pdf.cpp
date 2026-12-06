/******************************************************************************
* PDF rasterization for WinUI pictures and the Windows printer.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_pdf.hpp"
#include <d3d11.h>
#include <windows.data.pdf.interop.h>
#include <cmath>
#include <cstring>

namespace winui_pdf {
  bitmap
  render (winrt::Windows::Data::Pdf::PdfPage const& page,
          unsigned width, unsigned height) {
    auto size= page.Size ();
    if (!width) width= unsigned (std::ceil (size.Width));
    if (!height) height= unsigned (std::ceil (size.Height));
    if (!width || !height ||
        width > D3D11_REQ_TEXTURE2D_U_OR_V_DIMENSION ||
        height > D3D11_REQ_TEXTURE2D_U_OR_V_DIMENSION)
      throw winrt::hresult_invalid_argument ();

    // An explicit WARP target also works for headless import and printing.
    winrt::com_ptr<ID3D11Device> device;
    winrt::com_ptr<ID3D11DeviceContext> context;
    winrt::check_hresult (D3D11CreateDevice (nullptr, D3D_DRIVER_TYPE_WARP,
      nullptr, D3D11_CREATE_DEVICE_BGRA_SUPPORT, nullptr, 0,
      D3D11_SDK_VERSION, device.put (), nullptr, context.put ()));
    auto dxgi= device.as<IDXGIDevice> ();
    winrt::com_ptr<IPdfRendererNative> renderer;
    winrt::check_hresult (PdfCreateRenderer (dxgi.get (), renderer.put ()));

    D3D11_TEXTURE2D_DESC desc {};
    desc.Width= width;
    desc.Height= height;
    desc.MipLevels= desc.ArraySize= desc.SampleDesc.Count= 1;
    desc.Format= DXGI_FORMAT_B8G8R8A8_UNORM;
    desc.BindFlags= D3D11_BIND_RENDER_TARGET | D3D11_BIND_SHADER_RESOURCE;
    winrt::com_ptr<ID3D11Texture2D> target, staging;
    winrt::check_hresult (device->CreateTexture2D (&desc, nullptr, target.put ()));
    auto surface= target.as<IDXGISurface> ();
    PDF_RENDER_PARAMS params {};
    params.DestinationWidth= width;
    params.DestinationHeight= height;
    params.BackgroundColor= {1,1,1,1};
    params.IgnoreHighContrast= TRUE;
    winrt::check_hresult (renderer->RenderPageToSurface (page.as<IUnknown> ().get (),
                            surface.get (), POINT {}, &params));

    desc.Usage= D3D11_USAGE_STAGING;
    desc.BindFlags= 0;
    desc.CPUAccessFlags= D3D11_CPU_ACCESS_READ;
    winrt::check_hresult (device->CreateTexture2D (&desc, nullptr, staging.put ()));
    context->CopyResource (staging.get (), target.get ());
    bitmap result {width, height, std::vector<uint8_t> (size_t (width)*height*4)};
    D3D11_MAPPED_SUBRESOURCE mapped {};
    winrt::check_hresult (context->Map (staging.get (), 0, D3D11_MAP_READ, 0, &mapped));
    for (unsigned y= 0; y < height; ++y)
      std::memcpy (&result.bgra[size_t (y)*width*4],
                   (const uint8_t*) mapped.pData + size_t (y)*mapped.RowPitch,
                   size_t (width)*4);
    context->Unmap (staging.get (), 0);
    return result;
  }
}
