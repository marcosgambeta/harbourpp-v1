//
// Xbase++ xbpToolBar Compatible Class
//
// Copyright 2008-2012 Pritpal Bedi <bedipritpal@hotmail.com>
//

// $HB_BEGIN_LICENSE$
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2, or (at your option)
// any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with this program; see the file LICENSE.txt.  If not, write to
// the Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
// Boston, MA 02110-1301 USA (or visit https://www.gnu.org/licenses/).
//
// As a special exception, the Harbour Project gives permission for
// additional uses of the text contained in its release of Harbour.
//
// The exception is that, if you link the Harbour libraries with other
// files to produce an executable, this does not by itself cause the
// resulting executable to be covered by the GNU General Public License.
// Your use of that executable is in no way restricted on account of
// linking the Harbour library code into it.
//
// This exception does not however invalidate any other reasons why
// the executable file might be covered by the GNU General Public License.
//
// This exception applies only to the code released by the Harbour
// Project under the name Harbour.  If you copy code from other
// Harbour Project or Free Software Foundation releases into a copy of
// Harbour, as the General Public License permits, the exception does
// not apply to the code that you add in this way.  To avoid misleading
// anyone as to the status of such modified files, you must delete
// this exception notice from them.
//
// If you write modifications of your own for Harbour, it is your choice
// whether to permit this exception to apply to your modifications.
// If you do not wish that, delete this exception notice.
// $HB_END_LICENSE$

//                               EkOnkar
//                         ( The LORD is ONE )

#include <hbclass.ch>
#include <inkey.ch>
#include <hbgtinfo.ch>

#include "hbgtwvg.ch"
#include "wvtwin.ch"
#include "wvgparts.ch"

CREATE CLASS WvgToolBar INHERIT WvgWindow //WvgActiveXControl

   VAR appearance
   VAR style INIT WVGTOOLBAR_STYLE_STANDARD
   VAR allowCustomize INIT True
   VAR enabled INIT True
   VAR showToolTips INIT True
   VAR borderStyle INIT WVGFRAME_NONE
   VAR wrappable INIT True
   VAR buttonWidth INIT 0
   VAR buttonHeight INIT 0
   VAR textAlign INIT WVGALIGN_BOTTOM
   VAR imageWidth INIT 0
   VAR imageHeight INIT 0
   VAR transparentColor INIT 0

   VAR aItems INIT {}
   VAR hImageList
   VAR lSized INIT False

   VAR sl_change
   VAR sl_buttonMenuClick
   VAR sl_buttonDropDown

   METHOD numItems() INLINE Len(::aItems)

   METHOD new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD handleEvent(nMessage, aNM)
   METHOD destroy()
   METHOD configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD sendToolbarMessage(nMsg, p1, p2)
   METHOD addItem(cCaption, xImage, xDisabledImage, xHotImage, cDLL, nStyle, cKey, nMapRGB)
   METHOD delItem()

   METHOD getItem()
   METHOD clear()
   METHOD customize()
   METHOD loadImageSet()
   METHOD saveToolbar()
   METHOD restToolbar()
   METHOD setPosAndSize()
   METHOD setSize()

   METHOD buttonClick(xParam) SETGET
   METHOD change(xParam) SETGET
   METHOD buttonMenuClick(xParam) SETGET
   METHOD buttonDropDown(xParam) SETGET

ENDCLASS

METHOD WvgToolBar:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::WvgWindow:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

#if 0
   // + TBSTYLE_LIST   caption to the right, otherwise caption to the bottom
   ::style := WIN_WS_CHILD + TBSTYLE_FLAT + CCS_ADJUSTABLE + CCS_NODIVIDER + CCS_VERT
#endif

   ::exStyle := TBSTYLE_EX_DOUBLEBUFFER + TBSTYLE_EX_MIXEDBUTTONS
   ::className := TOOLBARCLASSNAME
   ::objType := objTypeToolBar

   Return Self

METHOD WvgToolBar:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   If ::style == WVGTOOLBAR_STYLE_FLAT
      ::style := TBSTYLE_FLAT
   ElseIf ::style == WVGTOOLBAR_STYLE_VERTICAL
      ::style := CCS_VERT
   Else
      ::style := 0
   EndIf
   ::style += WS_CHILD

   If ::wrappable
      ::style += TBSTYLE_WRAPABLE
   EndIf
   If ::showToolTips
      ::style += TBSTYLE_TOOLTIPS
   EndIf
   If ::borderStyle == WVGFRAME_RECT
      ::style += WS_BORDER
   EndIf
#if 0
   If ::appearance == WVG_APPEARANCE_3D
   EndIf
#endif

   ::oParent:AddChild(Self)

   ::createControl()

#if 0
   // Should not be defined as we only require its notifications
   // so the parent of toolbar will process them anyway
   // All other functionality should be default until ownerdraw is introduced.
   ::SetWindowProcCallback()
#endif

   If !Empty(::hWnd)
      ::SendToolbarMessage(TB_BUTTONSTRUCTSIZE)
      ::hImageList := wapi_ImageList_Create(::imageWidth, ::imageHeight, ILC_COLOR32 + ILC_MASK, 0, 1)
      ::SendToolbarMessage(TB_SETIMAGELIST, ::hImageList)

      ::SendToolbarMessage(TB_BUTTONSTRUCTSIZE)
#if 0
      ::SendToolbarMessage(TB_SETINDENT, 10)
#endif
   EndIf

   If ::visible
      ::show()
   EndIf

   Return Self

METHOD WvgToolBar:handleEvent(nMessage, aNM)

   Local nObj
   Local aNMMouse

   Switch nMessage

   Case HB_GTE_RESIZED
      If ::isParentCrt()
         ::rePosition()
      EndIf
      ::sendMessage(WM_SIZE, 0, 0)
      Return EVENT_HANDELLED

   Case HB_GTE_COMMAND
      Exit

   Case HB_GTE_NOTIFY
      aNMMouse := wvg_GetNMMouseInfo(aNM[2])

      Do Case

      Case aNMMouse[NMH_code] == NM_CLICK
         If (nObj := AScan(::aItems, {|e_|e_[1] == aNMMouse[NMH_dwItemSpec]})) > 0
            If hb_IsBlock(::sl_lbClick)
               If ::isParentCrt()
                  ::oParent:setFocus()
               EndIf
               Eval(::sl_lbClick, ::aItems[nObj][2], , Self)

            EndIf
         EndIf
         Return EVENT_HANDELLED

      Otherwise
         Return EVENT_UNHANDELLED

      EndCase

      Exit
   EndSwitch

   Return EVENT_UNHANDELLED

METHOD PROCEDURE WvgToolBar:destroy()

   Local i
   Local nItems

   If (nItems := Len(::aItems)) > 0
      For i := 1 To nItems
         If ::aItems[i, 2]:image != Nil
            wvg_DeleteObject(::aItems[i, 2]:image)
         EndIf
         If ::aItems[i, 2]:disabledImage != Nil
            wvg_DeleteObject(::aItems[i, 2]:disabledImage)
         EndIf
         If ::aItems[i, 2]:hotImage != Nil
            wvg_DeleteObject(::aItems[i, 2]:hotImage)
         EndIf
      Next
   EndIf

   If !Empty(::hImageList)
      wapi_ImageList_Destroy(::hImageList)
   EndIf

   ::wvgWindow:destroy()

   Return

METHOD WvgToolBar:configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::Initialize(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   Return Self

METHOD WvgToolBar:sendToolbarMessage(nMsg, p1, p2)
   Return wvg_SendToolBarMessage(::pWnd, nMsg, p1, p2)

METHOD WvgToolBar:addItem(cCaption, xImage, xDisabledImage, xHotImage, cDLL, nStyle, cKey, nMapRGB)

   Local oBtn
   Local pBitmap
   Local nBtn

   HB_SYMBOL_UNUSED(xDisabledImage)
   HB_SYMBOL_UNUSED(xHotImage)
   HB_SYMBOL_UNUSED(cDLL)

   // Issue this at the beginning of first item
   If !::lSized
#if 0
      ::SendToolbarMessage(TB_SETBUTTONWIDTH, ::buttonWidth, ::buttonWidth)
#endif
      ::lSized := True
   EndIf

   oBtn := WvgToolBarButton():new(cCaption, nStyle, cKey)

   oBtn:index := ::numItems + 1
   oBtn:command := 100 + oBtn:index

   Switch ValType(xImage)
   Case "C"
      If      "." $ xImage ;
         .Or. "/" $ xImage ;
         .Or. "\" $ xImage ;
         .Or. ":" $ xImage ;
         .Or. hb_FileExists(xImage)
         pBitmap := wvg_PrepareBitmapFromFile(xImage, ::imageWidth, ::imageHeight, True, ::hWnd)
      Else
         pBitmap := wvg_PrepareBitmapFromResourceName(xImage, ::imageWidth, ::imageHeight, True, ::hWnd)
      EndIf
      Exit

   Case "N"
      pBitmap := wvg_PrepareBitmapFromResourceId(xImage, ::imageWidth, ::imageHeight, True, ::hWnd)
      Exit

   Case "P"
      pBitmap := xImage
      Exit

   EndSwitch

   If !Empty(pBitmap)
      // oBtn:image := pBitmap

      If hb_IsNumeric(nMapRGB)
         nBtn := wapi_ImageList_AddMasked(::hImageList, pBitmap, nMapRGB)
      Else
         nBtn := wapi_ImageList_Add(::hImageList, pBitmap)
      EndIf
      If !hb_IsPointer(xImage)
         wvg_DeleteObject(pBitmap)
      EndIf

      wvg_AddToolBarButton(::pWnd, nBtn, oBtn:caption, oBtn:command, 1, ::showToolTips)

      // Set Button Size
      ::SendToolbarMessage(TB_SETBUTTONSIZE, ::buttonWidth, ::buttonHeight)

#if 0
      ::sendToolbarMessage(TB_SETPADDING, 10, 10)
#endif
      ::sendToolbarMessage(TB_AUTOSIZE)
   Else
      wvg_AddToolBarButton(::pWnd, , , oBtn:command, 3, False)

   EndIf

   AAdd(::aItems, {oBtn:command, oBtn})

   Return oBtn

METHOD WvgToolBar:delItem()
   Return Self

METHOD WvgToolBar:getItem()
   Return Self

METHOD WvgToolBar:clear()
   Return Self

METHOD WvgToolBar:customize()
   Return Self

METHOD WvgToolBar:loadImageSet()
   Return Self

METHOD WvgToolBar:saveToolbar()
   Return Self

METHOD WvgToolBar:restToolbar()
   Return Self

METHOD WvgToolBar:setPosAndSize()
   Return Self

METHOD WvgToolBar:setSize()

   ::sendMessage(TB_AUTOSIZE, 0, 0)

   Return Self

METHOD WvgToolBar:buttonClick(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_lbClick := xParam
   EndIf

   Return Self

METHOD WvgToolBar:change(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_change := xParam
   EndIf

   Return Self

METHOD WvgToolBar:buttonMenuClick(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_buttonMenuClick := xParam
   EndIf

   Return Self

METHOD WvgToolBar:buttonDropDown(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_buttonDropDown := xParam
   EndIf

   Return Self
