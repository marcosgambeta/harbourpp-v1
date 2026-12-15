//
// Xbase++ xbpTreeView compatible Class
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

//                                EkOnkar
//                          ( The LORD is ONE )

#include <hbclass.ch>
#include <inkey.ch>
#include <hbgtinfo.ch>

#include "hbgtwvg.ch"
#include "wvtwin.ch"
#include "wvgparts.ch"

CREATE CLASS WvgStatic INHERIT WvgWindow

   VAR autoSize INIT False
   VAR caption INIT ""
   VAR clipParent INIT True
   VAR clipSiblings INIT False
   VAR options INIT -1 // WVGSTATIC_TEXT_LEFT
   VAR TYPE INIT -1 // WVGSTATIC_TYPE_TEXT

   VAR hBitmap

   METHOD new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD destroy()
   METHOD handleEvent(nMessage, aNM)

   METHOD setCaption(xCaption, cDll)

ENDCLASS

METHOD WvgStatic:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   // SS_NOTIFY  SS_ETCHEDFRAME  SS_SUNKEN  SS_WHITERECT

   ::style := WS_CHILD + WS_CLIPCHILDREN
   ::className := "STATIC"
   ::objType := objTypeStatic

   Return Self

METHOD WvgStatic:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

#if 0
   SS_ETCHEDFRAME
   SS_SUNKEN
   SS_LEFTNOWORDWRAP
   SS_SIMPLE
   SS_CENTERIMAGE
   SS_REALSIZEIMAGE
   SS_ENHMETAFILE
   SS_ETCHEDHORZ
   SS_ETCHEDVERT
   SS_RIGHTJUST
#endif

   Switch ::type
   Case WVGSTATIC_TYPE_TEXT
      If hb_bitAnd(::options, WVGSTATIC_TEXT_LEFT) == WVGSTATIC_TEXT_LEFT
         ::style += SS_LEFT //+ SS_LEFTNOWORDWRAP
      EndIf
      If hb_bitAnd(::options, WVGSTATIC_TEXT_RIGHT) == WVGSTATIC_TEXT_RIGHT
         ::style += SS_RIGHT
      EndIf
      If hb_bitAnd(::options, WVGSTATIC_TEXT_CENTER) == WVGSTATIC_TEXT_CENTER
         ::style += SS_CENTER
      EndIf
      If hb_bitAnd(::options, WVGSTATIC_TEXT_WORDBREAK) == WVGSTATIC_TEXT_WORDBREAK
         ::style -= SS_LEFTNOWORDWRAP
      EndIf
      Exit

   Case WVGSTATIC_TYPE_GROUPBOX
      Exit
   Case WVGSTATIC_TYPE_ICON
      ::style += SS_ICON
      Exit
   Case WVGSTATIC_TYPE_SYSICON
      Exit
   Case WVGSTATIC_TYPE_BITMAP
      ::style += SS_BITMAP
      Do Case
      Case ::options == WVGSTATIC_BITMAP_TILED
         ::style += SS_CENTERIMAGE
      Case ::options == WVGSTATIC_BITMAP_SCALED

      Otherwise

      EndCase
      Exit

   Case WVGSTATIC_TYPE_FGNDRECT
      ::style += SS_WHITERECT
      Exit
   Case WVGSTATIC_TYPE_BGNDRECT
      ::style += SS_BLACKRECT
      Exit
   Case WVGSTATIC_TYPE_HALFTONERECT
      ::style += SS_GRAYRECT
      Exit
   Case WVGSTATIC_TYPE_FGNDFRAME
      ::style += SS_WHITEFRAME
      Exit
   Case WVGSTATIC_TYPE_BGNDFRAME
      ::style += SS_BLACKFRAME
      Exit
   Case WVGSTATIC_TYPE_HALFTONEFRAME
      ::style += SS_GRAYFRAME
      Exit
   Case WVGSTATIC_TYPE_RAISEDBOX
      ::style += SS_ETCHEDFRAME
      Exit

   Case WVGSTATIC_TYPE_RECESSEDBOX
      Exit
   Case WVGSTATIC_TYPE_RAISEDRECT
      Exit
   Case WVGSTATIC_TYPE_RECESSEDRECT
      Exit
   Case WVGSTATIC_TYPE_RAISEDLINE
      Exit
   Case WVGSTATIC_TYPE_RECESSEDLINE
      Exit
   EndSwitch  // ::type

#if 1
   // Options
   If AScan({WVGSTATIC_TYPE_FGNDFRAME, WVGSTATIC_TYPE_BGNDFRAME, WVGSTATIC_TYPE_HALFTONEFRAME}, ::type) > 0
      Do Case
      Case hb_bitAnd(::options, WVGSTATIC_FRAMETHIN) == WVGSTATIC_FRAMETHIN
         ::style += WS_BORDER
      Case hb_bitAnd(::options, WVGSTATIC_FRAMETHICK) == WVGSTATIC_FRAMETHICK
         ::style += WS_DLGFRAME
      EndCase
   EndIf
#endif
#if 0
   If ::type == WVGSTATIC_TYPE_TEXT
      Do Case
      Case ::options == WVGSTATIC_FRAMETHIN
         ::style += WS_BORDER
      Case ::options == WVGSTATIC_FRAMETHICK
         ::style += WS_DLGFRAME
      EndCase
   EndIf
#endif

   ::oParent:addChild(Self)

   ::createControl()

   ::SetWindowProcCallback()  // Static must not be subject to GT dependent

   If ::visible
      ::show()
   EndIf
   ::setPosAndSize()

   ::setCaption(::caption)

   Return Self

METHOD WvgStatic:handleEvent(nMessage, aNM)

   Switch nMessage

   Case HB_GTE_RESIZED
      If ::isParentCrt()
         ::rePosition()
      EndIf
      If hb_IsBlock(::sl_resize)
         Eval(::sl_resize, , , Self)
      EndIf
      AEval(::aChildren, {|o|o:handleEvent(HB_GTE_RESIZED, {0, 0, 0, 0, 0})})
      Return EVENT_HANDELLED

   Case HB_GTE_CTLCOLOR
      If hb_IsNumeric(::clr_FG)
         wvg_SetTextColor(aNM[1], ::clr_FG)
      EndIf
      If hb_IsNumeric(::hBrushBG)
         wvg_SetBkMode(aNM[1], 1)
         Return ::hBrushBG
      Else
         Return wvg_GetCurrentBrush(aNM[1])
      EndIf
      Exit

   Case HB_GTE_ANY
      If ::isParentCrt()
      EndIf

   EndSwitch

   Return EVENT_UNHANDELLED

METHOD PROCEDURE WvgStatic:destroy()

   If ::hBitmap != Nil
      wvg_DeleteObject(::hBitmap)
   EndIf
   ::wvgWindow:destroy()

   Return

METHOD WvgStatic:configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::Initialize(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   Return Self

METHOD WvgStatic:setCaption(xCaption, cDll)

   HB_SYMBOL_UNUSED(cDll)

   __defaultNIL(@xCaption, ::caption)
   ::caption := xCaption

   Do Case
   Case ::type == WVGSTATIC_TYPE_TEXT
      wvg_SendMessageText(::hWnd, WM_SETTEXT, 0, ::caption)

   Case ::type == WVGSTATIC_TYPE_BITMAP
      If ::hBitmap != nil
         wvg_DeleteObject(::hBitmap)
      EndIf

      ::hBitmap := wvg_LoadImage(::caption, IIf(hb_IsNumeric(::caption), 1, 2))

      wvg_SendMessage(::hWnd, STM_SETIMAGE, IMAGE_BITMAP, ::hBitmap)

   EndCase

   Return Self
