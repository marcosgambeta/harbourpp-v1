//
// Xbase++ xbpPushButton Compatible Class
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

CREATE CLASS WvgPushButton INHERIT WvgWindow

   VAR autosize INIT False
   VAR border INIT True
   VAR caption INIT Nil
   VAR pointerFocus INIT True
   VAR preSelect INIT False
   VAR drawMode INIT WVG_DRAW_NORMAL
   VAR default INIT False
   VAR cancel INIT False

   METHOD new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD destroy()
   METHOD handleEvent(nMessage, aNM)

   METHOD setCaption(xCaption, cDll)
   METHOD activate(xParam) SETGET
   METHOD draw(xParam) SETGET

   METHOD setColorFG() INLINE Nil
   METHOD setColorBG() INLINE Nil

ENDCLASS

METHOD WvgPushButton:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::style := WS_CHILD + BS_PUSHBUTTON  + BS_NOTIFY // + BS_PUSHLIKE
   ::className := "BUTTON"
   ::objType := objTypePushButton

   Return Self

METHOD WvgPushButton:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   If hb_IsNumeric(::caption)
      ::style += BS_BITMAP
   ElseIf hb_IsString(::caption)
      If ".ICO" == Upper(Right(::caption, 4))
         ::style += BS_ICON
      ElseIf ".BMP" == Upper(Right(::caption, 4))
         ::style += BS_BITMAP
      EndIf
   ElseIf hb_IsArray(::caption)
      ASize(::caption, 3)
      If hb_IsNumeric(::caption[2])
         If ::caption[2] == WVG_IMAGE_ICONFILE .Or. ::caption[2] == WVG_IMAGE_ICONRESOURCE
            ::style += BS_ICON
         ElseIf ::caption[2] == WVG_IMAGE_BITMAPFILE .Or. ::caption[2] == WVG_IMAGE_BITMAPRESOURCE
            ::style += BS_BITMAP
         EndIf
      EndIf
   EndIf

   If !::border
      ::style += BS_FLAT
   EndIf

   ::oParent:AddChild(Self)

   ::createControl()
#if 0
   ::SetWindowProcCallback()  // Let parent take control of it
#endif

   If ::visible
      ::show()
   EndIf
   ::setPosAndSize()

   ::setCaption(::caption)

   Return Self

METHOD WvgPushButton:handleEvent(nMessage, aNM)

   Switch nMessage

   Case HB_GTE_RESIZED
      If ::isParentCrt()
         ::rePosition()
      EndIf
      ::sendMessage(WM_SIZE, 0, 0)
      If hb_IsBlock(::sl_resize)
         Eval(::sl_resize, , , Self)
      EndIf
      Exit

   Case HB_GTE_COMMAND
      If aNM[1] == BN_CLICKED
         If hb_IsBlock(::sl_lbClick)
            If ::isParentCrt()
               ::oParent:setFocus()
            EndIf
            Eval(::sl_lbClick, , , Self)
            If ::pointerFocus
               ::setFocus()
            EndIf
         EndIf
         Return EVENT_HANDELLED
      EndIf
      Exit

   Case HB_GTE_NOTIFY
      // Will never be issued because pushbutton sends WM_COMMAND
      Exit

   Case HB_GTE_CTLCOLOR
      If hb_IsNumeric(::clr_FG)
         wvg_SetTextColor(aNM[1], ::clr_FG)
      EndIf
      If hb_IsNumeric(::hBrushBG)
         wvg_SetBkMode(aNM[1], 1)
         Return ::hBrushBG
      EndIf
      Exit

#if 0  // Must not reach here if WndProc is not installed
   Case HB_GTE_ANY
      If aNM[1] == WM_LBUTTONUP
         If hb_IsBlock(::sl_lbClick)
            If ::isParentCrt()
               ::oParent:setFocus()
            EndIf
            Eval(::sl_lbClick, , , Self)
         EndIf
      EndIf
      Exit
#endif

   EndSwitch

   Return EVENT_UNHANDELLED

METHOD PROCEDURE WvgPushButton:destroy()

   ::wvgWindow:destroy()

   Return

METHOD WvgPushButton:configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::Initialize(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   Return Self

METHOD WvgPushButton:setCaption(xCaption, cDll)

   Local nLoadFromResByIdNumber := 0
   Local nLoadFromResByIdName := 1
   Local nLoadFromDiskFile := 2

   __defaultNIL(@xCaption, ::caption)
   HB_SYMBOL_UNUSED(cDll)

   ::caption := xCaption

   If hb_IsString(xCaption)
      If ".ICO" == Upper(Right(::caption, 4))
         wvg_SendMessage(::hWnd, BM_SETIMAGE, IMAGE_ICON, wvg_LoadImage(::caption, nLoadFromDiskFile, IMAGE_ICON))
      ElseIf ".BMP" == Upper(Right(::caption, 4))
         wvg_SendMessage(::hWnd, BM_SETIMAGE, IMAGE_BITMAP, wvg_LoadImage(::caption, nLoadFromDiskFile, IMAGE_BITMAP))
      Else
         wvg_SendMessageText(::hWnd, WM_SETTEXT, 0, ::caption)
      EndIf

   ElseIf hb_IsNumeric(xCaption)  // Handle to the bitmap
      wvg_SendMessage(::hWnd, BM_SETIMAGE, IMAGE_BITMAP, ::caption)

   ElseIf hb_IsArray(xCaption)
      ASize(xCaption, 4)
      If hb_IsChar(xCaption[1])
         wvg_SendMessageText(::hWnd, WM_SETTEXT, 0, xCaption[1])
      EndIf
      If !Empty(xCaption[2])
         Switch xCaption[2]
         Case WVG_IMAGE_ICONFILE
            wvg_SendMessage(::hWnd, BM_SETIMAGE, IMAGE_ICON, wvg_LoadImage(xCaption[3], nLoadFromDiskFile, IMAGE_ICON))
            Exit
         Case WVG_IMAGE_ICONRESOURCE
            If hb_IsString(xCaption[3])
               wvg_SendMessage(::hWnd, BM_SETIMAGE, IMAGE_ICON, wvg_LoadImage(xCaption[3], nLoadFromResByIdName, IMAGE_ICON))
            Else
               wvg_SendMessage(::hWnd, BM_SETIMAGE, IMAGE_ICON, wvg_LoadImage(xCaption[3], nLoadFromResByIdNumber, IMAGE_ICON))
            EndIf
            Exit
         Case WVG_IMAGE_BITMAPFILE
            wvg_SendMessage(::hWnd, BM_SETIMAGE, IMAGE_BITMAP, wvg_LoadImage(xCaption[3], nLoadFromDiskFile, IMAGE_BITMAP))
            Exit
         Case WVG_IMAGE_BITMAPRESOURCE
            If hb_IsString(xCaption[3])
               wvg_SendMessage(::hWnd, BM_SETIMAGE, IMAGE_BITMAP, wvg_LoadImage(xCaption[3], nLoadFromResByIdName, IMAGE_BITMAP))
            Else
               wvg_SendMessage(::hWnd, BM_SETIMAGE, IMAGE_BITMAP, wvg_LoadImage(xCaption[3], nLoadFromResByIdNumber, IMAGE_BITMAP))
            EndIf
            Exit
         EndSwitch
      EndIf
   EndIf

   Return Self

METHOD WvgPushButton:activate(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_lbClick := xParam
   EndIf

   Return Self

METHOD WvgPushButton:draw(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_paint := xParam
   EndIf

   Return Self
