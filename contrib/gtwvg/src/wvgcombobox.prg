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

CREATE CLASS WvgComboBox INHERIT WvgWindow, WvgDataRef

   VAR type INIT WVGCOMBO_DROPDOWN
   VAR drawMode INIT WVG_DRAW_NORMAL
   VAR nCurSelected INIT 0

   VAR aInfo INIT Nil

   METHOD new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD destroy()
   METHOD handleEvent(nMessage, aNM)

   METHOD sendCBMessage(nMsg, wParam, lParam) INLINE wvg_SendCBMessage(::pWnd, nMsg, wParam, lParam)
   METHOD listBoxFocus(lFocus)
   METHOD listBoxSize()
   METHOD sleSize()

   METHOD addItem(cItem)
   METHOD clear() INLINE ::sendCBMessage(CB_RESETCONTENT)
   METHOD delItem(nIndex) INLINE ::sendCBMessage(CB_DELETESTRING, nIndex - 1)
   METHOD getItem(nIndex) INLINE ::sendCBMessage(CB_GETLBTEXT, nIndex - 1)
   METHOD insItem(nIndex, cItem) INLINE ::sendCBMessage(CB_INSERTSTRING, nIndex - 1, cItem)
   METHOD setItem(nIndex, cItem) VIRTUAL
   METHOD setIcon(nItem, cIcon)

   VAR oSLE
   VAR oListBox
   ACCESS XbpSLE INLINE ::oSLE
   ACCESS XbpListBox INLINE ::oListBox

   VAR sl_itemMarked
   VAR sl_itemSelected
   VAR sl_drawItem

   METHOD itemMarked(...) SETGET
   METHOD itemSelected(...) SETGET
   METHOD drawItem(...) SETGET

ENDCLASS

METHOD WvgComboBox:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::style := WS_CHILD + WS_TABSTOP + WS_BORDER + WS_VSCROLL + CBS_NOINTEGRALHEIGHT + CBS_AUTOHSCROLL
#if 0
   ::exStyle := WS_EX_CLIENTEDGE
#endif

   ::className := "COMBOBOX"
   ::objType := objTypeComboBox

   Return Self

METHOD WvgComboBox:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::oParent:AddChild(Self)

   Switch ::type
   Case WVGCOMBO_DROPDOWNLIST
      ::style += CBS_DROPDOWNLIST
      Exit
   Case WVGCOMBO_SIMPLE
      ::style += CBS_SIMPLE
      Exit
   Otherwise
      ::style += CBS_DROPDOWN
   EndSwitch

   ::createControl()

#if 0
   ::SetWindowProcCallback()   // Let parent control the events - WM_COMMAND
#endif

   If ::visible
      ::show()
   EndIf
   ::setPosAndSize()

   // Build SLE and ListBox Part - May not be available for all Windows Versions - How to handle then ?
   If !Empty(::aInfo := ::sendCBMessage(CB_GETCOMBOBOXINFO))
      ::oSLE := WvgSLE():new()
      ::oSLE:oParent := Self
      ::oSLE:hWnd := ::aInfo[5]
      ::oSLE:pWnd := win_N2P(::aInfo[5])

      ::oListBox := WvgListBox():new()
      ::oListBox:oParent := Self
      ::oListBox:hWnd := ::aInfo[6]
      ::oListBox:pWnd := win_N2P(::aInfo[6])
   EndIf

   Return Self

METHOD WvgComboBox:configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::Initialize(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   Return Self

METHOD PROCEDURE WvgComboBox:destroy()

#if 0
   If hb_IsObject(::oSLE)
      ::oSLE:destroy()
   EndIf
   If hb_IsObject(::oListBox)
      ::oListBox:destroy()
   EndIf
#endif
   ::wvgWindow:destroy()

   Return

METHOD WvgComboBox:handleEvent(nMessage, aNM)

   Switch nMessage

   Case HB_GTE_RESIZED
      If ::isParentCrt()
         ::rePosition()
      EndIf
      ::sendMessage(WM_SIZE, 0, 0)
      Exit

   Case HB_GTE_COMMAND
      Switch aNM[1]

      Case CBN_SELCHANGE
         ::nCurSelected := ::editBuffer := wvg_lbGetCurSel(::hWnd) + 1
         If ::isParentCrt()
            ::oParent:setFocus()
         EndIf
         ::itemMarked()
         If ::isParentCrt()
            If ::pointerFocus
               ::setFocus()
            EndIf
         EndIf
         Exit

      Case CBN_DBLCLK
         ::editBuffer := ::nCurSelected
         If ::isParentCrt()
            ::oParent:setFocus()
         EndIf
         ::itemSelected()
         If ::isParentCrt()
            If ::pointerFocus
               ::setFocus()
            EndIf
         EndIf
         Exit

      Case CBN_KILLFOCUS
         ::killInputFocus()
         Exit

      Case CBN_SETFOCUS
         ::setInputFocus()

      EndSwitch

      Exit

   Case HB_GTE_KEYTOITEM
      If aNM[1] == K_ENTER
         If ::isParentCrt()
            ::oParent:setFocus()
         EndIf
         ::itemSelected()
         If ::isParentCrt()
            If ::pointerFocus
               ::setFocus()
            EndIf
         EndIf
      EndIf
      Exit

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

   EndSwitch

   Return EVENT_UNHANDELLED

METHOD WvgComboBox:addItem(cItem)

   If hb_IsString(cItem)
      Return ::sendCBMessage(CB_ADDSTRING, cItem)
   EndIf

   Return -1

METHOD WvgComboBox:listBoxFocus(lFocus)

   Local lOldFocus := ::sendCBMessage(CB_GETDROPPEDSTATE)

   If hb_IsLogical(lFocus)
      ::sendCBMessage(CB_SHOWDROPDOWN, lFocus)
   EndIf

   Return lOldFocus

METHOD WvgComboBox:sleSize()

   If hb_IsObject(::oSLE)
      Return ::oSLE:currentSize()
   EndIf

   Return {0, 0}

METHOD WvgComboBox:listBoxSize()

   If hb_IsObject(::oListBox)
      Return ::oListBox:currentSize()
   EndIf

   Return {0, 0}

METHOD WvgComboBox:setIcon(nItem, cIcon)

   HB_SYMBOL_UNUSED(nItem)
   HB_SYMBOL_UNUSED(cIcon)

   Return Self

METHOD WvgComboBox:itemMarked(...)

   Local a_ := hb_AParams()

   If Len(a_) == 1 .And. hb_IsBlock(a_[1])
      ::sl_itemMarked := a_[1]
   ElseIf Len(a_) >= 0 .And. hb_IsBlock(::sl_itemMarked)
      Eval(::sl_itemMarked, , , Self)
   EndIf

   Return Self

METHOD WvgComboBox:itemSelected(...)

   Local a_ := hb_AParams()

   If Len(a_) == 1 .And. hb_IsBlock(a_[1])
      ::sl_itemSelected := a_[1]
   ElseIf Len(a_) >= 0 .And. hb_IsBlock(::sl_itemSelected)
      Eval(::sl_itemSelected, , , Self)
   EndIf

   Return Self

METHOD WvgComboBox:drawItem(...)

   Local a_ := hb_AParams()

   If Len(a_) == 1 .And. hb_IsBlock(a_[1])
      ::sl_xbePDrawItem := a_[1]
   ElseIf Len(a_) >= 2 .And. hb_IsBlock(::sl_xbePDrawItem)
      Eval(::sl_xbePDrawItem, a_[1], a_[2], Self)
   EndIf

   Return Self
