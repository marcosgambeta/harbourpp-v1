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

CREATE CLASS WvgTreeView INHERIT WvgWindow, WvgDataRef

   VAR alwaysShowSelection INIT False
   VAR hasButtons INIT False
   VAR hasLines INIT False

   VAR aItems INIT {}

   VAR oRootItem
   ACCESS rootItem() INLINE ::oRootItem

   METHOD new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD destroy()
   METHOD handleEvent(nMessage, aNM)

   METHOD itemFromPos(aPos)

   VAR sl_itemCollapsed
   VAR sl_itemExpanded
   VAR sl_itemMarked
   VAR sl_itemSelected

   METHOD itemCollapsed(xParam) SETGET
   METHOD itemExpanded(xParam) SETGET
   METHOD itemMarked(xParam) SETGET

   VAR oItemSelected
   ACCESS itemSelected INLINE ::sl_itemSelected
   ASSIGN itemSelected(bBlock) INLINE ::sl_itemSelected := bBlock

   VAR hParentSelected
   VAR hItemSelected
   VAR textParentSelected INIT ""
   VAR textItemSelected INIT ""

   METHOD getSelectionInfo(nlParam)
   METHOD setColorFG(nRGB) INLINE wvg_TreeView_SetTextColor(::hWnd, IIf(hb_IsString(nRGB), wvt_GetRGBColorByString(nRGB, 0), nRGB))
   METHOD setColorBG(nRGB) INLINE wvg_TreeView_SetBkColor(::hWnd, IIf(hb_IsString(nRGB), wvt_GetRGBColorByString(nRGB, 1), nRGB))
   METHOD setColorLines(nRGB) INLINE wvg_TreeView_SetLineColor(::hWnd, nRGB)
   METHOD showExpanded(lExpanded, nLevels) INLINE wvg_TreeView_ShowExpanded(::hWnd, IIf(lExpanded == Nil, False, lExpanded), nLevels)

ENDCLASS

METHOD WvgTreeView:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::style := WS_CHILD + WS_TABSTOP + WS_CLIPSIBLINGS
   ::exStyle := WS_EX_CLIENTEDGE // WS_EX_STATICEDGE //+ TVS_EX_FADEINOUTEXPANDOS

   ::className := "SysTreeView32"
   ::objType := objTypeTreeView

   Return Self

METHOD WvgTreeView:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   If ::alwaysShowSelection
      ::style += TVS_SHOWSELALWAYS
   EndIf
   If ::hasButtons
      ::style += TVS_HASBUTTONS
   EndIf
   If ::hasLines
      ::style += TVS_HASLINES + TVS_LINESATROOT
   EndIf

   ::oParent:AddChild(Self)

   ::createControl()

#if 0
   ::SetWindowProcCallback()  // Let parent control the events because all notifications are posted via WM_NOTIFY
#endif

   ::oRootItem := WvgTreeViewItem():New()
   ::oRootItem:hTree := ::hWnd
   ::oRootItem:oWnd := Self

   If ::visible
      ::show()
   EndIf
   ::setPosAndSize(::aPos, ::aSize)

   Return Self

METHOD WvgTreeView:handleEvent(nMessage, aNM)

   Local aHdr

   Switch nMessage

   Case HB_GTE_RESIZED
      If ::isParentCrt()
         ::rePosition()
      EndIf
      ::sendMessage(WM_SIZE, 0, 0)

   Case HB_GTE_COMMAND
      If hb_IsBlock(::sl_lbClick)
         Eval(::sl_lbClick, , , Self)
         Return EVENT_HANDELLED
      EndIf
      Exit

   Case HB_GTE_NOTIFY
      aHdr := wvg_GetNMTreeViewInfo(aNM[2])

      Switch aHdr[NMH_code]

      Case NM_DBLCLK
      Case NM_RETURN
         ::editBuffer := ::oItemSelected
         If ::isParentCrt()
            ::oParent:setFocus()
         EndIf
         If hb_IsBlock(::sl_itemSelected)
            Eval(::sl_itemSelected, ::oItemSelected, {0, 0, 0, 0}, Self)
         EndIf
         If ::isParentCrt()
            If ::pointerFocus
               ::setFocus()
            EndIf
         Else
            ::setFocus()
         EndIf
         Return False

      Case TVN_SELCHANGED
         ::getSelectionInfo(aNM[2])
         If ::isParentCrt()
            ::oParent:setFocus()
         EndIf
         If hb_IsBlock(::sl_itemMarked)
            Eval(::sl_itemMarked, ::oItemSelected, {0, 0, 0, 0}, Self)
         EndIf
         If ::isParentCrt()
            If ::pointerFocus
               ::setFocus()
            EndIf
         Else
            ::setFocus()
         EndIf
         Return True

      Otherwise
         Return False

      EndSwitch
      Exit

#if 0  // It must never reach here
   Case HB_GTE_ANY
      If aNM[1] == WM_LBUTTONDOWN
         aHdr := wvg_GetNMTreeViewInfo(aNM[3])
         ::getSelectionInfo(aNM[2])
         If hb_IsBlock(::sl_lbClick)
            If ::isParentCrt()
               ::oParent:setFocus()
            EndIf
            Eval(::sl_lbClick, , , Self)
            If ::isParentCrt()
               ::setFocus()
            EndIf
         EndIf
         Return EVENT_HANDELLED

      ElseIf aNM[1] == WM_LBUTTONDBLCLK .Or. (aNM[1] == WM_KEYDOWN .And. aNM[2] == K_ENTER)
         ::editBuffer := ::oItemSelected
         If hb_IsBlock(::sl_itemSelected)
            If ::isParentCrt()
               ::oParent:setFocus()
            EndIf
            Eval(::sl_itemSelected, ::oItemSelected, {0, 0, 0, 0}, Self)
            If ::isParentCrt()
               ::setFocus()
            EndIf
         EndIf
         Return False

      EndIf
      Exit
#endif
   EndSwitch

   Return EVENT_UNHANDELLED

METHOD PROCEDURE WvgTreeView:destroy()

   ::wvgWindow:destroy()

   Return

METHOD WvgTreeView:getSelectionInfo(nlParam)

   Local hItemSelected
   Local hParentOfSelected
   Local cParent := Space(20)
   Local cText := Space(20)
   Local n

   wvg_TreeView_GetSelectionInfo(::hWnd, nlParam, @cParent, @cText, @hParentOfSelected, @hItemSelected)

   ::hParentSelected := hParentOfSelected
   ::hItemSelected := hItemSelected
   ::textParentSelected := RTrim(cParent)
   ::textItemSelected := RTrim(cText)

   If (n := AScan(::aItems, {|o|o:hItem == hItemSelected})) > 0
      ::oItemSelected := ::aItems[n]
   EndIf

   Return Self

METHOD WvgTreeView:configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::Initialize(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   Return Self

METHOD WvgTreeView:itemFromPos(aPos)

   HB_SYMBOL_UNUSED(aPos)

   Return Self

METHOD WvgTreeView:itemCollapsed(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_paint := xParam
   EndIf

   Return Self

METHOD WvgTreeView:itemExpanded(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_itemExpanded := xParam
   EndIf

   Return Self

METHOD WvgTreeView:itemMarked(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_itemMarked := xParam
   EndIf

   Return Self

#if 0

METHOD WvgTreeView:itemSelected(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_itemSelected := xParam
   EndIf

   Return Self

#endif
