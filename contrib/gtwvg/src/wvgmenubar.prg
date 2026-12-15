//
// Xbase++ Compatible xbpMenuBar Class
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

CREATE CLASS WvgMenuBar INHERIT wvgWindow

   CLASS VAR nMenuItemID INIT 0

   VAR hMenu
   VAR pMenu

   // Event CallBack Slots
   VAR sl_beginMenu
   VAR sl_endMenu
   VAR sl_itemMarked
   VAR sl_itemSelected
   VAR sl_drawItem
   VAR sl_measureItem
   VAR sl_onMenuKey

   VAR aMenuItems INIT {}

   VAR nPass INIT 0

   VAR caption INIT ""
   VAR nItemID INIT 0
   VAR aIds INIT {}

   VAR className INIT "MENUBAR"

   METHOD numItems() INLINE Len(::aMenuItems)

   METHOD new(oParent, aPresParams, lVisible)
   METHOD create(oParent, aPresParams, lVisible)
   METHOD configure(oParent, aPresParams, lVisible)
   METHOD destroy()
   METHOD delAllItems()
   METHOD delItem(nItemNum)
   METHOD addItem(aItem, p2, p3, p4)
   METHOD findMenuItemById(nId)
   METHOD findMenuPosById(nId)
   METHOD checkItem(nItemNum, lCheck)
   METHOD enableItem(nItemNum)
   METHOD disableItem(nItemNum)

   METHOD getItem(nItemNum)
   METHOD insItem(nItemNum, aItem)
   METHOD isItemChecked(nItemNum)
   METHOD isItemEnabled(nItemNum)
   METHOD selectItem(nItemNum)
   METHOD setItem(nItemNum, aItem)

   // Event Callback Methods
   METHOD beginMenu(xParam) SETGET
   METHOD endMenu(xParam) SETGET
   METHOD itemMarked(xParam) SETGET
   METHOD itemSelected(xParam) SETGET
   METHOD drawItem(xParam) SETGET
   METHOD measureItem(xParam) SETGET
   METHOD onMenuKey(xParam) SETGET

   PROTECTED:
   METHOD putItem(aItem, nPos, lInsert)

ENDCLASS

METHOD WvgMenuBar:new(oParent, aPresParams, lVisible)

   __defaultNIL(@oParent, ::oParent)
   __defaultNIL(@aPresParams, ::aPresParams)
   __defaultNIL(@lVisible, ::visible)

   ::oParent := oParent
   ::aPresParams := aPresParams
   ::visible := lVisible

   ::wvgWindow:new(::oParent, , , , ::aPresParams, ::visible)

   Return Self

METHOD WvgMenuBar:create(oParent, aPresParams, lVisible)

   __defaultNIL(@oParent, ::oParent)
   __defaultNIL(@aPresParams, ::aPresParams)
   __defaultNIL(@lVisible, ::visible)

   ::oParent := oParent
   ::aPresParams := aPresParams
   ::visible := lVisible

   ::wvgWindow:create(::oParent, , , , ::aPresParams, ::visible)

   ::hMenu := wvg_CreateMenu()

   If ::hMenu != 0
      // TODO: check for if the parent already has a menu
      //       we need to destroy that first
      // finally set the menu
#if 0
      wvg_SetMenu(::oParent:getHWND(), ::hMenu)
#endif

#if 0
      // how to make menu invisible ?
      If ::visible
         wvg_ShowWindow(::oParent:getHWND(), SW_MINIMIZE)
         wvg_ShowWindow(::oParent:getHWND(), SW_NORMAL)
      EndIf
#endif

      ::oParent:oMenu := Self

      ::pMenu := win_N2P(::hMenu)
   EndIf

   Return Self

METHOD WvgMenuBar:configure(oParent, aPresParams, lVisible)

   __defaultNIL(@oParent, ::oParent)
   __defaultNIL(@aPresParams, ::aPresParams)
   __defaultNIL(@lVisible, ::visible)

   ::oParent := oParent
   ::aPresParams := aPresParams
   ::visible := lVisible

   Return Self

METHOD WvgMenuBar:destroy()

   If !Empty(::hMenu)
      ::DelAllItems()

      If !wvg_DestroyMenu(::hMenu)
#if 0
         Throw(ErrorNew("wvtMenu", 1000, "wvtMenu:Destroy()", "Destroy menu FAILED", {}))
#endif
      EndIf

      ::hMenu := 0
   EndIf

   Return True

METHOD WvgMenuBar:delAllItems()

   Local lResult := True
   Local nItems

   nItems := ::numItems()
   Do While nItems > 0 .And. lResult
      lResult := ::DelItem(nItems)
      nItems--
   EndDo

   Return lResult

METHOD WvgMenuBar:delItem(nItemNum)

   Local lResult := False

   If nItemNum > 0 .And. nItemNum <= ::numItems()
      If ::aMenuItems[nItemNum][WVT_MENU_TYPE] == MF_POPUP
         ::aMenuItems[nItemNum][WVT_MENU_MENUOBJ]:Destroy()
      EndIf

      If (lResult := wvg_DeleteMenu(::hMenu, nItemNum - 1, MF_BYPOSITION)) // Remember ZERO base
         hb_ADel(::aMenuItems, nItemNum, True)
      Else
#if 0
         Throw(ErrorNew("wvtMenu", 1000, "wvtMenu:DelItem()", "Delete menu item FAILED", {nItemNum}))
#endif
      EndIf
   EndIf

   Return lResult

// {xCaption, bAction, nStyle, nAttrb}
METHOD WvgMenuBar:addItem(aItem, p2, p3, p4)

   Local xCaption
   Local bAction
   Local nStyle
   Local nAttrib

   If PCount() == 1 .And. hb_IsArray(aItem)
      ASize(aItem, 4)
      xCaption := aItem[1]
      bAction := aItem[2]
      nStyle := aItem[3]
      nAttrib := aItem[4]
   Else
      xCaption := aItem
      bAction := p2
      nStyle := p3
      nAttrib := p4
   EndIf

   Return ::putItem({xCaption, bAction, nStyle, nAttrib}, -1, True)

METHOD WvgMenuBar:putItem(aItem, nPos, lInsert)

   Local nItemIndex
   Local cCaption
   Local xCaption
   Local bAction
   Local nStyle
   Local nAttrib

   __defaultNIL(@lInsert, True)

   ASize(aItem, 4)

   xCaption := aItem[1]
   bAction := aItem[2]
   nStyle := aItem[3]
   nAttrib := aItem[4]

   // xCaption : Nil | cPrompt | ncResource | oMenu
   Switch ValType(xCaption)
   Case "U"  // Separator
      aItem := {MF_SEPARATOR, 0, 0, , nStyle, nAttrib}
      Exit

   Case "C"
      If Left(xCaption, 1) == "-"
         aItem := {MF_SEPARATOR, 0, 0, , nStyle, nAttrib}
      Else
         aItem := {MF_STRING, ++::nMenuItemID, xCaption, bAction, nStyle, nAttrib}
      EndIf
      Exit

   Case "O"
      cCaption := IIf(bAction == Nil, xCaption:title, bAction)
      aItem := {MF_POPUP, xCaption:hMenu, cCaption, xCaption, nStyle, nAttrib}
      Exit

   Case "N"  // Resource ID
      Exit

   EndSwitch

   If nPos <= 0
      AAdd(::aMenuItems, aItem)
      nItemIndex := Len(::aMenuItems)
      wvg_AppendMenu(::hMenu, aItem[1], aItem[2], IIf(hb_IsString(aItem[3]), StrTran(aItem[3], "~", "&"), aItem[3]))
   Else
      nItemIndex := nPos
      If lInsert
         ::aMenuItems := hb_AIns(::aMenuItems, nPos, aItem, True)
         wvg_InsertMenu(::hMenu, nItemIndex - 1, aItem[1] + MF_BYPOSITION, aItem[2], IIf(hb_IsString(aItem[3]), StrTran(aItem[3], "~", "&"), aItem[3]))
      Else
         If hb_IsString(xCaption)
            aItem[2] := ::aMenuItems[nItemIndex][2]
         EndIf
         ::aMenuItems[nItemIndex] := aItem
         wvg_SetMenuItem(::hMenu, nItemIndex - 1, aItem[2], IIf(hb_IsString(aItem[3]), StrTran(aItem[3], "~", "&"), aItem[3]), hb_IsString(xCaption))
      EndIf
   EndIf

   If ++::nPass == 1
      If ::oParent:className() $ "WVGCRT,WVGDIALOG"
         wvg_SetMenu(::oParent:getHWND(), ::hMenu)
      EndIf
   Else
      If ::oParent:className() $ "WVGCRT,WVGDIALOG"
         wvg_DrawMenuBar(::oParent:getHWND())
      EndIf
   EndIf

   Return nItemIndex

METHOD WvgMenuBar:findMenuItemById(nId)

   Local x
   Local aResult := {}

   If !Empty(nId)
      x := ::numItems()

      Do While x > 0 .And. Empty(aResult)
         If ::aMenuItems[x][WVT_MENU_TYPE] == MF_POPUP
            aResult := ::aMenuItems[x][WVT_MENU_MENUOBJ]:findMenuItemById(nId)

         ElseIf ::aMenuItems[x][WVT_MENU_IDENTIFIER] == nId
            aResult := {x, ::aMenuItems[x][WVT_MENU_ACTION], ::sl_itemSelected, Self}

         EndIf
         x--
      EndDo
   EndIf

   Return aResult

METHOD WvgMenuBar:findMenuPosById(nId)

   Local x
   Local nPos

   If !Empty(nId)
      x := ::numItems()

      Do While x > 0 .And. Empty(nPos)
         If ::aMenuItems[x][WVT_MENU_TYPE] == MF_POPUP
            nPos := ::aMenuItems[x][WVT_MENU_MENUOBJ]:findMenuPosById(nId)

         ElseIf ::aMenuItems[x][WVT_MENU_IDENTIFIER] == nId
            nPos := x

         EndIf
         x--
      EndDo
   EndIf

   Return nPos

METHOD WvgMenuBar:checkItem(nItemNum, lCheck)

   Local nRet := -1

   __defaultNIL(@lCheck, True)

   If !Empty(::hMenu) .And. hb_IsNumeric(nItemNum)
      nRet := wvg_CheckMenuItem(::hMenu, nItemNum - 1, MF_BYPOSITION + IIf(lCheck, MF_CHECKED, MF_UNCHECKED))
   EndIf

   Return IIf(nRet == -1, False, True)

METHOD WvgMenuBar:enableItem(nItemNum)

   Local lSuccess := False

   If !Empty(::hMenu) .And. hb_IsNumeric(nItemNum)
      lSuccess := wvg_EnableMenuItem(::hMenu, nItemNum - 1, MF_BYPOSITION + MF_ENABLED)
   EndIf

   Return lSuccess

METHOD WvgMenuBar:disableItem(nItemNum)

   Local lSuccess := False

   If !Empty(::hMenu) .And. !Empty(nItemNum)
      lSuccess := wvg_EnableMenuItem(::hMenu, nItemNum - 1, MF_BYPOSITION + MF_GRAYED)
   EndIf

   Return lSuccess

METHOD WvgMenuBar:getItem(nItemNum)

   If hb_IsNumeric(nItemNum) .And. nItemNum > 0 .And. nItemNum <= Len(::aMenuItems)
      Return {::aMenuItems[nItemNum][3], ::aMenuItems[nItemNum][4], ::aMenuItems[nItemNum][5], ::aMenuItems[nItemNum][6]}
   EndIf

   Return Nil

METHOD WvgMenuBar:insItem(nItemNum, aItem)

   ::putItem(aItem, nItemNum, True)

   Return Self

METHOD WvgMenuBar:isItemChecked(nItemNum)
   Return wvg_IsMenuItemChecked(::hMenu, nItemNum - 1)

METHOD WvgMenuBar:isItemEnabled(nItemNum)
   Return wvg_IsMenuItemEnabled(::hMenu, nItemNum - 1)

METHOD WvgMenuBar:selectItem(nItemNum)
   Return !hb_IsNumeric(nItemNum)

METHOD WvgMenuBar:setItem(nItemNum, aItem)
   Return ::putItem(aItem, nItemNum, False)

METHOD WvgMenuBar:beginMenu(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_beginMenu := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgMenuBar:endMenu(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_endMenu := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgMenuBar:itemMarked(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_itemMarked := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgMenuBar:itemSelected(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_itemSelected := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgMenuBar:drawItem(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_drawItem := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgMenuBar:measureItem(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_measureItem := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgMenuBar:onMenuKey(xParam)

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_onMenuKey := xParam
      Return Nil
   EndIf

   Return Self
