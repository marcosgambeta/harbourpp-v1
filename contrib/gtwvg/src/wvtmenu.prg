//
// Wvt*Classes
//
// Copyright 2007-2012 Pritpal Bedi <bedipritpal@hotmail.com>
// Based On:
// Video subsystem for Windows using GUI windows instead of Console
//     Copyright 2003 Peter Rees <peter@rees.co.nz>
//                    Rees Software and Systems Ltd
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

#include <hbclass.ch>
#include <hbgtinfo.ch>
#include <inkey.ch>
#include <setcurs.ch>

#include "wvtwin.ch"

#define K_LBUTTONPRESSED        1021
#define K_RBUTTONPRESSED        1022
#define K_MBUTTONPRESSED        1023

#define K_SBLINEUP              1051
#define K_SBLINEDOWN            1052
#define K_SBPAGEUP              1053
#define K_SBPAGEDOWN            1054

#define K_SBLINELEFT            1055
#define K_SBLINERIGHT           1056
#define K_SBPAGELEFT            1057
#define K_SBPAGERIGHT           1058

#define K_SBTHUMBTRACKVERT      1059
#define K_SBTHUMBTRACKHORZ      1060

#define OBJ_CHILD_OBJ             1
#define OBJ_CHILD_EVENTS          2
#define OBJ_CHILD_DATABLOCK       3
#define OBJ_CHILD_REFRESHBLOCK    4

// Class WvtMenu [Peter Rees]
CREATE CLASS wvtMenu

   METHOD create(cCaption)
   METHOD AddItem(cCaption, bAction)
   METHOD DelAllItems()
   METHOD DelItem(nItemNum)
   METHOD EnableItem(nItemNum)
   METHOD DisableItem(nItemNum)
   METHOD NumItems()
   METHOD Destroy()
   METHOD GetItem(nItemNum)
   METHOD FindMenuItemById(nId)
   METHOD DrawMenuBar()

   CLASS VAR MenuItemId INIT 1

   VAR aItems
   VAR hMenu
   VAR Caption
   VAR IdNumber

ENDCLASS

METHOD wvtMenu:Create(cCaption)

   ::aItems := {}

   If Empty(::hMenu := wvt_CreateMenu())
#if 0
      Throw(ErrorNew("wvtMenu", 1000, "wvtMenu:Init()", "Create Menu Error", {cCaption, cCaption}))
#endif
   EndIf
   ::Caption := IIf(cCaption == Nil, "", cCaption)

   Return Self

METHOD wvtMenu:Destroy()

   If !Empty(::hMenu)
      ::DelAllItems()

      If !wvt_DestroyMenu(::hMenu)
#if 0
         Throw(ErrorNew("wvtMenu", 1000, "wvtMenu:Destroy()", "Destroy menu FAILED", {}))
#endif
      EndIf
      ::hMenu := 0
   EndIf

   Return True

METHOD wvtMenu:AddItem(cCaption, bAction)

   Local lResult := False
   Local aItem

   If !Empty(::hMenu) .And. (!Empty(cCaption) .Or. !Empty(bAction))
      If hb_IsObject(bAction)
         cCaption := IIf(!Empty(cCaption), cCaption, bAction:Caption)
         aItem := {MF_POPUP, bAction:hMenu, cCaption, bAction}   // bAction is a wvtMenu object reference
      ElseIf hb_IsBlock(bAction)
         aItem := {MF_STRING, ::MenuItemId++, cCaption, bAction} // bAction is a code block to execute
      ElseIf Left(cCaption, 1) == "-"
         aItem := {MF_SEPARATOR, 0, 0, Nil}
      Else
#if 0
         Throw(ErrorNew("wvtMenu", 3101, "wvtMenu:AddItem()", "Argument Error", {cCaption, bAction}))
#endif
      EndIf

      If !wvt_AppendMenu(::hMenu, aItem[WVT_MENU_TYPE], aItem[WVT_MENU_IDENTIFIER], aItem[WVT_MENU_CAPTION])
#if 0
         Throw(ErrorNew("wvtMenu", 1000, "wvtMenu:AddItem()", "Add menu item", {cCaption, bAction}))
#endif
      EndIf

      AAdd(::aItems, aItem)

      lResult := True
   EndIf

   Return lResult

METHOD wvtMenu:DelAllItems()

   Local lResult := True
   Local nItems

   nItems := ::NumItems()
   Do While nItems > 0 .And. lResult
      lResult := ::DelItem(nItems)
      nItems--
   EndDo

   Return lResult

METHOD wvtMenu:DelItem(nItemNum)

   Local lResult := False

   If nItemNum > 0 .And. nItemNum <= ::NumItems()
      If ::aItems[nItemNum][WVT_MENU_TYPE] == MF_POPUP
         ::aItems[nItemNum][WVT_MENU_MENUOBJ]:Destroy()
      EndIf

      If (lResult := wvt_DeleteMenu(::hMenu, nItemNum - 1, MF_BYPOSITION)) // Remember ZERO base
         hb_ADel(::aItems, nItemNum, True)
      Else
#if 0
         Throw(ErrorNew("wvtMenu", 1000, "wvtMenu:DelItem()", "Delete menu item FAILED", {nItemNum}))
#endif
      EndIf
   EndIf

   Return lResult

METHOD wvtMenu:EnableItem(nItemNum)

   Local nPrevious := -1

   If !Empty(::hMenu) .And. !Empty(nItemNum)
      nPrevious := wvt_EnableMenuItem(::hMenu, nItemNum - 1, MF_BYPOSITION + MF_ENABLED)
   EndIf

   Return nPrevious

METHOD wvtMenu:DisableItem(nItemNum)

   Local nPrevious := -1

   If !Empty(::hMenu) .And. !Empty(nItemNum)
      nPrevious := wvt_EnableMenuItem(::hMenu, nItemNum - 1, MF_BYPOSITION + MF_GRAYED)
   EndIf

   Return nPrevious

METHOD wvtMenu:NumItems()
   Return Len(::aItems)

METHOD wvtMenu:GetItem(nItemNum)

   Local nItems := ::NumItems()
   Local aResult := Nil

   If nItemNum > 0 .And. nItemNum <= nItems
      aResult := ::aItems[nItemNum]
   EndIf

   Return aResult

METHOD wvtMenu:FindMenuItemById(nId)

   Local x
   Local aResult := {}

   If !Empty(nId)
      x := ::NumItems()
      Do While x > 0 .And. Empty(aResult)
         If ::aItems[x][WVT_MENU_TYPE] == MF_POPUP
            aResult := ::aItems[x][WVT_MENU_MENUOBJ]:FindMenuItemById(nId)
         ElseIf ::aItems[x][WVT_MENU_IDENTIFIER] == nId
            aResult := ::aItems[x]
         EndIf
         x--
      EndDo
   EndIf

   Return aResult

METHOD PROCEDURE wvtMenu:DrawMenuBar()

   wvt_DrawMenuBar()

   Return
