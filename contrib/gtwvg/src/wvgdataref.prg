//
// Xbase++ dataRef Compatible Class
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

CREATE CLASS WvgDataRef

   VAR changed INIT False
   VAR dataLink INIT Nil
   VAR lastValid INIT True
   VAR sl_undo INIT Nil
   VAR undoBuffer INIT Nil
   VAR sl_validate INIT Nil

   METHOD new()

   VAR sl_editBuffer
   VAR sl_buffer

   ACCESS editBuffer INLINE ::sl_editBuffer
   ASSIGN editBuffer(xData) INLINE ::sl_editBuffer := xData

   METHOD getData()
   METHOD setData(xValue, mp2)
   METHOD undo()

   METHOD validate(xParam) SETGET

ENDCLASS

METHOD WvgDataRef:new()
   Return Self

METHOD WvgDataRef:getData()

   Do Case
   Case ::className() == "COMBOBOX"
      If hb_IsObject(::XbpListBox) .And. hb_IsBlock(::XbpListBox:dataLink)
         ::sl_editBuffer := ::XbpListBox:getData()
      ElseIf hb_IsObject(::XbpSLE) .And. hb_IsBlock(::XbpSLE:dataLink)
         ::sl_editBuffer := ::XbpSLE:getData()
      ElseIf hb_IsObject(::XbpListBox)
         ::sl_editBuffer := ::XbpListBox:getData()
      EndIf

   Case ::className() == "EDIT"
      ::sl_editBuffer := wvg_GetMessageText(::hWnd, WM_GETTEXT, ::bufferLength + 1)

   Case ::className() == "LISTBOX"
      ::sl_editBuffer := wvg_LBGetCurSel(::hWnd) + 1

#if 0 // This is contrary the documentation of Xbase++
      If ::oParent:className() == "COMBOBOX"
         ::sl_editBuffer := {}
         For i := 1 To ::numItems()
            AAdd(::sl_editBuffer, ::getItem(i))
         Next
      Else
         ::sl_editBuffer := wvg_LBGetCurSel(::hWnd) + 1
      EndIf
#endif
   EndCase

   If hb_IsBlock(::dataLink)
      Eval(::dataLink, ::sl_editBuffer)
   EndIf

   Return ::sl_editBuffer

METHOD WvgDataRef:setData(xValue, mp2)

   Local s

   HB_SYMBOL_UNUSED(mp2)

   If hb_IsBlock(::dataLink)
      ::sl_editBuffer := Eval(::dataLink)
   ElseIf xValue != Nil
      ::sl_editBuffer := xValue
   EndIf

   Switch ::className()

   Case "BUTTON"     // CheckBox, Radio, 3State
      ::sendMessage(BM_SETCHECK, IIf(::sl_editBuffer, BST_CHECKED, BST_UNCHECKED), 0)
      Exit

   Case "LISTBOX"    // Single Selection
      If hb_IsNumeric(::sl_editBuffer)
         Return wvg_lbSetCurSel(::hWnd, ::sl_editBuffer - 1) >= 0
      EndIf
      Exit

   Case "SysTreeView32"
      If ::sl_editBuffer != Nil .And. ::sl_editBuffer:hItem != Nil
         wvg_TreeView_SelectItem(::hWnd, ::sl_editBuffer:hItem)
      EndIf
      Exit

   Case "EDIT"
      If hb_IsString(::sl_editBuffer)
         wvg_SendMessageText(::hWnd, WM_SETTEXT, 0, ::sl_editBuffer)
      EndIf
      Exit

   Case "SCROLLBAR"
      If ::sl_editBuffer != Nil
         wapi_SetScrollPos(::pWnd, SB_CTL, ::sl_editBuffer, True)
      EndIf
      Exit

   Case "COMBOBOX"
      If hb_IsArray(::sl_editBuffer)
         // NOT sure which way it should behave.
         // Xbase++ documentation IN this regard is crappy.
         For Each s In ::sl_editBuffer
            ::addItem(s)
         Next
      EndIf

   EndSwitch

   Return ::sl_editBuffer

METHOD WvgDataRef:undo()
   Return False

METHOD WvgDataRef:validate(xParam)

   If PCount() == 0 .And. hb_IsBlock(::sl_validate)
      Return Eval(::sl_validate, Self)
   ElseIf hb_IsBlock(xParam)
      ::sl_validate := xParam
   EndIf

   Return True
