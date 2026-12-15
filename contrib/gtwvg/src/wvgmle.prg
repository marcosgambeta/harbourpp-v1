//
// Xbase++ xbpMLE compatible Class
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

CREATE CLASS WvgMLE INHERIT WvgWindow, WvgDataRef

   VAR border INIT True
   VAR editable INIT True
   VAR horizScroll INIT True
   VAR vertScroll INIT True
   VAR wordWrap INIT True
   VAR ignoreTab INIT False

   VAR bufferLength INIT 32000

   METHOD new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible) VIRTUAL
   METHOD destroy()
   METHOD handleEvent(nMessage, aNM)

   METHOD clear()
   METHOD copyMarked()
   METHOD cutMarked()
   METHOD deleteMarked() VIRTUAL
   METHOD delete() VIRTUAL
   METHOD pasteMarked() VIRTUAL
   METHOD queryFirstChar() VIRTUAL
   METHOD queryMarked() VIRTUAL
   METHOD setFirstChar() VIRTUAL
   METHOD setMarked() VIRTUAL
   METHOD insert() VIRTUAL
   METHOD charFromLine(nLine) VIRTUAL
   METHOD lineFromChar() VIRTUAL
   METHOD pos() VIRTUAL

   VAR sl_undo INIT True
   ACCESS undo INLINE IIf(::sl_undo, Nil, Nil)
   ASSIGN undo(lUndo) INLINE ::sl_undo := lUndo

   METHOD setEditable() VIRTUAL
   METHOD setWrap() VIRTUAL

   VAR sl_hScroll
   ACCESS hScroll INLINE ::sl_hScroll
   ASSIGN hScroll(bBlock) INLINE ::sl_hScroll := bBlock

   VAR sl_vScroll
   ACCESS vScroll INLINE ::sl_vScroll
   ASSIGN vScroll(bBlock) INLINE ::sl_vScroll := bBlock

   METHOD changed(lChanged) SETGET

ENDCLASS

METHOD WvgMLE:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::style := WS_CHILD + ES_MULTILINE + ES_WANTRETURN
   ::exStyle := WS_EX_CLIENTEDGE
   ::className := "EDIT"
   ::objType := objTypeMLE

   Return Self

METHOD WvgMLE:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   If ::tabStop
      ::style += WS_TABSTOP
   EndIf
   If !::editable
      ::style += ES_READONLY
   EndIf
   If ::border
      ::style += WS_BORDER
   EndIf
   If !::wordWrap
      If ::horizScroll
         ::style += WS_HSCROLL
      Else
         ::style += ES_AUTOHSCROLL
      EndIf
   EndIf
   If ::vertScroll
      ::style += WS_VSCROLL
   Else
      ::style += ES_AUTOVSCROLL
   EndIf

   ::oParent:addChild(Self)

   ::createControl()

   ::SetWindowProcCallback()

   If ::visible
      ::show()
   EndIf
   ::setPosAndSize()

   Return Self

METHOD WvgMLE:handleEvent(nMessage, aNM)

   Switch nMessage

   Case HB_GTE_COMMAND
      Switch aNM[NMH_code]
      Case EN_KILLFOCUS
         If hb_IsBlock(::sl_killInputFocus)
            Eval(::sl_killInputFocus, , , Self)
         EndIf
         Exit
      Case EN_SETFOCUS
         If hb_IsBlock(::sl_setInputFocus)
            Eval(::sl_setInputFocus, , , Self)
         EndIf
         Exit
      Case EN_HSCROLL
         If hb_IsBlock(::sl_hScroll)
            Eval(::sl_hScroll, , , Self)
         EndIf
         Exit
      Case EN_VSCROLL
         If hb_IsBlock(::sl_vScroll)
            Eval(::sl_vScroll, , , Self)
         EndIf
         Exit
      Case EN_CHANGE
         Exit
      Case EN_UPDATE
         Exit
      Case EN_MAXTEXT
      EndSwitch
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
      Exit

   Case HB_GTE_ANY
      If ::isParentCrt()
         Switch aNM[NMH_code]
         Case WM_KEYDOWN
            If aNM[2] == VK_TAB
               ::oParent:setFocus()
               Return EVENT_HANDELLED
            EndIf
            Exit
         Case WM_KILLFOCUS
            If hb_IsBlock(::sl_killInputFocus)
               Eval(::sl_killInputFocus, , , Self)
            EndIf
            Exit
         Case WM_SETFOCUS
            If hb_IsBlock(::sl_setInputFocus)
               Eval(::sl_setInputFocus, , , Self)
            EndIf
            Exit
         Case WM_HSCROLL
            If hb_IsBlock(::sl_hScroll)
               Eval(::sl_hScroll, , , Self)
            EndIf
            Exit
         Case WM_VSCROLL
            If hb_IsBlock(::sl_vScroll)
               Eval(::sl_vScroll, , , Self)
            EndIf
         EndSwitch
      EndIf

   EndSwitch

   Return EVENT_UNHANDELLED

METHOD PROCEDURE WvgMLE:destroy()

   ::wvgWindow:destroy()

   Return

METHOD WvgMLE:changed(lChanged)

   Local lChg := ::sendMessage(EM_GETMODIFY, 0, 0)

   If hb_IsLogical(lChanged)
      ::sendMessage(EM_SETMODIFY, IIf(lChanged, 0, 1), 0)
   EndIf

   Return lChg

METHOD WvgMLE:clear()

   Local cText := ::getData()

   ::setData("")

   Return Len(cText)

METHOD WvgMLE:copyMarked()

   Local n
   Local nB
   Local nE

   n := ::sendMessage(EM_GETSEL)
   nB := wvg_LOWORD(n)
   nE := wvg_HIWORD(n)

   If (n := nE - nB) > 0
      wvt_SetClipboard(SubStr(::getData(), nB, n))
   EndIf

   Return n

METHOD WvgMLE:cutMarked()

   Local n
   Local nB
   Local nE
   Local cText

   n := ::sendMessage(EM_GETSEL)
   nB := wvg_LOWORD(n)
   nE := wvg_HIWORD(n)

   If (n := nE - nB) > 0
      cText := ::getData()
      ::setData(SubStr(cText, 1, nB - 1) + SubStr(cText, nE))
   EndIf

   Return n
