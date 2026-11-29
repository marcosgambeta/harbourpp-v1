//
// The Debugger
//
// Copyright 1999 Antonio Linares <alinares@fivetech.com>
// Copyright 2000 Luiz Rafael Culik <culik@sl.conex.net> (:Move())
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

/* NOTE: Don't use SAY/DevOut()/DevPos() for screen output, otherwise
         the debugger output may interfere with the applications output
         redirection, and is also slower. [vszakats] */

#pragma -b-

#define HB_CLS_NOTOBJECT      // do not inherit from HBObject class
#include "hbclass.ch"

#include "hbmemvar.ch"

#include "box.ch"
#include "inkey.ch"
#include "setcurs.ch"

CREATE CLASS HBDbWindow // Debugger windows and dialogs

   VAR nTop
   VAR nLeft
   VAR nBottom
   VAR nRight
   VAR cCaption
   VAR cBackImage
   VAR cColor
   VAR lFocused     INIT False
   VAR bGotFocus
   VAR bLostFocus
   VAR bKeyPressed
   VAR bPainted
   VAR bLButtonDown
   VAR bLDblClick
   VAR lShadow      INIT False
   VAR lVisible     INIT False
   VAR Cargo
   VAR Browser

   METHOD New(nTop, nLeft, nBottom, nRight, cCaption, cColor)

   METHOD Hide()
   METHOD IsOver(nRow, nCol)
   METHOD nWidth() INLINE ::nRight - ::nLeft + 1
   METHOD Clear()
   METHOD ScrollUp(nLines)
   METHOD SetCaption(cCaption)
   METHOD ShowCaption()
   METHOD SetFocus(lOnOff)
   METHOD Show(lFocused)
   METHOD ShowModal()
   METHOD LButtonDown(nMRow, nMCol)
   METHOD LDblClick(nMRow, nMCol)
   METHOD LoadColors()

   METHOD Move()
   METHOD KeyPressed(nKey)
   METHOD Refresh()
   METHOD Resize(nTop, nLeft, nBottom, nRight)

ENDCLASS

METHOD HBDbWindow:New(nTop, nLeft, nBottom, nRight, cCaption, cColor)

   ::nTop     := nTop
   ::nLeft    := nLeft
   ::nBottom  := nBottom
   ::nRight   := nRight
   ::cCaption := cCaption
   ::cColor   := hb_defaultValue(cColor, __dbgColors()[1])

   Return Self

METHOD PROCEDURE HBDbWindow:Clear()

   hb_Scroll(::nTop + 1, ::nLeft + 1, ::nBottom - 1, ::nRight - 1, Nil, Nil, ::cColor)

   Return

METHOD PROCEDURE HBDbWindow:Hide()

   __dbgRestScreen(::nTop, ::nLeft, ::nBottom + IIf(::lShadow, 1, 0), ::nRight + IIf(::lShadow, 2, 0), ::cBackImage)
   ::cBackImage := Nil
   ::lVisible := False

   Return

METHOD HBDbWindow:IsOver(nRow, nCol)

   Return nRow >= ::nTop .AND. nRow <= ::nBottom .AND. nCol >= ::nLeft .AND. nCol <= ::nRight

METHOD PROCEDURE HBDbWindow:ScrollUp(nLines)

   hb_Scroll(::nTop + 1, ::nLeft + 1, ::nBottom - 1, ::nRight - 1, hb_defaultValue(nLines, 1), Nil, ::cColor)

   Return

METHOD PROCEDURE HBDbWindow:SetCaption(cCaption)

   ::cCaption := cCaption

   Return

METHOD PROCEDURE HBDbWindow:ShowCaption()

   If !Empty(::cCaption)
      hb_DispOutAt(::nTop, ::nLeft + ((::nRight - ::nLeft) / 2) - ((Len(::cCaption) + 2) / 2), " " + ::cCaption + " ", ::cColor)
   EndIf

   Return

METHOD PROCEDURE HBDbWindow:SetFocus(lOnOff)

   If !lOnOff .AND. hb_IsEvalItem(::bLostFocus)
      Eval(::bLostFocus, Self)
   EndIf

   ::lFocused := lOnOff

   If lOnOff .AND. hb_IsEvalItem(::bGotFocus)
      Eval(::bGotFocus, Self)
   EndIf

   Return

METHOD PROCEDURE HBDbWindow:Refresh()

   DispBegin()

   hb_DispBox(::nTop, ::nLeft, ::nBottom, ::nRight, IIf(::lFocused, HB_B_DOUBLE_UNI, HB_B_SINGLE_UNI), ::cColor)
   hb_DispOutAtBox(::nTop, ::nLeft + 1, hb_UTF8ToStrBox("[■]"), ::cColor)

   ::ShowCaption(::cCaption)

   If hb_IsEvalItem(::bPainted)
      Eval(::bPainted, Self)
   EndIf

   DispEnd()

   Return

METHOD PROCEDURE HBDbWindow:Show(lFocused)

   ::cBackImage := __dbgSaveScreen(::nTop, ::nLeft, ::nBottom + IIf(::lShadow, 1, 0), ::nRight + IIf(::lShadow, 2, 0))
   hb_Scroll(::nTop, ::nLeft, ::nBottom, ::nRight, Nil, Nil, ::cColor)
   ::SetFocus(hb_defaultValue(lFocused, ::lFocused))

   If ::lShadow
      hb_Shadow(::nTop, ::nLeft, ::nBottom, ::nRight)
   EndIf

   ::Refresh()
   ::lVisible := True

   Return

METHOD PROCEDURE HBDbWindow:ShowModal()

   Local lExit := False
   Local nKey

   ::lShadow := True
   ::Show()

   Do While !lExit
      nKey := __dbgInkey()

      If hb_IsEvalItem(::bKeyPressed)
         Eval(::bKeyPressed, nKey)
      EndIf

      Switch nKey
      Case K_ESC
         lExit := True
         Exit

      Case K_LBUTTONDOWN
         If MRow() == ::nTop .AND. MCol() >= ::nLeft + 1 .AND. ;
            MCol() <= ::nLeft + 3
            lExit := True
         EndIf
         Exit

      EndSwitch
   EndDo

   ::Hide()

   Return

METHOD PROCEDURE HBDbWindow:LButtonDown(nMRow, nMCol)

   If hb_IsEvalItem(::bLButtonDown)
      Eval(::bLButtonDown, nMRow, nMCol)
   EndIf

   Return

METHOD PROCEDURE HBDbWindow:LDblClick(nMRow, nMCol)

   If hb_IsEvalItem(::bLDblClick)
      Eval(::bLDblClick, nMRow, nMCol)
   EndIf

   Return

METHOD PROCEDURE HBDbWindow:Move()

   Local nOldTop    := ::nTop
   Local nOldLeft   := ::nLeft
   Local nOldBottom := ::nbottom
   Local nOldRight  := ::nright
   Local nKey

   Do While True
      __dbgRestScreen(Nil, Nil, Nil, Nil, ::cBackImage)
      hb_DispBox(::nTop, ::nLeft, ::nRight, ::nBottom, Replicate(hb_UTF8ToStrBox("░"), 8) + " ", ::cColor)

      Switch nKey := __dbgInkey()
      Case K_UP

         If ::nTop != 0
            ::nTop--
            ::nBottom--
         EndIf
         Exit

      Case K_DOWN

         If ::nBottom != MaxRow()
            ::nTop++
            ::nBottom++
         EndIf
         Exit

      Case K_LEFT

         If ::nLeft != 0
            ::nLeft--
            ::nRight--
         EndIf
         Exit

      Case K_RIGHT

         If ::nBottom != MaxRow()
            ::nLeft++
            ::nRight++
         EndIf
         Exit

      Case K_ESC

         ::nTop    := nOldTop
         ::nLeft   := nOldLeft
         ::nBottom := nOldBottom
         ::nRight  := nOldRight
         Exit

      EndSwitch

      If nKey == K_ESC .OR. nKey == K_ENTER
         Exit
      EndIf
   EndDo

#if 0
   hb_keySetLast(0)
#endif

   Return

METHOD PROCEDURE HBDbWindow:KeyPressed(nKey)

   If hb_IsEvalItem(::bKeyPressed)
      Eval(::bKeyPressed, nKey, Self)
   EndIf

   Return

METHOD PROCEDURE HBDbWindow:LoadColors()

   Local aClr := __dbgColors()

   ::cColor := aClr[1]

   If ::Browser != Nil
      ::Browser:ColorSpec := aClr[2] + "," + aClr[5] + "," + aClr[3] + "," + aClr[6]
   EndIf

   Return

METHOD HBDbWindow:Resize(nTop, nLeft, nBottom, nRight)

   Local lShow

   If (!hb_IsNumeric(nTop) .OR. nTop == ::nTop) .AND. ;
      (!hb_IsNumeric(nLeft) .OR. nLeft == ::nLeft) .AND. ;
      (!hb_IsNumeric(nBottom) .OR. nBottom == ::nBottom) .AND. ;
      (!hb_IsNumeric(nRight) .OR. nRight == ::nRight)
      Return Self
   EndIf

   If (lShow := ::lVisible)
      ::Hide()
   EndIf

   If hb_IsNumeric(nTop)
      ::nTop := nTop
   EndIf
   If hb_IsNumeric(nBottom)
      ::nBottom := nBottom
   EndIf
   If hb_IsNumeric(nLeft)
      ::nLeft := nLeft
   EndIf
   If hb_IsNumeric(nRight)
      ::nRight := nRight
   EndIf

   If ::Browser != Nil
      ::Browser:Resize(::nTop + 1, ::nLeft + 1, ::nBottom - 1, ::nRight - 1)
   EndIf

   If lShow
      ::Show(::lFocused)
   EndIf

   Return Self
