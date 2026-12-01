//
// CheckBox class
//
// Copyright 2000 Luiz Rafael Culik <culik@sl.conex.net>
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

#include "hbclass.ch"

#include "button.ch"
#include "color.ch"
#include "setcurs.ch"

// NOTE: Harbour doesn't support CA-Cl*pper 5.3 GUI functionality, but
//       it has all related variables and methods.

// NOTE: CA-Cl*pper 5.3 uses a mixture of QQOut(), DevOut(), Disp*()
//       functions to generate screen output. Harbour uses Disp*()
//       functions only. [vszakats]

#ifdef HB_COMPAT_C53

CREATE CLASS CheckBox Function HBCheckBox

   EXPORTED:

   VAR cargo

   METHOD display()
   METHOD hitTest(nMRow, nMCol)
   METHOD killFocus()
   METHOD select(lState)
   METHOD setFocus()

   METHOD bitmaps(aBitmaps) SETGET
   METHOD buffer() SETGET
   METHOD capCol(nCapCol) SETGET
   METHOD capRow(nCapRow) SETGET
   METHOD caption(cCaption) SETGET
   METHOD col(nCol) SETGET
   METHOD colorSpec(cColorSpec) SETGET
   METHOD fBlock(bFBlock) SETGET
   METHOD hasFocus() SETGET
   METHOD message(cMessage) SETGET
   METHOD row(nRow) SETGET
   METHOD sBlock(bSBlock) SETGET
   METHOD style(cStyle) SETGET
   METHOD typeOut() SETGET

   METHOD Init(nRow, nCol, cCaption) // NOTE: This method is a Harbour extension [vszakats]

   PROTECTED:

   VAR aBitmaps   INIT {"check_f.bmu", "check_e.bmu"}
   VAR lBuffer    INIT False
   VAR nCapCol
   VAR nCapRow
   VAR cCaption
   VAR nCol
   VAR cColorSpec
   VAR bFBlock
   VAR lHasFocus  INIT False
   VAR cMessage   INIT ""
   VAR nRow
   VAR bSBlock
   VAR cStyle     INIT hb_UTF8ToStr("[√ ]")

   VAR nCursor

ENDCLASS

METHOD CheckBox:setFocus()

   If !::lHasFocus
      ::nCursor := SetCursor(SC_NONE)
      ::lHasFocus := True
      ::display()

      If hb_IsEvalItem(::bFBlock)
         Eval(::bFBlock)
      EndIf
   EndIf

   Return Self

METHOD CheckBox:select(lState)

   Local lOldState := ::lBuffer

   ::lBuffer := IIf(hb_IsLogical(lState), lState, !::lBuffer)

   If lOldState != ::lBuffer
      ::display()

      If hb_IsEvalItem(::bSBlock)
         Eval(::bSBlock)
      EndIf
   EndIf

   Return Self

METHOD CheckBox:killFocus()

   If ::lHasFocus
      ::lHasFocus := False

      If hb_IsEvalItem(::bFBlock)
         Eval(::bFBlock)
      EndIf

      ::display()
      SetCursor(::nCursor)
   EndIf

   Return Self

METHOD CheckBox:hitTest(nMRow, nMCol)

   Local nPosAccel
   Local nLenCaption

   If nMRow == ::nRow .And. nMCol >= ::nCol .And. nMCol < ::nCol + 3
      Return HTCLIENT
   EndIf

   nLenCaption := Len(::cCaption)

   If (nPosAccel := At("&", ::cCaption)) > 0 .And. nPosAccel < nLenCaption
      nLenCaption--
   EndIf

   If nMRow == ::nCapRow .And. nMCol >= ::nCapCol .And. nMCol < ::nCapCol + nLenCaption
      Return HTCAPTION
   EndIf

   Return HTNOWHERE

METHOD CheckBox:display()

   Local cColor
   Local cStyle := ::cStyle
   Local cCaption
   Local nPos

   DispBegin()

   hb_DispOutAt(::nRow, ::nCol + 1, IIf(::lBuffer, SubStr(cStyle, 2, 1), SubStr(cStyle, 3, 1)), hb_ColorIndex(::cColorSpec, IIf(::lHasFocus, 1, 0)))

   cColor := hb_ColorIndex(::cColorSpec, 2)
   hb_DispOutAt(::nRow, ::nCol, Left(cStyle, 1), cColor)
   hb_DispOutAt(::nRow, ::nCol + 2, Right(cStyle, 1), cColor)

   If !Empty(cCaption := ::cCaption)

      If (nPos := At("&", cCaption)) == 0
      ElseIf nPos == Len(cCaption)
         nPos := 0
      Else
         cCaption := Stuff(cCaption, nPos, 1, "")
      EndIf

      If ::lHasFocus
         cColor := hb_ColorIndex(::cColorSpec, 3)
      EndIf

      hb_DispOutAt(::nCapRow, ::nCapCol, cCaption, cColor)

      If !::lHasFocus .And. nPos != 0
         hb_DispOutAt(::nCapRow, ::nCapCol + nPos - 1, SubStr(cCaption, nPos, 1), hb_ColorIndex(::cColorSpec, 3))
      EndIf
   EndIf

   DispEnd()

   Return Self

METHOD CheckBox:bitmaps(aBitmaps)

   If aBitmaps != Nil
      ::aBitmaps := __eInstVar53(Self, "BITMAPS", aBitmaps, "A", 1001)
   EndIf

   Return ::aBitmaps

METHOD CheckBox:buffer()
   Return ::lBuffer

METHOD CheckBox:capCol(nCapCol)

   If nCapCol != Nil
      ::nCapCol := __eInstVar53(Self, "CAPCOL", nCapCol, "N", 1001)
   EndIf

   Return ::nCapCol

METHOD CheckBox:capRow(nCapRow)

   If nCapRow != Nil
      ::nCapRow := __eInstVar53(Self, "CAPROW", nCapRow, "N", 1001)
   EndIf

   Return ::nCapRow

METHOD CheckBox:caption(cCaption)

   If cCaption != Nil
      ::cCaption := __eInstVar53(Self, "CAPTION", cCaption, "C", 1001)
   EndIf

   Return ::cCaption

METHOD CheckBox:col(nCol)

   If nCol != Nil
      ::nCol := __eInstVar53(Self, "COL", nCol, "N", 1001)
   EndIf

   Return ::nCol

METHOD CheckBox:colorSpec(cColorSpec)

   If cColorSpec != Nil
      ::cColorSpec := __eInstVar53(Self, "COLORSPEC", cColorSpec, "C", 1001, {||!Empty(hb_ColorIndex(cColorSpec, 3)) .And. Empty(hb_ColorIndex(cColorSpec, 4))})
   EndIf

   Return ::cColorSpec

METHOD CheckBox:fBlock(bFBlock)

   If PCount() > 0
      ::bFBlock := IIf(bFBlock == Nil, Nil, __eInstVar53(Self, "FBLOCK", bFBlock, "B", 1001))
   EndIf

   Return ::bFBlock

METHOD CheckBox:hasFocus()
   Return ::lHasFocus

METHOD CheckBox:message(cMessage)

   If cMessage != Nil
      ::cMessage := __eInstVar53(Self, "MESSAGE", cMessage, "C", 1001)
   EndIf

   Return ::cMessage

METHOD CheckBox:row(nRow)

   If nRow != Nil
      ::nRow := __eInstVar53(Self, "ROW", nRow, "N", 1001)
   EndIf

   Return ::nRow

METHOD CheckBox:sBlock(bSBlock)

   If PCount() > 0
      ::bSBlock := IIf(bSBlock == Nil, Nil, __eInstVar53(Self, "SBLOCK", bSBlock, "B", 1001))
   EndIf

   Return ::bSBlock

METHOD CheckBox:style(cStyle)

   If cStyle != Nil
      ::cStyle := __eInstVar53(Self, "STYLE", cStyle, "C", 1001, {||Len(cStyle) == 0 .Or. Len(cStyle) == 4})
   EndIf

   Return ::cStyle

METHOD CheckBox:typeOut()
   Return False

METHOD CheckBox:Init(nRow, nCol, cCaption)

   Local cColor

   __defaultNIL(@cCaption, "")

   ::caption := cCaption
   ::capRow  := nRow
   ::capCol  := nCol + 3 + 1
   ::row     := nRow
   ::col     := nCol

   If IsDefColor()
      ::cColorSpec := "W/N,W+/N,W/N,W+/N"
   Else
      cColor := SetColor()
      ::cColorSpec := ;
         hb_ColorIndex(cColor, CLR_UNSELECTED) + "," + ;
         hb_ColorIndex(cColor, CLR_ENHANCED) + "," + ;
         hb_ColorIndex(cColor, CLR_STANDARD) + "," + ;
         hb_ColorIndex(cColor, CLR_BACKGROUND)
   EndIf

   Return Self

Function _CheckBox_(lState, cCaption, cMessage, cColorSpec, bFBlock, bSBlock, cStyle, aBitmaps)

   Local o := HBCheckBox():New(Row(), Col(), cCaption)

   o:select(lState)
   o:caption   := cCaption
   o:message   := cMessage
   o:colorSpec := cColorSpec
   o:fBlock    := bFBlock
   o:sBlock    := bSBlock
   o:style     := cStyle
   o:bitmaps   := aBitmaps

   Return o

Function CheckBox(nRow, nCol, cCaption)
   Return HBCheckBox():New(nRow, nCol, cCaption)

#endif
