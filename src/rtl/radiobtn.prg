//
// RadioButton class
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

// NOTE: Harbour doesn't support CA-Cl*pper 5.3 GUI functionality, but
//       it has all related variables and methods.

// NOTE: CA-Cl*pper 5.3 uses a mixture of QQOut(), DevOut(), Disp*()
//       functions to generate screen output. Harbour uses Disp*()
//       functions only. [vszakats]

#ifdef HB_COMPAT_C53

CREATE CLASS RadioButtn Function HBRadioButton

   EXPORTED:

   VAR cargo                                 // NOTE: CA-Cl*pper 5.3 has a bug, where this var is filled with Nil every time its value is read ( cargo := o:cargo ).

   METHOD display()
   METHOD hitTest(nMRow, nMCol)
   METHOD isAccel(xKey)
   METHOD killFocus()
   METHOD select(lState)
   METHOD setFocus()

   METHOD bitmaps(aBitmaps) SETGET
   METHOD buffer() SETGET
   METHOD data(cData) SETGET               // NOTE: Undocumented CA-Cl*pper 5.3 method.
   METHOD capCol(nCapCol) SETGET
   METHOD capRow(nCapRow) SETGET
   METHOD caption(cCaption) SETGET
   METHOD col(nCol) SETGET
   METHOD colorSpec(cColorSpec) SETGET
   METHOD fBlock(bFBlock) SETGET
   METHOD hasFocus() SETGET
   METHOD row(nRow) SETGET
   METHOD sBlock(bSBlock) SETGET
   METHOD style(cStyle) SETGET

   METHOD Init(nRow, nCol, cCaption, cData)  // NOTE: This method is a Harbour extension [vszakats]

   PROTECTED:

   VAR aBitmaps   INIT {"radio_f.bmu", "radio_e.bmu"}
   VAR lBuffer    INIT False
   VAR cData
   VAR nCapCol
   VAR nCapRow
   VAR cCaption
   VAR nCol
   VAR cColorSpec
   VAR bFBlock
   VAR lHasFocus  INIT False
   VAR nRow
   VAR bSBlock
   VAR cStyle     INIT "(* )"

ENDCLASS

METHOD RadioButtn:setFocus()

   If !::lHasFocus
      ::lHasFocus := True
      ::display()

      If hb_IsEvalItem(::bFBlock)
         Eval(::bFBlock)
      EndIf
   EndIf

   Return Self

METHOD RadioButtn:select(lState)

   Local lOldState := ::lBuffer

   ::lBuffer := IIf(hb_IsLogical(lState), lState, !::lBuffer)

   If lOldState != ::lBuffer .AND. hb_IsEvalItem(::bSBlock)

      Eval(::bSBlock)
   EndIf

   Return Self

METHOD RadioButtn:killFocus()

   If ::lHasFocus
      ::lHasFocus := False

      If hb_IsEvalItem(::bFBlock)
         Eval(::bFBlock)
      EndIf

      ::display()
   EndIf

   Return Self

METHOD RadioButtn:display()

   Local cColor
   Local cStyle := ::cStyle
   Local nPos
   Local cOldCaption

   DispBegin()

   cColor := IIf(::lBuffer, hb_ColorIndex(::cColorSpec, 3), hb_ColorIndex(::cColorSpec, 1))
   hb_DispOutAt(::nRow, ::nCol, Left(cStyle, 1) + IIf(::lBuffer, SubStr(cStyle, 2, 1), SubStr(cStyle, 3, 1)) + Right(cStyle, 1), cColor)

   If !Empty(cOldCaption := ::cCaption)

      If (nPos := At("&", cOldCaption)) == 0
      ElseIf nPos == Len(cOldCaption)
         nPos := 0
      Else
         cOldCaption := Stuff(cOldCaption, nPos, 1, "")
      EndIf

      hb_DispOutAt(::nCapRow, ::nCapCol, cOldCaption, hb_ColorIndex(::cColorSpec, 4))

      If nPos != 0
         hb_DispOutAt(::nCapRow, ::nCapCol + nPos - 1, SubStr(cOldCaption, nPos, 1), IIf(::lHasfocus, hb_ColorIndex(::cColorSpec, 6), hb_ColorIndex(::cColorSpec, 5)))
      EndIf
   EndIf

   DispEnd()

   Return Self

METHOD RadioButtn:isAccel(xKey)

   Local cKey

   Do Case
   Case hb_IsString(xKey)
      cKey := xKey
   Case hb_IsNumeric(xKey)
      cKey := hb_keyChar(xKey)
   Otherwise
      Return False
   EndCase

   Return Len(cKey) > 0 .AND. hb_AtI("&" + cKey, ::cCaption) > 0

METHOD RadioButtn:hitTest(nMRow, nMCol)

   Local nPos
   Local nLen

   If nMRow == ::Row .AND. nMCol >= ::Col .AND. nMCol < ::Col + 3
      Return HTCLIENT
   EndIf

   nLen := Len(::cCaption)

   If (nPos := At("&", ::cCaption)) == 0 .AND. nPos < nLen
      nLen--
   EndIf

   If nMRow == ::CapRow .AND. nMCol >= ::CapCol .AND. nMCol < ::CapCol + nLen
      Return HTCLIENT
   EndIf

   Return HTNOWHERE

METHOD RadioButtn:bitmaps(aBitmaps)

   If aBitmaps != Nil
      ::aBitmaps := __eInstVar53(Self, "BITMAPS", aBitmaps, "A", 1001, {||Len(aBitmaps) == 2})
   EndIf

   Return ::aBitmaps

METHOD RadioButtn:buffer()
   Return ::lBuffer

METHOD RadioButtn:data(cData)

   If PCount() > 0
      ::cData := IIf(cData == Nil, Nil, __eInstVar53(Self, "DATA", cData, "C", 1001))
   EndIf

   Return IIf(::cData == Nil, __Caption(::Caption), ::cData)

METHOD RadioButtn:capCol(nCapCol)

   If nCapCol != Nil
      ::nCapCol := __eInstVar53(Self, "CAPCOL", nCapCol, "N", 1001)
   EndIf

   Return ::nCapCol

METHOD RadioButtn:capRow(nCapRow)

   If nCapRow != Nil
      ::nCapRow := __eInstVar53(Self, "CAPROW", nCapRow, "N", 1001)
   EndIf

   Return ::nCapRow

METHOD RadioButtn:caption(cCaption)

   If cCaption != Nil
      ::cCaption := __eInstVar53(Self, "CAPTION", cCaption, "C", 1001)
   EndIf

   Return ::cCaption

METHOD RadioButtn:col(nCol)

   If nCol != Nil
      ::nCol := __eInstVar53(Self, "COL", nCol, "N", 1001)
   EndIf

   Return ::nCol

METHOD RadioButtn:colorSpec(cColorSpec)

   If cColorSpec != Nil
      ::cColorSpec := __eInstVar53(Self, "COLORSPEC", cColorSpec, "C", 1001, {||!Empty(hb_ColorIndex(cColorSpec, 6)) .AND. Empty(hb_ColorIndex(cColorSpec, 7))})
   EndIf

   Return ::cColorSpec

METHOD RadioButtn:fBlock(bFBlock)

   If PCount() > 0
      ::bFBlock := IIf(bFBlock == Nil, Nil, __eInstVar53(Self, "FBLOCK", bFBlock, "B", 1001))
   EndIf

   Return ::bFBlock

METHOD RadioButtn:hasFocus()
   Return ::lHasFocus

METHOD RadioButtn:row(nRow)

   If nRow != Nil
      ::nRow := __eInstVar53(Self, "ROW", nRow, "N", 1001)
   EndIf

   Return ::nRow

METHOD RadioButtn:sBlock(bSBlock)

   If PCount() > 0
      ::bSBlock := IIf(bSBlock == Nil, Nil, __eInstVar53(Self, "SBLOCK", bSBlock, "B", 1001))
   EndIf

   Return ::bSBlock

METHOD RadioButtn:style(cStyle)

   If cStyle != Nil
      ::cStyle := __eInstVar53(Self, "STYLE", cStyle, "C", 1001, {||Len(cStyle) == 0 .OR. Len(cStyle) == 4})
   EndIf

   Return ::cStyle

METHOD RadioButtn:Init(nRow, nCol, cCaption, cData)

   Local cColor

   If !hb_IsNumeric(nRow) .OR. !hb_IsNumeric(nCol)
      Return Nil
   EndIf

   ::nCapRow  := nRow
   ::nCapCol  := nCol + 3 + 1
   ::cCaption := hb_defaultValue(cCaption, "")
   ::nCol     := nCol
   ::nRow     := nRow
   ::cData    := cData  // NOTE: Every type is allowed here to be fully compatible

   If IsDefColor()
      ::cColorSpec := "W/N,W+/N,W+/N,N/W,W/N,W/N,W+/N"
   Else
      cColor := SetColor()
      ::cColorSpec := ;
         hb_ColorIndex(cColor, CLR_UNSELECTED) + "," + ;
         hb_ColorIndex(cColor, CLR_UNSELECTED) + "," + ;
         hb_ColorIndex(cColor, CLR_ENHANCED) + "," + ;
         hb_ColorIndex(cColor, CLR_ENHANCED) + "," + ;
         hb_ColorIndex(cColor, CLR_STANDARD) + "," + ;
         hb_ColorIndex(cColor, CLR_STANDARD) + "," + ;
         hb_ColorIndex(cColor, CLR_BACKGROUND)
   EndIf

   Return Self

Function RadioButto(nRow, nCol, cCaption, cData) // NOTE: cData argument is undocumented
   Return HBRadioButton():New(nRow, nCol, cCaption, cData)

#endif
