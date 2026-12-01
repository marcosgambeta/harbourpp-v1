//
// RadioGroup class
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

#include "box.ch"
#include "button.ch"
#include "color.ch"
#include "setcurs.ch"

// NOTE: Harbour doesn't support CA-Cl*pper 5.3 GUI functionality, but
//       it has all related variables and methods.

// NOTE: CA-Cl*pper 5.3 uses a mixture of QQOut(), DevOut(), Disp*()
//       functions to generate screen output. Harbour uses Disp*()
//       functions only. [vszakats]

#ifdef HB_COMPAT_C53

CREATE CLASS RadioGroup Function HBRadioGroup

   EXPORTED:

   VAR cargo

   METHOD addItem(oRadioButton)
   METHOD delItem(nPos)
   METHOD display()
   METHOD getAccel(xKey)
   METHOD getItem(nPos)
   METHOD hitTest(nMRow, nMCol)
   METHOD insItem(nPos, oRadioButton)
   METHOD killFocus()
   METHOD nextItem()
   METHOD prevItem()
   METHOD select(xValue)
   METHOD setColor(cColorSpec)
   METHOD setFocus()
   METHOD setStyle(cStyle)

   METHOD bottom(nBottom) SETGET
   METHOD buffer() SETGET
   METHOD capCol(nCapCol) SETGET
   METHOD capRow(nCapRow) SETGET
   METHOD caption(cCaption) SETGET
   METHOD coldBox(cColdBox) SETGET
   METHOD colorSpec(cColorSpec) SETGET
   METHOD fBlock(bFBlock) SETGET
   METHOD hasFocus() SETGET
   METHOD hotBox(cHotBox) SETGET
   METHOD itemCount() SETGET
   METHOD left(nLeft) SETGET
   METHOD message(cMessage) SETGET
   METHOD right(nRight) SETGET
   METHOD textValue() SETGET                   // NOTE: Undocumented CA-Cl*pper var.
   METHOD top(nTop) SETGET
   METHOD typeOut() SETGET
   METHOD value() SETGET                       // NOTE: Undocumented CA-Cl*pper var.

   METHOD Init(nTop, nLeft, nBottom, nRight)  // NOTE: This method is a Harbour extension [vszakats]

   PROTECTED:

   VAR nBottom
   VAR xBuffer
   VAR nCapCol
   VAR nCapRow
   VAR cCaption   INIT ""
   VAR cColdBox   INIT HB_B_SINGLE_UNI
   VAR cColorSpec
   VAR bFBlock
   VAR lHasFocus  INIT False
   VAR cHotBox    INIT HB_B_DOUBLE_UNI
   VAR nItemCount INIT 0
   VAR nLeft
   VAR cMessage   INIT ""
   VAR nRight
   VAR cTextValue INIT ""
   VAR nTop
   VAR nValue     INIT 0

   VAR aItems     INIT {}
   VAR nCursor    INIT 0

   METHOD changeButton(nUnselect, nSelect)

ENDCLASS

METHOD RadioGroup:addItem(oRadioButton)

   If hb_IsObject(oRadioButton) .And. oRadioButton:ClassName() == "RADIOBUTTN"
      AAdd(::aItems, oRadioButton)
      ::nItemCount++
   EndIf

   Return Self

METHOD RadioGroup:delItem(nPos)

   If nPos >= 1 .And. nPos <= ::nItemCount
      hb_ADel(::aItems, nPos, True)
      ::nItemCount--
   EndIf

   If ::lHasFocus .And. ::nItemCount < ::nValue
      ::nValue := ::nItemCount
      ::cTextValue := ::aItems[::nValue]:data
      ::xBuffer := IIf(hb_IsNumeric(::xBuffer), ::nValue, ::cTextValue)
   EndIf

   Return Self

METHOD RadioGroup:display()

   Local cSelBox
   Local cUnSelBox
   Local cCaption
   Local nPos

   DispBegin()

   If ::lHasFocus
      cSelBox := ::cHotBox
      cUnSelBox := ::cColdbox
   Else
      cSelBox := ::cColdbox
      cUnSelBox := ::cHotBox
   EndIf

   Do Case
   Case !Empty(cSelBox)
      hb_DispBox(::nTop, ::nLeft, ::nBottom, ::nRight, cSelBox, hb_ColorIndex(::cColorSpec, 0))
   Case !Empty(cUnSelBox)
      hb_DispBox(::nTop, ::nLeft, ::nBottom, ::nRight, cUnSelBox, hb_ColorIndex(::cColorSpec, 0))
   EndCase

   If !Empty(cCaption := ::cCaption)

      If (nPos := At("&", cCaption)) > 0
         If nPos == Len(cCaption)
            nPos := 0
         Else
            cCaption := Stuff(cCaption, nPos, 1, "")
         EndIf
      EndIf

      hb_DispOutAt(::nCapRow, ::nCapCol, cCaption, hb_ColorIndex(::cColorSpec, 1))

      If nPos > 0
         hb_DispOutAt(::nCapRow, ::nCapCol + nPos - 1, SubStr(cCaption, nPos, 1), hb_ColorIndex(::cColorSpec, 2))
      EndIf
   EndIf

   AEval(::aItems, {|o|o:display()})

   DispEnd()

   Return Self

METHOD RadioGroup:getAccel(xKey)

   Local cKey

   Do Case
   Case hb_IsString(xKey)
      cKey := xKey
   Case hb_IsNumeric(xKey)
      cKey := hb_keyChar(xKey)
   Otherwise
      Return 0
   EndCase

   If Len(cKey) > 0
      cKey := Lower(cKey)
      Return AScan(::aItems, {|o|o:isAccel(cKey)})
   EndIf

   Return 0

METHOD RadioGroup:getItem(nPos)
   Return IIf(nPos >= 1 .And. nPos <= ::nItemCount, ::aItems[nPos], Nil)

METHOD RadioGroup:hitTest(nMRow, nMCol)

   Local nLen
   Local nPos
   Local item

   Do Case
   Case Empty(::cColdbox + ::cHotBox)
   Case nMRow == ::nTop
      Do Case
      Case nMCol == ::nLeft
         Return HTTOPLEFT
      Case nMCol == ::nRight
         Return HTTOPRIGHT
      Case nMCol >= ::nLeft .And. nMCol <= ::nRight
         Return HTTOP
      EndCase
   Case nMRow == ::nBottom
      Do Case
      Case nMCol == ::nLeft
         Return HTBOTTOMLEFT
      Case nMCol == ::nRight
         Return HTBOTTOM
      Case nMCol >= ::nLeft .And. nMCol <= ::nRight
         Return HTBOTTOMRIGHT
      EndCase
   Case nMCol == ::nLeft
      If nMRow >= ::nTop .And. nMRow <= ::nBottom
         Return HTLEFT
      Else
         Return HTNOWHERE
      EndIf
   Case nMCol == ::nRight
      If nMRow >= ::nTop .And. nMRow <= ::nBottom
         Return HTRIGHT
      Else
         Return HTNOWHERE
      EndIf
   EndCase

   nLen := Len(::cCaption)

   If (nPos := At("&", ::cCaption)) > 0 .And. nPos < nLen
      nLen--
   EndIf

   Do Case
   Case Empty(::cCaption)
   Case nMRow != ::nCapRow
   Case nMCol < ::nCapCol
   Case nMCol < ::nCapCol + nLen
      Return HTCAPTION
   EndCase

   Do Case
   Case nMRow < ::nTop
   Case nMRow > ::nBottom
   Case nMCol < ::nLeft
   Case nMCol <= ::nRight
      For Each item In ::aItems
         If item:hitTest(nMRow, nMCol) != HTNOWHERE
            Return item:__enumIndex()
         EndIf
      Next
      Return HTCLIENT
   EndCase

   Return HTNOWHERE

METHOD RadioGroup:insItem(nPos, oRadioButton)

   If hb_IsObject(oRadioButton) .And. oRadioButton:ClassName() == "RADIOBUTTN" .And. nPos < ::nItemCount

      hb_AIns(::aItems, nPos, oRadioButton, True)
      ::nItemCount++
   EndIf

   Return ::aItems[nPos]

METHOD RadioGroup:killFocus()

   Local item
   Local nOldMCur

   If ::lHasFocus

      ::lHasFocus := False

      If hb_IsEvalItem(::bFBlock)
         Eval(::bFBlock)
      EndIf

      nOldMCur := MSetCursor(False)

      DispBegin()

      For Each item In ::aItems
         item:killFocus()
      Next

      ::display()

      DispEnd()

      MSetCursor(nOldMCur)
      SetCursor(::nCursor)
   EndIf

   Return Self

METHOD RadioGroup:setFocus()

   Local item
   Local nOldMCur

   If !::lHasFocus

      ::nCursor := SetCursor(SC_NONE)
      ::lHasFocus := True

      nOldMCur := MSetCursor(False)

      DispBegin()

      For Each item In ::aItems
         item:setFocus()
      Next

      ::display()

      DispEnd()

      MSetCursor(nOldMCur)

      If hb_IsEvalItem(::bFBlock)
         Eval(::bFBlock)
      EndIf
   EndIf

   Return Self

METHOD RadioGroup:nextItem()

   Local nValue

   If ::lHasFocus .And. ::nItemCount > 0
      ::changeButton(nValue := ::nValue, IIf(nValue == ::nItemCount, 1, nValue + 1))
   EndIf

   Return Self

METHOD RadioGroup:prevItem()

   Local nValue
   Local nPos

   If ::lHasFocus .And. ::nItemCount > 0

      nValue := ::nValue

      Do Case
      Case nValue == 0 ; nPos := 1
      Case nValue == 1 ; nPos := ::nItemCount
      Otherwise        ; nPos := nValue - 1
      EndCase

      ::changeButton(nValue, nPos)
   EndIf

   Return Self

METHOD RadioGroup:select(xValue)

   Local nPos
   Local nLen

   Switch ValType(xValue)
   Case "C"

      nLen := ::nItemCount
      For nPos := 1 To nLen
         If ::aItems[nPos]:data == xValue

            If ::xBuffer == Nil
               ::xBuffer := ""
            EndIf

            ::changeButton(::nValue, nPos)

            Exit
         EndIf
      Next

      If nPos > nLen
         ::xBuffer := xValue
      EndIf
      Exit

   Case "N"

      If xValue >= 1 .And. xValue <= ::nItemCount
         If ::xBuffer == Nil
            ::xBuffer := 0
         EndIf

         ::changeButton(::nValue, xValue)
      EndIf
      Exit

   EndSwitch

   Return Self

METHOD RadioGroup:setColor(cColorSpec)

   Local item

   For Each item In ::aItems
      item:colorSpec := cColorSpec
   Next

   Return Self

METHOD RadioGroup:setStyle(cStyle)

   Local item

   For Each item In ::aItems
      item:style := cStyle
   Next

   Return Self

METHOD RadioGroup:changeButton(nUnselect, nSelect)

   Local nOldMCur := MSetCursor(False)

   If nUnselect != nSelect

      DispBegin()

      If nUnselect > 0
         ::aItems[nUnselect]:select(False)
         ::aItems[nUnselect]:display()
      EndIf
      If nSelect > 0
         ::aItems[nSelect]:select(True)
         ::aItems[nSelect]:display()
      EndIf

      DispEnd()

      ::nValue := nSelect
      ::cTextValue := ::aItems[nSelect]:data
      ::xBuffer := IIf(hb_IsNumeric(::xBuffer), nSelect, ::cTextValue)
   EndIf

   MSetCursor(nOldMCur)

   Return Self

METHOD RadioGroup:bottom(nBottom)

   If nBottom != Nil
      ::nBottom := __eInstVar53(Self, "BOTTOM", nBottom, "N", 1001)
   EndIf

   Return ::nBottom

METHOD RadioGroup:buffer()
   Return ::xBuffer

METHOD RadioGroup:capCol(nCapCol)

   If nCapCol != Nil
      ::nCapCol := __eInstVar53(Self, "CAPCOL", nCapCol, "N", 1001)
   EndIf

   Return ::nCapCol

METHOD RadioGroup:capRow(nCapRow)

   If nCapRow != Nil
      ::nCapRow := __eInstVar53(Self, "CAPROW", nCapRow, "N", 1001)
   EndIf

   Return ::nCapRow

METHOD RadioGroup:caption(cCaption)

   If cCaption != Nil
      ::cCaption := __eInstVar53(Self, "CAPTION", cCaption, "C", 1001)
   EndIf

   Return ::cCaption

METHOD RadioGroup:coldBox(cColdBox)

   If cColdBox != Nil
      ::cColdBox := __eInstVar53(Self, "COLDBOX", cColdBox, "C", 1001, {||Len(cColdBox) == 0 .Or. Len(cColdBox) == 8})
   EndIf

   Return ::cColdBox

METHOD RadioGroup:colorSpec(cColorSpec)

   If cColorSpec != Nil
      ::cColorSpec := __eInstVar53(Self, "COLORSPEC", cColorSpec, "C", 1001, {||!Empty(hb_ColorIndex(cColorSpec, 2)) .And. Empty(hb_ColorIndex(cColorSpec, 3))})
   EndIf

   Return ::cColorSpec

METHOD RadioGroup:fBlock(bFBlock)

   If PCount() > 0
      ::bFBlock := IIf(bFBlock == Nil, Nil, __eInstVar53(Self, "FBLOCK", bFBlock, "B", 1001))
   EndIf

   Return ::bFBlock

METHOD RadioGroup:hasFocus()
   Return ::lHasFocus

METHOD RadioGroup:hotBox(cHotBox)

   If cHotBox != Nil
      ::cHotBox := __eInstVar53(Self, "HOTBOX", cHotBox, "C", 1001, {||Len(cHotBox) == 0 .Or. Len(cHotBox) == 8})
   EndIf

   Return ::cHotBox

METHOD RadioGroup:itemCount()
   Return ::nItemCount

METHOD RadioGroup:left(nLeft)

   If nLeft != Nil
      ::nLeft := __eInstVar53(Self, "LEFT", nLeft, "N", 1001)
   EndIf

   Return ::nLeft

METHOD RadioGroup:message(cMessage)

   If cMessage != Nil
      ::cMessage := __eInstVar53(Self, "MESSAGE", cMessage, "C", 1001)
   EndIf

   Return ::cMessage

METHOD RadioGroup:right(nRight)

   If nRight != Nil
      ::nRight := __eInstVar53(Self, "RIGHT", nRight, "N", 1001)
   EndIf

   Return ::nRight

METHOD RadioGroup:textValue()
   Return ::cTextValue

METHOD RadioGroup:top(nTop)

   If nTop != Nil
      ::nTop := __eInstVar53(Self, "TOP", nTop, "N", 1001)
   EndIf

   Return ::nTop

METHOD RadioGroup:typeOut()
   Return ::nItemCount == 0 .Or. ::nValue > ::nItemCount

METHOD RadioGroup:value()
   Return ::nValue

METHOD RadioGroup:Init(nTop, nLeft, nBottom, nRight)

   Local cColor

   If !hb_IsNumeric(nTop) .Or. !hb_IsNumeric(nLeft) .Or. !hb_IsNumeric(nBottom) .Or. !hb_IsNumeric(nRight)
      Return Nil
   EndIf

   ::nTop    := nTop
   ::nLeft   := nLeft
   ::nBottom := nBottom
   ::nRight  := nRight
   ::nCapCol := nLeft + 2
   ::nCapRow := nTop

   If IsDefColor()
      ::cColorSpec := "W/N,W/N,W+/N"
   Else
      cColor := SetColor()
      ::cColorSpec := ;
         hb_ColorIndex(cColor, CLR_BORDER) + "," + ;
         hb_ColorIndex(cColor, CLR_STANDARD) + "," + ;
         hb_ColorIndex(cColor, CLR_BACKGROUND)
   EndIf

   Return Self

Function RadioGroup(nTop, nLeft, nBottom, nRight)
   Return HBRadioGroup():New(nTop, nLeft, nBottom, nRight)

Function _RadioGrp_(nTop, nLeft, nBottom, nRight, xValue, aItems, cCaption, cMessage, cColorSpec, bFBlock)

   Local o

   If (o := RadioGroup(nTop, nLeft, nBottom, nRight)) != Nil

      o:caption := cCaption
      o:message := cMessage
      o:colorSpec := cColorSpec
      o:fBlock := bFBlock

      AEval(aItems, {|aItem|o:AddItem(aItem)})

      o:select(xValue)
   EndIf

   Return o

#endif
