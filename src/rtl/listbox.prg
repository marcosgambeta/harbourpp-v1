//
// Listbox class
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
#include "inkey.ch"
#include "setcurs.ch"

/* NOTE: Harbour doesn't support CA-Cl*pper 5.3 GUI functionality, but
         it has all related variables and methods. */

/* NOTE: CA-Cl*pper 5.3 uses a mixture of QQOut(), DevOut(), Disp*()
         functions to generate screen output. Harbour uses Disp*()
         functions only. [vszakats] */

#ifdef HB_COMPAT_C53

#define _ITEM_cText         1
#define _ITEM_xData         2

#define _LISTBOX_ITEMDATA(aItem)  IIf(aItem[_ITEM_xData] == Nil, aItem[_ITEM_cText], aItem[_ITEM_xData])

CREATE CLASS ListBox Function HBListBox

   PROTECTED:

   /* --- Start of CA-Cl*pper compatible instance area --- */
   VAR nBottom
   VAR xBuffer
   VAR cCaption   INIT ""
   VAR nCapCol
   VAR nCapRow
   VAR cargo      EXPORTED
   VAR cColdBox   INIT HB_B_SINGLE_UNI
   VAR cColorSpec
   VAR aItems     INIT {}
   VAR lDropDown
   VAR bFBlock
   VAR lHasFocus  INIT False
   VAR cHotBox    INIT HB_B_DOUBLE_UNI
   VAR nItemCount INIT 0
   VAR nLeft
   VAR cMessage   INIT ""
   VAR aSaveScr
   VAR lIsOpen
   VAR nRight
   VAR bSBlock
   VAR nCursor
   VAR cStyle     INIT Chr(31) /* LOW-ASCII "▼" */
   VAR cTextValue INIT ""
   VAR nTop
   VAR nTopItem   INIT 0
   VAR oVScroll
   VAR nValue     INIT 0
   VAR cBitmap    INIT "dropbox.bmu"

   EXPORTED:

   METHOD addItem(cText, xData)
   METHOD close()
   METHOD delItem(nPos)
   METHOD display()
   METHOD findText(cText, nPos, lCaseSensitive, lExact)
   METHOD findData(xData, nPos, lCaseSensitive, lExact)  /* NOTE: Undocumented CA-Cl*pper method. */
   METHOD getData(nPos)
   METHOD getItem(nPos)
   METHOD getText(nPos)
   METHOD hitTest(nMRow, nMCol)
   METHOD insItem(nPos, cText, xData)
   METHOD killFocus()
   METHOD nextItem()
   METHOD open()
   METHOD prevItem()
   METHOD scroll(nMethod)
   METHOD select(xPos)
   METHOD setData(nPos, xData)
   METHOD setFocus()
   METHOD setItem(nPos, aItem)
   METHOD setText(nPos, cText)

   METHOD bitmap(cBitmap) SETGET
   METHOD bottom(nBottom) SETGET
   METHOD buffer() SETGET
   METHOD capCol(nCapCol) SETGET
   METHOD capRow(nCapRow) SETGET
   METHOD caption(cCaption) SETGET
   METHOD coldBox(cColdBox) SETGET
   METHOD colorSpec(cColorSpec) SETGET
   METHOD dropDown(lDropDown) SETGET
   METHOD fBlock(bFBlock) SETGET
   METHOD hasFocus() SETGET
   METHOD hotBox(cHotBox) SETGET
   METHOD isOpen() SETGET
   METHOD itemCount() SETGET
   METHOD left(nLeft) SETGET
   METHOD message(cMessage) SETGET
   METHOD right(nRight) SETGET
   METHOD sBlock(bSBlock) SETGET
   METHOD style(cStyle) SETGET                           /* NOTE: Undocumented CA-Cl*pper method. */
   METHOD textValue() SETGET                               /* NOTE: Undocumented CA-Cl*pper method. */
   METHOD top(nTop) SETGET
   METHOD topItem(nTopItem) SETGET
   METHOD typeOut() SETGET
   METHOD value() SETGET                                   /* NOTE: Undocumented CA-Cl*pper method. */
   METHOD vScroll(oVScroll) SETGET

   METHOD Init(nTop, nLeft, nBottom, nRight, lDropDown)   /* NOTE: This method is a Harbour extension [vszakats] */

   PROTECTED:

   METHOD changeItem(nOldPos, nNewPos)
   METHOD scrollbarPos()

ENDCLASS

METHOD ListBox:addItem(cText, xData)

   If hb_IsString(cText)

      AAdd(::aItems, {cText, xData})

      ::nItemCount++

      If ::nItemCount == 1
         ::nTopItem := 1
         If ::oVScroll != Nil
            ::oVScroll:total := (::nItemCount - (::nBottom - ::nTop - 2))
         EndIf
      EndIf
   EndIf

   Return Self

METHOD ListBox:close()

   If ::lIsOpen
      RestScreen(::aSaveScr[1], ::aSaveScr[2], ::aSaveScr[3], ::aSaveScr[4], ::aSaveScr[5])
      ::lIsOpen := False
      ::aSaveScr := Nil
   EndIf

   Return Self

METHOD ListBox:delItem(nPos)

   If nPos >= 1 .And. nPos <= ::nItemCount

      hb_ADel(::aItems, nPos, True)
      ::nItemCount--

      If ::nValue > ::nItemCount
         ::nValue := ::nItemCount

         ::cTextValue := IIf(::nValue == 0, "", _LISTBOX_ITEMDATA(::aItems[::nItemCount]))

         If ::xBuffer == Nil
         ElseIf hb_IsNumeric(::xBuffer)
            ::xBuffer := ::nItemCount
         ElseIf ::nValue > 0
            ::xBuffer := ::cTextValue
         EndIf
      EndIf

      If ::nTopItem > ::nItemCount
         ::nTopItem := ::nItemCount
      EndIf

      If ::oVScroll != Nil
         ::oVScroll:total := ::nItemCount - (::nBottom - ::nTop - 2)
      EndIf
   EndIf

   Return Self

METHOD ListBox:display()

   Local nItem
   Local nEnd
   Local cColor4
   Local cColor3
   Local cColorAny
   Local cColorScrl
   Local nTop := ::nTop
   Local nLeft := ::nLeft
   Local nSize := ::nRight - nLeft + 1
   Local cHotBox
   Local cCaption
   Local nPos

   If ::lHasFocus
      cHotBox   := ::cHotBox
      cColor3   := hb_ColorIndex(::cColorSpec, 2)
      cColor4   := hb_ColorIndex(::cColorSpec, 3)
      cColorAny := IIf(::lIsOpen, hb_ColorIndex(::cColorSpec, 1), hb_ColorIndex(::cColorSpec, 3))
   Else
      cHotBox   := ::cColdBox
      cColor3   := hb_ColorIndex(::cColorSpec, 0)
      cColor4   := hb_ColorIndex(::cColorSpec, 1)
      cColorAny := hb_ColorIndex(::cColorSpec, 1)
   EndIf

   DispBegin()

   nEnd := ::nTopItem + ::nBottom - ::nTop

   If ::lDropDown

      hb_DispOutAt(nTop, nLeft, IIf(::nValue == 0, Space(nSize - 1), PadR(::aItems[::nValue][_ITEM_cText], nSize - 1)), cColorAny)

      hb_DispOutAt(nTop++, nLeft + nSize - 1, ::cStyle, hb_ColorIndex(::cColorSpec, 7))

      nEnd--
   EndIf

   If ::lIsOpen
      If !Empty(cHotBox)

         cColorScrl := hb_ColorIndex(::cColorSpec, 4)
         hb_Scroll(nTop, nLeft, ::nBottom, ::nRight, Nil, Nil, cColorScrl)
         hb_DispBox(nTop, nLeft, ::nBottom, ::nRight, cHotBox, cColorScrl)

         If ::oVScroll != Nil
            ::oVScroll:display()
         EndIf

         nTop++
         nLeft++
         nSize -= 2
         nEnd -= 2
      EndIf

      If nEnd > ::nItemCount
         nEnd := ::nItemCount
      EndIf

      For nItem := ::nTopItem To nEnd
         hb_DispOutAt(nTop++, nLeft, PadR(::aItems[nItem][_ITEM_cText], nSize), IIf(nItem == ::nValue, cColor4, cColor3))
      Next
   EndIf

   If !Empty(cCaption := ::cCaption)

      If (nPos := At("&", cCaption)) == 0
      ElseIf nPos == Len(cCaption)
         nPos := 0
      Else
         cCaption := Stuff(cCaption, nPos, 1, "")
      EndIf

      hb_DispOutAt(::nCapRow, ::nCapCol - 1, cCaption, hb_ColorIndex(::cColorSpec, 5))

      If nPos != 0
         hb_DispOutAt(::nCapRow, ::nCapCol + nPos - 2, SubStr(cCaption, nPos, 1), hb_ColorIndex(::cColorSpec, 6))
      EndIf
   EndIf

   DispEnd()

   Return Self

METHOD ListBox:findText(cText, nPos, lCaseSensitive, lExact)

   Local nPosFound
   Local bSearch

#ifndef HB_CLP_STRICT
   /* NOTE: Cl*pper will RTE if passed a non-string cText */
   If !hb_IsString(cText)
      Return 0
   EndIf
#endif

   hb_default(@nPos, 1)
   hb_default(@lCaseSensitive, True)
   If !hb_IsLogical(lExact)
      lExact := Set(_SET_EXACT)
   EndIf

   If lExact
      If lCaseSensitive
         bSearch := {|aItem|aItem[_ITEM_cText] == cText}
      Else
         cText := Lower(cText)
         bSearch := {|aItem|Lower(aItem[_ITEM_cText]) == cText}
      EndIf
   Else
      If lCaseSensitive
         bSearch := {|aItem|hb_LeftEq(aItem[_ITEM_cText], cText)}
      Else
         bSearch := {|aItem|hb_LeftEqI(aItem[_ITEM_cText], cText)}
      EndIf
   EndIf

   If (nPosFound := AScan(::aItems, bSearch, nPos, Len(::aItems) - nPos + 1)) == 0 .And. nPos > 1
      nPosFound := AScan(::aItems, bSearch, 1, nPos - 1)
   EndIf

   Return nPosFound

/* NOTE: Both Cl*pper and Harbour may RTE when searching for
         a different type than present in an item value. The RTE
         will be different and in Cl*pper, but will occur under
         the same conditions. */
METHOD ListBox:findData(xData, nPos, lCaseSensitive, lExact)

   Local nPosFound
   Local bSearch

   hb_default(@nPos, 1)
   hb_default(@lCaseSensitive, True)
   If !hb_IsLogical(lExact)
      lExact := Set(_SET_EXACT)
   EndIf

   If lExact
      If lCaseSensitive
         bSearch := {|aItem|_LISTBOX_ITEMDATA(aItem) == xData}
      Else
         /* Cl*pper will also RTE here, if xData is not a string */
         xData := Lower(xData)
         bSearch := {|aItem|Lower(_LISTBOX_ITEMDATA(aItem)) == xData}
      EndIf
   Else
      If lCaseSensitive
         bSearch := {|aItem, xItemData|xItemData := _LISTBOX_ITEMDATA(aItem), IIf(hb_IsString(xItemData), hb_LeftEq(xItemData, xData), xItemData == xData)}
      Else
         /* Cl*pper will also RTE here, if xData is not a string */
         bSearch := {|aItem|hb_LeftEqI(_LISTBOX_ITEMDATA(aItem), xData)}
      EndIf
   EndIf

   If (nPosFound := AScan(::aItems, bSearch, nPos, Len(::aItems) - nPos + 1)) == 0 .And. nPos > 1
      nPosFound := AScan(::aItems, bSearch, 1, nPos - 1)
   EndIf

   Return nPosFound

METHOD ListBox:getData(nPos)
   Return IIf(nPos >= 1 .And. nPos <= ::nItemCount, ::aItems[nPos][_ITEM_xData], Nil)

METHOD ListBox:getItem(nPos)
   Return IIf(nPos >= 1 .And. nPos <= ::nItemCount, ::aItems[nPos], Nil)

METHOD ListBox:getText(nPos)
   Return IIf(nPos >= 1 .And. nPos <= ::nItemCount, ::aItems[nPos][_ITEM_cText], Nil)

METHOD ListBox:hitTest(nMRow, nMCol)

   Local nTop := ::nTop
   Local nOffset := 0
   Local nHit := 0

   // Check hit on the scrollbar
   If ::lIsOpen .And. ::oVScroll != Nil .And. (nHit := ::oVScroll:hitTest(nMRow, nMCol)) != 0
      Return nHit
   EndIf

   If ::lIsOpen .And. ::lDropDown
      nTop++
   EndIf

   // NOTE: Harbour extension over Cl*pper abilities, CLP5.3
   //       with mouse support will crash, RTE "Argument Error: +"
   //       when a borderless listbox/dropdown is mouse-clicked
   If ::lIsOpen .And. !Empty(::cHotBox + ::cColdBox)

      nOffset := 1
      Do Case
      Case nMRow == nTop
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
            Return HTBOTTOMRIGHT
         Case nMCol >= ::nLeft .And. nMCol <= ::nRight
            Return HTBOTTOM
         EndCase
      Case nMCol == ::nLeft
         If nMRow >= nTop .And. nMRow <= ::nBottom
            Return HTLEFT
         Else
            Return HTNOWHERE
         EndIf
      Case nMCol == ::nRight
         If nMRow >= nTop .And. nMRow <= ::nBottom
            Return HTRIGHT
         Else
            Return HTNOWHERE
         EndIf
      EndCase
   EndIf

   Do Case
   Case !::lIsOpen
   Case nMRow < nTop + nOffset
   Case nMRow > ::nBottom - nOffset
   Case nMCol < ::nLeft + nOffset
   Case nMCol <= ::nRight - nOffset
      Return ::nTopItem + nMRow - (nTop + nOffset)
   EndCase

   Do Case
   Case !::lDropDown
   Case nMRow != nTop
   Case nMCol < ::nLeft
   Case nMCol < ::nRight
      Return HTCLIENT
   Case nMCol == ::nRight
      Return HTDROPBUTTON
   EndCase

   Do Case
   Case Empty(::cCaption)
   Case nMRow != ::nCapRow
   Case nMCol < ::nCapCol
   Case nMCol < ::nCapCol + __CapLength(::cCaption)
      Return HTCAPTION
   EndCase

   Return HTNOWHERE

METHOD ListBox:insItem(nPos, cText, xData)

   If hb_IsString(cText) .And. hb_IsNumeric(nPos) .And. nPos < ::nItemCount

      hb_AIns(::aItems, nPos, {cText, xData}, True)
      ::nItemCount++

      If ::nItemCount == 1
         ::nTopItem := 1
      EndIf

      If ::oVScroll != Nil
         ::oVScroll:total := ::nItemCount - (::nBottom - ::nTop - 2)
      EndIf
   EndIf

   Return Self

METHOD ListBox:killFocus()

   Local nOldMCur

   If ::lHasFocus
      ::lHasFocus := False

      If hb_IsEvalItem(::bFBlock)
         Eval(::bFBlock)
      EndIf

      nOldMCur := MSetCursor(False)
      DispBegin()

      If ::lDropDown .And. ::lIsOpen
         ::close()
      EndIf
      ::display()

      DispEnd()
      MSetCursor(nOldMCur)

      SetCursor(::nCursor)
   EndIf

   Return Self

METHOD ListBox:nextItem()

   Local nOldValue

   If ::lHasFocus .And. ::nItemCount > 0
      ::changeItem(nOldValue := ::nValue, IIf(nOldValue == ::nItemCount, nOldValue, nOldValue + 1))
   EndIf

   Return Self

METHOD ListBox:open()

   If !::lIsOpen

      ::aSaveScr := {::nTop + 1, ::nLeft, ::nBottom, ::nRight, SaveScreen(::nTop + 1, ::nLeft, ::nBottom, ::nRight)}

      ::lIsOpen := True
      ::display()
   EndIf

   Return Self

METHOD ListBox:prevItem()

   Local nOldValue

   If ::lHasFocus .And. ::nItemCount > 0

      If (nOldValue := ::nValue) == 0
         ::changeItem(nOldValue, 1)
      ElseIf nOldValue > 1
         ::changeItem(nOldValue, nOldValue - 1)
      EndIf
   EndIf

   Return Self

METHOD ListBox:scroll(nMethod)

   Local nPos
   Local nTopItem
   Local nItemCount
   Local nThumbPos
   Local nCurrent
   Local nBarLength
   Local nTotal
   Local nSize
   Local nMRow
   Local nPrevMRow
   Local nKey
   Local nCount

   If hb_IsNumeric(nMethod)

      Switch nMethod
      Case HTSCROLLTHUMBDRAG

         nPrevMRow := MRow()

         Do While ((nKey := Inkey(0)) != K_LBUTTONUP)

            If nKey == K_MOUSEMOVE

               nMRow := MRow()

               If nMRow <= ::oVScroll:start()
                  nMRow := ::oVScroll:start() + 1
               EndIf
               If nMRow >= ::oVScroll:end()
                  nMRow := ::oVScroll:end() - 1
               EndIf

               If nMRow != nPrevMRow
                  nThumbPos  := ::oVScroll:thumbPos() + (nMRow - nPrevMRow)
                  nBarLength := ::oVScroll:barLength()
                  nTotal     := ::oVScroll:total()
                  nSize      := Min(Max((nThumbPos * (nTotal - nBarLength - 2) + 2 * nBarLength + 1 - nTotal) / (nBarLength - 1), 1), nTotal)
                  nCurrent   := ::oVScroll:current()
                  If nSize - nCurrent > 0
                     For nCount := 1 To nSize - nCurrent
                        ::scroll(HTSCROLLUNITINC)
                     Next
                  Else
                     For nCount := 1 To nCurrent - nSize
                        ::scroll(HTSCROLLUNITDEC)
                     Next
                  EndIf

                  nPrevMRow := nMRow
               EndIf
            EndIf
         EndDo
         Exit

      Case HTSCROLLUNITDEC

         If ::nTopItem > 1
            ::nTopItem--
            ::oVScroll:current := ::scrollbarPos()
            ::display()
         EndIf
         Exit

      Case HTSCROLLUNITINC

         If (::nTopItem + ::nBottom - ::nTop) <= ::nItemCount + 1
            ::nTopItem++
            ::oVScroll:current := ::scrollbarPos()
            ::display()
         EndIf
         Exit

      Case HTSCROLLBLOCKDEC

         nPos     := ::nBottom - ::nTop - IIf(::lDropDown, 2, 1)
         nTopItem := ::nTopItem - nPos
         If ::nTopItem > 1
            ::nTopItem := Max(nTopItem, 1)
            ::oVScroll:current := ::scrollbarPos()
            ::display()
         EndIf
         Exit

      Case HTSCROLLBLOCKINC

         nPos       := ::nBottom - ::nTop - 1
         nItemCount := ::nItemCount
         nTopItem   := ::nTopItem + nPos
         If ::nTopItem < nItemCount - nPos + 1
            If nTopItem + nPos - 1 > nItemCount
               nTopItem := nItemCount - nPos + 1
            EndIf
            ::nTopItem := nTopItem
            ::oVScroll:current := ::scrollbarPos()
            ::display()
         EndIf
         Exit

      EndSwitch
   EndIf

   Return Self

METHOD ListBox:select(xPos)

   Local nValue
   Local nPos
   Local cType := ValType(xPos)

   Do Case
   Case cType == "C"
      nPos := ::findData(xPos)
      If !ValType(::xBuffer) $ "CU"
         ::xBuffer := nPos
      ElseIf ::nValue == 0
         ::xBuffer := xPos
      Else
         ::xBuffer := _LISTBOX_ITEMDATA(::aItems[nPos])
      EndIf
   Case !cType == "N"
      Return ::nValue
   Case xPos < 1
      Return ::nValue
   Case xPos > ::nItemCount
      Return ::nValue
   Case xPos == ::nValue
      Return ::nValue
   Otherwise
      nPos := xPos
      If ValType(::xBuffer) $ "NU"
         ::xBuffer := nPos
      ElseIf nPos == 0
         ::xBuffer := ""
      Else
         ::xBuffer := _LISTBOX_ITEMDATA(::aItems[nPos])
      EndIf
   EndCase
   ::nValue := nPos

   ::cTextValue := IIf(nPos == 0, "", _LISTBOX_ITEMDATA(::aItems[nPos]))

   nValue := ::nValue - (::nBottom - ::nTop - IIf(Empty(::cHotBox + ::cColdBox), 0, 2))
   If ::nTopItem <= nValue
      ::nTopItem := nValue
      If ::oVScroll != Nil
         ::oVScroll:current := ::scrollbarPos()
      EndIf
   ElseIf ::nValue != 0 .And. ::nTopItem > ::nValue
      ::nTopItem := ::nValue
      If ::oVScroll != Nil
         ::oVScroll:current := ::scrollbarPos()
      EndIf
   EndIf

   ::display()

   If hb_IsEvalItem(::bSBlock)
      Eval(::bSBlock)
   EndIf

   Return ::nValue

/* NOTE: This function does nothing in Cl*pper, due to a bug. */
METHOD ListBox:setData(nPos, xData)

   If nPos >= 1 .And. nPos <= ::nItemCount
      ::aItems[nPos][_ITEM_xData] := xData
   EndIf

   Return Self

METHOD ListBox:setFocus()

   If !::lHasFocus

      ::nCursor := SetCursor(SC_NONE)
      ::lHasFocus := True

      ::display()

      If hb_IsEvalItem(::bFBlock)
         Eval(::bFBlock)
      EndIf
   EndIf

   Return Self

METHOD ListBox:setItem(nPos, aItem)

   If nPos >= 1 .And. nPos <= ::nItemCount .And. Len(aItem) == _ITEM_xData .And. hb_IsString(aItem[_ITEM_cText])

      ::aItems[nPos] := aItem
   EndIf

   Return Self

METHOD ListBox:setText(nPos, cText)

   If nPos >= 1 .And. nPos <= ::nItemCount
      ::aItems[nPos][_ITEM_cText] := cText
   EndIf

   Return Self

/* --- */

METHOD ListBox:changeItem(nOldPos, nNewPos)

   Local nValue

   If nOldPos != nNewPos

      ::nValue := nNewPos
      ::cTextValue := IIf(::nValue == 0, "", _LISTBOX_ITEMDATA(::aItems[::nValue]))

      If ::xBuffer == Nil
      ElseIf hb_IsNumeric(::xBuffer)
         ::xBuffer := ::nValue
      ElseIf ::nValue > 0
         ::xBuffer := ::cTextValue
      EndIf

      If ::nTopItem > ::nValue
         ::nTopItem := ::nValue
         If ::oVScroll != Nil
            ::oVScroll:current := ::scrollbarPos()
         EndIf
      Else
         nValue := ::nValue - (::nBottom - ::nTop - (IIf(Empty(::cHotBox + ::cColdBox), 0, 2) + IIf(::lDropDown, 1, 0)))

         If ::nTopItem <= nValue
            ::nTopItem := nValue
            If ::oVScroll != Nil
               ::oVScroll:current := ::scrollbarPos()
            EndIf
         EndIf
      EndIf

      ::display()

      If hb_IsEvalItem(::bSBlock)
         Eval(::bSBlock)
      EndIf
   EndIf

   Return Self

METHOD ListBox:scrollbarPos()

   Local nSize   := ::nBottom - ::nTop - IIf(::lDropDown, 2, 1)
   Local nCount  := ::nItemCount
   Local nLength := ::oVScroll:barLength

#ifndef HB_CLP_STRICT
   /* NOTE: Cl*pper will RTE with non default division by zero error handler */
   If nCount == nSize
      Return 0
   EndIf
#endif
   Return ((nCount - nLength) * ::nTopItem + nLength - nSize) / (nCount - nSize)

/* --- */

METHOD ListBox:bitmap(cBitmap)

   If cBitmap != Nil .And. ::lDropDown
      ::cBitmap := __eInstVar53(Self, "BITMAP", cBitmap, "C", 1001)
   EndIf

   Return ::cBitmap

METHOD ListBox:bottom(nBottom)

   If nBottom != Nil
      ::nBottom := __eInstVar53(Self, "BOTTOM", nBottom, "N", 1001)
      If ::oVScroll != Nil
         ::oVScroll:end := ::nBottom - 1
      EndIf
   EndIf

   Return ::nBottom

METHOD ListBox:buffer()
   Return ::xBuffer

METHOD ListBox:capCol(nCapCol)

   If nCapCol != Nil
      ::nCapCol := __eInstVar53(Self, "CAPCOL", nCapCol, "N", 1001)
   EndIf

   Return ::nCapCol

METHOD ListBox:capRow(nCapRow)

   If nCapRow != Nil
      ::nCapRow := __eInstVar53(Self, "CAPROW", nCapRow, "N", 1001)
   EndIf

   Return ::nCapRow

METHOD ListBox:caption(cCaption)

   If cCaption != Nil
      ::cCaption := __eInstVar53(Self, "CAPTION", cCaption, "C", 1001)
      If ::nCapCol == Nil
         ::nCapRow := ::nTop
         ::nCapCol := ::nLeft - Len(::cCaption)
      EndIf
   EndIf

   Return ::cCaption

METHOD ListBox:coldBox(cColdBox)

   If cColdBox != Nil
      ::cColdBox := __eInstVar53(Self, "COLDBOX", cColdBox, "C", 1001, {||Len(cColdBox) == 0 .Or. Len(cColdBox) == 8})
   EndIf

   Return ::cColdBox

METHOD ListBox:colorSpec(cColorSpec)

   If cColorSpec != Nil
      ::cColorSpec := __eInstVar53(Self, "COLORSPEC", cColorSpec, "C", 1001, ;
         IIf(::lDropDown, ;
            {||!Empty(hb_ColorIndex(cColorSpec, 7)) .And. Empty(hb_ColorIndex(cColorSpec, 8))}, ;
            {||!Empty(hb_ColorIndex(cColorSpec, 6)) .And. Empty(hb_ColorIndex(cColorSpec, 7))}))
   EndIf

   Return ::cColorSpec

METHOD ListBox:dropDown(lDropDown)

   If lDropDown != Nil

      ::lDropDown := __eInstVar53(Self, "DROPDOWN", lDropDown, "L", 1001)

      If !::lDropDown .And. !::lIsOpen
         ::lIsOpen := True
      EndIf

      ::display()
   EndIf

   Return ::lDropDown

METHOD ListBox:fBlock(bFBlock)

   If PCount() > 0
      ::bFBlock := IIf(bFBlock == Nil, Nil, __eInstVar53(Self, "FBLOCK", bFBlock, "B", 1001))
   EndIf

   Return ::bFBlock

METHOD ListBox:hasFocus()
   Return ::lHasFocus

METHOD ListBox:hotBox(cHotBox)

   If cHotBox != Nil
      ::cHotBox := __eInstVar53(Self, "HOTBOX", cHotBox, "C", 1001, {||Len(cHotBox) == 0 .Or. Len(cHotBox) == 8})
   EndIf

   Return ::cHotBox

METHOD ListBox:isOpen()
   Return ::lIsOpen

METHOD ListBox:itemCount()
   Return ::nItemCount

METHOD ListBox:left(nLeft)

   If nLeft != Nil
      ::nLeft := __eInstVar53(Self, "LEFT", nLeft, "N", 1001)
   EndIf

   Return ::nLeft

METHOD ListBox:message(cMessage)

   If cMessage != Nil
      ::cMessage := __eInstVar53(Self, "MESSAGE", cMessage, "C", 1001)
   EndIf

   Return ::cMessage

METHOD ListBox:right(nRight)

   If nRight != Nil
      ::nRight := __eInstVar53(Self, "RIGHT", nRight, "N", 1001)
      If ::oVScroll != Nil
         ::oVScroll:offset := ::nRight
      EndIf
   EndIf

   Return ::nRight

METHOD ListBox:sBlock(bSBlock)

   If PCount() > 0
      ::bSBlock := IIf(bSBlock == Nil, Nil, __eInstVar53(Self, "SBLOCK", bSBlock, "B", 1001))
   EndIf

   Return ::bSBlock

METHOD ListBox:style(cStyle)

   If cStyle != Nil
      ::cStyle := __eInstVar53(Self, "STYLE", cStyle, "C", 1001, {||Len(cStyle) == 1})
   EndIf

   Return ::cStyle

METHOD ListBox:textValue()
   Return ::cTextValue

METHOD ListBox:top(nTop)

   If nTop != Nil
      ::nTop := __eInstVar53(Self, "TOP", nTop, "N", 1001)
      If ::oVScroll != Nil
         ::oVScroll:start := ::nTop + 1
      EndIf
   EndIf

   Return ::nTop

METHOD ListBox:topItem(nTopItem)

   If nTopItem != Nil

      __eInstVar53(Self, "TOPITEM", nTopItem, "N", 1001, {||nTopItem > 0 .And. nTopItem <= ::nItemCount})

      nTopItem := Min(nTopItem, ::nItemCount - (::nBottom - ::nTop - IIf(Empty(::cHotBox + ::cColdBox), 0, 2)))

      If ::nTopItem != nTopItem
         ::nTopItem := nTopItem

         If ::oVScroll != Nil
            ::oVScroll:current := ::scrollbarPos()
         EndIf

         ::display()
      EndIf
   EndIf

   Return ::nTopItem

METHOD ListBox:typeOut()
   Return ::nItemCount == 0

METHOD ListBox:value()
   Return ::nValue

METHOD ListBox:vScroll(oVScroll)

   If PCount() > 0
      If oVScroll == Nil
         ::oVScroll := Nil
      Else
         ::oVScroll := __eInstVar53(Self, "VSCROLL", oVScroll, "O", 1001, {||oVScroll:ClassName() == "SCROLLBAR" .And. oVScroll:orient == SCROLL_VERTICAL})
         ::oVScroll:total := ::nItemCount
      EndIf
   EndIf

   Return ::oVScroll

/* --- */

METHOD ListBox:Init(nTop, nLeft, nBottom, nRight, lDropDown)

   Local cColor

   If !hb_IsNumeric(nTop) .Or. !hb_IsNumeric(nLeft) .Or. !hb_IsNumeric(nBottom) .Or. !hb_IsNumeric(nRight)
      Return Nil
   EndIf

   hb_default(@lDropDown, False)

   ::nBottom   := nBottom
   ::nRight    := nRight
   ::nTop      := nTop
   ::nLeft     := nLeft
   ::nCapCol   := nLeft
   ::nCapRow   := nTop
   ::lIsOpen   := !lDropDown
   ::lDropDown := lDropDown
   ::aSaveScr  := {nTop + 1, nleft, nBottom, nRight, SaveScreen(nTop + 1, nLeft, nBottom, nRight)}

   If IsDefColor()
      ::cColorSpec := "W/N,W+/N,W+/N,N/W,W/N,W/N,W+/N,W/N"
   Else
      cColor := SetColor()
      ::cColorSpec := ;
         hb_ColorIndex(cColor, CLR_UNSELECTED) + "," + ;
         hb_ColorIndex(cColor, CLR_UNSELECTED) + "," + ;
         hb_ColorIndex(cColor, CLR_UNSELECTED) + "," + ;
         hb_ColorIndex(cColor, CLR_ENHANCED) + "," + ;
         hb_ColorIndex(cColor, CLR_BORDER) + "," + ;
         hb_ColorIndex(cColor, CLR_STANDARD) + "," + ;
         hb_ColorIndex(cColor, CLR_BACKGROUND)
   EndIf

   Return Self

Function ListBox(nTop, nLeft, nBottom, nRight, lDropDown)
   Return HBListBox():New(nTop, nLeft, nBottom, nRight, lDropDown)

Function _ListBox_(nTop, nLeft, nBottom, nRight, xPos, aItems, cCaption, cMessage, cColorSpec, bFBlock, bSBlock, lDropDown, lScrollBar, cBitmap)

   Local o
   Local xItem

   If (o := HBListBox():New(nTop, nLeft, nBottom, nRight, lDropDown)) != Nil

      If hb_IsString(cCaption)
         o:caption := cCaption
         o:capCol  := nLeft - __CapLength(cCaption)
      EndIf

      o:colorSpec := cColorSpec
      o:message   := cMessage
      o:fBlock    := bFBlock
      o:sBlock    := bSBlock

      For Each xItem In aItems
         Do Case
         Case !hb_IsArray(xItem)
            o:addItem(xItem)
         Case Len(xItem) == _ITEM_cText
            o:addItem(xItem[_ITEM_cText])
#ifdef HB_CLP_STRICT
         Otherwise  /* Cl*pper will RTE on empty subarray */
#else
         Case Len(xItem) >= _ITEM_xData
#endif
            o:addItem(xItem[_ITEM_cText], xItem[_ITEM_xData])
         EndCase
      Next

      If hb_defaultValue(lScrollBar, False)
         If hb_defaultValue(lDropDown, False)
            nTop++
         EndIf
         o:VScroll := ScrollBar(nTop + 1, nBottom - 1, nRight)
      EndIf

      If hb_IsString(cBitmap)
         o:bitmap := cBitmap
      EndIf

      o:select(xPos)
   EndIf

   Return o

#endif
