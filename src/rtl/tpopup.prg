//
// Popup menu class
//
// Copyright 2000 Jose Lalin <dezac@corevia.com>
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

// NOTE: Harbour doesn't support CA-Cl*pper 5.3 GUI functionality, but
//       it has all related variables and methods.

// NOTE: CA-Cl*pper 5.3 uses a mixture of QQOut(), DevOut(), Disp*()
//       functions to generate screen output. Harbour uses Disp*()
//       functions only. [vszakats]

#ifdef HB_COMPAT_C53

CREATE CLASS PopupMenu Function HBPopupMenu

   EXPORTED:

   VAR cargo

   METHOD addItem(oItem)
   METHOD close(lCloseChild)
   METHOD delItem(nPos)
   METHOD display()
   METHOD getAccel(xKey)
   METHOD getFirst()
   METHOD getItem(nPos)
   METHOD getLast()
   METHOD getNext()
   METHOD getPrev()
   METHOD getShortCt(nKey)
   METHOD hitTest(nMRow, nMCol)
   METHOD insItem(nPos, oItem)
   METHOD isOpen()
   METHOD open()
   METHOD select(nPos)
   METHOD setItem(nPos, oItem)

   METHOD border(cBorder) SETGET
   METHOD bottom(nBottom) SETGET
   METHOD colorSpec(cColorSpec) SETGET
   METHOD current() SETGET
   METHOD itemCount() SETGET
   METHOD left(nLeft) SETGET
   METHOD right(nRight) SETGET
   METHOD top(nTop) SETGET
   METHOD width() SETGET

   METHOD Init(nTop, nLeft, nBottom, nRight) // NOTE: This method is a Harbour extension [vszakats]

   PROTECTED:

   VAR cBorder    INIT HB_B_SINGLE_UNI + HB_SEPARATOR_SINGLE_UNI
   VAR nBottom
   VAR cColorSpec
   VAR nCurrent   INIT 0
   VAR nItemCount INIT 0
   VAR nLeft
   VAR nRight
   VAR nTop
   VAR nWidth     INIT 0

   VAR aItems     INIT {}
   VAR aSaveScr

   VAR lShadowed  INIT False // Harbour extension

   METHOD setMetrics()

ENDCLASS

METHOD PopupMenu:addItem(oItem)

   If hb_IsObject(oItem) .And. oItem:ClassName() == "MENUITEM"

      AAdd(::aItems, oItem)
      ::nItemCount++

      ::nWidth := Max(__CapMetrics(oItem), ::nWidth)

   EndIf

   Return Self

METHOD PopupMenu:close(lCloseChild)

   __defaultNIL(@lCloseChild, True)

   If ::isOpen()

      ::setMetrics()

      If ::nCurrent > 0 .And. ::aItems[::nCurrent]:isPopUp() .And. ::aItems[::nCurrent]:data:isOpen()

         ::aItems[::nCurrent]:data:Close()
      EndIf

      RestScreen(::aSaveScr[1], ::aSaveScr[2], ::aSaveScr[3], ::aSaveScr[4], ::aSaveScr[5])

      ::aSaveScr := Nil
      ::nCurrent := 0
   EndIf

   Return Self

METHOD PopupMenu:delItem(nPos)

   Local nLen
   Local nWidth
   Local item

   If nPos >= 1 .And. nPos <= ::nItemCount

      nLen := Len(::aItems[nPos]:caption)

      hb_ADel(::aItems, nPos, True)
      ::nItemCount--

      If ::nWidth == nLen + 2
         nWidth := 0
         For Each item In ::aItems
            nWidth := Max(__CapMetrics(item), nWidth)
         Next
         ::nWidth := nWidth
      EndIf
   EndIf

   Return Self

METHOD PopupMenu:display()

   Local nTop
   Local nLeft
   Local nCurrent
   Local item
   Local nWidth
   Local oPopup
   Local nHotKeyPos
   Local cCaption
   Local nCharPos

   If ::isOpen()

      ::setMetrics()

      nTop     := ::nTop
      nLeft    := ::nLeft
      nCurrent := ::nCurrent
      nWidth   := ::nWidth

      DispBegin()

      hb_DispBox(nTop, nLeft, ::nBottom, ::nRight, SubStr(::cBorder, 1, 8) + " ", hb_ColorIndex(::cColorSpec, 5))

      If ::lShadowed
         hb_Shadow(nTop, nLeft, ::nBottom, ::nRight)
      EndIf

      nLeft++
      For Each item In ::aItems

         nTop++

         If item:__issep

            hb_DispOutAtBox(nTop, nLeft - 1, SubStr(::cBorder, 9, 1) + Replicate(SubStr(::cBorder, 10, 1), nWidth) + SubStr(::cBorder, 11, 1), hb_ColorIndex(::cColorSpec, 5))

         Else
            cCaption := PadR(item:caption, nWidth - 1)

            If item:checked
               cCaption := SubStr(item:style, 1, 1) + cCaption
            Else
               cCaption := " " + cCaption
            EndIf

            If item:isPopup()

               oPopup := item:data
               oPopup:top    := nTop
               oPopup:left   := ::nRight + 1
               oPopup:bottom := Nil
               oPopup:right  := Nil

               cCaption += SubStr(item:style, 2, 1)
            Else
               cCaption += " "
            EndIf

            item:__row := nTop
            item:__col := nLeft

            If (nHotKeyPos := At("&", cCaption)) == 0
               If (nCharPos := RAt(SubStr(item:style, 2, 1), cCaption)) > 0
                  cCaption := Stuff(cCaption, nCharPos - 1, 1, "")
               Else
                  cCaption := hb_StrShrink(cCaption)
               EndIf
            ElseIf nHotKeyPos == Len(RTrim(cCaption))
               cCaption := hb_StrShrink(cCaption)
               nHotKeyPos := 0
            Else
               cCaption := Stuff(cCaption, nHotKeyPos, 1, "")
            EndIf

            hb_DispOutAt(nTop, nLeft, cCaption, hb_ColorIndex(::cColorSpec, IIf(item:__enumIndex() == nCurrent, 1, IIf(item:enabled, 0, 4))))

            If item:enabled .And. nHotKeyPos != 0
               hb_DispOutAt(nTop, nLeft + nHotKeyPos - 1, SubStr(cCaption, nHotKeyPos, 1), hb_ColorIndex(::cColorSpec, IIf(item:__enumIndex() == nCurrent, 3, 2)))
            EndIf
         EndIf
      Next

      DispEnd()

   EndIf

   Return Self

METHOD PopupMenu:getAccel(xKey)

   Local cKey
   Local item

   Do Case
   Case hb_IsString(xKey)
      cKey := xKey
   Case hb_IsNumeric(xKey)
      cKey := hb_keyChar(xKey)
   Otherwise
      Return 0
   EndCase

   If Len(cKey) > 0
      cKey := "&" + cKey
      For Each item In ::aItems
         If hb_AtI(cKey, item:caption) > 0
            Return item:__enumIndex()
         EndIf
      Next
   EndIf

   Return 0

METHOD PopupMenu:getFirst()

   Local item

   For Each item In ::aItems
      If item:enabled
         Return item:__enumIndex()
      EndIf
   Next

   Return 0

METHOD PopupMenu:getItem(nPos)
   Return IIf(nPos >= 1 .And. nPos <= ::nItemCount, ::aItems[nPos], Nil)

METHOD PopupMenu:getLast()

   Local item

   For Each item In ::aItems DESCEND
      If item:enabled
         Return item:__enumIndex()
      EndIf
   Next

   Return 0

METHOD PopupMenu:getNext()

   Local nPos

   For nPos := ::nCurrent + 1 To ::nItemCount
      If ::aItems[nPos]:enabled
         Return nPos
      EndIf
   Next

   Return 0

METHOD PopupMenu:getPrev()

   Local nPos

   For nPos := ::nCurrent - 1 To 1 Step -1
      If ::aItems[nPos]:enabled
         Return nPos
      EndIf
   Next

   Return 0

// NOTE: This method corrects a bug in Cl*pper:
//       1) when a menuitem is disabled it will ignore the key [jlalin]

METHOD PopupMenu:getShortCt(nKey)

   Local item

   For Each item In ::aItems
      If item:shortcut == nKey
         Return item:__enumIndex()
      EndIf
   Next

   Return 0

// NOTE: This method corrects one bug in CA-Cl*pper:
//       1) when a menuitem is disabled it will ignore the click [jlalin]

METHOD PopupMenu:hitTest(nMRow, nMCol)

   Local nPos

   ::setMetrics()

   Do Case
   Case nMRow == ::nTop
      If nMCol == ::nLeft
         Return HTTOPLEFT
      ElseIf nMCol == ::nRight
         Return HTTOPRIGHT
      ElseIf nMCol >= ::nLeft .And. nMCol <= ::nRight
         Return HTTOP
      EndIf
   Case nMRow == ::nBottom
      If nMCol == ::nLeft
         Return HTBOTTOMLEFT
      ElseIf nMCol == ::nRight
         Return HTBOTTOMRIGHT
      ElseIf nMCol >= ::nLeft .And. nMCol <= ::nRight
         Return HTBOTTOM
      EndIf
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
   Case nMRow > ::nTop .And. nMRow < ::nBottom .And. nMCol > ::nLeft .And. nMCol < ::nRight

      nPos := nMRow - ::nTop
      Do Case
      Case ::aItems[nPos]:__issep
         Return HTSEPARATOR
      Otherwise
         Return nPos
      EndCase
   EndCase

   Return HTNOWHERE

METHOD PopupMenu:insItem(nPos, oItem)

   If nPos >= 1 .And. nPos <= ::nItemCount .And. hb_IsObject(oItem) .And. oItem:ClassName() == "MENUITEM"

      hb_AIns(::aItems, nPos, oItem, True)
      ::nItemCount++

      ::nWidth := Max(__CapMetrics(oItem), ::nWidth)
   EndIf

   Return Self

METHOD PopupMenu:isOpen()
   Return ::aSaveScr != Nil

METHOD PopupMenu:open()

   Local nTop
   Local nLeft
   Local nBottom
   Local nRight

   ::setMetrics()

   nTop := ::nTop
   nLeft := ::nLeft

   If (nBottom := ::nBottom) < 0
      nBottom := nTop + ::nItemCount + 1
   EndIf
   If (nRight := ::nRight) < 0
      nRight := nLeft + ::nWidth + 1
   EndIf

   If nRight < 0 .Or. nRight > IIf(::lShadowed, MaxCol() - 2, MaxCol())
      ::nLeft := MaxCol() - ::nWidth - IIf(::lShadowed, 3, 1)
      ::nRight := IIf(::lShadowed, MaxCol() - 2, MaxCol())
      nLeft := ::nLeft
      nRight := ::nRight
      nTop := ::nTop
      nBottom := ::nBottom
   EndIf
   If ::lShadowed
      nBottom += 1
      nRight  += 2
   EndIf

   ::aSaveScr := {nTop, nLeft, nBottom, nRight, SaveScreen(nTop, nLeft, nBottom, nRight)}

   ::display()

   Return Self

METHOD PopupMenu:select(nPos)

   If (nPos >= 1 .And. nPos <= ::nItemCount .And. ::nCurrent != nPos .And. ::aItems[nPos]:enabled) .Or. nPos == 0

#if 0
      If ::isOpen() .And. ::nCurrent > 0 .And. ::aItems[::nCurrent]:isPopUp()

         ::aItems[::nCurrent]:data:close()
      EndIf
#endif

      ::nCurrent := nPos
   EndIf

   Return Self

METHOD PopupMenu:setItem(nPos, oItem)

   If nPos >= 1 .And. nPos <= ::nItemCount .And. hb_IsObject(oItem) .And. oItem:ClassName() == "MENUITEM"

      ::aItems[nPos] := oItem
      ::nWidth := Max(__CapMetrics(oItem), ::nWidth)
   EndIf

   Return Self // NOTE: CA-Cl*pper returns Nil, which is wrong.

METHOD PopupMenu:setMetrics()

   If ::nTop != Nil
   ElseIf ::nBottom == Nil
      ::nTop := Int((MaxRow() - (::nItemCount + 2)) / 2)
   Else
      ::nTop := ::nBottom - ::nItemCount - 1
   EndIf

   If ::nLeft != Nil
   ElseIf ::nRight == Nil
      ::nLeft := Int((MaxCol() - (::nWidth + 2)) / 2)
   Else
      ::nLeft := ::nRight - ::nWidth - 1
   EndIf

   ::nBottom := ::nTop + ::nItemCount + 1
   ::nRight := ::nLeft + ::nWidth + 1

   Return Self

METHOD PopupMenu:border(cBorder)

   If cBorder != Nil
      ::cBorder := __eInstVar53(Self, "BORDER", cBorder, "C", 1001, {||Len(cBorder) == 0 .Or. Len(cBorder) == 11})
   EndIf

   Return ::cBorder

METHOD PopupMenu:bottom(nBottom)

#ifdef HB_CLP_STRICT
   If nBottom != Nil
      ::nBottom := __eInstVar53(Self, "BOTTOM", nBottom, "N", 1001)
   EndIf
#else
   If PCount() > 0
      ::nBottom := IIf(nBottom == Nil, Nil, __eInstVar53(Self, "BOTTOM", nBottom, "N", 1001))
   EndIf
#endif

   Return ::nBottom

METHOD PopupMenu:colorSpec(cColorSpec)

   If cColorSpec != Nil
      ::cColorSpec := __eInstVar53(Self, "COLORSPEC", cColorSpec, "C", 1001, ;
         {||!Empty(hb_ColorIndex(cColorSpec, 5)) .And. Empty(hb_ColorIndex(cColorSpec, 6))})
   EndIf

   Return ::cColorSpec

METHOD PopupMenu:current()
   Return ::nCurrent

METHOD PopupMenu:itemCount()
   Return ::nItemCount

METHOD PopupMenu:left(nLeft)

#ifdef HB_CLP_STRICT
   If nLeft != Nil
      ::nLeft := __eInstVar53(Self, "LEFT", nLeft, "N", 1001)
   EndIf
#else
   If PCount() > 0
      ::nLeft := IIf(nLeft == Nil, Nil, __eInstVar53(Self, "LEFT", nLeft, "N", 1001))
   EndIf
#endif

   Return ::nLeft

METHOD PopupMenu:right(nRight)

#ifdef HB_CLP_STRICT
   If nRight != Nil
      ::nRight := __eInstVar53(Self, "RIGHT", nRight, "N", 1001)
   EndIf
#else
   If PCount() > 0
      ::nRight := IIf(nRight == Nil, Nil, __eInstVar53(Self, "RIGHT", nRight, "N", 1001))
   EndIf
#endif

   Return ::nRight

METHOD PopupMenu:top(nTop)

#ifdef HB_CLP_STRICT
   If nTop != Nil
      ::nTop := __eInstVar53(Self, "TOP", nTop, "N", 1001)
   EndIf
#else
   If PCount() > 0
      ::nTop := IIf(nTop == Nil, Nil, __eInstVar53(Self, "TOP", nTop, "N", 1001))
   EndIf
#endif

   Return ::nTop

METHOD PopupMenu:width()
   Return ::nWidth

METHOD PopupMenu:Init(nTop, nLeft, nBottom, nRight)

   Local cColor

   If hb_IsNumeric(nTop)
      ::nTop := nTop
   EndIf
   If hb_IsNumeric(nLeft)
      ::nLeft := nLeft
   EndIf
   If hb_IsNumeric(nBottom)
      ::nBottom := nBottom
   EndIf
   If hb_IsNumeric(nRight)
      ::nRight := nRight
   EndIf

   If IsDefColor()
      ::cColorSpec := "N/W,W/N,W+/W,W+/N,N+/W,W/N"
   Else
      cColor := SetColor()
      ::cColorSpec := ;
         hb_ColorIndex(cColor, CLR_UNSELECTED) + "," + ;
         hb_ColorIndex(cColor, CLR_ENHANCED) + "," + ;
         hb_ColorIndex(cColor, CLR_BACKGROUND) + "," + ;
         hb_ColorIndex(cColor, CLR_ENHANCED) + "," + ;
         hb_ColorIndex(cColor, CLR_STANDARD) + "," + ;
         hb_ColorIndex(cColor, CLR_BORDER)
   EndIf

   Return Self

Function Popup(nTop, nLeft, nBottom, nRight)
   Return HBPopupMenu():New(nTop, nLeft, nBottom, nRight)

#endif
