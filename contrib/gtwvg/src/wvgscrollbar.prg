//
// Xbase++ xbpScrollBar Compatible Class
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

CREATE CLASS WvgScrollBar INHERIT WvgWindow, WvgDataRef

   VAR autoTrack INIT True
   VAR range INIT {0, 1}
   VAR scrollBoxSize INIT -1
   VAR type INIT WVGSCROLL_HORIZONTAL
   VAR excludeScrollBox INIT False

   VAR sl_xbeSB_Scroll

   VAR lTracking INIT False

   METHOD new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible) VIRTUAL
   METHOD destroy()
   METHOD handleEvent(nMessage, aNM)

   METHOD Scroll(xParam) SETGET

   METHOD setRange(aRange)
   METHOD setScrollBoxSize(nUnits)

ENDCLASS

METHOD WvgScrollBar:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::WvgWindow:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::style := WS_CHILD  // + SBS_SIZEBOX + SBS_SIZEGRIP
   ::className := "SCROLLBAR"
   ::objType := objTypeScrollBar

   Return Self

METHOD WvgScrollBar:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   If ::type == WVGSCROLL_VERTICAL
      ::style += SBS_VERT
   Else
      ::style += SBS_HORZ
   EndIf

   ::oParent:AddChild(Self)

   ::createControl()

   If ::isParentCrt()
      ::SetWindowProcCallback()
   EndIf

   ::setRange(::range)

   If ::visible
      ::show()
   EndIf
   ::setPosAndSize()

#if 0
   si IS SCROLLINFO
   si:cbSize := si:sizeof
   cSI := si:value
   If wapi_GetScrollInfo(::pWnd, SB_CTL, @cSI)
      si:buffer(cSI)
   EndIf
#endif

   Return Self

METHOD WvgScrollBar:handleEvent(nMessage, aNM)

   Local nScrMsg
   Local nScrPos
   Local nCommand

   Switch nMessage

   Case HB_GTE_RESIZED
      If ::isParentCrt()
         ::rePosition()
      EndIf
      ::sendMessage(WM_SIZE, 0, 0)
      Exit

   Case HB_GTE_CTLCOLOR
      If hb_IsNumeric(::hBrushBG)
         wvg_SetBkMode(aNM[1], 1)
         Return ::hBrushBG
      EndIf
      Exit

   Case HB_GTE_HSCROLL
      If ::isParentCrt()
         ::oParent:setFocus()
      EndIf

      If !hb_IsBlock(::sl_xbeSB_Scroll)
         Return EVENT_UNHANDELLED
      EndIf

      nScrMsg := aNM[1]
      If nScrMsg == SB_THUMBPOSITION .Or. nScrMsg == SB_THUMBTRACK
         nScrPos := aNM[2]
      Else
         nScrPos := wapi_GetScrollPos(::pWnd, SB_CTL)
      EndIf

      Switch nScrMsg

      Case SB_LEFT
         nCommand := WVGSB_PREVPOS
         If nScrPos > ::range[1]
            wapi_SetScrollPos(::pWnd, SB_CTL, --nScrPos, True)
         EndIf
         Exit

      Case SB_RIGHT
         nCommand := WVGSB_NEXTPOS
         If nScrPos < ::range[2]
            wapi_SetScrollPos(::pWnd, SB_CTL, ++nScrPos, True)
         EndIf
         Exit

      Case SB_LINELEFT
         nCommand := WVGSB_PREVPAGE
         If nScrPos > ::range[1]
            wapi_SetScrollPos(::pWnd, SB_CTL, --nScrPos, True)
         EndIf
         Exit

      Case SB_LINERIGHT
         nCommand := WVGSB_NEXTPAGE
         If nScrPos < ::range[2]
            wapi_SetScrollPos(::pWnd, SB_CTL, ++nScrPos, True)
         EndIf
         Exit

      Case SB_PAGELEFT
         nCommand := WVGSB_PREVPAGE
         If nScrPos > ::range[1]
            wapi_SetScrollPos(::pWnd, SB_CTL, --nScrPos, True)
         EndIf
         Exit

      Case SB_PAGERIGHT
         nCommand := WVGSB_NEXTPAGE
         If nScrPos < ::range[2]
            wapi_SetScrollPos(::pWnd, SB_CTL, ++nScrPos, True)
         EndIf
         Exit

      Case SB_THUMBPOSITION
         nCommand := WVGSB_SLIDERTRACK
         wapi_SetScrollPos(::pWnd, SB_CTL, nScrPos, True)
         Exit

      Case SB_THUMBTRACK
         nCommand := WVGSB_ENDTRACK
         wapi_SetScrollPos(::pWnd, SB_CTL, nScrPos, True)
         Exit

      Case SB_ENDSCROLL
         nCommand := WVGSB_ENDSCROLL
         wapi_SetScrollPos(::pWnd, SB_CTL, nScrPos, True)

      EndSwitch

      ::sl_editBuffer := nScrPos
      Eval(::sl_xbeSB_Scroll, {nScrPos, nCommand}, , Self)
      Return EVENT_HANDELLED

   Case HB_GTE_VSCROLL
      If ::isParentCrt()
         ::oParent:setFocus()
      EndIf

      nScrMsg := aNM[1]
      If nScrMsg == SB_THUMBPOSITION .Or. nScrMsg == SB_THUMBTRACK
         nScrPos := aNM[2]
      Else
         nScrPos := wapi_GetScrollPos(::pWnd, SB_CTL)
      EndIf

      If !hb_IsBlock(::sl_xbeSB_Scroll)
         Return EVENT_UNHANDELLED
      EndIf

      Switch nScrMsg

      Case SB_TOP
         nCommand := WVGSB_TOP
         If nScrPos > ::range[1]
            wapi_SetScrollPos(::pWnd, SB_CTL, --nScrPos, True)
         EndIf
         Exit

      Case SB_BOTTOM
         nCommand := WVGSB_BOTTOM
         If nScrPos < ::range[2]
            wapi_SetScrollPos(::pWnd, SB_CTL, ++nScrPos, True)
         EndIf
         Exit

      Case SB_LINEUP
         nCommand := WVGSB_PREVPOS
         If nScrPos > ::range[1]
            wapi_SetScrollPos(::pWnd, SB_CTL, --nScrPos, True)
         EndIf
         Exit

      Case SB_LINEDOWN
         nCommand := WVGSB_NEXTPOS
         If nScrPos < ::range[2]
            wapi_SetScrollPos(::pWnd, SB_CTL, ++nScrPos, True)
         EndIf
         Exit

      Case SB_PAGEUP
         nCommand := WVGSB_PREVPAGE
         If nScrPos > ::range[1]
            wapi_SetScrollPos(::pWnd, SB_CTL, --nScrPos, True)
         EndIf
         Exit

      Case SB_PAGEDOWN
         nCommand := WVGSB_NEXTPAGE
         If nScrPos < ::range[2]
            wapi_SetScrollPos(::pWnd, SB_CTL, ++nScrPos, True)
         EndIf
         Exit

      Case SB_THUMBPOSITION
         nCommand := WVGSB_SLIDERTRACK
         wapi_SetScrollPos(::pWnd, SB_CTL, nScrPos, True)
         Exit

      Case SB_THUMBTRACK
         nCommand := WVGSB_ENDTRACK
         wapi_SetScrollPos(::pWnd, SB_CTL, nScrPos, True)
         Exit

      Case SB_ENDSCROLL
         nCommand := WVGSB_ENDSCROLL
         wapi_SetScrollPos(::pWnd, SB_CTL, nScrPos, True)

      EndSwitch

      ::sl_editBuffer := nScrPos
      Eval(::sl_xbeSB_Scroll, {nScrPos, nCommand}, , Self)
      Return EVENT_HANDELLED

   EndSwitch

   Return EVENT_UNHANDELLED

METHOD PROCEDURE WvgScrollBar:destroy()

   ::wvgWindow:destroy()

   Return

METHOD WvgScrollBar:Scroll(xParam)

   If hb_IsBlock(xParam)
      ::sl_xbeSB_Scroll := xParam
   EndIf

   Return Self

METHOD WvgScrollBar:setRange(aRange)

   Local aOldRange
   Local nMin
   Local nMax

   If wapi_GetScrollRange(::pWnd, SB_CTL, @nMin, @nMax)
      aOldRange := {nMin, nMax}
   Else
      aOldRange := ::range
   EndIf

   If wapi_SetScrollRange(::pWnd, SB_CTL, aRange[1], aRange[2], True)
      ::range := aRange
   EndIf

   Return aOldRange

METHOD WvgScrollBar:setScrollBoxSize(nUnits)
   Return nUnits
