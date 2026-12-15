//
// Xbase++ Compatible xbpPartHandler Class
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

CREATE CLASS WvgPartHandler

   VAR cargo

   METHOD new(oParent, oOwner)
   METHOD create(oParent, oOwner)
   METHOD configure(oParent, oOwner)
   METHOD destroy()
   METHOD handleEvent(hEvent, mp1, mp2)
   METHOD status()

   METHOD removeChild(oChild)
   METHOD addChild(oWvg)
   METHOD childFromName(nNameId)
   METHOD childList()
   METHOD delChild(oWvg)
   METHOD setName(nNameId)
   METHOD setOwner(oWvg)
   METHOD setParent(oWvg)

   METHOD notifier(nEvent, xParams)
   METHOD controlWndProc(hWnd, nMessage, nwParam, nlParam)

   VAR aChildren INIT {}
   VAR nNameId
   VAR oParent
   VAR oOwner
   VAR nStatus INIT 0

   // Application Level Notifier
   VAR sb_notifier
   METHOD notifierBlock(...) SETGET

ENDCLASS

METHOD WvgPartHandler:new(oParent, oOwner)

   ::oParent := oParent
   ::oOwner := oOwner

   Return Self

METHOD WvgPartHandler:create(oParent, oOwner)

   __defaultNIL(@oParent, ::oParent)
   __defaultNIL(@oOwner, ::oOwner)

   ::oParent := oParent
   ::oOwner := oOwner

   Return Self

METHOD WvgPartHandler:configure(oParent, oOwner)

   __defaultNIL(@oParent, ::oParent)
   __defaultNIL(@oOwner, ::oOwner)

   ::oParent := oParent
   ::oOwner := oOwner

   Return Self

METHOD WvgPartHandler:destroy()

   ::hChildren := Nil
   ::nNameId := Nil
   ::oParent := Nil
   ::oOwner := Nil

   Return Self

METHOD WvgPartHandler:handleEvent(hEvent, mp1, mp2)

   HB_SYMBOL_UNUSED(hEvent)
   HB_SYMBOL_UNUSED(mp1)
   HB_SYMBOL_UNUSED(mp2)

   Return Self

METHOD WvgPartHandler:status()
   Return ::nStatus

METHOD WvgPartHandler:addChild(oWvg)

   oWvg:nNameID := oWvg:nID
   AAdd(::aChildren, oWvg)

   Return Self

METHOD WvgPartHandler:childFromName(nNameId)

   Local i
   Local oWvg

   For i := 1 To Len(::aChildren)
      If ::aChildren[i]:nNameID != Nil .And. ::aChildren[i]:nNameID == nNameID
         oWvg := ::aChildren[i]
      EndIf
   Next

   Return oWvg

METHOD WvgPartHandler:childList()
   Return ::aChildren

METHOD WvgPartHandler:removeChild(oChild)

   Local n

   If (n := AScan(::aChildren, {|o|o == oChild})) > 0
      hb_ADel(::aChildren, n, True)
   EndIf

   Return Self

METHOD WvgPartHandler:delChild(oWvg)

   Local n

   n := AScan(::aChildren, {|o|o == oWvg})
   If n > 0
      oWvg:destroy()
      hb_ADel(::aChildren, n, True)
   EndIf

   Return Self

METHOD WvgPartHandler:setName(nNameId)

   Local nOldNameId := ::nNameId

   If hb_IsNumeric(nNameId)
      ::nNameID := nNameId
   EndIf

   Return nOldNameId

METHOD WvgPartHandler:setOwner(oWvg)

   Local oOldXbp := ::oOwner

   If hb_IsObject(oWvg)
      ::oOwner := oWvg
   EndIf

   Return oOldXbp

METHOD WvgPartHandler:setParent(oWvg)

   Local oOldXbp := ::oParent

   If hb_IsObject(oWvg)
      ::oParent := oWvg
   EndIf

   Return oOldXbp

METHOD PROCEDURE WvgPartHandler:notifierBlock(...)

   Local a_ := hb_AParams()

   If !Empty(a_) .And. hb_IsBlock(a_[1])
      ::sb_notifier := a_[1]

   ElseIf !Empty(a_) .And. hb_IsBlock(::sb_notifier) .And. hb_IsNumeric(a_[1]) .And. hb_IsArray(a_[2])
      Eval(::sb_notifier, a_[1], a_[2], Self)

   EndIf

   Return

// This will be called by the WvgCrt() console for various events to be propagated to child controls
METHOD WvgPartHandler:notifier(nEvent, xParams)

   Local aPos
   Local aMenuItem
   Local nIndex
   Local nCtrlID
   Local oObj
   Local nReturn := 0

   Switch nEvent

   Case HB_GTE_MOUSE

      Switch xParams[1]
      Case WM_MOUSEHOVER
         aPos := {xParams[3], xParams[4]}
         Exit
      Case WM_MOUSELEAVE
         // Nothing
         Exit
      Otherwise
         aPos := IIf(::mouseMode == 2, {xParams[3], xParams[4]}, {xParams[5], xParams[6]})
      EndSwitch

      Switch xParams[1]
      Case WM_MOUSEHOVER
         If hb_IsBlock(::sl_enter)
            Eval(::sl_enter, aPos, , Self)
         EndIf
         Exit
      Case WM_MOUSELEAVE
         If hb_IsBlock(::sl_leave)
            Eval(::sl_leave, aPos, , Self)
         EndIf
         Exit
      Case WM_RBUTTONDOWN
         If hb_IsBlock(::sl_rbDown)
            Eval(::sl_rbDown, aPos, , Self)
         EndIf
         Exit
      Case WM_LBUTTONDOWN
         If hb_IsBlock(::sl_lbDown)
            Eval(::sl_lbDown, aPos, , Self)
         EndIf
         Exit
      Case WM_RBUTTONUP
         If hb_IsBlock(::sl_rbUp)
            Eval(::sl_rbUp, aPos, , Self)
         EndIf
         Exit
      Case WM_LBUTTONUP
         If hb_IsBlock(::sl_lbUp)
            Eval(::sl_lbUp, aPos, , Self)
         EndIf
         Exit
      Case WM_RBUTTONDBLCLK
         If hb_IsBlock(::sl_rbDblClick)
            Eval(::sl_rbDblClick, aPos, , Self)
         EndIf
         Exit
      Case WM_LBUTTONDBLCLK
         If hb_IsBlock(::sl_lbDblClick)
            Eval(::sl_lbDblClick, aPos, , Self)
         EndIf
         Exit
      Case WM_MBUTTONDOWN
         If hb_IsBlock(::sl_mbDown)
            Eval(::sl_mbDown, aPos, , Self)
         EndIf
         Exit
      Case WM_MBUTTONUP
         If hb_IsBlock(::sl_mbClick)
            Eval(::sl_mbClick, aPos, , Self)
         EndIf
         Exit
      Case WM_MBUTTONDBLCLK
         If hb_IsBlock(::sl_mbDblClick)
            Eval(::sl_mbDblClick, aPos, , Self)
         EndIf
         Exit
      Case WM_MOUSEMOVE
         If hb_IsBlock(::sl_motion)
            Eval(::sl_motion, aPos, , Self)
         EndIf
         Exit
      Case WM_MOUSEWHEEL
         If hb_IsBlock(::sl_wheel)
            Eval(::sl_wheel, aPos, , Self)
         EndIf
         Exit
      Case WM_NCMOUSEMOVE
         Exit
      EndSwitch
      Exit

   Case HB_GTE_KEYBOARD
      If hb_IsBlock(::keyboard)
         Eval(::keyboard, xParams, , Self)
      EndIf
      Exit

   Case HB_GTE_SETFOCUS
#if 0
      AEval(::aChildren, {|o|wvg_InvalidateRect(o:hWnd)})
#endif

      If hb_IsBlock(::sl_setInputFocus)
         Eval(::sl_setInputFocus, , , Self)
      EndIf
      ::lHasInputFocus := True
      Exit

   Case HB_GTE_KILLFOCUS
      If hb_IsBlock(::sl_killInputFocus)
         Eval(::sl_killInputFocus, , , Self)
      EndIf
      ::lHasInputFocus := False
      Exit

   Case HB_GTE_PAINT
#if 0
      AEval(::aChildren, {|o|wvg_InvalidateRect(o:hWnd)})
#endif
      Exit

   Case HB_GTE_GUIPARTS
      // Eventually every window be checked if it falls within returned rectangle or not
      // then it will avoid a lot of flickering
      AEval(::aChildren, {|o|wvg_InvalidateRect(o:hWnd)})
      Exit

   Case HB_GTE_CLOSE
      If hb_IsBlock(::close)
         nReturn := Eval(::close, , , Self)
      EndIf
      Exit

   Case HB_GTE_MENU
      Do Case
      Case xParams[1] == 0                             // menu selected
         If hb_IsObject(::oMenu)
            If !Empty(aMenuItem := ::oMenu:FindMenuItemById(xParams[2]))
               Do Case
               Case hb_IsBlock(aMenuItem[2])
                  Eval(aMenuItem[2], aMenuItem[1], , aMenuItem[4])
               Case hb_IsBlock(aMenuItem[3])
                  Eval(aMenuItem[3], aMenuItem[1], , aMenuItem[4])
               EndCase
            EndIf
         EndIf

      Case xParams[1] == 1 .And. hb_IsObject(::oMenu) // enter menu loop
         If hb_IsBlock(::oMenu:sl_beginMenu)
            Eval(::oMenu:sl_beginMenu, , , Self)
         EndIf

      Case xParams[1] == 2 .And. hb_IsObject(::oMenu) // exit menu loop
         If hb_IsBlock(::oMenu:sl_endMenu)
            Eval(::oMenu:sl_endMenu, , , Self)
         EndIf

      EndCase
      Exit

   Case HB_GTE_NOTIFY
      nCtrlID := xParams[1]
      If (nIndex := AScan(::aChildren, {|o|o:nID == nCtrlID})) > 0
         Return ::aChildren[nIndex]:handleEvent(HB_GTE_NOTIFY, xParams)
      EndIf
      Exit

   Case HB_GTE_COMMAND
      nCtrlID := xParams[2]
      If (nIndex := AScan(::aChildren, {|o|o:nID == nCtrlID})) > 0
         Return ::aChildren[nIndex]:handleEvent(HB_GTE_COMMAND, xParams)
      EndIf
      Exit

   Case HB_GTE_CTLCOLOR
      oObj := ::findObjectByHandle(xParams[2])
      If hb_IsObject(oObj)
         Return oObj:handleEvent(HB_GTE_CTLCOLOR, xParams)
      EndIf
      Exit

   Case HB_GTE_HSCROLL
      If xParams[3] == ::hWnd
         Return ::handleEvent(HB_GTE_VSCROLL, xParams)
      Else
         oObj := ::findObjectByHandle(xParams[3])
         If hb_IsObject(oObj)
            Return oObj:handleEvent(HB_GTE_VSCROLL, xParams)
         EndIf
      EndIf
      Exit

   Case HB_GTE_VSCROLL
      If xParams[3] == ::hWnd
         Return ::handleEvent(HB_GTE_VSCROLL, xParams)
      Else
         oObj := ::findObjectByHandle(xParams[3])
         If hb_IsObject(oObj)
            Return oObj:handleEvent(HB_GTE_VSCROLL, xParams)
         EndIf
      EndIf
      Exit

   Case HB_GTE_RESIZED
      If ::objType == objTypeDialog
         If ::drawingArea:objType == objTypeDA
            ::drawingArea:setPosAndSize({0, 0}, ::currentSize(), False)
         EndIf
      EndIf
      If hb_IsBlock(::sl_resize)
         Eval(::sl_resize, {xParams[1], xParams[2]}, {xParams[3], xParams[4]}, Self)
      EndIf
      AEval(::aChildren, {|o|o:handleEvent(HB_GTE_RESIZED, {0, 0, 0, 0, 0})})
      Exit

   Case HB_GTE_KEYTOITEM
      If xParams[3] == ::hWnd
         Return ::handleEvent(HB_GTE_KEYTOITEM, xParams)
      Else
         oObj := ::findObjectByHandle(xParams[3])
         If hb_IsObject(oObj)
            Return oObj:handleEvent(HB_GTE_KEYTOITEM, xParams)
         EndIf
      EndIf

   EndSwitch

   Return nReturn

// This will be called if a control is assigned its own WndProc via ::SetWindowProcCallback()
METHOD WvgPartHandler:controlWndProc(hWnd, nMessage, nwParam, nlParam)

   Local nCtrlID
   Local nNotifctn
   Local hWndCtrl
   Local nObj
   Local aMenuItem
   Local oObj
   Local nReturn

   Switch nMessage

   Case WM_ERASEBKGND
      If ::objType == objTypeDA .And. !Empty(::hBrushBG)
         ::handleEvent(HB_GTE_CTLCOLOR, {nwParam, nlParam})
      EndIf
      Exit

   Case WM_COMMAND
      nCtrlID := wvg_LOWORD(nwParam)
      nNotifctn := wvg_HIWORD(nwParam)
      hWndCtrl := nlParam

      If hWndCtrl == 0                            // It is menu
         If hb_IsObject(::oMenu)
            If !Empty(aMenuItem := ::oMenu:FindMenuItemById(nCtrlID))
               Do Case
               Case hb_IsBlock(aMenuItem[2])
                  Eval(aMenuItem[2], aMenuItem[1], , aMenuItem[4])
               Case hb_IsBlock(aMenuItem[3])
                  Eval(aMenuItem[3], aMenuItem[1], , aMenuItem[4])
               EndCase
            EndIf
         EndIf
         Return 0
      Else
         If (nObj := AScan(::aChildren, {|o|o:nID == nCtrlID})) > 0
            nReturn := ::aChildren[nObj]:handleEvent(HB_GTE_COMMAND, {nNotifctn, nCtrlID, hWndCtrl})
            If hb_IsNumeric(nReturn) .And. nReturn == 0
               Return 0
            EndIf
         EndIf
      EndIf
      Exit

   Case WM_NOTIFY
      If (nObj := AScan(::aChildren, {|o|o:nID == nwParam})) > 0
         nReturn := ::aChildren[nObj]:handleEvent(HB_GTE_NOTIFY, {nwParam, nlParam})
         Do Case
         Case hb_IsNumeric(nReturn) .And. nReturn == EVENT_HANDELLED
            Return 0
         Case hb_IsLogical(nReturn)
            Return nReturn
         EndCase
      EndIf
      Exit

   Case WM_CTLCOLORLISTBOX
   Case WM_CTLCOLORMSGBOX
   Case WM_CTLCOLOREDIT
   Case WM_CTLCOLORBTN
   Case WM_CTLCOLORDLG
   Case WM_CTLCOLORSCROLLBAR
   Case WM_CTLCOLORSTATIC
      oObj := ::findObjectByHandle(nlParam)
      If hb_IsObject(oObj)
         nReturn := oObj:handleEvent(HB_GTE_CTLCOLOR, {nwParam, nlParam})
         If nReturn == EVENT_UNHANDELLED
            Return wvg_CallWindowProc(::nOldProc, hWnd, nMessage, nwParam, nlParam)
         Else
            Return nReturn
         EndIf
      EndIf
      Exit

   Case WM_HSCROLL
      ::handleEvent(HB_GTE_HSCROLL, {wvg_LOWORD(nwParam), wvg_HIWORD(nwParam), nlParam})
      Return 0

   Case WM_VSCROLL
      If ::handleEvent(HB_GTE_VSCROLL, {wvg_LOWORD(nwParam), wvg_HIWORD(nwParam), nlParam}) == EVENT_HANDELLED
         Return 0
      EndIf
      Exit

   Case WM_CAPTURECHANGED
      Exit
#if 0
   Case WM_MOUSEMOVE
      If ::objType == objTypeScrollBar
         If !::lTracking
            ::lTracking := wvg_BeginMouseTracking(::hWnd)
         EndIf
      EndIf
      Exit

   Case WM_MOUSEHOVER
      If ::objType == objTypeScrollBar
         If ::oParent:objType == objTypeCrt
            wapi_SetFocus(::oParent:pWnd)
         EndIf
         Return 0
      EndIf
      Exit

   Case WM_MOUSELEAVE
      If ::objType == objTypeScrollBar
         ::lTracking := False
         If ::oParent:objType == objTypeCrt
            wapi_SetFocus(::oParent:pWnd)
         EndIf
      EndIf
      Exit
#endif

   Case WM_VKEYTOITEM
   Case WM_CHARTOITEM
      ::handleEvent(HB_GTE_ANY, {nMessage, nwParam, nlParam})
      Exit

   Otherwise
      If ::handleEvent(HB_GTE_ANY, {nMessage, nwParam, nlParam}) == EVENT_HANDELLED
         Return 0
      EndIf
      Exit

   EndSwitch

   Return wvg_CallWindowProc(::nOldProc, hWnd, nMessage, nwParam, nlParam)
