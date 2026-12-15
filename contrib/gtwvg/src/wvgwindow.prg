//
// Xbase++ Compatible xbpWindow Class
//
// Copyright 2008-2019 Pritpal Bedi <bedipritpal@hotmail.com>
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
//

#include <hbclass.ch>
#include <inkey.ch>
#include <hbgtinfo.ch>

#include "hbgtwvg.ch"
#include "wvtwin.ch"
#include "wvgparts.ch"

// To Switch Over from ASCALLBACK() to SET/GET_Prop() calls
#if 0
#define __BYASCALLBACK__
#else
#define __BYSETPROP__
#endif

CREATE CLASS WvgWindow INHERIT WvgPartHandler

   // Configuration
   VAR animate INIT False
   VAR clipChildren INIT False
   VAR clipParent INIT False
   VAR clipSiblings INIT True
   VAR group INIT 0    // XBP_NO_GROUP
   VAR sizeRedraw INIT False
   VAR tabStop INIT False
   VAR visible INIT True

   VAR pointerFocus INIT True

   // Runtime variables
   VAR dropZone INIT False
   VAR helpLink
   VAR s_tooltipText INIT ""
   METHOD tooltipText(cText) SETGET

   VAR clr_FG
   VAR clr_BG
   VAR fnt_COMMPOUNDNAME
   VAR fnt_hFont

   // Callback slots
   VAR sl_enter
   VAR sl_leave
   VAR sl_lbClick
   VAR sl_lbDblClick
   VAR sl_lbDown
   VAR sl_lbUp
   VAR sl_mbClick
   VAR sl_mbDblClick
   VAR sl_mbDown
   VAR sl_mbUp
   VAR sl_motion
   VAR sl_rbClick
   VAR sl_rbDblClick
   VAR sl_rbDown
   VAR sl_rbUp
   VAR sl_wheel

   VAR sl_helpRequest
   VAR sl_keyboard
   VAR sl_killInputFocus
   VAR sl_move
   VAR sl_paint
   VAR sl_quit
   VAR sl_resize
   VAR sl_setInputFocus
   VAR sl_dragEnter
   VAR sl_dragMotion
   VAR sl_dragLeave
   VAR sl_dragDrop

   VAR sl_close
   VAR sl_setDisplayFocus
   VAR sl_killDisplayFocus

   VAR hBrushBG
   VAR is_hidden INIT False
   VAR is_enabled INIT True
   VAR title INIT " "
   VAR icon INIT 0
   VAR closable INIT True
   VAR resizable INIT True
   VAR resizeMode INIT 0
   VAR style INIT WIN_WS_OVERLAPPEDWINDOW
   VAR exStyle INIT 0
   VAR lModal INIT False
   VAR pGTp
   VAR pGT
   VAR objType INIT objTypeNone
   VAR className INIT ""

   VAR hWnd
   VAR pWnd
   VAR aPos INIT {0, 0}
   VAR aSize INIT {0, 0}
   VAR aPresParams INIT {}
   VAR lHasInputFocus INIT False
   VAR nFrameState INIT 0       // normal

   VAR maxCol INIT 79
   VAR maxRow INIT 24
   VAR mouseMode INIT 1

   VAR nID INIT 0
   VAR nControlID INIT 5000
   VAR nOldProc INIT 0

   VAR oMenu

   VAR nTop
   VAR nLeft
   VAR nBottom
   VAR nRight

   VAR hWndTT

   METHOD new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD destroy()
   METHOD SetWindowProcCallback()

   METHOD captureMouse()
   METHOD currentPos()
   METHOD currentSize()
   METHOD disable()
   METHOD enable()
   METHOD getHWND()
   METHOD getModalState()
   METHOD hasInputFocus()
   METHOD hide()
   METHOD invalidateRect(aRect)
   METHOD lockPS()
   METHOD lockUpdate()
   METHOD isDerivedFrom(cClassORoObject)
   METHOD setColorBG(nRGB)
   METHOD setModalState()
   METHOD setPointer()
   METHOD setTrackPointer()
   METHOD setPos(aPos, lPaint)
   METHOD setPosAndSize(aPos, aSize, lPaint)
   METHOD setSize(aSize, lPaint)
   METHOD setFont()
   METHOD setFontCompoundName(xFont)
   METHOD setPresParam()
   METHOD show()
   METHOD toBack()
   METHOD toFront()
   METHOD unlockPS()
   METHOD winDevice()

   METHOD Initialize(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD setFocus()
   METHOD sendMessage(nMessage, nlParam, nwParam)
   METHOD findObjectByHandle(hWnd)

   METHOD getControlID() INLINE ++::nControlID
   METHOD HandleEvent() INLINE EVENT_UNHANDELLED
   METHOD isEnabled() INLINE ::is_enabled
   METHOD isVisible() INLINE !::is_hidden
   METHOD setColorFG(nRGB) INLINE ::clr_FG := IIf(hb_IsString(nRGB), wvt_GetRGBColorByString(nRGB, 0), nRGB), ::invalidateRect()

   METHOD enter(xParam) SETGET
   METHOD leave(xParam) SETGET
   METHOD lbClick(xParam) SETGET
   METHOD lbDblClick(xParam) SETGET
   METHOD lbDown(xParam) SETGET
   METHOD lbUp(xParam) SETGET
   METHOD mbClick(xParam) SETGET
   METHOD mbDblClick(xParam) SETGET
   METHOD mbDown(xParam) SETGET
   METHOD mbUp(xParam) SETGET
   METHOD motion(xParam) SETGET
   METHOD rbClick(xParam) SETGET
   METHOD rbDblClick(xParam) SETGET
   METHOD rbDown(xParam) SETGET
   METHOD rbUp(xParam) SETGET
   METHOD wheel(xParam) SETGET
   METHOD close(xParam) SETGET
   METHOD helpRequest(xParam) SETGET
   METHOD keyboard(xParam) SETGET
   METHOD killDisplayFocus(xParam) SETGET
   METHOD killInputFocus(xParam) SETGET
   METHOD move(xParam) SETGET
   METHOD paint(xParam) SETGET
   METHOD quit(xParam, xParam1) SETGET
   METHOD resize(xParam, xParam1) SETGET
   METHOD setDisplayFocus(xParam) SETGET
   METHOD setInputFocus(xParam) SETGET
   METHOD dragEnter(xParam, xParam1) SETGET
   METHOD dragMotion(xParam) SETGET
   METHOD dragLeave(xParam) SETGET
   METHOD dragDrop(xParam, xParam1) SETGET

   PROTECTED:

   METHOD getPosAndSize(aPs, aSz)
   METHOD isParentCrt() INLINE (IIf(hb_IsObject(::oParent), ::oParent:objType == objTypeCrt, False))
   METHOD rePosition()
   METHOD createControl()

ENDCLASS

METHOD WvgWindow:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   __defaultNIL(@oParent    , ::oParent)
   __defaultNIL(@oOwner     , ::oOwner)
   __defaultNIL(@aPos       , ::aPos)
   __defaultNIL(@aSize      , ::aSize)
   __defaultNIL(@aPresParams, ::aPresParams)
   __defaultNIL(@lVisible   , ::visible)

   ::oParent := oParent
   ::oOwner := oOwner
   ::aPos := aPos
   ::aSize := aSize
   ::aPresParams := aPresParams
   ::visible := lVisible

   ::WvgPartHandler:new(oParent, oOwner)

   Return Self

METHOD WvgWindow:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   __defaultNIL(@oParent    , ::oParent)
   __defaultNIL(@oOwner     , ::oOwner)
   __defaultNIL(@aPos       , ::aPos)
   __defaultNIL(@aSize      , ::aSize)
   __defaultNIL(@aPresParams, ::aPresParams)
   __defaultNIL(@lVisible   , ::visible)

   ::oParent := oParent
   ::oOwner := oOwner
   ::aPos := aPos
   ::aSize := aSize
   ::aPresParams := aPresParams
   ::visible := lVisible

   If Empty(::oParent)
      If !::ClassName() $ "WVGCRT,WVGDIALOG"
         ::oParent := WvgSetAppWindow()
      EndIf
   EndIf

   ::WvgPartHandler:create(oParent, oOwner)

   Return Self

METHOD WvgWindow:configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   __defaultNIL(@oParent    , ::oParent)
   __defaultNIL(@oOwner     , ::oOwner)
   __defaultNIL(@aPos       , ::aPos)
   __defaultNIL(@aSize      , ::aSize)
   __defaultNIL(@aPresParams, ::aPresParams)
   __defaultNIL(@lVisible   , ::visible)

   Return Self

METHOD WvgWindow:destroy()

   If !Empty(::oParent)
      ::oParent:removeChild(Self)
   EndIf

   If Len(::aChildren) > 0
      AEval(::aChildren, {|o|o:destroy()})
      ::aChildren := {}
   EndIf

   wvg_ReleaseWindowProcBlock(::pWnd)

   If wvg_IsWindow(::hWndTT)
      wvg_DestroyWindow(::hWndTT)
   EndIf
   If wvg_IsWindow(::hWnd)
      wvg_DestroyWindow(::hWnd)
   EndIf

   If ::hBrushBG != Nil
      wvg_DeleteObject(::hBrushBG)
   EndIf

   ::hWnd := Nil
   ::hWndTT := Nil
   ::pWnd := Nil
   ::aPos := Nil
   ::aSize := Nil
   ::aPresParams := Nil
   ::lHasInputFocus := Nil
   ::nFrameState := Nil
   ::maxCol := Nil
   ::maxRow := Nil
   ::mouseMode := Nil
   ::nID := Nil
   ::nControlID := Nil
   ::nOldProc := Nil
   ::oMenu := Nil
   ::animate := Nil
   ::clipChildren := Nil
   ::clipParent := Nil
   ::clipSiblings := Nil
   ::group := Nil
   ::sizeRedraw := Nil
   ::tabStop := Nil
   ::visible := Nil
   ::dropZone := Nil
   ::helpLink := Nil
   ::tooltipText := Nil
   ::clr_FG := Nil
   ::clr_BG := Nil
   ::fnt_COMMPOUNDNAME := Nil
   ::fnt_hFont := Nil
   ::sl_enter := Nil
   ::sl_leave := Nil
   ::sl_lbClick := Nil
   ::sl_lbDblClick := Nil
   ::sl_lbDown := Nil
   ::sl_lbUp := Nil
   ::sl_mbClick := Nil
   ::sl_mbDblClick := Nil
   ::sl_mbDown := Nil
   ::sl_mbUp := Nil
   ::sl_motion := Nil
   ::sl_rbClick := Nil
   ::sl_rbDblClick := Nil
   ::sl_rbDown := Nil
   ::sl_rbUp := Nil
   ::sl_wheel := Nil
   ::sl_helpRequest := Nil
   ::sl_keyboard := Nil
   ::sl_killInputFocus := Nil
   ::sl_move := Nil
   ::sl_paint := Nil
   ::sl_quit := Nil
   ::sl_resize := Nil
   ::sl_setInputFocus := Nil
   ::sl_dragEnter := Nil
   ::sl_dragMotion := Nil
   ::sl_dragLeave := Nil
   ::sl_dragDrop := Nil
   ::sl_close := Nil
   ::sl_setDisplayFocus := Nil
   ::sl_killDisplayFocus := Nil

   Return Nil

METHOD WvgWindow:SetWindowProcCallback()

   ::nOldProc := wvg_SetWindowProcBlock(::pWnd, {|h, m, w, l|::ControlWndProc(h, m, w, l)})

   Return Self

METHOD WvgWindow:captureMouse()
   Return Self

METHOD WvgWindow:disable()

   If wvg_EnableWindow(::hWnd, False)
      ::is_enabled := False
      Return True
   EndIf

   Return False

METHOD WvgWindow:enable()

   If wvg_EnableWindow(::hWnd, True)
      ::is_enabled := True
      Return True
   EndIf

   Return False

METHOD WvgWindow:hide()

   If wvg_IsWindow(::hWnd)
      wvg_ShowWindow(::hWnd, SW_HIDE)
      ::is_hidden := True
   EndIf

   Return Self

METHOD WvgWindow:invalidateRect(aRect)

   Return wvg_InvalidateRect(::hWnd, aRect)

METHOD WvgWindow:lockPS()
   Return Self

METHOD WvgWindow:lockUpdate()
   Return Self

METHOD WvgWindow:setColorBG(nRGB)

   Local hBrush

   If hb_IsString(nRGB)
      nRGB := wvt_GetRGBColorByString(nRGB, 1)
   EndIf
   If hb_IsNumeric(nRGB)
      hBrush := wvg_CreateBrush(BS_SOLID, nRGB, 0)
      If hBrush != 0
         ::clr_BG := nRGB
         ::hBrushBG := hBrush

         If ::className() == "WVGDIALOG" .Or. __objGetClsName(Self) == "WVGCHECKBOX"
            wvg_SetCurrentBrush(::hWnd, ::hBrushBG)
         EndIf
      EndIf
   EndIf

   Return Self

METHOD WvgWindow:setModalState()
   Return Self

METHOD WvgWindow:setPointer()
   Return Self

METHOD WvgWindow:setTrackPointer()
   Return Self

METHOD WvgWindow:setPos(aPos, lPaint)

   Local aPosSz

   If hb_IsArray(aPos)
      __defaultNIL(@lPaint, True)

      Switch ::objType

      Case objTypeCrt
         Exit

      Otherwise
         aPosSz := ::getPosAndSize(aPos)
         wvg_SetWindowPosition(::hWnd, aPosSz[1], aPosSz[2], lPaint)

      EndSwitch
   EndIf

   Return Self

METHOD WvgWindow:rePosition()    // This will always be called from HB_GTE_RESIZED message of WVG engine
   Return ::setPosAndSize(::aPos, ::aSize)

METHOD WvgWindow:setPosAndSize(aPos, aSize, lPaint)

   Local aPosSz

   __defaultNIL(@aPos , ::aPos)
   __defaultNIL(@aSize, ::aSize)

   If hb_IsArray(aPos) .And. hb_IsArray(aSize)
      __defaultNIL(@lPaint, True)

      Switch ::objType

      Case objTypeCrt
         Exit

      Otherwise
         aPosSz := ::getPosAndSize(aPos, aSize)
         wvg_SetWindowPosAndSize(::hWnd, aPosSz[1], aPosSz[2], aPosSz[3], aPosSz[4], lPaint)

      EndSwitch
   EndIf

   Return Self

METHOD WvgWindow:setSize(aSize, lPaint)

   Local aPosSz

   If hb_IsArray(aSize)
      __defaultNIL(@lPaint, True)

      Switch ::objType

      Case objTypeCrt
         Exit

      Otherwise
         aPosSz := ::getPosAndSize(, aSize)
         wvg_SetWindowSize(::hWnd, aPosSz[3], aPosSz[4], lPaint)

      EndSwitch
   EndIf

   Return Self

METHOD WvgWindow:isDerivedFrom(cClassORoObject)

   Local lTrue := False
   Local cCls := __objGetClsName(self)

   // Compares without Xbp or Wvg prefixes

   If hb_IsString(cClassORoObject)
      If Upper(SubStr(cClassORoObject, 4)) == Upper(SubStr(cCls, 4))
         lTrue := True
      EndIf

   ElseIf hb_IsObject(cClassORoObject)
      If Upper(SubStr(cClassORoObject:className(), 4)) == Upper(SubStr(cCls, 4))
         lTrue := True
      EndIf
   EndIf

   Return lTrue

METHOD WvgWindow:show()

   wvg_ShowWindow(::hWnd, SW_NORMAL)
   ::is_hidden := False
   ::lHasInputFocus := True

   Return Self

METHOD WvgWindow:toBack()
   Return wvg_SetWindowPosToBack(::hWnd)

METHOD WvgWindow:toFront()
   Return wvg_SetWindowPosToTop(::hWnd)

METHOD WvgWindow:unlockPS()
   Return Self

METHOD WvgWindow:winDevice()
   Return Self

METHOD WvgWindow:SetFont()
   Return Self

METHOD WvgWindow:setFontCompoundName(xFont)

   Local cOldFont
   Local s
   Local n
   Local nPoint
   Local cFont
   Local cAttr
   Local cFace
   Local aAttr := {"normal", "italic", "bold"}

   cOldFont := ::fnt_COMMPOUNDNAME

   If hb_IsNumeric(cFont)

   Else
      If !Empty(xFont)
         cFont := xFont
         s := Lower(cFont)
         n := AScan(aAttr, {|e|At(e, cFont) > 0})
         If n > 0
            cAttr := aAttr[n]
            n := At(cAttr, s)
            cFont := SubStr(cFont, 1, n - 1)
         Else
            cAttr := "normal"
         EndIf

         If (n := At(".", cFont)) > 0
            nPoint := Val(SubStr(cFont, 1, n - 1))
            cFont := SubStr(cFont, n + 1)
         Else
            nPoint := 0
         EndIf

         cFace := AllTrim(cFont)

         HB_SYMBOL_UNUSED(cFace)
         HB_SYMBOL_UNUSED(cAttr)
         HB_SYMBOL_UNUSED(nPoint)
      EndIf
   EndIf

   Return cOldFont

METHOD WvgWindow:setPresParam()
   Return Self

METHOD WvgWindow:currentPos()

   Local aRect := wvg_GetWindowRect(::hWnd)

   Return {aRect[1], aRect[2]}

METHOD WvgWindow:currentSize()

   Local aRect

   aRect := wvg_GetClientRect(::hWnd)

   Return {aRect[3] - aRect[1], aRect[4] - aRect[2]}

METHOD WvgWindow:getHWND()
   Return ::hWnd

METHOD WvgWindow:getModalState()
   Return Self

METHOD WvgWindow:hasInputFocus()
   Return Self

METHOD WvgWindow:enter(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_enter)
      Eval(::sl_enter, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_enter := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:leave(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_leave)
      Eval(::sl_leave, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_leave := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:lbClick(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_lbClick)
      Eval(::sl_lbClick, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_lbClick := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:lbDblClick(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_lbDblClick)
      Eval(::sl_lbDblClick, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_lbDblClick := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:lbDown(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_lbDown)
      Eval(::sl_lbDown, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_lbDown := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:lbUp(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_lbUp)
      Eval(::sl_lbUp, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_lbUp := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:mbClick(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_mbClick)
      Eval(::sl_mbClick, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_mbClick := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:mbDblClick(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_mbDblClick)
      Eval(::sl_mbDblClick, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_mbDblClick := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:mbDown(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_mbDown)
      Eval(::sl_mbDown, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_mbDown := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:mbUp(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_mbUp)
      Eval(::sl_mbUp, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_mbUp := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:motion(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_motion)
      Eval(::sl_motion, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_motion := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:rbClick(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_rbClick)
      Eval(::sl_rbClick, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_rbClick := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:rbDblClick(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_rbDblClick)
      Eval(::sl_rbDblClick, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_rbDblClick := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:rbDown(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_rbDown)
      Eval(::sl_rbDown, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_rbDown := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:rbUp(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_rbUp)
      Eval(::sl_rbUp, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_rbUp := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:wheel(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_wheel)
      Eval(::sl_wheel, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_wheel := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:close(xParam)

   If ::objType == objTypeCrt
      If xParam == Nil .And. hb_IsBlock(::sl_close)
         Eval(::sl_close, , , Self)
         Return Self
      EndIf

      If hb_IsBlock(xParam) .Or. xParam == Nil
         ::sl_close := xParam
         Return Nil
      EndIf
   EndIf

   Return Self

METHOD WvgWindow:helpRequest(xParam)

   If xParam == Nil .And. hb_IsBlock(::sl_helpRequest)
      Eval(::sl_helpRequest, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_helpRequest := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:keyboard(xParam)

   If hb_IsNumeric(xParam) .And. hb_IsBlock(::sl_keyboard)
      Eval(::sl_keyboard, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_keyboard := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:killDisplayFocus(xParam)

   If ::objType == objTypeCrt
      If xParam == Nil .And. hb_IsBlock(::sl_killDisplayFocus)
         Eval(::sl_killDisplayFocus, , , Self)
         Return Self
      EndIf

      If hb_IsBlock(xParam) .Or. xParam == Nil
         ::sl_killDisplayFocus := xParam
         Return Nil
      EndIf
   EndIf

   Return Self

METHOD WvgWindow:killInputFocus(xParam)

   If xParam == Nil .And. hb_IsBlock(::sl_killInputFocus)
      Eval(::sl_killInputFocus, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_killInputFocus := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:move(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_move)
      Eval(::sl_move, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_move := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:paint(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_paint)
      Eval(::sl_paint, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_paint := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:quit(xParam, xParam1)

   If hb_IsNumeric(xParam) .And. hb_IsBlock(::sl_quit)
      Eval(::sl_quit, xParam, xParam1, Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_quit := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:resize(xParam, xParam1)

   If hb_IsArray(xParam) .And. hb_IsArray(xParam1) .And. hb_IsBlock(::sl_resize)
      Eval(::sl_resize, xParam, xParam1, Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) // .Or. xParam == Nil
      ::sl_resize := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:setDisplayFocus(xParam)

   If ::objType == objTypeCrt
      If xParam == Nil .And. hb_IsBlock(::setDisplayFocus)
         Eval(::setDisplayFocus, , , Self)
         Return Self
      EndIf

      If hb_IsBlock(xParam) .Or. xParam == Nil
         ::setDisplayFocus := xParam
         Return Nil
      EndIf
   EndIf

   Return Self

METHOD WvgWindow:setInputFocus(xParam)

   If xParam == Nil .And. hb_IsBlock(::sl_setInputFocus)
      Eval(::sl_setInputFocus, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_setInputFocus := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:dragEnter(xParam, xParam1)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_dragEnter)
      Eval(::sl_dragEnter, xParam, xParam1, Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_dragEnter := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:dragMotion(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_dragMotion)
      Eval(::sl_dragMotion, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_dragMotion := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:dragLeave(xParam)

   If xParam == Nil .And. hb_IsBlock(::sl_dragLeave)
      Eval(::sl_dragLeave, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_dragLeave := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:dragDrop(xParam, xParam1)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_dragDrop)
      Eval(::sl_dragDrop, xParam, xParam1, Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_dragDrop := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgWindow:Initialize(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   __defaultNIL(@oParent    , ::oParent)
   __defaultNIL(@oOwner     , ::oOwner)
   __defaultNIL(@aPos       , ::aPos)
   __defaultNIL(@aSize      , ::aSize)
   __defaultNIL(@aPresParams, ::aPresParams)
   __defaultNIL(@lVisible   , ::visible)

   ::oParent := oParent
   ::oOwner := oOwner
   ::aPos := aPos
   ::aSize := aSize
   ::aPresParams := aPresParams
   ::visible := lVisible

   Return Self

METHOD WvgWindow:setFocus()

   wvg_SetFocus(::hWnd)

   Return Self

METHOD WvgWindow:sendMessage(nMessage, nlParam, nwParam)
   Return wvg_SendMessage(::hWnd, nMessage, nlParam, nwParam)

METHOD WvgWindow:findObjectByHandle(hWnd)

   Local nObj

   If Len(::aChildren) > 0
      If (nObj := AScan(::aChildren, {|o|o:hWnd == hWnd})) > 0
         Return ::aChildren[nObj]
      EndIf
   EndIf

   Return Nil

METHOD WvgWindow:getPosAndSize(aPs, aSz)

   Local nX
   Local nY
   Local nW
   Local nH
   Local aPos
   Local aSize
   Local aFontInfo

   __defaultNIL(@aPs, AClone(::aPos))
   __defaultNIL(@aSz, AClone(::aSize))

   aPos := AClone(aPs)
   aSize := AClone(aSz)

   If ::isParentCrt()
      If hb_IsBlock(aPos[1])
         aPos[1] := Eval(aPos[1])
      EndIf
      If hb_IsBlock(aPos[2])
         aPos[2] := Eval(aPos[2])
      EndIf
      If hb_IsBlock(aSize[1])
         aSize[1] := Eval(aSize[1])
      EndIf
      If hb_IsBlock(aSize[2])
         aSize[2] := Eval(aSize[2])
      EndIf

      If aPos[1] < 0 .Or. aPos[2] < 0 .Or. aSize[1] < 0 .Or. aSize[2] < 0
         aFontInfo := wvt_GetFontInfo()

         nX := aPos[2]
         If nX < 0
            nX := Int(Abs(aPos[2]) * aFontInfo[7])
         EndIf
         nY := aPos[1]
         If nY < 0
            nY := Int(Abs(aPos[1]) * aFontInfo[6])
         EndIf
         nW := aSize[2]
         If nW < 0
            nW := Int(Abs(aSize[2]) * aFontInfo[7])
         EndIf
         nH := aSize[1]
         If nH < 0
            nH := Int(Abs(aSize[1]) * aFontInfo[6])
         EndIf
         Return {nX, nY, nW, nH}
      EndIf
   EndIf

   Return {aPos[1], aPos[2], aSize[1], aSize[2]}

METHOD WvgWindow:toolTipText(cText)

   If hb_IsString(cText)
      ::s_toolTipText := cText
      If wvg_IsWindow(::hWndTT)
         wvg_SetToolTipText(::hWnd, ::hWndTT, ::s_toolTipText)
      EndIf
   EndIf

   Return ::s_toolTipText

METHOD WvgWindow:createControl()

   Local hWnd
   Local aPosSz

   ::nID := ::oParent:GetControlId()

   aPosSz := ::getPosAndSize(::aPos, ::aSize)

   hWnd := wvg_CreateWindowEx( ;
      ::exStyle, ;
      ::className(), ;
      "", ;                              // window name
      ::style, ;
      aPosSz[1], aPosSz[2], ;
      aPosSz[3], aPosSz[4], ;
      ::oParent:hWnd, ;
      ::nID, ;                           // hMenu
      Nil, ;                             // hInstance
      Nil)                              // lParam

   If wvg_IsWindow(hWnd)
      ::hWnd := hWnd
      ::pWnd := win_N2P(hWnd)
      ::sendMessage(WM_SETFONT, wvg_GetStockObject(DEFAULT_GUI_FONT), 1)
      ::hWndTT := wvg_CreateToolTipWindow(::hWnd)
   EndIf

   Return Self
