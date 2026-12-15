//
// Xbase++ Compatible xbpCrt Class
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
//

#include <hbclass.ch>
#include <inkey.ch>
#include <hbgtinfo.ch>

#include "hbgtwvg.ch"
#include "wvtwin.ch"
#include "wvgparts.ch"

CREATE CLASS WvgCrt INHERIT WvgWindow, WvgPartHandler

   VAR oMenu

   // Configuration
   VAR alwaysOnTop INIT False        // Determines whether the dialog can be covered by other windows
   VAR border INIT 0          // Border type for the XbpCrt window
   VAR clipChildren INIT False
   VAR closable INIT True
   VAR fontHeight INIT 16
   VAR fontWidth INIT 10
   VAR fontName INIT "Courier New"
   VAR gridMove INIT False
   VAR icon INIT 0
   VAR minMax INIT True
   VAR sysMenu INIT True
   VAR taskList INIT True
   VAR title INIT " "
   VAR titleBar INIT True
   VAR visible INIT True

   VAR autoFocus INIT True
   VAR autoMark INIT True
   VAR dropFont INIT True
   VAR dropZone INIT False
   VAR helpLink
   VAR maxCol INIT 79
   VAR maxRow INIT 24
   VAR mouseMode INIT 1          // Determines whether mouse coordinates are given as graphics or text coordinates.
   VAR modalResult                                           // Specifies the result of a modal dialog.
   VAR aSyncFlush INIT False        // Determines the display behavior of text-mode output.
   VAR tooltipText INIT ""
   VAR useShortCuts INIT False        // Enables shortcut keys for the system menu
   VAR xSize INIT 640 READONLY
   VAR ySize INIT 400 READONLY

   // GUI Specifics
   VAR animate INIT False
   VAR clipParent INIT False
   VAR clipSiblings INIT True
   VAR group INIT 0          // XBP_NO_GROUP
   VAR sizeRedraw INIT False
   VAR tabStop INIT False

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

   VAR sl_close
   VAR sl_helpRequest
   VAR sl_keyboard
   VAR sl_killDisplayFocus                    // only for CRT
   VAR sl_killInputFocus
   VAR sl_move
   VAR sl_paint                               // only for GUI dialogs
   VAR sl_quit
   VAR sl_resize
   VAR sl_setDisplayFocus                     // only for CRT
   VAR sl_setInputFocus
   VAR sl_dragEnter
   VAR sl_dragMotion
   VAR sl_dragLeave
   VAR sl_dragDrop

   // Harbour implementation
   VAR resizable INIT True
   VAR resizeMode INIT HB_GTI_RESIZEMODE_FONT
   VAR style INIT (WS_OVERLAPPED + WS_CAPTION + WS_SYSMENU + WS_SIZEBOX + WS_MINIMIZEBOX + WS_MAXIMIZEBOX)
   VAR exStyle INIT 0
   VAR lModal INIT False
   VAR pGTp
   VAR pGT
   VAR objType INIT objTypeCrt
   VAR ClassName INIT "WVGCRT"
   VAR drawingArea
   VAR hWnd
   VAR aPos INIT {0, 0}
   VAR aSize INIT {24, 79}
   VAR aPresParams INIT {}
   VAR lHasInputFocus INIT False
   VAR nFrameState INIT 0  // normal

   VAR isGT INIT False

   METHOD setTitle(cTitle) INLINE ::title := cTitle, hb_gtInfo(HB_GTI_WINTITLE, cTitle)
   METHOD getTitle() INLINE hb_gtInfo(HB_GTI_WINTITLE)
   METHOD showWindow() INLINE ::show()
   METHOD refresh() INLINE ::invalidateRect()
   METHOD refreshEx()

   // Life cycle
   METHOD new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD destroy()

   // Methods
   METHOD currentPos()
   METHOD currentSize()
   METHOD captureMouse()
   METHOD disable()
   METHOD enable()
   METHOD getFrameState()
   METHOD getHWND()
   METHOD getModalState()
   METHOD hasInputFocus()
   METHOD hide()
   METHOD invalidateRect(nTop, nLeft, nBottom, nRight)
   METHOD isEnabled()
   METHOD isVisible()
   METHOD lockPS()
   METHOD lockUpdate()
   METHOD menuBar()
   METHOD setColorBG()
   METHOD setColorFG()
   METHOD setFont()
   METHOD setFontCompoundName()
   METHOD setFrameState(nState)
   METHOD setPresParam()
   METHOD setModalState()
   METHOD setPointer()
   METHOD setTrackPointer()
   METHOD setPos()
   METHOD setPosAndSize()
   METHOD setSize(aSize, lPaint)
   METHOD showModal()
   METHOD show()
   METHOD toBack()
   METHOD toFront()
   METHOD unlockPS()
   METHOD winDevice()

   // MESSAGES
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
   METHOD resize(xParam) SETGET
   METHOD setDisplayFocus(xParam) SETGET
   METHOD setInputFocus(xParam) SETGET
   METHOD dragEnter(xParam, xParam1) SETGET
   METHOD dragMotion(xParam) SETGET
   METHOD dragLeave(xParam) SETGET
   METHOD dragDrop(xParam, xParam1) SETGET

ENDCLASS

METHOD WvgCrt:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::WvgWindow:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   If hb_IsArray(aPos)
      ::aPos := aPos
   EndIf
   If hb_IsArray(aSize)
      ::aSize := aSize
   EndIf
   If hb_IsArray(aPresParams)
      ::aPresParams := aPresParams
   EndIf
   If hb_IsLogical(lVisible)
      ::visible := lVisible
   EndIf

   // Drawing Area of oCrt will point to itself
   ::drawingArea := Self

   Return Self

METHOD WvgCrt:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   Local lRowCol := True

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

   ::maxRow := ::aSize[1]
   ::maxCol := ::aSize[2]

   ::WvgWindow:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   If ::lModal
      ::pGT := hb_gtCreate("WVG")
      ::pGTp := hb_gtSelect(::pGT)
   Else
      hb_gtReload("WVG")
      ::pGT := hb_gtSelect()
   EndIf

   hb_gtInfo(HB_GTI_NOTIFIERBLOCKGUI, {|nEvent, ...|::notifier(nEvent, ...)})
   hb_gtInfo(HB_GTI_NOTIFIERBLOCK, {|nEvent, ...|::notifierBlock(nEvent, ...)})

   If ::lModal
      ::style := WS_POPUP + WS_CAPTION + WS_SYSMENU
      If ::resizable
         ::style += WS_MINIMIZEBOX + WS_MAXIMIZEBOX + WS_THICKFRAME
      EndIf
   EndIf

   hb_gtInfo(HB_GTI_RESIZABLE, ::resizable)
   hb_gtInfo(HB_GTI_PRESPARAMS, {::exStyle, ::style, ::aPos[1], ::aPos[2], ::maxRow + 1, ::maxCol + 1, ::pGTp, False, lRowCol, HB_WNDTYPE_CRT})
   hb_gtInfo(HB_GTI_SETFONT, {::fontName, ::fontHeight, ::fontWidth})

   If hb_IsNumeric(::icon)
      hb_gtInfo(HB_GTI_ICONRES, ::icon)
   ElseIf ".ico" $ Lower(::icon)
      hb_gtInfo(HB_GTI_ICONFILE, ::icon)
   Else
      hb_gtInfo(HB_GTI_ICONRES, ::icon)
   EndIf

   // CreateWindow() be forced to execute
   CLS
   ::hWnd := hb_gtInfo(HB_GTI_SPEC, HB_GTS_WINDOWHANDLE)
   ::setFocus()

   hb_gtInfo(HB_GTI_CLOSABLE, ::closable)
   hb_gtInfo(HB_GTI_WINTITLE, ::title)
   hb_gtInfo(HB_GTI_RESIZEMODE, IIf(::resizeMode == HB_GTI_RESIZEMODE_ROWS, HB_GTI_RESIZEMODE_ROWS, HB_GTI_RESIZEMODE_FONT))

   If ::lModal
      hb_gtInfo(HB_GTI_DISABLE, ::pGTp)
   EndIf

   If ::visible
      hb_gtInfo(HB_GTI_SPEC, HB_GTS_SHOWWINDOW, SW_NORMAL)
      ::lHasInputFocus := True
   EndIf

   Return Self

METHOD WvgCrt:configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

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

METHOD WvgCrt:destroy()

   If hb_IsObject(::oMenu)
      ::oMenu:destroy()
   EndIf

   If Len(::aChildren) > 0
      AEval(::aChildren, {|o|o:destroy()})
      ::aChildren := {}
   EndIf

   If !::isGT
      If ::lModal
         hb_gtInfo(HB_GTI_ENABLE, ::pGTp)
         hb_gtSelect(::pGTp)
         hb_gtInfo(HB_GTI_SETFOCUS, ::pGTp)
      EndIf
      ::pGT := Nil
      ::pGTp := Nil
   EndIf

   ::WvgWindow:destroy()

   Return Self

METHOD WvgCrt:currentPos()
   Return Self

METHOD WvgCrt:currentSize()
   Return {hb_gtInfo(HB_GTI_SCREENWIDTH), hb_gtInfo(HB_GTI_SCREENHEIGHT)}

METHOD WvgCrt:captureMouse()
   Return Self

METHOD WvgCrt:disable()

   hb_gtInfo(HB_GTI_DISABLE, ::pGT)

   Return Self

METHOD WvgCrt:enable()

   hb_gtInfo(HB_GTI_ENABLE, ::pGT)

   Return Self

METHOD WvgCrt:getFrameState()

   If wvg_IsIconic(::hWnd)
      Return WVGDLG_FRAMESTAT_MINIMIZED
   EndIf
   If wvg_IsZoomed(::hWnd)
      Return WVGDLG_FRAMESTAT_MAXIMIZED
   EndIf

   Return WVGDLG_FRAMESTAT_NORMALIZED

METHOD WvgCrt:getHWND()
   Return ::hWnd

METHOD WvgCrt:getModalState()
   Return Self

METHOD WvgCrt:hasInputFocus()
   Return ::lHasInputFocus

METHOD WvgCrt:hide()

   hb_gtInfo(HB_GTI_SPEC, HB_GTS_SHOWWINDOW, HB_GTS_SW_HIDE)

   Return Self

METHOD WvgCrt:refreshEx()
   wvg_InvalidateRect(::hWnd)
   Return Self

METHOD WvgCrt:invalidateRect(nTop, nLeft, nBottom, nRight)

   __defaultNIL(@nTop, 0)
   __defaultNIL(@nLeft, 0)
   __defaultNIL(@nBottom, MaxRow())
   __defaultNIL(@nRight, MaxCol())

   wvt_InvalidateRect(nTop, nLeft, nBottom, nRight)

   Return Self

METHOD WvgCrt:isEnabled()
   Return Self

METHOD WvgCrt:isVisible()
   Return Self

METHOD WvgCrt:lockPS()
   Return Self

METHOD WvgCrt:lockUpdate()
   Return Self

METHOD WvgCrt:menuBar()

   If !hb_IsObject(::oMenu)
      ::oMenu := WvgMenuBar():New(Self):create()
   EndIf

   Return ::oMenu

METHOD WvgCrt:setColorBG()
   Return Self

METHOD WvgCrt:setColorFG()
   Return Self

METHOD WvgCrt:setFont()
   Return Self

METHOD WvgCrt:setFontCompoundName()
   Return ""

METHOD WvgCrt:setFrameState(nState)

   Local lSuccess := False

   Switch nState

   Case WVGDLG_FRAMESTAT_MINIMIZED
      lSuccess := ::sendMessage(WM_SYSCOMMAND, SC_MINIMIZE, 0)
      Exit

   Case WVGDLG_FRAMESTAT_MAXIMIZED
      lSuccess := ::sendMessage(WM_SYSCOMMAND, SC_MAXIMIZE, 0)
      Exit

   Case WVGDLG_FRAMESTAT_NORMALIZED
      lSuccess := ::sendMessage(WM_SYSCOMMAND, SC_RESTORE, 0)

   EndSwitch

   Return lSuccess

METHOD WvgCrt:setModalState()
   Return Self

METHOD WvgCrt:setPointer()
   Return Self

METHOD WvgCrt:setTrackPointer()
   Return Self

METHOD WvgCrt:setPos()
   Return Self

METHOD WvgCrt:setPosAndSize()
   Return Self

METHOD WvgCrt:setPresParam()
   Return Self

METHOD WvgCrt:setSize(aSize, lPaint)

   If hb_IsArray(aSize)
      __defaultNIL(@lPaint, True)

      hb_gtInfo(HB_GTI_SCREENHEIGHT, aSize[1])
      hb_gtInfo(HB_GTI_SCREENWIDTH, aSize[2])
   EndIf

   Return Self

METHOD WvgCrt:show()

   hb_gtInfo(HB_GTI_SPEC, HB_GTS_SHOWWINDOW, SW_NORMAL)
   ::lHasInputFocus := True

   Return Self

METHOD WvgCrt:showModal()
   Return Self

METHOD WvgCrt:toBack()
   Return Self

METHOD WvgCrt:toFront()
   Return wvg_SetWindowPosToTop(::hWnd)

METHOD WvgCrt:unlockPS()
   Return Self

METHOD WvgCrt:winDevice()
   Return Self

METHOD WvgCrt:enter(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_enter)
      Eval(::sl_enter, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_enter := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:leave(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_leave)
      Eval(::sl_leave, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_leave := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:lbClick(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_lbClick)
      Eval(::sl_lbClick, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_lbClick := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:lbDblClick(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_lbDblClick)
      Eval(::sl_lbDblClick, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_lbDblClick := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:lbDown(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_lbDown)
      Eval(::sl_lbDown, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_lbDown := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:lbUp(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_lbUp)
      Eval(::sl_lbUp, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_lbUp := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:mbClick(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_mbClick)
      Eval(::sl_mbClick, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_mbClick := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:mbDblClick(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_mbDblClick)
      Eval(::sl_mbDblClick, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_mbDblClick := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:mbDown(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_mbDown)
      Eval(::sl_mbDown, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_mbDown := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:mbUp(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_mbUp)
      Eval(::sl_mbUp, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_mbUp := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:motion(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_motion)
      Eval(::sl_motion, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_motion := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:rbClick(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_rbClick)
      Eval(::sl_rbClick, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_rbClick := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:rbDblClick(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_rbDblClick)
      Eval(::sl_rbDblClick, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_rbDblClick := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:rbDown(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_rbDown)
      Eval(::sl_rbDown, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_rbDown := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:rbUp(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_rbUp)
      Eval(::sl_rbUp, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_rbUp := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:wheel(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_wheel)
      Eval(::sl_wheel, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_wheel := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:close(xParam)

   If xParam == Nil .And. hb_IsBlock(::sl_close)
      Eval(::sl_close, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_close := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:helpRequest(xParam)

   If xParam == Nil .And. hb_IsBlock(::sl_helpRequest)
      Eval(::sl_helpRequest, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_helpRequest := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:keyboard(xParam)

   If hb_IsNumeric(xParam) .And. hb_IsBlock(::sl_keyboard)
      Eval(::sl_keyboard, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_keyboard := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:killDisplayFocus(xParam)

   If xParam == Nil .And. hb_IsBlock(::sl_killDisplayFocus)
      Eval(::sl_killDisplayFocus, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_killDisplayFocus := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:killInputFocus(xParam)

   If xParam == Nil .And. hb_IsBlock(::sl_killInputFocus)
      Eval(::sl_killInputFocus, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_killInputFocus := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:move(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_move)
      Eval(::sl_move, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_move := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:paint(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_paint)
      Eval(::sl_paint, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_paint := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:quit(xParam, xParam1)

   If hb_IsNumeric(xParam) .And. hb_IsBlock(::sl_quit)
      Eval(::sl_quit, xParam, xParam1, Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_quit := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:resize(xParam)

   If hb_IsBlock(xParam) // .Or. xParam == Nil
      ::sl_resize := xParam
      Return Nil
   EndIf
   If Empty(xParam)
      ::sendMessage(WM_SIZE, 0, 0)
   EndIf

   Return Self

METHOD WvgCrt:setDisplayFocus(xParam)

   If xParam == Nil .And. hb_IsBlock(::setDisplayFocus)
      Eval(::setDisplayFocus, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::setDisplayFocus := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:setInputFocus(xParam)

   If xParam == Nil .And. hb_IsBlock(::sl_setInputFocus)
      Eval(::sl_setInputFocus, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_setInputFocus := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:dragEnter(xParam, xParam1)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_dragEnter)
      Eval(::sl_dragEnter, xParam, xParam1, Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_dragEnter := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:dragMotion(xParam)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_dragMotion)
      Eval(::sl_dragMotion, xParam, , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_dragMotion := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:dragLeave(xParam)

   If xParam == Nil .And. hb_IsBlock(::sl_dragLeave)
      Eval(::sl_dragLeave, , , Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_dragLeave := xParam
      Return Nil
   EndIf

   Return Self

METHOD WvgCrt:dragDrop(xParam, xParam1)

   If hb_IsArray(xParam) .And. hb_IsBlock(::sl_dragDrop)
      Eval(::sl_dragDrop, xParam, xParam1, Self)
      Return Self
   EndIf

   If hb_IsBlock(xParam) .Or. xParam == Nil
      ::sl_dragDrop := xParam
      Return Nil
   EndIf

   Return Self
