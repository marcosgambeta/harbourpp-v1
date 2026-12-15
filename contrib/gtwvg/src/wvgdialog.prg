//
// Xbase++ Compatible xbpDialog Class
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

CREATE CLASS WvgDialog INHERIT WvgWindow

   VAR oMenu
   VAR aRect
   VAR drawingArea
   VAR tasklist INIT True

   METHOD new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD destroy()
   METHOD setFrameState(nState)
   METHOD getFrameState()
   METHOD menuBar()

   METHOD showModal() INLINE Nil
   METHOD setTitle(cTitle) INLINE ::title := cTitle, hb_gtInfo(HB_GTI_WINTITLE, cTitle)
   METHOD getTitle() INLINE hb_gtInfo(HB_GTI_WINTITLE)
   METHOD calcClientRect() INLINE ::aRect := wvg_GetClientRect(::hWnd), {0, 0, ::aRect[3], ::aRect[4]}
   METHOD calcFrameRect() INLINE ::aRect := wvg_GetWindowRect(::hWnd), {::aRect[1], ::aRect[2], ::aRect[3] - ::aRect[1], ::aRect[4] - ::aRect[2]}

ENDCLASS

METHOD WvgDialog:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::WvgWindow:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::className := "WVGDIALOG"
   ::resizeMode := 0
   ::mouseMode := 0
   ::objType := objTypeDialog

   ::style := WS_THICKFRAME + WS_OVERLAPPED + WS_CAPTION + WS_SYSMENU + WS_MINIMIZEBOX + WS_MAXIMIZEBOX

   Return Self

METHOD WvgDialog:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   Local oW

   ::WvgWindow:create(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   If ::lModal
      ::pGT := hb_gtCreate("WGU")
      ::pGTp := hb_gtSelect(::pGT)
   Else
      hb_gtReload("WGU")
      ::pGT := hb_gtSelect()
   EndIf

   hb_gtInfo(HB_GTI_PRESPARAMS, {::exStyle, ::style, ::aPos[1], ::aPos[2], ::aSize[1], ::aSize[2], ::pGTp, False, False, HB_WNDTYPE_DIALOG})

   If ::visible
      hb_gtInfo(HB_GTI_SPEC, HB_GTS_SHOWWINDOW, SW_NORMAL)
   Else
      hb_gtInfo(HB_GTI_SPEC, HB_GTS_SHOWWINDOW, SW_HIDE)
   EndIf

   ::hWnd := hb_gtInfo(HB_GTI_SPEC, HB_GTS_WINDOWHANDLE)

   hb_gtInfo(HB_GTI_RESIZABLE, ::resizable)
   hb_gtInfo(HB_GTI_CLOSABLE, ::closable)
   hb_gtInfo(HB_GTI_WINTITLE, ::title)

   If !Empty(::icon)
      If hb_IsNumeric(::icon)
         hb_gtInfo(HB_GTI_ICONRES, ::icon)

      ElseIf hb_IsString(::icon)
         hb_gtInfo(HB_GTI_ICONFILE, ::icon)

      EndIf
   EndIf

   If ::lModal
      hb_gtInfo(HB_GTI_DISABLE, ::pGTp)
   EndIf

   If ::visible
      ::lHasInputFocus := True
   EndIf

   oW := WvgDrawingArea():new(Self):create(, , {0, 0}, Self:currentSize(), , False)
   If !Empty(oW:hWnd)
      ::drawingArea := oW
   Else
      ::drawingArea := Self
   EndIf

   hb_gtInfo(HB_GTI_NOTIFIERBLOCK, {|nEvent, ...|::notifier(nEvent, ...)})

   Return Self

METHOD WvgDialog:configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::WvgWindow:configure(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   Return Self

METHOD WvgDialog:destroy()

   If hb_IsObject(::oMenu)
      ::oMenu:destroy()
   EndIf

   If Len(::aChildren) > 0
      AEval(::aChildren, {|o|o:destroy()})
   EndIf

   If !Empty(::hBrushBG)
      wvg_DeleteObject(::hBrushBG)
   EndIf

   ::pGT := Nil
   ::pGTp := Nil

   Return Self

METHOD WvgDialog:setFrameState(nState)

   Local lSuccess := False

   Switch nState

   Case WVGDLG_FRAMESTAT_MINIMIZED
      Return ::sendMessage(WM_SYSCOMMAND, SC_MINIMIZE, 0) != 0

   Case WVGDLG_FRAMESTAT_MAXIMIZED
      Return ::sendMessage(WM_SYSCOMMAND, SC_MAXIMIZE, 0) != 0

   Case WVGDLG_FRAMESTAT_NORMALIZED
      Return ::sendMessage(WM_SYSCOMMAND, SC_RESTORE, 0) != 0

   EndSwitch

   Return lSuccess

METHOD WvgDialog:getFrameState()

   If wvg_IsIconic(::hWnd)
      Return WVGDLG_FRAMESTAT_MINIMIZED
   EndIf
   If wvg_IsZoomed(::hWnd)
      Return WVGDLG_FRAMESTAT_MAXIMIZED
   EndIf

   Return WVGDLG_FRAMESTAT_NORMALIZED

METHOD WvgDialog:menuBar()

   If !hb_IsObject(::oMenu)
      ::oMenu := WvgMenuBar():New(Self):create()
   EndIf

   Return ::oMenu
