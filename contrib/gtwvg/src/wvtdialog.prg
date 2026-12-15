//
// Wvt*Classes
//
// Copyright 2007-2012 Pritpal Bedi <bedipritpal@hotmail.com>
// Based On:
// Video subsystem for Windows using GUI windows instead of Console
//     Copyright 2003 Peter Rees <peter@rees.co.nz>
//                    Rees Software and Systems Ltd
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

#include <hbclass.ch>
#include <hbgtinfo.ch>
#include <inkey.ch>
#include <setcurs.ch>

#include "wvtwin.ch"

#define K_LBUTTONPRESSED        1021
#define K_RBUTTONPRESSED        1022
#define K_MBUTTONPRESSED        1023

#define K_SBLINEUP              1051
#define K_SBLINEDOWN            1052
#define K_SBPAGEUP              1053
#define K_SBPAGEDOWN            1054

#define K_SBLINELEFT            1055
#define K_SBLINERIGHT           1056
#define K_SBPAGELEFT            1057
#define K_SBPAGERIGHT           1058

#define K_SBTHUMBTRACKVERT      1059
#define K_SBTHUMBTRACKHORZ      1060

#define OBJ_CHILD_OBJ             1
#define OBJ_CHILD_EVENTS          2
#define OBJ_CHILD_DATABLOCK       3
#define OBJ_CHILD_REFRESHBLOCK    4

CREATE CLASS WvtDialog

   // To hold previous settings
   VAR nOldRows
   VAR nOldCols
   VAR aOldFont
   VAR cOldTitle
   VAR cOldColor
   VAR nOldCursor
   VAR aPalette
   VAR cScreen
   VAR aWvtScreen
   VAR aOldPnt
   VAR oldTooltipActive
   VAR oldTooltipWidth
   VAR oldTooltipBkColor
   VAR oldTooltipTextColor
   VAR oldMenuHandle
   VAR oldMenuBlock
   VAR lGui

   // Dialog parameters
   VAR nRows
   VAR nCols
   VAR cFont
   VAR nFontHeight
   VAR nFontWidth
   VAR nFontBold
   VAR nFontQuality
   VAR cTitle
   VAR cColor

   // Objects handling
   VAR aObjects INIT {}
   VAR oCurObj
   VAR oLastObj
   VAR oObjOver
   VAR oLastOver
   VAR nCurObj INIT 1
   VAR nLastObj INIT 0
   VAR nObjOver INIT 0
   VAR nLastOver INIT -1
   VAR nUseObj
   VAR oMenu
   VAR aDialogKeys INIT {}
   VAR cDialogID INIT ""

   // Tooltip Management
   VAR nTooltipWidth
   VAR nTooltipBkColor
   VAR nTooltipTextColor

   // Miscellaneous
   VAR ClassName INIT "WVTDIALOG"
   VAR cPaintBlockID
   VAR nPaintID INIT 1
   VAR nObjID INIT 5000
   VAR nKey
   VAR hFonts INIT {}
   VAR lEventHandled
   VAR lTabStops INIT False
   VAR bOnCreate

   ACCESS nObjects INLINE Len(::aObjects)

   METHOD New(nRows, nCols, cTitle, cFont, nFontHeight, nFontWidth, nFontBold, nFontQuality)
   METHOD create()
   METHOD Destroy()
   METHOD Event()
   METHOD Execute()
   METHOD Inkey()
   METHOD MouseOver()
   METHOD Update()
   METHOD CreateObjects()
   METHOD Eval(bBlock, p1, p2, p3, p4, p5)
   METHOD ActivateMenu()

   METHOD AddObject(oObject) INLINE AAdd(::aObjects, oObject)
   METHOD MaxRow() INLINE ::nRows - 1
   METHOD MaxCol() INLINE ::nCols - 1
   METHOD OnTimer() INLINE AEval(::aObjects, {|o|o:OnTimer()})

ENDCLASS

METHOD WvtDialog:New(nRows, nCols, cTitle, cFont, nFontHeight, nFontWidth, nFontBold, nFontQuality)

   Local fnt_ := wvt_GetFontInfo()

   __defaultNIL(@nRows        , 25)
   __defaultNIL(@nCols        , 80)
   __defaultNIL(@cTitle       , wvt_GetTitle())
   __defaultNIL(@cFont        , fnt_[1])
   __defaultNIL(@nFontHeight  , fnt_[2])
   __defaultNIL(@nFontWidth   , fnt_[3])
   __defaultNIL(@nFontBold    , fnt_[4])
   __defaultNIL(@nFontQuality , fnt_[5])

   If Empty(cFont)
      cFont := fnt_[1]
   EndIf
   If Empty(nFontHeight)
      nFontHeight := fnt_[2]
   EndIf
   If Empty(nFontWidth)
      nFontWidth := fnt_[3]
   EndIf

   ::nOldRows := MaxRow() + 1
   ::nOldCols := MaxCol() + 1
   ::aOldFont := wvt_GetFontInfo()
   ::cOldTitle := wvt_GetTitle()
   ::cOldColor := SetColor()
   ::nOldCursor := SetCursor()
   ::aPalette := wvt_GetPalette()

   ::oldMenuHandle := wvt_GetMenu()
   ::oldMenuBlock := SetKey(wvt_SetMenuKeyEvent())

   ::oldTooltipWidth := wvt_GetToolTipWidth()
   ::oldTooltipBkColor := wvt_GetToolTipBkColor()
   ::oldTooltipTextColor := wvt_GetToolTipTextColor()

   ::nRows := nRows
   ::nCols := nCols
   ::cTitle := cTitle
   ::cFont := cFont
   ::nFontHeight := nFontHeight
   ::nFontWidth := nFontWidth
   ::nFontBold := nFontBold
   ::nFontQuality := nFontQuality

   ::cPaintBlockID := StrZero(hb_Random(99999998), 8)
   ::nObjOver := 0
   ::nKey := 0
   ::cColor := "N/W"
   ::nUseObj := 0
   ::lGui := wvt_SetGUI(False)

   Return Self

METHOD WvtDialog:Create()

   Local aPalette
   Local i
   Local j

   ::oldToolTipActive := wvt_SetToolTipActive(True)
   If ::nTooltipWidth != Nil
      wvt_SetToolTipWidth(::nTooltipWidth)
   EndIf
   If ::nTooltipBkColor != Nil
      wvt_SetToolTipBkColor(::nTooltipBkColor)
   EndIf
   If ::nTooltipTextColor != Nil
      wvt_SetToolTipTextColor(::nTooltipTextColor)
   EndIf

   aPalette := wvt_GetPalette()
   aPalette[9] := RGB(175, 175, 175)
   wvt_SetPalette(aPalette)

   ::cScreen := SaveScreen(0, 0, MaxRow(), MaxCol())
   ::aWvtScreen := wvt_SaveScreen(0, 0, MaxRow(), MaxCol())
   ::aOldPnt := WvtSetPaint({})

   SetMode(::nRows, ::nCols)
   Do While True
      If wvt_SetFont(::cFont, ::nFontHeight, ::nFontWidth, ::nFontBold, ::nFontQuality)
         Exit
      EndIf
      ::nFontHeight--
   EndDo
#if 0
   wvt_SetFont(::cFont, ::nFontHeight, ::nFontWidth, ::nFontBold, ::nFontQuality)
#endif
   SetMode(::nRows, ::nCols)

   wvt_SetTitle(::cTitle)

   SetColor(::cColor)
   CLS
   ::Eval(::bOnCreate)

   ::CreateObjects()

   If Len(::aObjects) > 0
      ::oCurObj := ::aObjects[1]
   EndIf

   For i := 1 To Len(::aObjects)
      If !Empty(::aObjects[i]:aPaint)
         For j := 1 To Len(::aObjects[i]:aPaint)
            wvg_SetPaint(::cPaintBlockID, ::nPaintID++, ::aObjects[i]:aPaint[j][1], ::aObjects[i]:aPaint[j][2])
         Next
      EndIf
   Next
   WvtSetPaint(wvg_GetPaint(::cPaintBlockID))

   If AScan(::aObjects, {|o|o:lTabStop}) > 0
      ::lTabStops := True
   EndIf

   ::Update()

   If hb_IsObject(::oMenu)
      wvt_SetMenu(::oMenu:hMenu)
      wvt_DrawMenuBar()
      SetKey(wvt_SetMenuKeyEvent(), {||::ActivateMenu(::oMenu)})
   EndIf

   Return Self

METHOD PROCEDURE WvtDialog:Destroy()

   If hb_IsObject(::oMenu)
      ::oMenu:Destroy()
   EndIf

   AEval(::aObjects, {|o|o:destroy()})

   wvt_SetToolTip(0, 0, 0, 0, "")
   wvt_SetToolTipActive(::oldToolTipActive)
   wvt_SetToolTipWidth(::oldTooltipWidth)
   wvt_SetToolTipBkColor(::oldTooltipBkColor)
   wvt_SetToolTipTextColor(::oldTooltipTextColor)

   // Here set mode is before setting the font
   SetMode(::nOldRows, ::nOldCols)
   wvt_SetFont(::aOldFont[1], ::aOldFont[2], ::aOldFont[3], ::aOldFont[4], ::aOldFont[5])
   wvt_SetTitle(::cOldTitle)
   wvt_SetPalette(::aPalette)
   wvt_SetPointer(WVT_IDC_ARROW)
   wvt_SetMousePos(MRow(), MCol())

   SetColor(::cOldColor)
   SetCursor(::nOldCursor)

   If ::oldMenuHandle != Nil .And. ::oldMenuHandle != 0
      wvt_SetMenu(::oldMenuHandle)
   EndIf
   SetKey(wvt_SetMenuKeyEvent(), ::oldMenuBlock)
   RestScreen(0, 0, MaxRow(), MaxCol(), ::cScreen)
   wvt_RestScreen(0, 0, MaxRow(), MaxCol(), ::aWvtScreen)
   wvg_PurgePaint(::cPaintBlockID)
   WvtSetPaint(::aOldPnt)
   wvt_SetGUI(::lGui)

   Return

METHOD WvtDialog:Event()

   Local nKey

   If (nKey := Inkey(0.1, INKEY_ALL + HB_INKEY_GTEVENT)) == 0
      If wvt_IsLButtonPressed()
         nKey := K_LBUTTONPRESSED
      EndIf
   EndIf

   Return nKey

METHOD WvtDialog:Execute()

   If ::nObjects == 0
      Do While True
         If Inkey(0.1, hb_bitOr(INKEY_ALL, HB_INKEY_GTEVENT)) == K_ESC
            Exit
         EndIf
      EndDo
   Else
      Do While ::Inkey() != K_ESC
      EndDo
   EndIf

   Return ::nKey

METHOD WvtDialog:Inkey()

   Local n
   Local oObj
   Local nID
   Local i

   ::lEventHandled := False
   ::nUseObj := 0

   ::nKey := ::Event()
   ::OnTimer()

   If ::nKey != 0
      If ::nKey == K_ESC .Or. ::nKey == K_CTRL_ENTER
         Return K_ESC
      EndIf

      Switch ::nKey

      Case K_TAB
         If ::lTabStops
            Do While True
               ::nCurObj++
               If ::nCurObj > ::nObjects
                  ::nCurObj := 1
               EndIf
               If ::aObjects[::nCurObj]:lTabStop
                  Exit
               EndIf
            EndDo
         EndIf

         ::lEventHandled := True

         Exit

      Case K_SH_TAB
         If ::lTabStops
            Do While True
               ::nCurObj--
               If ::nCurObj < 1
                  ::nCurObj := ::nObjects
               EndIf
               If ::aObjects[::nCurObj]:lTabStop
                  Exit
               EndIf
            EndDo
         EndIf

         ::lEventHandled := True

         Exit

      Case K_MOUSEMOVE
      Case K_MMLEFTDOWN
         ::MouseOver()
         If ::nObjOver == 0
            wvt_SetPointer(WVT_IDC_ARROW)
         ElseIf ::oObjOver:nPointer != Nil .And. ::oObjOver:lActive
            wvt_SetPointer(::oObjOver:nPointer)
         Else
            wvt_SetPointer(WVT_IDC_ARROW)
         EndIf
         ::lEventHandled := True

      EndSwitch

      If      ::nKey == K_LBUTTONDOWN    ;
         .Or. ::nKey == K_LBUTTONUP      ;
         .Or. ::nKey == K_LDBLCLK        ;
         .Or. ::nKey == K_MMLEFTDOWN     ;
         .Or. ::nKey == K_LBUTTONPRESSED ;
         .Or. ::nKey == K_RBUTTONDOWN

         ::MouseOver()

         If ::nObjOver > 0
            If      ::aObjects[::nObjOver]:nType == DLG_OBJ_BUTTON     ;
               .Or. ::aObjects[::nObjOver]:nType == DLG_OBJ_TOOLBAR    ;
               .Or. ::aObjects[::nObjOver]:nType == DLG_OBJ_PUSHBUTTON ;
               .Or. ::aObjects[::nObjOver]:nType == DLG_OBJ_SCROLLBAR

               oObj := ::aObjects[::nObjOver]
               If oObj:oParent:className() == "WVTBROWSE"
                  nID := oObj:oParent:nID
                  If (n := AScan(::aObjects, {|o|o:nID == nID})) > 0
                     ::nCurObj := n
                  EndIf
               EndIf
            Else
               ::nCurObj := ::nObjOver
            EndIf
            ::nUseObj := ::nObjOver
         Else
            ::lEventHandled := True
         EndIf
      EndIf

      If ::nLastOver != ::nObjOver
         If ::nLastOver > 0
            ::aObjects[::nLastOver]:HoverOff()
         EndIf

         ::nLastOver := ::nObjOver

         If ::nObjOver > 0
            ::oObjOver:HoverOn()
         EndIf

         If ::nObjOver == 0
            wvt_SetToolTip(0, 0, 0, 0, "")
         ElseIf ::oObjOver:lActive
            ::oObjOver:SetTooltip()
         Else
            wvt_SetToolTip(0, 0, 0, 0, "")
         EndIf
      EndIf

      If ::nCurObj != ::nLastObj
         If ::nLastObj == 0
            ::aObjects[::nCurObj]:Hilite()
         Else
            ::aObjects[::nLastObj]:DeHilite()
            ::aObjects[::nCurObj]:Hilite()
         EndIf

         ::nLastObj := ::nCurObj
         ::oCurObj := ::aObjects[::nCurObj]
         ::oLastObj := ::aObjects[::nCurObj]

         If ::oCurObj:nType == DLG_OBJ_BROWSE
            dbSelectArea(::oCurObj:cAlias)
         EndIf

         ::Eval(::oCurObj:bOnFocus, ::oCurObj)
      EndIf

      If ::nKey == K_LBUTTONDOWN
         If ::nUseObj > 0
            If !(::lEventHandled := ::aObjects[::nUseObj]:LeftDown())
               ::lEventHandled := ::Eval(::aObjects[::nUseObj]:bOnLeftDown)
               If ::aObjects[::nUseObj]:className() == "WVTBROWSE"
                  ::lEventHandled := False
               EndIf
            EndIf
         EndIf
      EndIf

      If ::nKey == K_LBUTTONUP
         If ::nUseObj > 0
            If !(::lEventHandled := ::aObjects[::nUseObj]:LeftUp())
               ::lEventHandled := ::Eval(::aObjects[::nUseObj]:bOnLeftUp)
            EndIf
         EndIf
      EndIf

      If ::nKey == K_MMLEFTDOWN
         If ::nUseObj > 0
            If !(::lEventHandled := ::aObjects[::nUseObj]:MMLeftDown())
               ::lEventHandled := ::Eval(::aObjects[::nUseObj]:bOnMMLeftDown)
            EndIf
         EndIf
      EndIf

      If ::nKey == K_LBUTTONPRESSED
         If ::nUseObj > 0
            If !(::lEventHandled := ::aObjects[::nUseObj]:LeftPressed())
               ::lEventHandled := ::Eval(::aObjects[::nUseObj]:bOnLeftPressed)
            EndIf
         EndIf
      EndIf

      If ::nKey == K_LDBLCLK
         If ::nUseObj > 0
            ::lEventHandled := ::Eval(::aObjects[::nUseObj]:bOnSelect)
         EndIf
      EndIf

      If ::nKey == K_RBUTTONDOWN .And. ::nUseObj > 0
         ::lEventHandled := ::aObjects[::nUseObj]:ShowPopup()
      EndIf

      If !::lEventHandled
         If ::nCurObj > 0
            If !Empty(::aDialogKeys)
               If (n := AScan(::aDialogKeys, {|e_|e_[1] == ::nKey})) > 0
                  Eval(::aDialogKeys[n][2], Self, ::oCurObj)
               EndIf
            EndIf

            ::lEventHandled := ::oCurObj:HandleEvent(::nKey)

            If ::lEventHandled
               If ::oCurObj:nChildren > 0
                  For i := 1 To ::oCurObj:nChildren
                     If AScan(::oCurObj:aChildren[i][OBJ_CHILD_EVENTS], ::nKey) > 0
                        ::oCurObj:NotifyChild(i, ::nKey, ::oCurObj)
                     EndIf
                  Next
               EndIf
            EndIf
         EndIf
      EndIf

      If !::lEventHandled
         If hb_IsBlock(SetKey(::nKey))
            Eval(SetKey(::nKey))
         EndIf
      EndIf
   EndIf

   Return ::nKey

METHOD WvtDialog:MouseOver()

   Local mRow := MRow()
   Local mCol := MCol()
   Local nObj

   nObj := AScan(::aObjects, {|o|o:nType != DLG_OBJ_STATIC .And. o:nType != DLG_OBJ_TOOLBAR .And. ;
      mRow >= o:nTop  .And. mRow <= o:nBottom .And. mCol >= o:nLeft .And. mCol <= o:nRight})

   ::nObjOver := nObj
   ::oObjOver := IIf(nObj > 0, ::aObjects[nObj], Nil)
   If nObj > 0
      ::aObjects[nObj]:nmRow := mRow
      ::aObjects[nObj]:nmCol := mCol
   EndIf

   Return Self

METHOD WvtDialog:Update()

   wvt_InvalidateRect(0, 0, ::MaxRow(), ::MaxCol())

   Return Self

METHOD WvtDialog:CreateObjects()

   Local i
   Local nObjs

   nObjs := Len(::aObjects)

   For i := 1 To nObjs
      Switch ::aObjects[i]:nType

      Case DLG_OBJ_BROWSE
         ::aObjects[i]:Create()
         Exit
      Case DLG_OBJ_STATUSBAR
         ::aObjects[i]:Create()
         Exit
      Case DLG_OBJ_LABEL
         ::aObjects[i]:Create()
         Exit
      Case DLG_OBJ_TOOLBAR
         ::aObjects[i]:Create()
         Exit
      Case DLG_OBJ_BUTTON
         ::aObjects[i]:Create()
         Exit
      Case DLG_OBJ_PUSHBUTTON
         ::aObjects[i]:Create()
         Exit
      Case DLG_OBJ_IMAGE
         ::aObjects[i]:Create()
         Exit
      Case DLG_OBJ_STATIC
         ::aObjects[i]:Create()
         Exit
#if 0
      Case DLG_OBJ_SCROLLBAR
         ::aObjects[i]:Create()
         Exit
#endif
      Case DLG_OBJ_GETS
         ::aObjects[i]:Create()
         Exit
      Case DLG_OBJ_BANNER
         ::aObjects[i]:Create()
         Exit
      Case DLG_OBJ_TEXTBOX
         ::aObjects[i]:Create()
         Exit
      Case DLG_OBJ_PROGRESSBAR
         ::aObjects[i]:Create()
         Exit
      EndSwitch
   Next

   Return Self

METHOD WvtDialog:Eval(bBlock, p1, p2, p3, p4, p5)

   Local lRet

   If (lRet := hb_IsBlock(bBlock))
      Eval(bBlock, p1, p2, p3, p4, p5)
   EndIf

   Return lRet

METHOD WvtDialog:ActivateMenu()

   Local nMenu := wvt_GetLastMenuEvent()
   Local aMenuItem

   If !Empty(nMenu)
      If hb_IsObject(::oMenu)
         If !Empty(aMenuItem := ::oMenu:FindMenuItemById(nMenu))
            If hb_IsBlock(aMenuItem[WVT_MENU_ACTION])
               Eval(aMenuItem[WVT_MENU_ACTION])
            EndIf
         EndIf
      EndIf
   EndIf

   Return Self
