//
// Routines to manage Wvt*Classes Gui Painting
//
// Copyright 2004 Pritpal Bedi <bedipritpal@hotmail.com>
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

#include "wvtwin.ch"

#include <hbgtinfo.ch>

Thread Static t_paint_ := {{"", {}}}

// This function must have to be defined in your applications
#if 0

Procedure wvt_Paint()

   WvtPaintObjects()  // Call this function from this function

   Return

#endif

Function WvtPaintObjects()

   Local i
   Local lExe
   Local nLeft
   Local nRight
   Local b
   Local tlbr_
   Local aBlocks
   Local nBlocks

   aBlocks := WvtSetPaint()

   If (nBlocks := Len(aBlocks)) > 0
      tlbr_ := wvt_GetPaintRect()

      For i := 1 To nBlocks
         lExe := True

         If aBlocks[i][3] != Nil .And. !Empty(aBlocks[i][3])
            // Check parameters against tlbr_ depending upon the
            // type of object and attributes contained in aAttr
            Switch aBlocks[i][3][1]
            Case WVT_BLOCK_GRID_V
               b := aBlocks[i][3][6]
               If Len(b:aColumnsSep) == 0
                  lExe := False
               Else
                  nLeft := b:aColumnsSep[1]
                  nRight := b:aColumnsSep[Len(b:aColumnsSep)]
                  If      tlbr_[1] > aBlocks[i][3][4] ; // top    > bottom
                     .Or. tlbr_[3] < aBlocks[i][3][2] ; // bottom < top
                     .Or. tlbr_[2] > nRight + 1       ; // left   > right
                     .Or. tlbr_[4] < nLeft - 2          // right  < left
                     lExe := False
                  EndIf
               EndIf
               Exit
            Case WVT_BLOCK_GETS
               If      tlbr_[1] > aBlocks[i][3][4] ;  // top    > bottom
                  .Or. tlbr_[3] < aBlocks[i][3][2] ;  // bottom < top
                  .Or. tlbr_[2] > aBlocks[i][3][5] ;  // left   > right
                  .Or. tlbr_[4] < aBlocks[i][3][3]    // right  < left
                  lExe := False
               EndIf
               Exit
            Otherwise
               // If refreshing rectangle's top is less than objects' bottom
               // and left is less than objects' right
               If      tlbr_[1] > aBlocks[i][3][4] ; // top    > bottom
                  .Or. tlbr_[3] < aBlocks[i][3][2] ; // bottom < top
                  .Or. tlbr_[2] > aBlocks[i][3][5] ; // left   > right
                  .Or. tlbr_[4] < aBlocks[i][3][3]   // right  < left
                  lExe := False
               EndIf
            EndSwitch
         EndIf

         If lExe
            Eval(aBlocks[i][2])
         EndIf
      Next
   EndIf

   Return 0

Function WvtSetPaint(a_)

   Thread Static t

   Local o

   If t == Nil
      t := {}
   EndIf

   o := t

   If a_ != Nil
      t := a_
   EndIf

   Return o

Function wvg_SetPaint(cID, nAction, xData, aAttr)

   Local n
   Local n1
   Local oldData

   If xData != Nil
      If (n := AScan(t_paint_, {|e_|e_[1] == cID})) > 0
         If (n1 := AScan(t_paint_[n][2], {|e_|e_[1] == nAction})) > 0
            oldData := t_paint_[n][2][n1][2]
            t_paint_[n][2][n1][2] := xData
            t_paint_[n][2][n1][3] := aAttr
         Else
            AAdd(t_paint_[n][2], {nAction, xData, aAttr})
         EndIf
      Else
         AAdd(t_paint_, {cID, {}})
         n := Len(t_paint_)
         AAdd(t_paint_[n][2], {nAction, xData, aAttr})
      EndIf
   EndIf

   Return oldData

Function wvg_GetPaint(cID)

   Local n

   If (n := AScan(t_paint_, {|e_|e_[1] == cID})) > 0
      Return t_paint_[n][2]
   EndIf

   Return {}

Function wvg_DelPaint(cID, nAction)

   Local xData
   Local n1
   Local n

   If (n := AScan(t_paint_, {|e_|e_[1] == cID})) > 0
      If (n1 := AScan(t_paint_[n][2], {|e_|e_[1] == nAction})) > 0
         xData := t_paint_[n][2][n1][2]
         t_paint_[n][2][n1][2] := {||True}
      EndIf
   EndIf

   Return xData

Function wvg_PurgePaint(cID, lDummy)

   Local n
   Local aPaint

   __defaultNIL(@lDummy, False)

   If (n := AScan(t_paint_, {|e_|e_[1] == cID})) > 0
      aPaint := t_paint_[n]
      hb_ADel(t_paint_, n, True)
   EndIf

   If lDummy
      WvtSetPaint({})
   EndIf

   Return aPaint

Procedure wvg_InsertPaint(cID, aPaint, lSet)

   Local n

   __defaultNIL(@lSet, False)

   If (n := AScan(t_paint_, {|e_|e_[1] == cID})) > 0
      t_paint_[n] := aPaint
   Else
      AAdd(t_paint_, aPaint)
   EndIf

   If lSet
      WvtSetPaint(aPaint)
   EndIf

   Return

// RunTime Dialog Generation Routines
// Courtesy hbwhat library

// nMode : 0 == Rows/cols - DEFAULT    1 == DlagUnits as from any standard dialog definition
Function wvt_SetDlgCoMode(nMode)

   Static sMode := 0

   Local nOldMode

   nOldMode := sMode
   If hb_IsNumeric(nMode) .And. nMode <= 1 .And. nMode >= 0
      sMode := nMode
   EndIf

   Return nOldMode

Function wvt_MakeDlgTemplate(nTop, nLeft, nRows, nCols, aOffSet, cTitle, nStyle, cFaceName, nPointSize, nWeight, lItalic, nHelpId, nExStyle)

   Local aDlg := {{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}}
   Local aXY
   Local nX
   Local nY
   Local nW
   Local nH
   Local nXM
   Local nYM
   Local nBaseUnits
   Local nBaseUnitsX
   Local nBaseUnitsY
   Local aFont
   Local nMode := wvt_SetDlgCoMode()

   aFont := wvt_GetFontInfo()

   If nMode == 0
      __defaultNIL(@aOffSet, {})
      ASize(aOffSet, 4)
      __defaultNIL(@aOffSet[1], 0)
      __defaultNIL(@aOffSet[2], 0)
      __defaultNIL(@aOffSet[3], 0)
      __defaultNIL(@aOffSet[4], 0)

      nBaseUnits := wvg_GetDialogBaseUnits()
      nBaseUnitsX := wvg_LOWORD(nBaseUnits)
      nBaseUnitsY := wvg_HIWORD(nBaseUnits)

      nW := aFont[7] * nCols + aOffSet[4]
      nH := aFont[6] * nRows + aOffSet[3]

      // Position it exactly where user has requested

      aXY := wvt_ClientToScreen(nTop, nLeft)
      nX := aXY[1] + aOffSet[2]
      nY := aXY[2] + aOffSet[1]

      // MSDN says DlgBaseUnits and Screen Coordinates has multiplier of 4,8 for X and Y.
      // But in my practice, the values below are 99% accurate.
      // I have tested it on many fonts but on 1280/800 resolution.
      // Please feel free to experiment if you find these values inappropriate.
      nXM := 5.25
      nYM := 10.25

      nX := nX * nXM / nBaseUnitsX
      nY := nY * nYM / nBaseUnitsY
      nW := nW * nXM / nBaseUnitsX
      nH := nH * nYM / nBaseUnitsY
   Else
      nX := nLeft
      nY := nTop
      nW := nCols
      nH := nRows
   EndIf

   If !hb_IsNumeric(nStyle)
      nStyle := WS_CAPTION + WS_SYSMENU + WS_GROUP + WS_TABSTOP + DS_SETFONT + WS_THICKFRAME + WS_VISIBLE + WS_POPUP + DS_3DLOOK
   EndIf

   AAdd(aDlg[1], IIf(Empty(nHelpId), 0, nHelpId))
   AAdd(aDlg[1], IIf(Empty(nExStyle), 0, nExStyle))
   AAdd(aDlg[1], nStyle)
   AAdd(aDlg[1], 0)
   AAdd(aDlg[1], nX)
   AAdd(aDlg[1], nY)
   AAdd(aDlg[1], nW)
   AAdd(aDlg[1], nH)
   AAdd(aDlg[1], 0)
   AAdd(aDlg[1], 0)
   AAdd(aDlg[1], IIf(hb_IsString(cTitle), cTitle, ""))

   If hb_bitAnd(nStyle, DS_SETFONT) == DS_SETFONT
      AAdd(aDlg[1], IIf(hb_IsNumeric(nPointSize), nPointSize, 8))
      AAdd(aDlg[1], IIf(hb_IsNumeric(nWeight), nWeight, 400))
      AAdd(aDlg[1], IIf(hb_IsLogical(lItalic), lItalic, False))
      AAdd(aDlg[1], IIf(hb_IsString(cFaceName), cFaceName, "MS Sans Serif"))
   EndIf

   Return aDlg

Function wvt_AddDlgItem(aDlg, nTop, nLeft, nRows, nCols, aOffSet, cnId, cnDlgClass, nStyle, cText, nHelpId, nExStyle)

   Local aXY
   Local nX
   Local nY
   Local nW
   Local nH
   Local nXM
   Local nYM
   Local nBaseUnits
   Local nBaseUnitsX
   Local nBaseUnitsY
   Local nBottom
   Local nRight
   Local nMode := wvt_SetDlgCoMode()

   If nMode == 0
      nBottom := nTop  + nRows - 1
      nRight := nLeft + nCols - 1

      __defaultNIL(@aOffSet, {})

      ASize(aOffSet, 4)

      __defaultNIL(@aOffSet[1], 0)
      __defaultNIL(@aOffSet[2], 0)
      __defaultNIL(@aOffSet[3], 0)
      __defaultNIL(@aOffSet[4], 0)

      nBaseUnits := wvg_GetDialogBaseUnits()
      nBaseUnitsX := wvg_LOWORD(nBaseUnits)
      nBaseUnitsY := wvg_HIWORD(nBaseUnits)

      aXY := wvt_GetXYFromRowCol(nTop, nLeft)
      nX := aXY[1] + aOffSet[2]
      nY := aXY[2] + aOffSet[1]

      aXY := wvt_GetXYFromRowCol(nBottom + 1, nRight + 1)
      nW := aXY[1] + aOffSet[4] - nX
      nH := aXY[2] + aOffSet[3] - nY

      nXM := 5.25
      nYM := 10.25

      nX := nX * nXM / nBaseUnitsX
      nY := nY * nYM / nBaseUnitsY
      nW := nW * nXM / nBaseUnitsX
      nH := nH * nYM / nBaseUnitsY
   Else
      nX := nLeft
      nY := nTop
      nW := nCols
      nH := nRows
   EndIf

   aDlg[1][4]++  // item count

   AAdd(aDlg[2], IIf(hb_IsNumeric(nHelpId), nHelpId, 0))
   AAdd(aDlg[3], IIf(hb_IsNumeric(nExStyle), nExStyle, 0))
   AAdd(aDlg[4], IIf(hb_IsNumeric(nStyle), nStyle, WS_CHILD + WS_VISIBLE))
   AAdd(aDlg[5], nX)
   AAdd(aDlg[6], nY)
   AAdd(aDlg[7], nW)
   AAdd(aDlg[8], nH)
   AAdd(aDlg[9], cnId)
   AAdd(aDlg[10], cnDlgClass)
   AAdd(aDlg[11], IIf(hb_IsString(cText), cText, IIf(hb_IsNumeric(cText), cText, "")))
   AAdd(aDlg[12], 0)

   Return aDlg

Function wvt_CreateDialog(acnDlg, lOnTop, cbDlgProc, ncIcon, nTimerTicks, hMenu)

   Local hDlg
   Local cType
   Local xTemplate
   Local nDlgMode

   If hb_IsString(cbDlgProc)
      cbDlgProc := Upper(cbDlgProc)
   EndIf

   cType := ValType(acnDlg)
   nDlgMode := IIf(cType == "C", 0, IIf(cType == "N", 1, 2))

   If cType == "A"
      xTemplate := wvt__MakeDlgTemplate(acnDlg[1], acnDlg[2], acnDlg[3], acnDlg[4], acnDlg[5], acnDlg[6], acnDlg[7], acnDlg[8], acnDlg[9], acnDlg[10], acnDlg[11], acnDlg[12])
   Else
      xTemplate := acnDlg
   EndIf

   hDlg := wvt_CreateDialogDynamic(xTemplate, lOnTop, cbDlgProc, nDlgMode)

   If hDlg != 0
      If ncIcon != Nil
         wvt_DlgSetIcon(hDlg, ncIcon)
      EndIf

      If hb_IsNumeric(nTimerTicks)
         wvg_SetTimer(hDlg, 1001, nTimerTicks)
      EndIf

      If hMenu != Nil
         wvg_SetMenu(hDlg, hMenu)
      EndIf
   EndIf

   Return hDlg

Function wvt_DialogBox(acnDlg, cbDlgProc, hWndParent)

   Local nResult
   Local cType
   Local xTemplate
   Local nDlgMode

   If hb_IsString(cbDlgProc)
      cbDlgProc := Upper(cbDlgProc)
   EndIf

   cType := ValType(acnDlg)
   nDlgMode := IIf(cType == "C", 0, IIf(cType == "N", 1, 2))

   If cType == "A"
      xTemplate := wvt__MakeDlgTemplate(acnDlg[1], acnDlg[2], acnDlg[3], acnDlg[4], acnDlg[5], acnDlg[6], acnDlg[7], acnDlg[8], acnDlg[9], acnDlg[10], acnDlg[11], acnDlg[12])
   Else
      xTemplate := acnDlg
   EndIf

   nResult := wvt_CreateDialogModal(xTemplate, False, cbDlgProc, nDlgMode, hWndParent)

   wvg_SetFocus(hWndParent)

   Return nResult

// wvt_GetOpenFileName(hWnd, @cPath, cTitle, aFilter, nFlags, cInitDir, cDefExt, nIndex)
//
// hWnd:     Handle to parent window
// cPath:    (optional) if OFN_ALLOWMULTISELECT the path is stored
// cTitle:   Window Title
// aFilter:  Array of Files Types i.e. {{"Databases", "*.dbf"}, {"Harbour", "*.prg"}}
// nFlags:   OFN_* values default to OFN_EXPLORER
// cInitDir: Initial directory
// cDefExt:  Default Extension i.e. "DBF"
// nIndex:   Index position of types
// cDefName: DEFAULT file name
//
// Returns:  If OFN_ALLOWMULTISELECT ?  Array of files selected : FileName.
Function wvt_GetOpenFileName(hWnd, cPath, cTitle, acFilter, nFlags, cInitDir, cDefExt, nFilterIndex, cDefName)

   Local cRet
   Local aTmp
   Local xRet
   Local i

   HB_SYMBOL_UNUSED(hWnd)

   __defaultNIL(@cPath, "")
   __defaultNIL(@nFlags, OFN_EXPLORER + OFN_NOCHANGEDIR)

// win_GetOpenFileName([[@]<nFlags>], [<cTitle>], [<cInitDir>], [<cDefExt>], [<acFilter>], [[@]<nFilterIndex>], [<nBufferSize>], [<cDefName>])
//    --> <cFilePath> | <cPath> + e"\0" + <cFile1> [ + e"\0" + <cFileN> ] | ""
   cRet := win_GetOpenFileName(@nFlags, cTitle, cInitDir, cDefExt, acFilter, @nFilterIndex, /* nBufferSize */, cDefName)

   If wvg_And(nFlags, OFN_ALLOWMULTISELECT) > 0
      xRet := {}
      If !Empty(aTmp := hb_ATokens(cRet, Chr(0)))
         cPath := aTmp[1]
         For i := 2 To Len(aTmp)
            AAdd(xRet, cPath + "\" + aTmp[i])
         Next
      EndIf
   Else
      xRet := cRet
   EndIf

   Return xRet

// wvt_GetSaveFileName(hWnd, cDefFile, cTitle, acFilter, nFlags, cInitDir, cDefExt, @nFilterIndex)
//
// hWnd:     Handle to parent window
// cDefName: (optional) Default FileName
// cTitle:   Window Title
// aFilter:  Array of Files Types i.e. {{"Databases", "*.dbf"}, {"Harbour", "*.prg"}}
// nFlags:   OFN_* values default to OFN_EXPLORER
// cInitDir: Initial directory
// cDefExt:  Default Extension i.e. "DBF"
// nIndex:   Index position of types
//
// Returns:  FileName.
Function wvt_GetSaveFileName(hWnd, cDefName, cTitle, acFilter, nFlags, cInitDir, cDefExt, nFilterIndex)

   Local cRet
   Local aTmp
   Local xRet
   Local i
   Local cPath

   HB_SYMBOL_UNUSED(hWnd)

   __defaultNIL(@nFlags, OFN_EXPLORER + OFN_NOCHANGEDIR)

// win_GetSaveFileName([[@]<nFlags>], [<cTitle>], [<cInitDir>], [<cDefExt>], [<acFilter>], [[@]<nFilterIndex>], [<nBufferSize>], [<cDefName>])
//    --> <cFilePath> | <cPath> + e"\0" + <cFile1> [ + e"\0" + <cFileN> ] | ""
   cRet := win_GetSaveFileName(@nFlags, cTitle, cInitDir, cDefExt, acFilter, @nFilterIndex, /*nBufferSize*/, cDefName)

   If wvg_And(nFlags, OFN_ALLOWMULTISELECT) > 0
      xRet := {}
      If !Empty(aTmp := hb_ATokens(cRet, Chr(0)))
         cPath := aTmp[1]
         For i := 2 To Len(aTmp)
            AAdd(xRet, cPath + "\" + aTmp[i])
         Next
      EndIf
   Else
      xRet := cRet
   EndIf

   Return xRet

// C functions to PRG Ports

#include <hbgtinfo.ch>
#include "hbgtwvg.ch"

Function wvt_SetTitle(cTitle)
   Return hb_gtInfo(HB_GTI_WINTITLE, cTitle)

Function wvt_GetTitle()
   Return hb_gtInfo(HB_GTI_WINTITLE)

Function wvt_SetIcon(ncIconRes, cIconName)

   If hb_IsNumeric(ncIconRes)
      hb_gtInfo(HB_GTI_ICONRES, ncIconRes)

   ElseIf hb_IsString(cIconName)
      hb_gtInfo(HB_GTI_ICONRES, cIconName)

   ElseIf hb_IsString(ncIconRes)
      hb_gtInfo(HB_GTI_ICONFILE, ncIconRes)

   EndIf

   Return Nil

Function wvt_SetFont(cFontName, nSize, nWidth, nWeight, nQuality)

   __defaultNIL(@cFontName, hb_gtInfo(HB_GTI_FONTNAME))
   __defaultNIL(@nWidth, hb_gtInfo(HB_GTI_FONTWIDTH))
   __defaultNIL(@nWeight, hb_gtInfo(HB_GTI_FONTWEIGHT))
   __defaultNIL(@nQuality, hb_gtInfo(HB_GTI_FONTQUALITY))
   __defaultNIL(@nSize, hb_gtInfo(HB_GTI_FONTSIZE))

   Return hb_gtInfo(HB_GTI_SETFONT, {cFontName, nSize, nWidth, nWeight, nQuality})

Function wvt_SetCodepage(nCodePage)
   Return hb_gtInfo(HB_GTI_CODEPAGE, nCodePage)

Function wvt_GetPalette()
   Return hb_gtInfo(HB_GTI_PALETTE)

Function wvt_SetPalette(aRGB)
   Return hb_gtInfo(HB_GTI_PALETTE, aRGB)

Function wvt_GetRGBColor(nIndex)
   Return hb_gtInfo(HB_GTI_PALETTE, nIndex)

#define BLACK               RGB(0x00, 0x00, 0x00)
#define BLUE                RGB(0x00, 0x00, 0x85)
#define GREEN               RGB(0x00, 0x85, 0x00)
#define CYAN                RGB(0x00, 0x85, 0x85)
#define RED                 RGB(0x85, 0x00, 0x00)
#define MAGENTA             RGB(0x85, 0x00, 0x85)
#define BROWN               RGB(0x85, 0x85, 0x00)
#define LIGHT_GRAY          RGB(0xC6, 0xC6, 0xC6)
#define GRAY                RGB(0x60, 0x60, 0x60)
#define BRIGHT_BLUE         RGB(0x00, 0x00, 0xFF)
#define BRIGHT_GREEN        RGB(0x60, 0xFF, 0x60)
#define BRIGHT_CYAN         RGB(0x60, 0xFF, 0xFF)
#define BRIGHT_RED          RGB(0xF8, 0x00, 0x26)
#define BRIGHT_MAGENTA      RGB(0xFF, 0x60, 0xFF)
#define YELLOW              RGB(0xFF, 0xFF, 0x00)
#define WHITE               RGB(0xFF, 0xFF, 0xFF)

Function wvt_GetRGBColorByString(cColor, nForeBack)

   Local s
   Local n
   Local lEnh
   Local nIndex := 0
   Local a_ := {"N", "B", "G", "BG", "R", "RB", "GR", "W"}

   nForeBack := IIf(hb_IsNumeric(nForeBack), nForeBack, 0)

   If hb_IsString(cColor)
      If (n := At("/", cColor)) > 0
         If nForeBack == 0
            s := SubStr(cColor, 1, n - 1)
         Else
            s := SubStr(cColor, n + 1)
            If "," $ s
               s := Substr(s, 1, At(",", s) - 1)
            EndIf
         EndIf
      Else
         s := cColor
      EndIf
      s := Upper(s)
      lEnh := ("*" $ s) .Or. ("+" $ s)
      If lEnh
         s := StrTran(s, "*")
         s := StrTran(s, "+")
      EndIf
      nIndex := AScan(a_, {|e|e == s})
      If nIndex > 0
         If lEnh
            nIndex += 8
         EndIf
         nIndex--
      ElseIf Val(s) > 0 .And. Val(s) < 16
         nIndex := Val(s)
      EndIf
   EndIf

   Return hb_gtInfo(HB_GTI_PALETTE, nIndex)

Function wvt_SetAltF4Close(lSetClose)
   Return hb_gtInfo(HB_GTI_CLOSABLE, lSetClose)

Function wvt_GetScreenWidth()
   Return hb_gtInfo(HB_GTI_DESKTOPWIDTH)

Function wvt_GetScreenHeight()
   Return hb_gtInfo(HB_GTI_DESKTOPHEIGHT)

Function wvt_GetWindowHandle()
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_WINDOWHANDLE)

Function wvt_CenterWindow(lCenter, lRePaint)

   __defaultNIL(@lCenter, True)
   __defaultNIL(@lRePaint, False)

   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_CENTERWINDOW, {lCenter, lRePaint})

Function wvt_WindowCentre(lCenter, lRePaint)

   __defaultNIL(@lCenter, True)
   __defaultNIL(@lRePaint, False)

   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_CENTERWINDOW, {lCenter, lRePaint})

Function wvt_ProcessMessages()

   hb_gtInfo(HB_GTI_SPEC, HB_GTS_PROCESSMESSAGES)

   Return True

Procedure wvt_Keyboard(nKey)

   hb_gtInfo(HB_GTI_SPEC, HB_GTS_KEYBOARD, nKey)

   Return

Function wvt_GetClipboard()
   Return hb_gtInfo(HB_GTI_CLIPBOARDDATA)

Function wvt_SetClipboard(cText)
   Return hb_gtInfo(HB_GTI_CLIPBOARDDATA, cText)

Procedure wvt_PasteFromClipboard()

   Local cText
   Local nLen
   Local i

   cText := hb_gtInfo(HB_GTI_CLIPBOARDDATA)
   If (nLen := Len(cText)) > 0
      For i := 1 To nLen
         wvt_Keyboard(Asc(SubStr(cText, i, 1)))
      Next
   EndIf

   Return

Function wvt_ResetWindow()
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_RESETWINDOW)

Function wvt_SetTimer(nTimerID, nMiliSeconds)
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_SETTIMER, {nTimerID, nMiliSeconds})

Function wvt_KillTimer(nTimerID)
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_KILLTIMER, nTimerID)

Function wvt_SetOnTop()
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_WNDSTATE, HB_GTS_WS_SETONTOP)

Function wvt_SetAsNormal()
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_WNDSTATE, HB_GTS_WS_SETASNORMAL)

Function wvt_Minimize()
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_WNDSTATE, HB_GTS_WS_MINIMIZED)

Function wvt_Maximize()
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_WNDSTATE, HB_GTS_WS_MAXIMIZED)

Function wvt_Hide()
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_WNDSTATE, HB_GTS_WS_HIDDEN)

Function wvt_Show()
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_WNDSTATE, HB_GTS_WS_NORMAL)

Function wvt_SetWindowPos(nX, nY)
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_SETPOSITION, {nX, nY})

Function wvt_ShowWindow(nState)
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_SHOWWINDOW, nState)

Function wvt_Update()
   Return hb_gtInfo(HB_GTI_SPEC, HB_GTS_UPDATEWINDOW)
