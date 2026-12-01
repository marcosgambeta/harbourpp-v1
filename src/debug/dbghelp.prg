//
// The Debugger Help
//
// Copyright 2002 Antonio Linares <alinares@fivetech.com>
// Copyright 2014 Viktor Szakats (vszakats.net/harbour) (GetTopics())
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

#pragma -b-

/* NOTE: Don't use SAY/DevOut()/DevPos() for screen output, otherwise
         the debugger output may interfere with the applications output
         redirection, and is also slower. [vszakats] */

#include "box.ch"
#include "inkey.ch"

Procedure __dbgHelp(cTopic)

   Local cColor := IIf(__dbg():lMonoDisplay, "N/W, W/N, W+/W, W+/N", "N/W, N/BG, R/W, R/BG")
   Local oBrw
   Local nTopic
   Local aTopics := GetTopics()
   Local oDlg := HBDbWindow():New(2, 2, MaxRow() - 2, MaxCol() - 2, "Help", cColor)

   oBrw := HBDbBrowser():New(oDlg:nTop + 1, oDlg:nLeft + 1, oDlg:nBottom - 1, oDlg:nLeft + 12)
   oBrw:Cargo := 1
   oBrw:AddColumn(HBDbColumnNew("", {|| aTopics[oBrw:Cargo][1] }, 12))
   oBrw:ColorSpec := StrTran(__dbg():ClrModal(), ", R/W")
   oBrw:SkipBlock := {| nSkip, nOld | nOld := oBrw:Cargo, oBrw:Cargo += nSkip, ;
      oBrw:Cargo := Min(Max(oBrw:Cargo, 1), Len(aTopics)), ;
      oBrw:Cargo - nOld }
   oBrw:GoTopBlock := {|| oBrw:Cargo := 1 }
   oBrw:GoBottomBlock := {|| oBrw:Cargo := Len(aTopics) }

   If hb_IsString(cTopic) .And. ;
      (nTopic := AScan(aTopics, {| x | hb_LeftEqI(x[1], cTopic) })) > 1
      oBrw:nFirstVisible := nTopic
   EndIf

   oDlg:bPainted := {|| PaintWindow(oDlg, oBrw, aTopics) }
   oDlg:bKeyPressed := {| nKey | ProcessKey(nKey, oDlg, oBrw, aTopics, oDlg:cColor) }

   oDlg:ShowModal()

   Return

Static Procedure PaintWindow(oDlg, oBrw, aTopics)

   hb_DispBox(oDlg:nTop + 1, oDlg:nLeft + 13, oDlg:nBottom - 1, oDlg:nLeft + 13, HB_B_SINGLE_UNI, oDlg:cColor)
   hb_DispOutAtBox(oDlg:nTop, oDlg:nLeft + 13, hb_UTF8ToStrBox("┬"), oDlg:cColor)
   hb_DispOutAtBox(oDlg:nBottom, oDlg:nLeft + 13, hb_UTF8ToStrBox("┴"), oDlg:cColor)

   oBrw:ForceStable()
   ShowTopic(oDlg, aTopics, oBrw:Cargo, 0)  // Start on page 1

   Return

Static Procedure ProcessKey(nKey, oDlg, oBrw, aTopics)

   Local n
   Local nSkip

   Switch nKey
   Case K_UP

      If oBrw:Cargo > 1
         oBrw:Up()
         oBrw:ForceStable()
         ShowTopic(oDlg, aTopics, oBrw:Cargo, 0)  // Start on page 1
      EndIf
      Exit

   Case K_DOWN

      If oBrw:Cargo < Len(aTopics)
         oBrw:Down()
         oBrw:ForceStable()
         ShowTopic(oDlg, aTopics, oBrw:Cargo, 0)  // Start on page 1
      EndIf
      Exit

   Case K_HOME

      If oBrw:Cargo > 1
         oBrw:GoTop()
         oBrw:ForceStable()
         ShowTopic(oDlg, aTopics, oBrw:Cargo, 0)  // Start on page 1
      EndIf
      Exit

   Case K_END

      If oBrw:Cargo < Len(aTopics)
         oBrw:GoBottom()
         oBrw:ForceStable()
         ShowTopic(oDlg, aTopics, oBrw:Cargo, 0)  // Start on page 1
      EndIf
      Exit

   Case K_PGUP
   Case K_CTRL_B

      ShowTopic(oDlg, aTopics, oBrw:Cargo, -1)  // Skip to previous page
      Exit

   Case K_PGDN
#if 0
   Case K_CTRL_F
#endif
   Case K_SPACE

      ShowTopic(oDlg, aTopics, oBrw:Cargo, 1)  // Skip to next page
      Exit

   Case K_LBUTTONDOWN

      If (nSkip := MRow() - oDlg:nTop - oBrw:RowPos) != 0
         If nSkip > 0
            For n := 1 To nSkip
               oBrw:Down()
               oBrw:Stabilize()
            Next
         Else
            For n := 1 To nSkip + 2 Step -1
               oBrw:Up()
               oBrw:Stabilize()
            Next
         EndIf
         oBrw:ForceStable()
         ShowTopic(oDlg, aTopics, oBrw:Cargo, 0)  // Start on page 1
      EndIf
      Exit

   EndSwitch

   Return

Static PROCEDURE ShowTopic(oDlg, aTopics, nTopic, nPageOp)

   Local oDebug := __dbg()
   Local nRows  := oDlg:nBottom - oDlg:nTop - 1
   Local nPages
   Local nRowsToPaint
   Local n

   If nTopic > Len(aTopics)
      nTopic := 1
   EndIf

   nPages := Int((Len(aTopics[nTopic][2]) + nRows - 1) / nRows)

   If nPages <= 1
      If nPageOp == -1 .Or. nPageOp == 1
         Return
      EndIf
      oDebug:nHelpPage := 1
   Else
      Switch nPageOp
      Case 0  // Show first page

         oDebug:nHelpPage := 1
         Exit

      Case 1  // Show next page

         If oDebug:nHelpPage < nPages
            oDebug:nHelpPage++
         Else
            Return
         EndIf
         Exit

      Case -1  // Show previous page

         If oDebug:nHelpPage > 1
            oDebug:nHelpPage--
         Else
            Return
         EndIf
         Exit

      EndSwitch
   EndIf

   hb_Scroll(oDlg:nTop + 1, oDlg:nLeft + 14, oDlg:nBottom - 1, oDlg:nRight - 1, Nil, Nil, oDlg:cColor)

   nRowsToPaint := Min(nRows, Len(aTopics[nTopic][2]) - ((oDebug:nHelpPage - 1) * nRows))

   For n := 1 To nRowsToPaint
      hb_DispOutAt(2 + n, 16, aTopics[nTopic][2][((oDebug:nHelpPage - 1) * nRows) + n], oDlg:cColor)
   Next

   hb_DispOutAt(oDlg:nBottom, oDlg:nRight - 16, " Page " + Str(oDebug:nHelpPage, 1) + " of " + Str(nPages, 1) + " ", oDlg:cColor)

   Return

Static Function GetTopics()

   Local aTopics := {}
   Local cLine

   For Each cLine In hb_ATokens(help_en(), True)
      If hb_LeftEq(cLine, "--")
         AAdd(aTopics, {PadR(SubStr(cLine, Len("--") + 1), 12), {}})
      ElseIf !Empty(aTopics) .And. ;
         (!Empty(cLine) .Or. !cLine:__enumIsLast()) // skip last EOL
         AAdd(ATail(aTopics)[2], cLine)
      EndIf
   Next

   Return aTopics

Static Function help_en()
   #pragma __streaminclude "en.txt" | RETURN %s
