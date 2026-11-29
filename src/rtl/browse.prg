//
// Quick Clipper Browse()
//
// Copyright 1999 Antonio Linares <alinares@fivetech.com>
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

#include "box.ch"
#include "inkey.ch"
#include "setcurs.ch"

Function Browse(nTop, nLeft, nBottom, nRight)

   Local oBrw
   Local lContinue
   Local lAppend
   Local lKeyPressed
   Local lRefresh
   Local n
   Local nOldCursor
   Local nKey
   Local cOldScreen
   Local bAction

   If !Used()
      Return False
   EndIf

   lAppend := lKeyPressed := lRefresh := False

   If PCount() < 4
      nTop    := 1
      nLeft   := 0
      nBottom := MaxRow()
      nRight  := MaxCol()
   EndIf

   DispBegin()

   nOldCursor := SetCursor(SC_NONE)
   cOldScreen := SaveScreen(nTop, nLeft, nBottom, nRight)

   hb_DispBox(nTop, nLeft, nBottom, nRight, HB_B_DOUBLE_SINGLE_UNI)
   hb_DispOutAtBox(nTop + 3, nLeft, hb_UTF8ToStrBox("╞"))
   hb_DispOutAtBox(nTop + 3, nRight, hb_UTF8ToStrBox("╡"))
   hb_DispOutAt(nTop + 1, nLeft + 1, Space(nRight - nLeft - 1))

   oBrw := TBrowseDB(nTop + 2, nLeft + 1, nBottom - 1, nRight - 1)
   oBrw:HeadSep := " " + hb_UTF8ToStrBox("═")
   oBrw:SkipBlock := {|nRecs|Skipped(nRecs, lAppend)}

   For n := 1 To FCount()
      oBrw:AddColumn(TBColumnNew(FieldName(n), FieldBlock(FieldName(n))))
   Next

   If Eof()
      dbGoTop()
   EndIf

   oBrw:ForceStable()

   DispEnd()

   If LastRec() == 0
      nKey := K_DOWN
      lKeyPressed := True
   EndIf

   lContinue := True

   Do While lContinue

      Do While !lKeyPressed .AND. !oBrw:Stabilize()
         lKeyPressed := (nKey := Inkey()) != 0
      EndDo

      If lKeyPressed
         lKeyPressed := False
      Else
         If oBrw:HitBottom .AND. (!lAppend .OR. RecNo() != LastRec() + 1)
            If lAppend
               oBrw:RefreshCurrent()
               oBrw:ForceStable()
               dbGoBottom()
            Else
               lAppend := True
               SetCursor(IIf(ReadInsert(), SC_INSERT, SC_NORMAL))
            EndIf
            oBrw:Down()
            oBrw:ForceStable()
            oBrw:ColorRect({oBrw:RowPos, 1, oBrw:RowPos, oBrw:ColCount}, {2, 2})
         EndIf

         StatLine(oBrw, lAppend)

         oBrw:ForceStable()

         nKey := Inkey(0)
         If (bAction := SetKey(nKey)) != NIL
            Eval(bAction, ProcName(1), ProcLine(1), "")
            Loop
         EndIf
      EndIf

      Switch nKey

#ifdef HB_COMPAT_C53
      Case K_LBUTTONDOWN
      Case K_LDBLCLK
         TBMouse(oBrw, MRow(), MCol())
         Exit
#endif
#ifndef HB_CLP_STRICT
      Case K_MWFORWARD
#endif
      Case K_UP
         If lAppend
            lRefresh := True
         Else
            oBrw:Up()
         EndIf
         Exit

#ifndef HB_CLP_STRICT
      Case K_MWBACKWARD
#endif
      Case K_DOWN
         If lAppend
            oBrw:HitBottom := True
         Else
            oBrw:Down()
         EndIf
         Exit

      Case K_PGUP
         If lAppend
            lRefresh := True
         Else
            oBrw:PageUp()
         EndIf
         Exit

      Case K_PGDN
         If lAppend
            oBrw:HitBottom := True
         Else
            oBrw:PageDown()
         EndIf
         Exit

      Case K_CTRL_PGUP
         If lAppend
            lRefresh := True
         Else
            oBrw:GoTop()
         EndIf
         Exit

      Case K_CTRL_PGDN
         If lAppend
            lRefresh := True
         Else
            oBrw:GoBottom()
         EndIf
         Exit

      Case K_LEFT
         oBrw:Left()
         Exit

      Case K_RIGHT
         oBrw:Right()
         Exit

      Case K_HOME
         oBrw:Home()
         Exit

      Case K_END
         oBrw:End()
         Exit

      Case K_CTRL_LEFT
         oBrw:panLeft()
         Exit

      Case K_CTRL_RIGHT
         oBrw:panRight()
         Exit

      Case K_CTRL_HOME
         oBrw:panHome()
         Exit

      Case K_CTRL_END
         oBrw:panEnd()
         Exit

      Case K_INS
         If lAppend
            SetCursor(IIf(ReadInsert(!ReadInsert()), SC_NORMAL, SC_INSERT))
         EndIf
         Exit

      Case K_DEL
         If RecNo() != LastRec() + 1
            If Deleted()
               dbRecall()
            Else
               dbDelete()
            EndIf
         EndIf
         Exit

      Case K_ENTER
         If lAppend .OR. RecNo() != LastRec() + 1
            lKeyPressed := (nKey := DoGet(oBrw, lAppend)) != 0
         Else
            nKey := K_DOWN
            lKeyPressed := True
         EndIf
         Exit

      Case K_ESC
         lContinue := False
         Exit

      Otherwise
         If !hb_keyChar(nKey) == ""
            hb_keyIns(nKey)
            nKey := K_ENTER
            lKeyPressed := True
         EndIf
      EndSwitch

      If lRefresh
         lRefresh := lAppend := False
         FreshOrder(oBrw)
         SetCursor(SC_NONE)
      EndIf

   EndDo

   RestScreen(nTop, nLeft, nBottom, nRight, cOldScreen)
   SetCursor(nOldCursor)

   Return True

Static Procedure StatLine(oBrw, lAppend)

   Local nTop   := oBrw:nTop - 1
   Local nRight := oBrw:nRight
   Local nRecNo := RecNo()
   Local nLastRec := LastRec()

   hb_DispOutAt(nTop, nRight - 27, "Record ")

   If nLastRec == 0 .AND. !lAppend
      hb_DispOutAt(nTop, nRight - 20, "<none>               ")
   ElseIf nRecNo == nLastRec + 1
      hb_DispOutAt(nTop, nRight - 40, "         ")
      hb_DispOutAt(nTop, nRight - 20, "                <new>")
   Else
      hb_DispOutAt(nTop, nRight - 40, IIf(Deleted(), "<Deleted>", "         "))
      hb_DispOutAt(nTop, nRight - 20, PadR(hb_ntos(nRecNo) + "/" + hb_ntos(nLastRec), 16) + IIf(oBrw:HitTop, "<bof>", "     "))
   EndIf

   Return

Static Function DoGet(oBrw, lAppend)

   Local lScore
   Local lExit
   Local bIns
   Local nCursor
   Local oCol
   Local oGet
   Local cIndexKey
   Local cForExp
   Local xKeyValue
   Local bIndexKey
   Local lSuccess
   Local nKey
   Local xValue

   oBrw:HitTop := False
   StatLine(oBrw, lAppend)
   oBrw:ForceStable()

   lScore := Set(_SET_SCOREBOARD, False)
   lExit := Set(_SET_EXIT, True)
   bIns := SetKey(K_INS, {||SetCursor(IIf(ReadInsert(!ReadInsert()), SC_NORMAL, SC_INSERT))})
   nCursor := SetCursor(IIf(ReadInsert(), SC_INSERT, SC_NORMAL))
   If !Empty(cIndexKey := IndexKey(0))
      xKeyValue := Eval(bIndexKey := hb_macroBlock(cIndexKey))
   EndIf

   oCol := oBrw:GetColumn(oBrw:ColPos)
   xValue := Eval(oCol:Block)
   oGet := GetNew(Row(), Col(), {|xNewVal|IIf(PCount() == 0, xValue, xValue := xNewVal)}, "mGetVar", NIL, oBrw:ColorSpec)
   lSuccess := False
   If ReadModal({oGet})
      If lAppend .AND. RecNo() == LastRec() + 1
         dbAppend()
      EndIf
      Eval(oCol:Block, xValue)

      If !lAppend .AND. !Empty(cForExp := ordFor(IndexOrd())) .AND. !Eval(hb_macroBlock(cForExp))
         dbGoTop()
      EndIf
      If !lAppend .AND. !Empty(bIndexKey) .AND. !xKeyValue == Eval(bIndexKey)
         lSuccess := True
      EndIf
   EndIf

   If lSuccess
      FreshOrder(oBrw)
      nKey := 0
   Else
      oBrw:RefreshCurrent()
      nKey := ExitKey(lAppend)
   EndIf

   If lAppend
      oBrw:ColorRect({oBrw:RowPos, 1, oBrw:RowPos, oBrw:ColCount}, {2, 2})
   EndIf

   SetCursor(nCursor)
   SetKey(K_INS, bIns)
   Set(_SET_EXIT, lExit)
   Set(_SET_SCOREBOARD, lScore)

   Return nKey

Static Function ExitKey(lAppend)

   Local nKey

   Switch nKey := LastKey()
   Case K_PGDN
      Return IIf(lAppend, 0, K_DOWN)
   Case K_PGUP
      Return IIf(lAppend, 0, K_UP)
   Case K_DOWN
   Case K_UP
      Return nKey
   EndSwitch

   Return IIf(nKey == K_ENTER .OR. !(hb_keyChar(nKey) == ""), K_RIGHT, 0)

Static Procedure FreshOrder(oBrw)

   Local nRec := RecNo()

   oBrw:RefreshAll()
   oBrw:ForceStable()

   If nRec != LastRec() + 1
      Do While RecNo() != nRec .AND. !Bof()
         oBrw:Up()
         oBrw:ForceStable()
      EndDo
   EndIf

   Return

Static Function Skipped(nRecs, lAppend)

   Local nSkipped := 0

   If LastRec() != 0
      Do Case
      Case nRecs == 0
         dbSkip(0)
      Case nRecs > 0 .AND. RecNo() != LastRec() + 1
         Do While nSkipped < nRecs
            dbSkip()
            If Eof()
               If lAppend
                  ++nSkipped
               Else
                  dbSkip(-1)
               EndIf
               Exit
            EndIf
            ++nSkipped
         EndDo
      Case nRecs < 0
         Do While nSkipped > nRecs
            dbSkip(-1)
            If Bof()
               Exit
            EndIf
            --nSkipped
         EndDo
      EndCase
   EndIf

   Return nSkipped
