//
// AChoice() function
//
// Released to Public Domain by Peter Townsend <cephas@tpgi.com.au>
//

#include "achoice.ch"
#include "color.ch"
#include "inkey.ch"
#include "setcurs.ch"

#define INRANGE(xLo, xVal, xHi)  (xVal >= xLo .AND. xVal <= xHi)
#define BETWEEN(xLo, xVal, xHi)  Min(Max(xLo, xVal), xHi)

// NOTE: Extension: Harbour supports codeblocks and function pointers
//       as the xSelect parameter (both when supplied as is, or as an
//       array of codeblocks). [vszakats]

Function AChoice(nTop, nLeft, nBottom, nRight, acItems, xSelect, xUserFunc, nPos, nHiLiteRow)

   Local nNumCols           // Number of columns in the window
   Local nNumRows           // Number of rows in the window
   Local nRowsClr           // Number of rows to clear
   Local alSelect           // Select permission
   Local nNewPos   := 0     // The next item to be selected
   Local lFinished          // Is processing finished?
   Local nKey      := 0     // The keystroke to be processed
   Local nMode              // The current operating mode
   Local nAtTop             // The number of the item at the top
   Local nItems    := 0     // The number of items
   Local nGap               // The number of lines between top and current lines
   // Block used to search for items
   Local lUserFunc          // Is a user function to be used?
   Local nUserFunc          // Return value from user function
   Local nSaveCsr
   Local nFrstItem := 0
   Local nLastItem := 0
   //
   Local bAction
   Local cKey
   Local nAux

   nTop := Int(hb_defaultValue(nTop, 0))
   nBottom := Int(hb_defaultValue(nBottom, 0))

   hb_default(@nLeft, 0)
   hb_default(@nRight, 0)

   If nRight > MaxCol()
      nRight := MaxCol()
   EndIf

   If nBottom > MaxRow()
      nBottom := MaxRow()
   EndIf

   If !hb_IsArray(acItems) .OR. Len(acItems) == 0
      SetPos(nTop, nRight + 1)
      Return 0
   EndIf

   nSaveCsr := SetCursor(SC_NONE)

   ColorSelect(CLR_STANDARD)

   // NOTE: Undocumented parameter passing handled. AChoice()
   //       is called in such way in rldialg.prg from RL tool
   //       supplied with Clipper 5.x. 6th parameter is the
   //       user function and 7th parameter is zero (empty I
   //       suppose). [vszakats]
   If Empty(xUserFunc) .AND. ValType(xSelect) $ "CBS"
      xUserFunc := xSelect
      xSelect := Nil
   EndIf

   lUserFunc := !Empty(xUserFunc) .AND. ValType(xUserFunc) $ "CBS"

   If !hb_IsArray(xSelect) .AND. !hb_IsLogical(xSelect)
      xSelect := True               // Array or logical, what is selectable
   EndIf

   hb_default(@nPos, 1)          // The number of the selected item
   hb_default(@nHiLiteRow, 0)    // The row to be highlighted

   nNumCols := nRight - nLeft + 1
   nNumRows := nBottom - nTop + 1

   If hb_IsArray(xSelect)
      alSelect := xSelect
   Else
      alSelect := Array(Len(acItems))
      AFill(alSelect, xSelect)
   EndIf

   If (nMode := Ach_Limits(@nFrstItem, @nLastItem, @nItems, alSelect, acItems)) == AC_NOITEM
      nPos := 0
   EndIf

   // Ensure highlighted item can be selected
   nPos := BETWEEN(nFrstItem, nPos, nLastItem)

   // Force highlighted row to be valid
   nHiLiteRow := BETWEEN(0, nHiLiteRow, nNumRows - 1)

   // Force the topmost item to be a valid index of the array
   nAtTop := BETWEEN(1, Max(1, nPos - nHiLiteRow), nItems)

   // Ensure as much of the selection area as possible is covered
   If (nAtTop + nNumRows - 1) > nItems
      nAtTop := Max(1, nItems - nNumrows + 1)
   EndIf

   DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems, nItems)

   lFinished := (nMode == AC_NOITEM)
   If lFinished .AND. lUserFunc
      Do(xUserFunc, nMode, nPos, nPos - nAtTop)
   EndIf
   Do While !lFinished

      If nMode != AC_EXCEPT .AND. nMode != AC_NOITEM
         nKey  := Inkey(0)
         nMode := AC_IDLE
      EndIf

      Do Case
      Case (bAction := SetKey(nKey)) != Nil

         Eval(bAction, ProcName(1), ProcLine(1), "")
         If NextKey() == 0
            hb_keySetLast(255)
            nKey := 0
         EndIf

         nRowsClr := Min(nNumRows, nItems)

         If (nMode := Ach_Limits(@nFrstItem, @nLastItem, @nItems, alSelect, acItems)) == AC_NOITEM
            nPos := 0
            nAtTop := Max(1, nPos - nNumRows + 1)
         Else
            Do While nPos < nLastItem .AND. !Ach_Select(alSelect, nPos)
               nPos++
            EndDo

            If nPos > nLastItem
               nPos := BETWEEN(nFrstItem, nPos, nLastItem)
            EndIf

            nAtTop := Min(nAtTop, nPos)

            If nAtTop + nNumRows - 1 > nItems
               nAtTop := BETWEEN(1, nPos - nNumRows + 1, nItems - nNumRows + 1)
            EndIf

            If nAtTop < 1
               nAtTop := 1
            EndIf
         EndIf

         DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems, nRowsClr)

      Case (nKey == K_ESC .OR. nMode == AC_NOITEM) .AND. !lUserFunc

         If nPos != 0
            DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, True, False, nNumCols)
         EndIf

         nMode     := AC_IDLE
         nPos      := 0
         lFinished := True

      Case nKey == K_LDBLCLK .OR. nKey == K_LBUTTONDOWN
         nAux := HitTest(nTop, nLeft, nBottom, nRight, MRow(), MCol())
         If nAux != 0 .AND. (nNewPos := nAtTop + nAux - 1) <= nItems
            If Ach_Select(alSelect, nNewPos)
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), False, nNumCols)
               nPos := nNewPos
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), True, nNumCols)
               If nKey == K_LDBLCLK
                  hb_keyIns(K_ENTER)
               EndIf
            EndIf
         EndIf

#ifdef HB_CLP_STRICT
      Case nKey == K_UP
#else
      Case nKey == K_UP .OR. nKey == K_MWFORWARD
#endif

         If nPos == nFrstItem
            nMode := AC_HITTOP
            If nAtTop > Max(1, nPos - nNumRows + 1)
               nAtTop := Max(1, nPos - nNumRows + 1)
               DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
            EndIf
         Else
            nNewPos := nPos - 1
            Do While !Ach_Select(alSelect, nNewPos)
               nNewPos--
            EndDo
            If INRANGE(nAtTop, nNewPos, nAtTop + nNumRows - 1)
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), False, nNumCols)
               nPos := nNewPos
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), True, nNumCols)
            Else
               DispBegin()
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), False, nNumCols)
               Scroll(nTop, nLeft, nBottom, nRight, nNewPos - (nAtTop + nNumRows - 1))
               nAtTop := nNewPos
               nPos   := Max(nPos, nAtTop + nNumRows - 1)
               Do While nPos > nNewPos
                  If nTop + nPos - nAtTop <= nBottom
                     DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), False, nNumCols)
                  EndIf
                  nPos--
               EndDo
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), True, nNumCols)
               DispEnd()
            EndIf
         EndIf

#ifdef HB_CLP_STRICT
      Case nKey == K_DOWN
#else
      Case nKey == K_DOWN .OR. nKey == K_MWBACKWARD
#endif

         // Find the next selectable item to display
         If nPos == nLastItem
            nMode := AC_HITBOTTOM
            If nAtTop < Min(nPos, nItems - nNumRows + 1)
               nAtTop := Min(nPos, nItems - nNumRows + 1)
               DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
            EndIf
         Else

            nNewPos := nPos + 1

            Do While !Ach_Select(alSelect, nNewPos)
               nNewPos++
            EndDo

            If INRANGE(nAtTop, nNewPos, nAtTop + nNumRows - 1)
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), False, nNumCols)
               nPos := nNewPos
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), True, nNumCols)
            Else
               DispBegin()
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), False, nNumCols)
               Scroll(nTop, nLeft, nBottom, nRight, nNewPos - (nAtTop + nNumRows - 1))
               nAtTop := nNewPos - nNumRows + 1
               nPos   := Max(nPos, nAtTop)
               Do While nPos < nNewPos
                  DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), False, nNumCols)
                  nPos++
               EndDo
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), True, nNumCols)
               DispEnd()
            EndIf
         EndIf

      Case nKey == K_CTRL_PGUP .OR. (nKey == K_HOME .AND. !lUserFunc)

         If nPos == nFrstItem
            If nAtTop == Max(1, nPos - nNumRows + 1)
               nMode := AC_HITTOP
            Else
               nAtTop := Max(1, nPos - nNumRows + 1)
               DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
            EndIf
         Else
            nPos   := nFrstItem
            nAtTop := nPos
            DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
         EndIf

      Case nKey == K_CTRL_PGDN .OR. (nKey == K_END .AND. !lUserFunc)

         If nPos == nLastItem
            If nAtTop == Min(nLastItem, nItems - Min(nItems, nNumRows) + 1)
               nMode := AC_HITBOTTOM
            Else
               nAtTop := Min(nLastItem, nItems - nNumRows + 1)
               DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
            EndIf
         Else
            If INRANGE(nAtTop, nLastItem, nAtTop + nNumRows - 1)
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), False, nNumCols)
               nPos := nLastItem
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), True, nNumCols)
            Else
               nPos   := nLastItem
               nAtTop := Max(1, nPos - nNumRows + 1)
               DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
            EndIf
         EndIf

      Case nKey == K_CTRL_HOME

         If nPos == nFrstItem
            If nAtTop == Max(1, nPos - nNumRows + 1)
               nMode := AC_HITTOP
            Else
               nAtTop := Max(1, nPos - nNumRows + 1)
               DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
            EndIf
         Else
            nNewPos := nAtTop
            Do While !Ach_Select(alSelect, nNewPos)
               nNewPos++
            EndDo
            If nNewPos != nPos
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), False, nNumCols)
               nPos := nNewPos
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), True, nNumCols)
            EndIf
         EndIf

      Case nKey == K_CTRL_END

         If nPos == nLastItem
            If nAtTop == Min(nPos, nItems - Min(nItems, nNumRows) + 1) .OR. nPos == nItems
               nMode := AC_HITBOTTOM
            Else
               nAtTop := Min(nPos, nItems - nNumRows + 1)
               DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
            EndIf
         Else
            nNewPos := Min(nAtTop + nNumRows - 1, nItems)
            Do While !Ach_Select(alSelect, nNewPos)
               nNewPos--
            EndDo
            If nNewPos != nPos
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), False, nNumCols)
               nPos := nNewPos
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), True, nNumCols)
            EndIf
         EndIf

      Case nKey == K_PGUP

         If nPos == nFrstItem
            nMode := AC_HITTOP
            If nAtTop > Max(1, nPos - nNumRows + 1)
               nAtTop := Max(1, nPos - nNumRows + 1)
               DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
            EndIf
         Else
            If INRANGE(nAtTop, nFrstItem, nAtTop + nNumRows - 1)
               // On same page as nFrstItem
               nPos   := nFrstItem
               nAtTop := Max(nPos - nNumRows + 1, 1)
            Else
               If (nPos - nNumRows + 1) < nFrstItem
                  nPos   := nFrstItem
                  nAtTop := nFrstItem
               Else
                  nPos   := Max(nFrstItem, nPos - nNumRows + 1)
                  nAtTop := Max(1, nAtTop - nNumRows + 1)
                  Do While nPos > nFrstItem .AND. !Ach_Select(alSelect, nPos)
                     nPos--
                     nAtTop--
                  EndDo
                  nAtTop := Max(1, nAtTop)
                  If nAtTop < nNumRows .AND. nPos < nNumRows
                     nPos := nNumRows
                     nAtTop := 1
                  EndIf
               EndIf
            EndIf
            DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
         EndIf

      Case nKey == K_PGDN

         If nPos == nLastItem
            nMode := AC_HITBOTTOM
            If nAtTop < Min(nPos, nItems - nNumRows + 1)
               nAtTop := Min(nPos, nItems - nNumRows + 1)
               DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
            EndIf
         Else
            If INRANGE(nAtTop, nLastItem, nAtTop + nNumRows - 1)
               // On the same page as nLastItem
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), False, nNumCols)
               nPos := nLastItem
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), True, nNumCols)
            Else
               nGap := nPos - nAtTop
               nPos := Min(nLastItem, nPos + nNumRows - 1)
               If (nPos + nNumRows - 1) > nLastItem
                  // On the last page
                  nAtTop := nLastItem - nNumRows + 1
                  nPos   := Min(nLastItem, nAtTop + nGap)
               Else
                  // Not on the last page
                  nAtTop := nPos - nGap
               EndIf
               // Make sure that the item is selectable
               Do While nPos < nLastItem .AND. !Ach_Select(alSelect, nPos)
                  nPos++
                  nAtTop++
               EndDo
               // Don't leave blank space on the page
               Do While (nAtTop + nNumRows - 1) > nItems
                  nAtTop--
               EndDo
               DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
            EndIf
         EndIf

      Case nKey == K_ENTER .AND. !lUserFunc

         If nPos != 0
            DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, True, False, nNumCols)
         EndIf

         nMode     := AC_IDLE
         lFinished := True

      Case nKey == K_RIGHT .AND. !lUserFunc

         If nPos != 0
            DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, True, False, nNumCols)
         EndIf

         nPos      := 0
         lFinished := True

      Case nKey == K_LEFT .AND. !lUserFunc

         If nPos != 0
            DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, True, False, nNumCols)
         EndIf

         nPos      := 0
         lFinished := True

      Case (!lUserFunc .OR. nMode == AC_EXCEPT) .AND. !(cKey := Upper(hb_keyChar(nKey))) == ""

         // Find next selectable item
         For nNewPos := nPos + 1 To nItems
            If Ach_Select(alSelect, nNewPos) .AND. hb_LeftEqI(acItems[nNewPos], cKey)
               Exit
            EndIf
         Next
         If nNewPos == nItems + 1
            For nNewPos := 1 To nPos - 1
               If Ach_Select(alSelect, nNewPos) .AND. hb_LeftEqI(acItems[nNewPos], cKey)
                  Exit
               EndIf
            Next
         EndIf

         If nNewPos != nPos
            If INRANGE(nAtTop, nNewPos, nAtTop + nNumRows - 1)
               // On same page
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), False, nNumCols)
               nPos := nNewPos
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, Ach_Select(alSelect, nPos), True, nNumCols)
            Else
               // On different page
               nPos   := nNewPos
               nAtTop := BETWEEN(1, nPos - nNumRows + 1, nItems)
               DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems)
            EndIf
         EndIf

         nMode := AC_IDLE

      Case nMode == AC_EXCEPT

         // Handle keypresses which don't translate to characters
         nMode := AC_IDLE

      Case nMode != AC_NOITEM

         nMode := IIf(nKey == 0, AC_IDLE, AC_EXCEPT)

      EndCase

      If lUserFunc

         If hb_IsNumeric(nUserFunc := Do(xUserFunc, nMode, nPos, nPos - nAtTop))

            Switch nUserFunc
            Case AC_ABORT
            Case AC_REDRAW  // QUESTION: Is this correct?
               If nPos != 0
                  DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, True, False, nNumCols)
               EndIf
               lFinished := True
               nPos      := 0
               Exit
            Case AC_SELECT
               If nPos != 0
                  DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, True, False, nNumCols)
               EndIf
               lFinished := True
               Exit
            Case AC_CONT
               // Do nothing
               nMode := AC_IDLE
               Exit
            Case AC_GOTO
               // Do nothing. The next keystroke won't be read and
               // this keystroke will be processed as a goto.
               nMode := AC_EXCEPT
               Exit
            EndSwitch

            If nPos > 0 .AND. nMode != AC_EXCEPT

#if 0
               // TODO: Disabled nRowsClr in DispPage() call:
               // Please verify it, I do not know why it was added but
               // it breaks code which adds dynamically new acItems positions
               nRowsClr := Min(nNumRows, nItems)
#endif
               If (nMode := Ach_Limits(@nFrstItem, @nLastItem, @nItems, alSelect, acItems)) == AC_NOITEM
                  nPos := 0
                  nAtTop := Max(1, nPos - nNumRows + 1)
               Else
                  Do While nPos < nLastItem .AND. !Ach_Select(alSelect, nPos)
                     nPos++
                  EndDo

                  If nPos > nLastItem
                     nPos := BETWEEN(nFrstItem, nPos, nLastItem)
                  EndIf

                  nAtTop := Min(nAtTop, nPos)

                  If nAtTop + nNumRows - 1 > nItems
                     nAtTop := BETWEEN(1, nPos - nNumRows + 1, nItems - nNumRows + 1)
                  EndIf

                  If nAtTop < 1
                     nAtTop := 1
                  EndIf
               EndIf

               DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nItems /*, nRowsClr */)
            EndIf
         Else
            If nPos != 0
               DispLine(acItems[nPos], nTop + nPos - nAtTop, nLeft, True, False, nNumCols)
            EndIf
            nPos      := 0
            lFinished := True
         EndIf
      EndIf
   EndDo

   SetCursor(nSaveCsr)

   Return nPos

Static Function HitTest(nTop, nLeft, nBottom, nRight, mRow, mCol)

   If mCol >= nLeft .AND. mCol <= nRight .AND. mRow >= nTop .AND. mRow <= nBottom
      Return mRow - nTop + 1
   EndIf

   Return 0

Static Procedure DispPage(acItems, alSelect, nTop, nLeft, nRight, nNumRows, nPos, nAtTop, nArrLen, nRowsClr)

   Local nCntr
   Local nRow       // Screen row
   Local nIndex     // Array index

   hb_default(@nRowsClr, nArrLen)

   DispBegin()

   For nCntr := 1 To Min(nNumRows, nRowsClr)

      nRow   := nTop + nCntr - 1
      nIndex := nCntr + nAtTop - 1

      If INRANGE(1, nIndex, nArrLen)
         DispLine(acItems[nIndex], nRow, nLeft, Ach_Select(alSelect, nIndex), nIndex == nPos, nRight - nLeft + 1)
      Else
         ColorSelect(CLR_STANDARD)
         hb_DispOutAt(nRow, nLeft, Space(nRight - nLeft + 1))
      EndIf
   Next

   DispEnd()

   Return

Static Procedure DispLine(cLine, nRow, nCol, lSelect, lHiLite, nNumCols)

   ColorSelect(IIf(lSelect .AND. hb_IsString(cLine), IIf(lHiLite, CLR_ENHANCED, CLR_STANDARD), CLR_UNSELECTED))

   hb_DispOutAt(nRow, nCol, IIf(hb_IsString(cLine), PadR(cLine, nNumCols), Space(nNumCols)))
   If lHiLite
      SetPos(nRow, nCol)
   EndIf

   ColorSelect(CLR_STANDARD)

   Return

Static Function Ach_Limits(/* @ */ nFrstItem, /* @ */ nLastItem, /* @ */ nItems, alSelect, acItems)

   Local nCntr

   nFrstItem := nLastItem := nItems := 0

   For nCntr := 1 To Len(acItems)
      If hb_IsString(acItems[nCntr]) .AND. Len(acItems[nCntr]) > 0
         nItems++
         If Ach_Select(alSelect, nCntr)
            If nFrstItem == 0
               nFrstItem := nLastItem := nCntr
            Else
               nLastItem := nItems
            EndIf
         EndIf
      Else
         Exit
      EndIf
   Next

   If nFrstItem == 0
      nLastItem := nItems
      Return AC_NOITEM
   EndIf

   Return AC_IDLE

Static Function Ach_Select(alSelect, nPos)

   Local sel

   If nPos >= 1 .AND. nPos <= Len(alSelect)
      sel := alSelect[nPos]
      Do Case
      Case hb_IsEvalItem(sel)
         sel := Eval(sel)
      Case hb_IsString(sel) .AND. !Empty(sel)
         sel := Eval(hb_macroBlock(sel))
      EndCase
      If hb_IsLogical(sel)
         Return sel
      EndIf
   EndIf

   Return True
