//
// PROMPT/MENU TO commands
//
// Released to Public Domain by Phil Barnett <philb@iag.net>
//

// NOTE: Recursive use is supported.

#include "color.ch"
#include "inkey.ch"
#include "hbmemvar.ch"
#include "setcurs.ch"

#define _ITM_ROW     1
#define _ITM_COL     2
#define _ITM_PROMPT  3
#define _ITM_MSG     4
#define _ITM_COLOR   5

THREAD STATIC t_aLevel   := {}
THREAD STATIC t_nPointer := 1

// NOTE: <cColor> parameter is a Harbour extension.

Function __AtPrompt(nRow, nCol, cPrompt, cMsg, cColor)

   If t_nPointer < 1
      t_nPointer := 1
   EndIf

   // add the current level empty array.
   Do While Len(t_aLevel) < t_nPointer
      AAdd(t_aLevel, {})
   EndDo

   // add to the static array
   AAdd(t_aLevel[t_nPointer], { ;
      nRow, ;      // _ITM_ROW
      nCol, ;      // _ITM_COL
      cPrompt, ;   // _ITM_PROMPT
      cMsg, ;      // _ITM_MSG
      cColor})    // _ITM_COLOR

   // put this prompt on the screen right now
   DispOutAt(nRow, nCol, cPrompt, cColor)

   Return False

Function __MenuTo(bBlock, cVariable)

   Local nKey
   Local cKey
   Local y
   Local q
   Local n
   Local lExit
   Local nArrLen
   Local xMsg
   Local nMsgCol
   Local nMsgRow
   Local lMsgCenter
   Local nSaveCursor
   Local cSaveReadVar
   Local lDeclared
   Local bAction
#ifdef HB_COMPAT_C53
   Local nMouseClik
#endif
   Local nPointer
   Local cColor
   Local cColorSelect
   Local cColorNormal
#ifndef HB_CLP_STRICT
   Local nHiLited
#endif

   // Detect if a memvar was passed
   lDeclared := !__mvExist(cVariable)

   If lDeclared
      __mvPublic(cVariable)
   EndIf

   n := Eval(bBlock)

   // if no prompts were defined, exit with 0

   If t_nPointer < 1 .OR. t_nPointer > Len(t_aLevel)

      n := 0

   Else

      t_nPointer++
      nPointer := t_nPointer

      nArrLen := Len(t_aLevel[nPointer - 1])

      // put choice in a valid range

      If !hb_IsNumeric(n) .OR. n < 1
         n := 1
      EndIf

      If n > nArrLen
         n := nArrLen
      EndIf

      //

#ifndef HB_CLP_STRICT
      nHiLited := 0
#endif

      nSaveCursor := SetCursor(IIf(Set(_SET_INTENSITY), SC_NONE, Nil))
      cSaveReadVar := ReadVar(hb_asciiUpper(cVariable))
      xMsg := ""
      nMsgCol := 0
      nMsgRow := Set(_SET_MESSAGE)
      lMsgCenter := Set(_SET_MCENTER)
      lExit := False

      Do While n != 0

         // should we display messages?
         If nMsgRow > 0

            If !Empty(xMsg)
               DispOutAt(nMsgRow, nMsgCol, Space(Len(xMsg)))
            EndIf

            xMsg := t_aLevel[nPointer - 1][n][_ITM_MSG]

            // Codeblock messages (yes, they are documented!)
            If hb_IsEvalItem(xMsg)
               xMsg := Eval(xMsg)
            EndIf

            hb_default(@xMsg, "")

            If lMsgCenter
               nMsgCol := Int((MaxCol() - Len(xMsg)) / 2)
            EndIf

            DispOutAt(nMsgRow, nMsgCol, xMsg)

         EndIf

         // save the current row
         q := n

         cColor := t_aLevel[t_nPointer - 1][n][_ITM_COLOR]
         cColorNormal := hb_ColorIndex(IIf(Empty(hb_ColorIndex(cColor, CLR_STANDARD)), SetColor(), cColor), CLR_STANDARD)
         If Set(_SET_INTENSITY)
            cColorSelect := hb_ColorIndex(IIf(Empty(hb_ColorIndex(cColor, CLR_ENHANCED)), SetColor(), cColor), CLR_ENHANCED)
         Else
            cColorSelect := cColorNormal
         EndIf

#ifndef HB_CLP_STRICT
         // avoid flicker
         If nHiLited != n
            nHiLited := n
#endif
            // highlight the prompt
            DispOutAt(t_aLevel[nPointer - 1][n][_ITM_ROW], t_aLevel[nPointer - 1][n][_ITM_COL], t_aLevel[nPointer - 1][n][_ITM_PROMPT], cColorSelect)
#ifndef HB_CLP_STRICT
         EndIf
#endif

         If lExit
            Exit
         EndIf

         nKey := 0
         Do While nKey == 0

            // wait for a keystroke
            nKey := Inkey(0)

            If (bAction := SetKey(nKey)) != Nil

               Eval(bBlock, n)
               Eval(bAction, ProcName(1), ProcLine(1), hb_asciiUpper(cVariable))
               n := Eval(bBlock)

               If n < 1
                  n := 1
               ElseIf n > nArrLen
                  n := nArrLen
               EndIf

               nKey := 0

            EndIf
         EndDo

         // check for keystrokes
         Switch nKey
#ifdef HB_COMPAT_C53
         Case K_MOUSEMOVE
            Exit
         Case K_LBUTTONDOWN
         Case K_LDBLCLK
            If (nMouseClik := HitTest(t_aLevel[nPointer - 1], MRow(), MCol())) > 0
               n := nMouseClik
            EndIf
            // QUESTION: Clipper does this, but shouldn't we only
            //           exit when HitTest() was successful?
            If nKey == K_LDBLCLK
               lExit := True
            EndIf
            Exit
#endif
         Case K_DOWN
         Case K_RIGHT
            If ++n > nArrLen
               n := IIf(Set(_SET_WRAP), 1, nArrLen)
            EndIf
            Exit
         Case K_UP
         Case K_LEFT
            If --n < 1
               n := IIf(Set(_SET_WRAP), nArrLen, 1)
            EndIf
            Exit
         Case K_HOME
            n := 1
            Exit
         Case K_END
            n := nArrLen
            Exit
         Case K_ENTER
         Case K_PGUP
         Case K_PGDN
            lExit := True
            Exit
         Case K_ESC
            n := 0
            Exit
         Otherwise
            // did user hit a hot key?
            If Len(cKey := Upper(hb_keyChar(nKey))) > 0
               For y := 1 To nArrLen
                  If hb_LeftEqI(LTrim(t_aLevel[nPointer - 1][y][_ITM_PROMPT]), cKey)
                     n := y
                     lExit := True
                     Exit
                  EndIf
               Next
            EndIf
         EndSwitch

         If n != 0
#ifndef HB_CLP_STRICT
            // avoid flicker
            If nHiLited != n
               nHiLited := 0
#endif
               DispOutAt(t_aLevel[nPointer - 1][q][_ITM_ROW], t_aLevel[nPointer - 1][q][_ITM_COL], t_aLevel[nPointer - 1][q][_ITM_PROMPT], cColorNormal)
#ifndef HB_CLP_STRICT
            EndIf
#endif
         EndIf

      EndDo

      ReadVar(cSaveReadVar)
      SetCursor(nSaveCursor)

      t_nPointer := nPointer
      t_nPointer--
      ASize(t_aLevel, t_nPointer - 1)

   EndIf

   Eval(bBlock, n)

   If lDeclared
      __mvXRelease(cVariable)
   EndIf

   SetPos(MaxRow() - 1, 0)

   Return n

#ifdef HB_COMPAT_C53

Static Function HitTest(aMenu, nMRow, nMCol)

   Local aMenuItem

   For Each aMenuItem In aMenu
      If nMRow == aMenuItem[_ITM_ROW] .AND. nMCol >= aMenuItem[_ITM_COL] .AND. nMCol < aMenuItem[_ITM_COL] + Len(aMenuItem[_ITM_PROMPT])

         Return aMenuItem:__enumIndex()
      EndIf
   Next

   Return 0

#endif
