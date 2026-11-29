//
// HBGetList Class
//
// Copyright 1999 Antonio Linares <alinares@fivetech.com>
// Copyright 2001 Luiz Rafael Culik (Support for CA-Cl*pper 5.3 GET-system)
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

#include "hbclass.ch"

#include "button.ch"
#include "getexit.ch"
#include "inkey.ch"
#include "setcurs.ch"
#include "tbrowse.ch"

#define SCORE_ROW       0
#define SCORE_COL       60

#define _GET_INSERT_ON  7
#define _GET_INSERT_OFF 8
#define _GET_INVD_DATE  9

#define K_UNDO          K_CTRL_U

#define MSGFLAG         1
#define MSGROW          2
#define MSGLEFT         3
#define MSGRIGHT        4
#define MSGCOLOR        5

CREATE CLASS HBGetList

   EXPORTED:

   VAR HasFocus        AS LOGICAL   INIT False

#ifdef HB_COMPAT_C53
   METHOD ReadModal(nPos, oMenu, nMsgRow, nMsgLeft, nMsgRight, cMsgColor)
#else
   METHOD ReadModal()
#endif
   METHOD Settle(nPos, lInit)
   METHOD Reader(oMenu, aMsg)
   METHOD GetApplyKey(nKey, oGet, oMenu, aMsg)
   METHOD GetPreValidate(oGet, aMsg)
   METHOD GetPostValidate(oGet, aMsg)
   METHOD GetDoSetKey(bKeyBlock, oGet)
   METHOD PostActiveGet()
   METHOD GetReadVar()
   METHOD SetFormat(bFormat)
   METHOD KillRead(lKill)
   METHOD GetActive(oGet)
   METHOD DateMsg()
   METHOD ShowScoreBoard()
   METHOD ReadUpdated(lUpdated)
   METHOD ReadVar(cNewVarName)
   METHOD SetFocus()
   METHOD Updated()                                  // returns ::lUpdated
   METHOD Get()                                      // returns ::oGet

#ifdef HB_COMPAT_C53
   METHOD GUIReader(oGet, oMenu, aMsg)
   METHOD GUIApplyKey(oGet, oGUI, nKey, oMenu, aMsg)
   METHOD GUIPreValidate(oGet, oGUI, aMsg)
   METHOD GUIPostValidate(oGet, oGUI, aMsg)
   METHOD TBApplyKey(oGet, oTB, nKey, oMenu, aMsg)
   METHOD TBReader(oGet, oMenu, aMsg)
   METHOD Accelerator(nKey, aMsg)
   METHOD hitTest(nMRow, nMCol, aMsg)
#endif
   METHOD ReadStats(nElement, xNewValue)
   METHOD ShowGetMsg(oGet, aMsg)
   METHOD EraseGetMsg(aMsg)

   METHOD Init(GetList)

   PROTECTED:

   VAR oGet
   VAR aGetList

   VAR lUpdated        AS LOGICAL   INIT False
   VAR bFormat
   VAR lKillRead       AS LOGICAL   INIT False
   VAR lBumpTop        AS LOGICAL   INIT False
   VAR lBumpBot        AS LOGICAL   INIT False
   VAR nLastExitState               INIT 0
   VAR nLastPos        AS NUMERIC   INIT 0
   VAR oActiveGet
   VAR xReadVar
   VAR cVarName
   VAR cReadProcName   AS CHARACTER INIT ""
   VAR nReadProcLine                INIT 0
   VAR nNextGet                     INIT 0
   VAR nHitCode        AS NUMERIC   INIT 0
   VAR nPos            AS NUMERIC   INIT 1
   VAR cMsgSaveS
   VAR nMenuID
   VAR nSaveCursor

ENDCLASS

// ---

#ifdef HB_COMPAT_C53
METHOD HBGetList:ReadModal(nPos, oMenu, nMsgRow, nMsgLeft, nMsgRight, cMsgColor)
#else
METHOD HBGetList:ReadModal()
#endif

#ifdef HB_COMPAT_C53
   Local lMsgFlag
   Local aMsg
#endif

#ifdef HB_COMPAT_C53
   ::nSaveCursor   := SetCursor(SC_NONE)
#endif
   ::cReadProcName := ProcName(2)
   ::nReadProcLine := ProcLine(2)

#ifdef HB_COMPAT_C53
   ::nPos := ::Settle(hb_defaultValue(nPos, 0), True)

   If (lMsgFlag := hb_IsNumeric(nMsgRow) .AND. hb_IsNumeric(nMsgLeft) .AND. hb_IsNumeric(nMsgRight))

      If !hb_IsString(cMsgColor)
         cMsgColor := GetClrPair(SetColor(), 1)
      EndIf

      Scroll(nMsgRow, nMsgLeft, nMsgRow, nMsgRight)

      ::cMsgSaveS := SaveScreen(nMsgRow, nMsgLeft, nMsgRow, nMsgRight)
   EndIf

   ::nNextGet := 0
   ::nHitCode := 0
   ::nMenuID := 0

   aMsg := {lMsgFlag, nMsgRow, nMsgLeft, nMsgRight, cMsgColor, Nil, Nil, Nil, Nil, Nil}
#else
   ::nPos := ::Settle(0)
#endif

   Do While ::nPos != 0

      ::oGet := ::aGetList[::nPos]
      ::PostActiveGet()

#ifdef HB_COMPAT_C53
      If hb_IsEvalItem(::oGet:reader)
         Eval(::oGet:reader, ::oGet, Self, oMenu, aMsg)
      Else
         ::Reader(oMenu, aMsg)
      EndIf
#else
      If hb_IsEvalItem(::oGet:reader)
         Eval(::oGet:reader, ::oGet)
      Else
         ::Reader()
      EndIf
#endif

      ::nPos := ::Settle(::nPos)

   EndDo

#ifdef HB_COMPAT_C53
   If lMsgFlag
      RestScreen(nMsgRow, nMsgLeft, nMsgRow, nMsgRight, ::cMsgSaveS)
   EndIf

   SetCursor(::nSaveCursor)
#endif

   Return Self

METHOD HBGetList:Updated()
   Return ::lUpdated

METHOD HBGetList:Get()
   Return ::oGet

METHOD HBGetList:SetFocus()

   __GetListSetActive(Self)
   __GetListLast(Self)
   ::aGetList[::nPos]:setFocus()

   Return Self

METHOD HBGetList:Reader(oMenu, aMsg)

   Local oGet := ::oGet
   Local nRow
   Local nCol
#ifdef HB_COMPAT_C53
   Local nOldCursor
   Local nKey
#endif

#ifdef HB_COMPAT_C53
   If ::nLastExitState == GE_SHORTCUT .OR. ::nLastExitState == GE_MOUSEHIT .OR. ::GetPreValidate(oGet, aMsg)
#else
   If ::GetPreValidate(oGet, aMsg)
#endif

      ::ShowGetMsg(oGet, aMsg)

      ::nHitCode := 0
      ::nLastExitState := 0
      oGet:setFocus()

      Do While oGet:exitState == GE_NOEXIT .AND. !::lKillRead
         If oGet:typeOut
            oGet:exitState := GE_ENTER
         EndIf

//       If oGet:buffer == Nil
//          oGet:exitState := GE_ENTER
//       EndIf

         Do While oGet:exitState == GE_NOEXIT .AND. !::lKillRead
#ifdef HB_COMPAT_C53
            SetCursor(IIf(::nSaveCursor == SC_NONE, SC_NORMAL, ::nSaveCursor))
            nKey := Inkey(0)
            SetCursor(SC_NONE)
            ::GetApplyKey(nKey, oGet, oMenu, aMsg)
#else
            ::GetApplyKey(Inkey(0), oGet, oMenu, aMsg)
#endif
            nRow := Row()
            nCol := Col()
            ::ShowGetMsg(oGet, aMsg)
            SetPos(nRow, nCol)
         EndDo

#ifdef HB_COMPAT_C53
         If !::nLastExitState == GE_SHORTCUT .AND. !::nLastExitState == GE_MOUSEHIT .AND. !::GetPostValidate(oGet, aMsg)
#else
         If !::GetPostValidate(oGet, aMsg)
#endif
            oGet:exitState := GE_NOEXIT
         EndIf
      EndDo

#ifdef HB_COMPAT_C53
      nRow := Row()
      nCol := Col()
      nOldCursor := SetCursor()
#endif
      oGet:killFocus()
#ifdef HB_COMPAT_C53
      SetCursor(nOldCursor)
      SetPos(nRow, nCol)
#endif

      ::EraseGetMsg(aMsg)
   EndIf

   Return Self

METHOD HBGetList:GetApplyKey(nKey, oGet, oMenu, aMsg)

   Local cKey
   Local bKeyBlock
#ifdef HB_COMPAT_C53
   Local nMRow
   Local nMCol
   Local nButton
   Local nHotItem
#endif

   hb_default(@oGet, ::oGet)

   If (bKeyBlock := SetKey(nKey)) != Nil
      If ::GetDoSetKey(bKeyBlock, oGet)
         Return Self
      EndIf
   EndIf

#ifdef HB_COMPAT_C53
   If ::aGetList != Nil .AND. (nHotItem := ::Accelerator(nKey, aMsg)) != 0

      oGet:exitState := GE_SHORTCUT
      ::nNextGet := nHotItem
      ::nLastExitState := GE_SHORTCUT
   ElseIf !hb_IsObject(oMenu)
   ElseIf (nHotItem := oMenu:getAccel(nKey)) != 0
      ::nMenuID := MenuModal(oMenu, nHotItem, aMsg[MSGROW], aMsg[MSGLEFT], aMsg[MSGRIGHT], aMsg[MSGCOLOR])
      nKey := 0
   ElseIf IsShortcut(oMenu, nKey)
      nKey := 0
   EndIf
#else
   HB_SYMBOL_UNUSED(oMenu)
   HB_SYMBOL_UNUSED(aMsg)
#endif

   Switch nKey
   Case K_UP
      oGet:exitState := GE_UP
      Exit

   Case K_SH_TAB
      oGet:exitState := GE_UP
      Exit

   Case K_DOWN
      oGet:exitState := GE_DOWN
      Exit

   Case K_TAB
      oGet:exitState := GE_DOWN
      Exit

   Case K_ENTER
      oGet:exitState := GE_ENTER
      Exit

   Case K_ESC
      If Set(_SET_ESCAPE)
         oGet:undo()
         oGet:exitState := GE_ESCAPE
      EndIf
      Exit

   Case K_PGUP
      oGet:exitState := GE_WRITE
      Exit

   Case K_PGDN
      oGet:exitState := GE_WRITE
      Exit

   Case K_CTRL_HOME
      oGet:exitState := GE_TOP
      Exit

#ifdef CTRL_END_SPECIAL
   Case K_CTRL_END
      oGet:exitState := GE_BOTTOM
      Exit
#else
   Case K_CTRL_W
      oGet:exitState := GE_WRITE
      Exit
#endif

#ifdef HB_COMPAT_C53
   Case K_LBUTTONDOWN
   Case K_LDBLCLK

      nMRow := MRow()
      nMCol := MCol()

      If !hb_IsObject(oMenu)
         nButton := 0
      ElseIf !oMenu:ClassName() == "TOPBARMENU"
         nButton := 0
      ElseIf (nButton := oMenu:hitTest(nMRow, nMCol)) != 0
         ::nMenuID := MenuModal(oMenu, nHotItem, aMsg[MSGROW], aMsg[MSGLEFT], aMsg[MSGRIGHT], aMsg[MSGCOLOR])
         nButton := 1
      EndIf

      If nButton != 0
      ElseIf (nButton := oGet:hitTest(nMRow, nMCol)) == HTCLIENT

         Do While oGet:col + oGet:pos - 1 > nMCol
            oGet:left()

            // Handle editing buffer if first character is non-editable:
            If oGet:typeOut
               // reset typeout:
               oGet:home()
               Exit
            EndIf

         EndDo

         Do While oGet:col + oGet:pos - 1 < nMCol
            oGet:right()

            // Handle editing buffer if last character is non-editable:
            If oGet:typeOut
               // reset typeout:
               oGet:end()
               Exit
            EndIf

         EndDo

      ElseIf nButton != HTNOWHERE
      ElseIf ::aGetList != Nil .AND. ::hitTest(nMRow, nMCol, aMsg) != 0
         oGet:exitState := GE_MOUSEHIT
         ::nLastExitState := GE_MOUSEHIT
      Else
         oGet:exitState := GE_NOEXIT
      EndIf
      Exit
#endif

   Case K_UNDO
      oGet:undo()
      Exit

   Case K_HOME
      oGet:home()
      Exit

   Case K_END
      oGet:end()
      Exit

   Case K_RIGHT
      oGet:right()
      Exit

   Case K_LEFT
      oGet:left()
      Exit

   Case K_CTRL_RIGHT
      oGet:wordRight()
      Exit

   Case K_CTRL_LEFT
      oGet:wordLeft()
      Exit

   Case K_BS
      oGet:backSpace()
      Exit

   Case K_DEL
      oGet:delete()
      Exit

   Case K_CTRL_T
      oGet:delWordRight()
      Exit

   Case K_CTRL_Y
      oGet:delEnd()
      Exit

   Case K_CTRL_BS
      oGet:delWordLeft()
      Exit

   Case K_INS
      Set(_SET_INSERT, !Set(_SET_INSERT))
      ::ShowScoreboard()
      Exit

   Otherwise

      If !(cKey := hb_keyChar(nKey)) == ""
         If oGet:type == "N" .AND. (cKey == "." .OR. cKey == ",")
            oGet:toDecPos()
         Else
            If Set(_SET_INSERT)
               oGet:insert(cKey)
            Else
               oGet:overStrike(cKey)
            EndIf

            If oGet:typeOut
               If Set(_SET_BELL)
                  QQOut(Chr(7))
               EndIf
               If !Set(_SET_CONFIRM)
                  oGet:exitState := GE_ENTER
               EndIf
            EndIf
         EndIf
      EndIf
   EndSwitch

   Return Self

METHOD HBGetList:GetPreValidate(oGet, aMsg)

   Local lUpdated
   Local lWhen := True

   hb_default(@oGet, ::oGet)

   If oGet:preBlock != Nil

      lUpdated := ::lUpdated

      lWhen := Eval(oGet:preBlock, oGet, aMsg)

      If !hb_IsObject(oGet:control) .AND. !lWhen
         oGet:display()
      EndIf

      ::ShowScoreBoard()

      ::lUpdated := lUpdated

      __GetListLast(Self)
   EndIf

   If ::lKillRead
      lWhen := False
      oGet:exitState := GE_ESCAPE
   ElseIf !lWhen
      oGet:exitState := GE_WHEN
   Else
      oGet:exitState := GE_NOEXIT
   EndIf

   Return lWhen

METHOD HBGetList:GetPostValidate(oGet, aMsg)

   Local lUpdated
   Local lValid := True
#ifdef HB_COMPAT_C53
   Local nOldCursor
#endif

   hb_default(@oGet, ::oGet)

   If oGet:exitState == GE_ESCAPE
      Return True
   EndIf

   If oGet:badDate
      oGet:home()
      ::DateMsg()
      ::ShowScoreboard()
      Return False
   EndIf

   If oGet:changed
      oGet:assign()
      ::lUpdated := True
   EndIf

#ifdef HB_COMPAT_C53
   nOldCursor := SetCursor()
#endif
   oGet:reset()
#ifdef HB_COMPAT_C53
   SetCursor(nOldCursor)
#endif

   If oGet:postBlock != Nil

      lUpdated := ::lUpdated

      If hb_IsString(oGet:buffer)
         SetPos(oGet:row, oGet:col + Len(oGet:buffer))
      EndIf
      lValid := Eval(oGet:postBlock, oGet, aMsg)
      SetPos(oGet:row, oGet:col)

      ::ShowScoreBoard()
      oGet:updateBuffer()

#ifdef HB_COMPAT_C53
      ::lUpdated := IIf(oGet:changed, True, lUpdated)
#else
      ::lUpdated := lUpdated
#endif

      __GetListLast(Self)

      If ::lKillRead
         oGet:exitState := GE_ESCAPE
         lValid := True
      EndIf
   EndIf

   Return lValid

METHOD HBGetList:GetDoSetKey(bKeyBlock, oGet)

   Local lUpdated
   Local lSetKey

   hb_default(@oGet, ::oGet)

   If oGet:changed
      oGet:assign()
      ::lUpdated := True
   EndIf

   lUpdated := ::lUpdated

   lSetKey := Eval(bKeyBlock, ::cReadProcName, ::nReadProcLine, ::ReadVar())

   ::ShowScoreboard()
   oGet:updateBuffer()

   ::lUpdated := lUpdated

   __GetListLast(Self)

   If ::lKillRead
      oGet:exitState := GE_ESCAPE
   EndIf

   Return hb_defaultValue(lSetKey, True)

METHOD HBGetList:Settle(nPos, lInit)

   Local nExitState

   hb_default(@nPos, ::nPos)

   If nPos == 0
      nExitState := GE_DOWN
   ElseIf nPos > 0 .AND. hb_defaultValue(lInit, False)  // NOTE: Never True in C5.2 mode.
      nExitState := GE_NOEXIT
   Else
      nExitState := ::aGetList[nPos]:exitState
   EndIf

   If nExitState == GE_ESCAPE .OR. nExitState == GE_WRITE
      Return 0
   EndIf

   If nExitState != GE_WHEN
      ::nLastPos := nPos
      ::lBumpTop := False
      ::lBumpBot := False
   Else
      If ::nLastExitState != 0
         nExitState := ::nLastExitState
      ElseIf ::nNextGet < ::nLastPos
         nExitState := GE_UP
      Else
         nExitState := GE_DOWN
      EndIf

   EndIf

   Switch nExitState
   Case GE_UP
      nPos--
      Exit

   Case GE_DOWN
      nPos++
      Exit

   Case GE_TOP
      nPos := 1
      ::lBumpTop := True
      nExitState := GE_DOWN
      Exit

   Case GE_BOTTOM
      nPos := Len(::aGetList)
      ::lBumpBot := True
      nExitState := GE_UP
      Exit

   Case GE_ENTER
      nPos++
      Exit

   Case GE_SHORTCUT
      Return ::nNextGet

   Case GE_MOUSEHIT
      Return ::nNextGet

   EndSwitch

   If nPos == 0
      If !Set(_SET_EXIT) .AND. !::lBumpBot
         ::lBumpTop := True
         nPos       := ::nLastPos
         nExitState := GE_DOWN
      EndIf

   ElseIf nPos == Len(::aGetList) + 1
      If !Set(_SET_EXIT) .AND. nExitState != GE_ENTER .AND. !::lBumpTop
         ::lBumpBot := True
         nPos       := ::nLastPos
         nExitState := GE_UP
      Else
         nPos := 0
      EndIf
   EndIf

   ::nLastExitState := nExitState

   If nPos != 0
      ::aGetList[nPos]:exitState := nExitState
   EndIf

   Return nPos

METHOD HBGetList:PostActiveGet()

   ::GetActive(::oGet)
   ::ReadVar(::GetReadVar())
   ::ShowScoreBoard()

   Return Self

METHOD HBGetList:GetReadVar()
   Return hb_GetReadVar(::oGet)

METHOD HBGetList:SetFormat(bFormat)

   Local bSavFormat := ::bFormat

   If hb_IsEvalItem(bFormat)
      ::bFormat := bFormat
   EndIf

   Return bSavFormat

METHOD HBGetList:KillRead(lKill)

   Local lSavKill := ::lKillRead

   If PCount() > 0
      ::lKillRead := lKill
   EndIf

   Return lSavKill

METHOD HBGetList:GetActive(oGet)

   Local oOldGet := ::oActiveGet

   If PCount() > 0
      ::oActiveGet := oGet
   EndIf

   Return oOldGet

METHOD HBGetList:ShowScoreboard()

   If Set(_SET_SCOREBOARD)

      hb_DispOutAt(SCORE_ROW, SCORE_COL, IIf(Set(_SET_INSERT), ;
         __natMsg(_GET_INSERT_ON), ;
         IIf(Len(__natMsg(_GET_INSERT_OFF)) == Len(__natMsg(_GET_INSERT_ON)), ;
            __natMsg(_GET_INSERT_OFF), ;
            Space(Len(__natMsg(_GET_INSERT_ON))))))

   EndIf

   Return Self

METHOD HBGetList:DateMsg()

   Local nKey

   If Set(_SET_SCOREBOARD)

      hb_DispOutAt(SCORE_ROW, SCORE_COL, __natMsg(_GET_INVD_DATE))

      Do While (nKey := Inkey(0)) == 0
      EndDo
      hb_keyIns(nKey)

      hb_DispOutAt(SCORE_ROW, SCORE_COL, Space(Len(__natMsg(_GET_INVD_DATE))))

   EndIf

   Return Self

METHOD HBGetList:ReadVar(cNewVarName)

   Local cOldName := ::cVarName

   If hb_IsString(cNewVarName)
      ::cVarName := cNewVarName
   EndIf

   Return cOldName

METHOD HBGetList:ReadUpdated(lUpdated)

   Local lSavUpdated := ::lUpdated

   If PCount() > 0
      ::lUpdated := lUpdated
   EndIf

   Return lSavUpdated

#ifdef HB_COMPAT_C53

METHOD HBGetList:GUIReader(oGet, oMenu, aMsg)

   Local oGUI

   If hb_IsObject(oGet:control) .AND. ::nLastExitState == GE_SHORTCUT .OR. ::nLastExitState == GE_MOUSEHIT .OR. ::GetPreValidate(oGet, aMsg)

      ::ShowGetMsg(oGet, aMsg)

      ::nLastExitState := 0

      // Activate the GET for reading
      oGUI := oGet:control
      oGUI:Select(oGet:varGet())
      oGUI:setFocus()

      If oGet:exitState == GE_NOEXIT  // Added.
         Do Case
         Case ::nHitCode > 0
            oGUI:Select(::nHitCode)
         Case ::nHitCode == HTCAPTION
            oGUI:Select()
         Case ::nHitCode == HTCLIENT
            oGUI:Select(K_LBUTTONDOWN)
         Case ::nHitCode == HTDROPBUTTON
            oGUI:Open()
         Case ::nHitCode >= HTSCROLLFIRST .AND. ::nHitCode <= HTSCROLLLAST
            oGUI:Scroll(::nHitCode)
         EndCase
      EndIf

      ::nHitCode := 0

      Do While oGet:exitState == GE_NOEXIT .AND. !::lKillRead

         // Check for initial typeout (no editable positions)
         If oGUI:typeOut
            oGet:exitState := GE_ENTER
         EndIf

         // Apply keystrokes until exit
         Do While oGet:exitState == GE_NOEXIT .AND. !::lKillRead
            ::GUIApplyKey(oGet, oGUI, Inkey(0), oMenu, aMsg)

            ::ShowGetMsg(oGet, aMsg)
         EndDo

         If ::nLastExitState != GE_SHORTCUT .AND. ::nLastExitState != GE_MOUSEHIT .AND. !::GetPostValidate(oGet, aMsg)
            oGet:exitState := GE_NOEXIT
         EndIf
      EndDo

      // De-activate the GET
      Switch oGUI:ClassName()
      Case "LISTBOX"
      Case "RADIOGROUP"
         If hb_IsNumeric(oGet:varGet())
            oGet:varPut(oGUI:value)
            Exit
         EndIf
         // fallthrough
      Otherwise
         oGet:varPut(oGUI:buffer)
      EndSwitch
      oGUI:killFocus()

      ::EraseGetMsg(aMsg)

      If oGUI:ClassName() == "LISTBOX" .AND. oGUI:dropDown .AND. oGUI:isOpen

         oGUI:Close()
      EndIf

   EndIf

   Return Self

METHOD HBGetList:GUIApplyKey(oGet, oGUI, nKey, oMenu, aMsg)

   Local bKeyBlock
   Local oTheClass
   Local nHotItem
   Local lClose
   Local nMRow
   Local nMCol
   Local nButton
   Local cKey

   // Check for SET KEY first
   If (bKeyBlock := SetKey(nKey)) != Nil
      If ::GetDoSetKey(bKeyBlock, oGet)
         Return Self
      EndIf
   EndIf

   If (nHotItem := ::Accelerator(nKey, aMsg)) != 0
      oGet:exitState := GE_SHORTCUT
      ::nNextGet := nHotItem
   ElseIf !hb_IsObject(oMenu)
   ElseIf (nHotItem := oMenu:getAccel(nKey)) != 0
      ::nMenuID := MenuModal(oMenu, nHotItem, aMsg[MSGROW], aMsg[MSGLEFT], aMsg[MSGRIGHT], aMsg[MSGCOLOR])
      nKey := 0
   ElseIf IsShortcut(oMenu, nKey)
      nKey := 0
   EndIf

   If nKey == 0
   ElseIf (oTheClass := oGUI:ClassName()) == "RADIOGROUP"
      If nKey == K_UP
         oGUI:PrevItem()
         nKey := 0

      ElseIf nKey == K_DOWN
         oGUI:NextItem()
         nKey := 0

      ElseIf (nHotItem := oGUI:getAccel(nKey)) != 0
         oGUI:Select(nHotItem)

      EndIf

      If hb_IsNumeric(oGet:varGet())
         oGet:varPut(oGUI:Value)
      EndIf

   ElseIf oTheClass == "CHECKBOX"
      If nKey == K_SPACE
         oGUI:Select()
      EndIf

   ElseIf oTheClass == "PUSHBUTTON"
      If nKey == K_SPACE
         oGUI:Select(K_SPACE)

      ElseIf nKey == K_ENTER
         oGUI:Select()
         nKey := 0

      EndIf

   ElseIf oTheClass == "LISTBOX"
      If nKey == K_UP
         oGUI:PrevItem()
         nKey := 0

      ElseIf nKey == K_DOWN
         oGUI:NextItem()
         nKey := 0

      ElseIf nKey == K_SPACE
         If !oGUI:DropDown
         ElseIf !oGUI:IsOpen
            oGUI:Open()
            nKey := 0
         EndIf

      ElseIf !((cKey := hb_keyChar(nKey)) == "") .AND. (nButton := oGUI:FindText(cKey, oGUI:Value + 1, False, False)) != 0
         oGUI:Select(nButton)

      EndIf

      If hb_IsNumeric(oGet:varGet())
         oGet:varPut(oGUI:Value)
      EndIf

   EndIf

   Switch nKey
   Case K_UP
      oGet:exitState := GE_UP
      Exit

   Case K_SH_TAB
      oGet:exitState := GE_UP
      Exit

   Case K_DOWN
      oGet:exitState := GE_DOWN
      Exit

   Case K_TAB
      oGet:exitState := GE_DOWN
      Exit

   Case K_ENTER
      oGet:exitState := GE_ENTER
      Exit

   Case K_ESC
      If Set(_SET_ESCAPE)
         oGet:exitState := GE_ESCAPE
      EndIf
      Exit

   Case K_PGUP
      oGet:exitState := GE_WRITE
      Exit

   Case K_PGDN
      oGet:exitState := GE_WRITE
      Exit

   Case K_CTRL_HOME
      oGet:exitState := GE_TOP
      Exit


#ifdef CTRL_END_SPECIAL

   // Both ^W and ^End go to the last GET
   Case K_CTRL_END
      oGet:exitState := GE_BOTTOM
      Exit

#else

   // Both ^W and ^End terminate the READ (the default)
   Case K_CTRL_W
      oGet:exitState := GE_WRITE
      Exit

#endif

   Case K_LBUTTONDOWN
   Case K_LDBLCLK

      nMRow := MRow()
      nMCol := MCol()

      If !hb_IsObject(oMenu)
         nButton := 0
      ElseIf !oMenu:ClassName() == "TOPBARMENU"
         nButton := 0
      ElseIf (nButton := oMenu:hitTest(nMRow, nMCol)) != 0
         ::nMenuID := MenuModal(oMenu, nHotItem, aMsg[MSGROW], aMsg[MSGLEFT], aMsg[MSGRIGHT], aMsg[MSGCOLOR])
         nButton := 1
      EndIf

      lClose := True

      If nButton != 0
      ElseIf (nButton := oGUI:hitTest(nMRow, nMCol)) == HTNOWHERE
         If ::HitTest(nMRow, nMCol, aMsg) != 0
            oGet:exitState := GE_MOUSEHIT
            ::nLastExitState := GE_MOUSEHIT
         Else
            oGet:exitState := GE_NOEXIT
         EndIf

      ElseIf nButton >= HTCLIENT
         oGUI:Select(nButton)

      ElseIf nButton == HTDROPBUTTON
         If !oGUI:IsOpen
            oGUI:Open()
            lClose := False
         EndIf

      ElseIf nButton >= HTSCROLLFIRST .AND. nButton <= HTSCROLLLAST
         oGUI:Scroll(nButton)
         lClose := False

      EndIf

      If !lClose
      ElseIf !oTheClass == "LISTBOX"
      ElseIf !oGUI:DropDown
      ElseIf oGUI:IsOpen
         oGUI:Close()
         oGUI:Display()
      EndIf

      Exit

   EndSwitch

   Return Self

METHOD HBGetList:GUIPreValidate(oGet, oGUI, aMsg)

   Local lUpdated
   Local lWhen := True

   hb_default(@oGet, ::oGet)

   If oGet:preBlock != Nil

      lUpdated := ::lUpdated

      lWhen := Eval(oGet:preBlock, oGet, aMsg)

      If !oGUI:ClassName() == "TBROWSE"
         oGet:display()
      EndIf

      ::ShowScoreBoard()
      ::lUpdated := lUpdated

      __GetListLast(Self)
   EndIf

   If ::lKillRead
      lWhen := False
      oGet:exitState := GE_ESCAPE
   ElseIf !lWhen
      oGet:exitState := GE_WHEN
   Else
      oGet:exitState := GE_NOEXIT
   EndIf

   Return lWhen

METHOD HBGetList:GUIPostValidate(oGet, oGUI, aMsg)

   Local lUpdated
   Local lValid := True
   Local xOldValue
   Local xNewValue

   hb_default(@oGet, ::oGet)

   If oGet:exitState == GE_ESCAPE
      Return True                   // NOTE
   EndIf

   If !oGUI:ClassName() == "TBROWSE"
      xOldValue := oGet:varGet()
      Switch oGUI:ClassName()
      Case "LISTBOX"
      Case "RADIOGROUP"
         If hb_IsNumeric(oGet:varGet())
            xNewValue := oGUI:value
            Exit
         EndIf
         // fallthrough
      Otherwise
         xNewValue := oGUI:buffer
      EndSwitch
   EndIf

   If !xOldValue == xNewValue
      oGet:varPut(xNewValue)
      ::lUpdated := True
   EndIf

   // Check VALID condition if specified
   If oGet:postBlock != Nil

      lUpdated := ::lUpdated

      lValid := Eval(oGet:postBlock, oGet, aMsg)

      // Reset S'87 compatibility cursor position
      SetPos(oGet:row, oGet:col)

      ::ShowScoreBoard()
      If !oGUI:ClassName() == "TBROWSE"
         oGUI:Select(oGet:varGet())
      EndIf

      ::lUpdated := lUpdated

      __GetListLast(Self)

      If ::lKillRead
         oGet:exitState := GE_ESCAPE  // Provokes ReadModal() exit
         lValid := True
      EndIf

   EndIf

   Return lValid

METHOD HBGetList:TBApplyKey(oGet, oTB, nKey, oMenu, aMsg)

   Local bKeyBlock
   Local nMRow
   Local nMCol
   Local nButton
   Local nHotItem

   // Check for SET KEY first
   If (bKeyBlock := SetKey(nKey)) != Nil
      If ::GetDoSetKey(bKeyBlock, oGet)
         Return Self
      EndIf
   EndIf

   If (nHotItem := ::Accelerator(nKey, aMsg)) != 0
      oGet:exitState := GE_SHORTCUT
      ::nNextGet := nHotItem
   ElseIf !hb_IsObject(oMenu)
   ElseIf (nHotItem := oMenu:getAccel(nKey)) != 0
      ::nMenuID := MenuModal(oMenu, nHotItem, aMsg[MSGROW], aMsg[MSGLEFT], aMsg[MSGRIGHT], aMsg[MSGCOLOR])
      nKey := 0
   ElseIf IsShortcut(oMenu, nKey)
      nKey := 0
   EndIf

   Switch nKey
   Case K_TAB
      oGet:exitState := GE_DOWN
      Exit

   Case K_SH_TAB
      oGet:exitState := GE_UP
      Exit

   Case K_ENTER
#ifndef HB_CLP_STRICT
      If !oTb:Stable
         oTb:ForceStable()
      EndIf
#endif
      oGet:exitState := GE_ENTER
      Exit

   Case K_ESC
      If Set(_SET_ESCAPE)
         oGet:exitState := GE_ESCAPE
      EndIf
      Exit

#ifdef CTRL_END_SPECIAL

   // Both ^W and ^End go to the last GET
   Case K_CTRL_END
      oGet:exitState := GE_BOTTOM
      Exit

#else

   // Both ^W and ^End terminate the READ (the default)
   Case K_CTRL_W
      oGet:exitState := GE_WRITE
      Exit

#endif

   Case K_LBUTTONDOWN
   Case K_LDBLCLK

      nMRow := MRow()
      nMCol := MCol()

      If !hb_IsObject(oMenu)
         nButton := 0
      ElseIf !oMenu:ClassName() == "TOPBARMENU"
         nButton := 0
      ElseIf (nButton := oMenu:hitTest(nMRow, nMCol)) != 0
         ::nMenuID := MenuModal(oMenu, nHotItem, aMsg[MSGROW], aMsg[MSGLEFT], aMsg[MSGRIGHT], aMsg[MSGCOLOR])
         nButton := 1
      EndIf

      If nButton != 0
      ElseIf oTB:hitTest(nMRow, nMCol) == HTNOWHERE
         If ::hitTest(nMRow, nMCol, aMsg) != 0
            oGet:exitState := GE_MOUSEHIT
            ::nLastExitState := GE_MOUSEHIT
         Else
            oGet:exitState := GE_NOEXIT
         EndIf
      EndIf

      Exit

   EndSwitch

   Return Self

METHOD HBGetList:TBReader(oGet, oMenu, aMsg)

   Local oTB
   Local nKey
   Local lAutoLite
   Local nSaveCursor
   Local nProcessed
// Local oGUI := oGet:control

   // Read the GET if the WHEN condition is satisfied
   If hb_IsObject(oGet:control) .AND. ::nLastExitState == GE_SHORTCUT .OR. ::nLastExitState == GE_MOUSEHIT .OR. ::GetPreValidate(oGet, aMsg)

      ::ShowGetMsg(oGet, aMsg)
      ::nLastExitState := 0

      nSaveCursor := SetCursor(SC_NONE)

      // Activate the GET for reading
      oTB := oGet:control

      lAutoLite := oTB:Autolite
      oTB:Autolite := True
      oTB:Hilite()

      If oGet:exitState == GE_NOEXIT
         If ::nHitcode == HTCELL
            // Replaces call to TBMouse(oTB, MRow(), MCol()):
            oTB:RowPos := oTb:mRowPos
            oTB:ColPos := oTb:mColPos
            oTB:Invalidate()
         EndIf
      EndIf

      ::nHitcode := 0

      Do While oGet:exitState == GE_NOEXIT .AND. !::lKillRead

         // Apply keystrokes until exit
         Do While oGet:exitState == GE_NOEXIT .AND. !::lKillRead
            nKey := 0

            Do While !oTB:Stabilize() .AND. nKey == 0
               nKey := Inkey()
            EndDo

            If nKey == 0
               nKey := Inkey(0)
            EndIf

            nProcessed := oTB:ApplyKey(nKey)
            If nProcessed == TBR_EXIT
               oGet:exitState := GE_ESCAPE
               Exit

            ElseIf nProcessed == TBR_EXCEPTION
               ::TBApplyKey(oGet, oTB, nKey, oMenu, aMsg)

               ::ShowGetMsg(oGet, aMsg)

            EndIf

         EndDo

         // Disallow exit if the VALID condition is not satisfied
         If ::nLastExitState == GE_SHORTCUT
         ElseIf ::nLastExitState == GE_MOUSEHIT
         ElseIf !::GetPostValidate(oGet, aMsg)
            oGet:exitState := GE_NOEXIT
         EndIf

      EndDo

      // De-activate the GET
      oTB:Autolite := lAutoLite
      oTB:DeHilite()

      ::EraseGetMsg(aMsg)

      SetCursor(nSaveCursor)
   EndIf

   Return Self

METHOD HBGetList:Accelerator(nKey, aMsg)

   Local nGet
   Local oGet
   Local nHotPos
   Local cKey
   Local cCaption
   Local nStart
   Local nEnd
   Local nIteration
   Local lGUI

   Do Case
   Case nKey >= K_ALT_Q .AND. nKey <= K_ALT_P ; cKey := SubStr("qwertyuiop", nKey - K_ALT_Q + 1, 1)
   Case nKey >= K_ALT_A .AND. nKey <= K_ALT_L ; cKey := SubStr("asdfghjkl", nKey - K_ALT_A + 1, 1)
   Case nKey >= K_ALT_Z .AND. nKey <= K_ALT_M ; cKey := SubStr("zxcvbnm", nKey - K_ALT_Z + 1, 1)
   Case nKey >= K_ALT_1 .AND. nKey <= K_ALT_0 ; cKey := SubStr("1234567890", nKey - K_ALT_1 + 1, 1)
   Otherwise
      Return 0
   EndCase

   nStart := ::nPos + 1
   nEnd   := Len(::aGetList)

   For nIteration := 1 To 2
      For nGet := nStart To nEnd

         oGet  := ::aGetList[nGet]

         If hb_IsObject(oGet:control) .AND. !oGet:Control:ClassName() == "TBROWSE"

            cCaption := oGet:control:caption
         Else
            cCaption := oGet:caption
         EndIf

         If (nHotPos := At("&", cCaption)) == 0
         ElseIf nHotPos == Len(cCaption)
         ElseIf Lower(SubStr(cCaption, nHotPos + 1, 1)) == cKey

            // Test the current GUI-GET or Get PostValidation:
            lGUI := hb_IsObject(::aGetList[::nPos]:control)

            If lGUI .AND. !::GUIPostValidate(::aGetList[::nPos], ::aGetList[::nPos]:control, aMsg)
               Return 0

            ElseIf !lGUI .AND. !::GetPostValidate(::aGetList[::nPos], aMsg)
               Return 0

            EndIf

            // Test the next GUI-GET or Get PreValidation:
            lGUI := hb_IsObject(oGet:control)

            If lGUI .AND. !::GUIPreValidate(oGet, oGet:control, aMsg)
               // Return 0  // Commented out.
               Return nGet  // Changed.

            ElseIf !lGUI .AND. !::GetPreValidate(oGet, aMsg)
               // Return 0  // Commented out.
               Return nGet  // Changed.

            EndIf

            Return nGet
         EndIf
      Next

      nStart := 1
      nEnd   := ::nPos - 1
   Next

   Return 0

METHOD HBGetList:HitTest(nMRow, nMCol, aMsg)

   Local oGet
   Local lGUI

   ::nNextGet := 0

   For Each oGet In ::aGetList
      If (::nHitCode := oGet:hitTest(nMRow, nMCol)) != HTNOWHERE
         ::nNextGet := oGet:__enumIndex()
         Exit
      EndIf
   Next

   // Do While ::nNextGet != 0  // Commented out.

   If ::nNextGet != 0  // Changed.

      // Test the current GUI-GET or Get PostValidation:
      lGUI := hb_IsObject(::aGetList[::nPos]:control)

      If lGUI .AND. !::GUIPostValidate(::aGetList[::nPos], ::aGetList[::nPos]:control, aMsg)

         ::nNextGet := 0
         // Exit  // Commented out.
         Return 0  // Changed.

      ElseIf !lGUI .AND. !::GetPostValidate(::aGetList[::nPos], aMsg)

         ::nNextGet := 0
         // Exit  // Commented out.
         Return 0  // Changed.

      EndIf

      // Test the next GUI-GET or Get PreValidation:
      lGUI := hb_IsObject(::aGetList[::nNextGet]:control)

      If lGUI .AND. !::GUIPreValidate(::aGetList[::nNextGet], ::aGetList[::nNextGet]:control, aMsg)

         ::nNextGet := 0
         // Exit  // Commented out.
         Return ::nNextGet  // Changed.

      ElseIf !lGUI .AND. !::GetPreValidate(::aGetList[::nNextGet], aMsg)

         ::nNextGet := 0
         // Exit  // Commented out.
         Return ::nNextGet  // Changed.

      EndIf

      // Exit  // Commented out.
      Return ::nNextGet  // Changed.
   // EndDo  // Commented out.

   EndIf

   // Return ::nNextGet != 0  // Commented out.
   Return 0

#endif

#define SLUPDATED       1
#define SBFORMAT        2
#define SLKILLREAD      3
#define SLBUMPTOP       4
#define SLBUMPBOT       5
#define SNLASTEXIT      6
#define SNLASTPOS       7
#define SOACTIVEGET     8
#define SXREADVAR       9
#define SCREADPROCNAME  10
#define SNREADPROCLINE  11
#define SNNEXTGET       12
#define SNHITCODE       13
#define SNPOS           14
#define SCSCRSVMSG      15
#define SNMENUID        16
#define SNSVCURSOR      17

METHOD HBGetList:ReadStats(nElement, xNewValue)

   Local xRetVal

   Switch nElement
   Case SLUPDATED      ; xRetVal := ::lUpdated       ; Exit
   Case SBFORMAT       ; xRetVal := ::bFormat        ; Exit
   Case SLKILLREAD     ; xRetVal := ::lKillRead      ; Exit
   Case SLBUMPTOP      ; xRetVal := ::lBumpTop       ; Exit
   Case SLBUMPBOT      ; xRetVal := ::lBumpBot       ; Exit
   Case SNLASTEXIT     ; xRetVal := ::nLastExitState ; Exit
   Case SNLASTPOS      ; xRetVal := ::nLastPos       ; Exit
   Case SOACTIVEGET    ; xRetVal := ::oActiveGet     ; Exit
   Case SXREADVAR      ; xRetVal := ::cVarName       ; Exit
   Case SCREADPROCNAME ; xRetVal := ::cReadProcName  ; Exit
   Case SNREADPROCLINE ; xRetVal := ::nReadProcLine  ; Exit
   Case SNNEXTGET      ; xRetVal := ::nNextGet       ; Exit
   Case SNHITCODE      ; xRetVal := ::nHitCode       ; Exit
   Case SNPOS          ; xRetVal := ::nPos           ; Exit
   Case SCSCRSVMSG     ; xRetVal := ::cMsgSaveS      ; Exit
   Case SNMENUID       ; xRetVal := ::nMenuID        ; Exit
   Case SNSVCURSOR     ; xRetVal := ::nSaveCursor    ; Exit
   Otherwise           ; xRetVal := Nil
   EndSwitch

   If PCount() > 1

      Switch nElement
      Case SLUPDATED      ; ::lUpdated       := xNewValue ; Exit
      Case SBFORMAT       ; ::bFormat        := xNewValue ; Exit
      Case SLKILLREAD     ; ::lKillRead      := xNewValue ; Exit
      Case SLBUMPTOP      ; ::lBumpTop       := xNewValue ; Exit
      Case SLBUMPBOT      ; ::lBumpBot       := xNewValue ; Exit
      Case SNLASTEXIT     ; ::nLastExitState := xNewValue ; Exit
      Case SNLASTPOS      ; ::nLastPos       := xNewValue ; Exit
      Case SOACTIVEGET    ; ::oActiveGet     := xNewValue ; Exit
      Case SXREADVAR      ; ::xReadVar       := xNewValue ; Exit
      Case SCREADPROCNAME ; ::cReadProcName  := xNewValue ; Exit
      Case SNREADPROCLINE ; ::nReadProcLine  := xNewValue ; Exit
      Case SNNEXTGET      ; ::nNextGet       := xNewValue ; Exit
      Case SNHITCODE      ; ::nHitCode       := xNewValue ; Exit
      Case SNPOS          ; ::nPos           := xNewValue ; Exit
      Case SCSCRSVMSG     ; ::cMsgSaveS      := xNewValue ; Exit
      Case SNMENUID       ; ::nMenuID        := xNewValue ; Exit
      Case SNSVCURSOR     ; ::nSaveCursor    := xNewValue ; Exit
      EndSwitch
   EndIf

   Return xRetVal

METHOD HBGetList:ShowGetMsg(oGet, aMsg)

#ifdef HB_COMPAT_C53
   Local cMsg
   Local lMOldState

   If !Empty(aMsg) .AND. aMsg[MSGFLAG]

      hb_default(@oGet, ::oGet)

      cMsg := IIf(hb_IsObject(oGet:control), oGet:control:message, oGet:message)

      If !Empty(cMsg)
         lMOldState := MSetCursor(False)
         hb_DispOutAt(aMsg[MSGROW], aMsg[MSGLEFT], PadC(cMsg, aMsg[MSGRIGHT] - aMsg[MSGLEFT] + 1), aMsg[MSGCOLOR])
         MSetCursor(lMOldState)
      EndIf
   EndIf
#else
   HB_SYMBOL_UNUSED(oGet)
   HB_SYMBOL_UNUSED(aMsg)
#endif

   Return Self

METHOD HBGetList:EraseGetMsg(aMsg)

#ifdef HB_COMPAT_C53
   Local nRow := Row()
   Local nCol := Col()
   Local lMOldState

   If !Empty(aMsg) .AND. aMsg[MSGFLAG]
      lMOldState := MSetCursor(False)
      RestScreen(aMsg[MSGROW], aMsg[MSGLEFT], aMsg[MSGROW], aMsg[MSGRIGHT], ::cMsgSaveS)
      MSetCursor(lMOldState)
   EndIf

   SetPos(nRow, nCol)
#else
   HB_SYMBOL_UNUSED(aMsg)
#endif

   Return Self

// ---

METHOD HBGetList:Init(GetList)

   ::aGetList := GetList

   If hb_IsArray(GetList) .AND. Len(GetList) >= 1
      ::oGet := GetList[1]
   EndIf

   Return Self
