//
// TMENUSYS class
//
// Copyright 2002 Larry Sevilla <lsevilla@nddc.edu.ph>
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

#include "getexit.ch"
#include "inkey.ch"
#include "setcurs.ch"

#define IS_IN(str, list)  ("|" + (str) + "|" $ "|" + (list) + "|")

/* NOTE: Harbour doesn't support CA-Cl*pper 5.3 GUI functionality, but
         it has all related variables and methods. */

#ifdef HB_COMPAT_C53

/* Some helper constants for the ReadStats() calls. */
#define SNLASTEXIT      6
#define SNNEXTGET       12

/* Class to simulate menusys.prg of CA-Cl*pper 5.3 */

CREATE CLASS HBMenuSys

   EXPORTED:

   METHOD Modal(nSelection, nMsgRow, nMsgLeft, nMsgRight, cMsgColor, GetList)
   METHOD Init(oMenu)

   PROTECTED:

   METHOD PushMenu()
   METHOD PopMenu()
   METHOD PopChild(nNewLevel)
   METHOD PopAll()
   METHOD Execute()
   METHOD MHitTest(oNewMenu, nNewLevel, nNewItem)
   METHOD ShowMsg(lMode)
   METHOD GetMsgArray()

   VAR oMenu
   VAR lOldMsgFlag
   VAR cOldMessage
   VAR aMenuList
   VAR nMenuLevel
   VAR nOldRow
   VAR nOldCol
   VAR nOldCursor
   VAR lMsgFlag
   VAR nMsgRow
   VAR nMsgLeft
   VAR nMsgRight
   VAR cMsgColor
   VAR cMsgSaveS

ENDCLASS

/* Standard Menu System Modal handling for Menu Items */
METHOD HBMenuSys:Modal(nSelection, nMsgRow, nMsgLeft, nMsgRight, cMsgColor, GetList)

   Local oTopMenu := ::oMenu
   Local nReturn := 0
   Local nKey
   Local nNewItem
   Local lLeftDown
   Local oNewMenu
   Local nNewLevel
   Local oMenuItem
   Local nMenuItem
   Local nTemp
   Local bKeyBlock
   Local lSubMenu

   ::nOldRow    := Row()
   ::nOldCol    := Col()
   ::nOldCursor := SetCursor(SC_NONE)

   ::nMsgRow    := nMsgRow
   ::nMsgLeft   := nMsgLeft
   ::nMsgRight  := nMsgRight
   ::cMsgColor  := cMsgColor

   If (::lMsgFlag := hb_IsNumeric(::nMsgRow) .And. hb_IsNumeric(::nMsgLeft) .And. hb_IsNumeric(::nMsgRight))

      If !hb_IsString(::cMsgColor)
         ::cMsgColor := GetClrPair(SetColor(), 1)
      EndIf

      Scroll(::nMsgRow, ::nMsgLeft, ::nMsgRow, ::nMsgRight)

      ::cMsgSaveS := SaveScreen(::nMsgRow, ::nMsgLeft, ::nMsgRow, ::nMsgRight)
   EndIf

   oTopMenu:select(nSelection)

   If oTopMenu:ClassName() == "TOPBARMENU" .Or. oTopMenu:isOpen
      oTopMenu:display()
   Else
      oTopMenu:open()
   EndIf

   If nSelection <= 0

      Do While nSelection <= 0

         nKey := Inkey(0, hb_bitOr(INKEY_KEYBOARD, INKEY_LDOWN))

         If nKey == K_LBUTTONDOWN .Or. nKey == K_LDBLCLK
            nSelection := oTopMenu:hitTest(MRow(), MCol())

         ElseIf (nSelection := oTopMenu:getAccel(nKey)) != 0

         ElseIf IsShortcut(oTopMenu, nKey, @nReturn)
            Return nReturn
         Else
            nSelection := 1
         EndIf
      EndDo

      oTopMenu:select(nSelection)
      oTopMenu:display()
   EndIf

   If !oTopMenu:getItem(nSelection):enabled
      Return 0
   EndIf

   ::aMenuList      := Array(16)
   ::nMenuLevel     := 1
   ::aMenuList[1] := ::oMenu

   lLeftDown := MLeftDown()

   ::ShowMsg(True)

   Do While True

      nKey := Inkey(0)

      If (bKeyBlock := SetKey(nKey)) != Nil
         Eval(bKeyBlock, ProcName(1), ProcLine(1), "")
         Loop
      EndIf

      Do Case
      Case nKey == K_MOUSEMOVE

         If lLeftDown

            If !::MHitTest(@oNewMenu, @nNewLevel, @nNewItem)  // hit nowhere.

            ElseIf nNewLevel != ::nMenuLevel  // menu level change.

               If nNewItem != oNewMenu:current .And. oNewMenu:GetItem(nNewItem):enabled
                  ::oMenu := oNewMenu
                  ::PopChild(nNewLevel)
                  ::oMenu:select(nNewItem)
                  ::oMenu:display()
                  ::PushMenu()
                  ::ShowMsg(True)
               EndIf

            ElseIf nNewItem != oNewMenu:Current()  // menu item change.

               ::PopChild(::nMenuLevel)

               If ::oMenu:getItem(nNewItem):enabled
                  ::oMenu:select(nNewItem)
                  ::oMenu:display()
                  ::PushMenu()
                  ::ShowMsg(True)
               EndIf
            EndIf
         EndIf

      Case nKey == K_DOWN

         If ::oMenu:ClassName() == "TOPBARMENU"
            If ::PushMenu()
               ::ShowMsg(True)
            EndIf
         Else
            nTemp := ::oMenu:getNext()
            If nTemp == 0
               nTemp := ::oMenu:getFirst()
            EndIf
            ::oMenu:select(nTemp)
            ::oMenu:display()
            ::ShowMsg(True)
         EndIf

      Case nKey == K_UP

         If !::oMenu:ClassName() == "TOPBARMENU"
            nTemp := ::oMenu:getPrev()
            If nTemp == 0
               nTemp := ::oMenu:getLast()
            EndIf
            ::oMenu:select(nTemp)
            ::oMenu:display()
            ::ShowMsg(True)
         EndIf

      Case nKey == K_LEFT

         If (lSubMenu := (::nMenuLevel > 1))
            ::PopMenu()
         EndIf

         If ::oMenu:ClassName() == "TOPBARMENU"
            nTemp := ::oMenu:getPrev()
            If nTemp == 0
               nTemp := ::oMenu:getLast()
            EndIf
            ::oMenu:select(nTemp)
            ::oMenu:display()
            If lSubMenu
               ::PushMenu()
            EndIf
         EndIf
         ::ShowMsg(True)

      Case nKey == K_RIGHT

         If (lSubMenu := (::nMenuLevel > 1))
            ::PopMenu()
         EndIf

         If ::oMenu:ClassName() == "TOPBARMENU"
            nTemp := ::oMenu:getNext()
            If nTemp == 0
               nTemp := ::oMenu:getFirst()
            EndIf
            ::oMenu:select(nTemp)
            ::oMenu:display()
            If lSubMenu
               ::PushMenu()
            EndIf
         EndIf
         ::ShowMsg(True)

      Case nKey == K_ENTER

         If ::PushMenu()
            ::ShowMsg(True)
         Else
            ::ShowMsg(False)
            nReturn := ::execute()
            If nReturn != 0
               Exit
            EndIf
         EndIf

      Case nKey == K_ESC // go to previous menu

         If ::PopMenu()
            ::oMenu:display()
            ::ShowMsg(True)
         Else
            If IS_IN(::oMenu:ClassName(), "POPUPMENU|HB_POPUPMENU")
               ::oMenu:close()
            EndIf

            nReturn := -1  // Bail out if at the top menu item
            Exit
         EndIf

      Case nKey == K_LBUTTONDOWN

         If !::MHitTest(@oNewMenu, @nNewLevel, @nNewItem)

            If GetList != Nil .And. HitTest(GetList, MRow(), MCol(), ::GetMsgArray()) != 0
               GetActive():ExitState := GE_MOUSEHIT
               ReadStats(SNLASTEXIT, GE_MOUSEHIT) // Reset Get System values
               If IS_IN(::oMenu:ClassName(), "POPUPMENU|HB_POPUPMENU")
                  ::PopMenu()
               EndIf
               nReturn := -1
               Exit
            EndIf

            If IS_IN(::oMenu:ClassName(), "POPUPMENU|HB_POPUPMENU")
               ::PopMenu()
            EndIf

         ElseIf nNewLevel == ::nMenuLevel
            ::oMenu:select(nNewItem)
            ::oMenu:display()
            ::PushMenu()
            ::ShowMsg(True)

         Else
            ::nMenuLevel := nNewLevel
            ::oMenu      := ::aMenuList[::nMenuLevel]

            nMenuItem := ::oMenu:current
            If (oMenuItem := ::oMenu:getItem(::oMenu:Current)):isPopUp()
               oMenuItem:data:close()
            EndIf

            If nMenuItem != nNewItem
               ::oMenu:select(nNewItem)
               ::oMenu:display()
               ::PushMenu()
            EndIf

            ::ShowMsg(True)
         EndIf

         lLeftDown := True

      Case nKey == K_LBUTTONUP

         lLeftDown := False

         If ::MHitTest(@oNewMenu, @nNewLevel, @nNewItem) .And. nNewLevel == ::nMenuLevel

            If nNewItem == ::oMenu:current
               ::ShowMsg(False)
               nReturn := ::execute()
               If nReturn != 0
                  Exit
               EndIf
            EndIf
         EndIf

      Case (nNewItem := ::oMenu:getAccel(nKey)) != 0

         If ::oMenu:getItem(nNewItem):enabled
            ::oMenu:select(nNewItem)
            ::oMenu:display()

            If !::PushMenu()
               ::ShowMsg(False)
               nReturn := ::execute()
               If nReturn != 0
                  Exit
               EndIf
            EndIf
            ::ShowMsg(True)
         EndIf

      Case IsShortcut(oTopMenu, nKey, @nReturn)

         If nReturn != 0
            Exit
         EndIf

      Case GetList != Nil .And. (nNewItem := Accelerator(GetList, nKey, ::GetMsgArray())) != 0

         GetActive():ExitState := GE_SHORTCUT
         ReadStats(SNNEXTGET, nNewItem)  // reset get system values
         If IS_IN(::oMenu:ClassName(), "POPUPMENU|HB_POPUPMENU")
            ::PopMenu()
         EndIf

         nReturn := -1
         Exit

      Case (nNewItem := oTopMenu:getAccel(nKey)) != 0  // check for the top menu item accelerator key

         If oTopMenu:getItem(nNewItem):enabled
            ::PopAll()
            ::oMenu:select(nNewItem)
            ::oMenu:display()
            If oTopMenu:getItem(nNewItem):isPopUp()
               ::PushMenu()
            Else
               ::ShowMsg(False)
               nReturn := ::execute()
               If nReturn != 0
                  Exit
               EndIf
            EndIf
            ::ShowMsg(True)
         EndIf

      EndCase
   EndDo

   If ::lMsgFlag
      RestScreen(::nMsgRow, ::nMsgLeft, ::nMsgRow, ::nMsgRight, ::cMsgSaveS)
   EndIf

   ::PopAll()

   SetPos(::nOldRow, ::nOldCol)
   SetCursor(::nOldCursor)

   Return nReturn

/* Increment ::nMenuLevel and optionally select first item.
   If selected MenuItem IsPopUp, assign ::oMenu. */
METHOD HBMenuSys:PushMenu()

   Local oNewMenu := ::oMenu:getItem(::oMenu:current)

   If hb_IsObject(oNewMenu) .And. oNewMenu:IsPopUp

      ::oMenu := oNewMenu:data
      ::aMenuList[++::nMenuLevel] := ::oMenu
      ::oMenu:select(::oMenu:getFirst())

      If !::oMenu:isOpen
         ::oMenu:open()
      EndIf

      Return True
   EndIf

   Return False

/* Close SubMenuItem and Return to the upper MenuItem level. */
METHOD HBMenuSys:PopMenu()

   If ::nMenuLevel > 1
      ::oMenu:select(0)
      ::oMenu:close(True)
      ::oMenu := ::aMenuList[--::nMenuLevel] // Decrement MenuItem level and assign
      Return True
   EndIf

   Return False

/* Close PopUp Child MenuItem and Return to the upper MenuItem level. */
METHOD HBMenuSys:PopChild(nNewLevel)

   Local oOldMenuItem
   Local nCurrent

   If (nCurrent := ::oMenu:current) != 0
      oOldMenuItem := ::oMenu:getItem(nCurrent)
      If oOldMenuItem:isPopUp
         oOldMenuItem:data:close()
         ::nMenuLevel := nNewLevel
         Return True
      EndIf
   EndIf

   Return False

/* Close all Menus below Top Menu and Return to upper MenuItem level. */
METHOD HBMenuSys:PopAll()

   If ::aMenuList[2] != Nil
      ::aMenuList[2]:close()
   EndIf
   // Set the menu level and position relative to the top menu item:
   ::nMenuLevel := 1
   ::oMenu      := ::aMenuList[1]

   Return True

/* Eval() the Data block if selected MenuItem is !IsPopUp. */
METHOD HBMenuSys:Execute()

   Local oNewMenu := ::oMenu:getItem(::oMenu:current)
   Local lPas := True

   // Execute the Data block if selected MenuItem is !IsPopUp:
   If hb_IsObject(oNewMenu) .And. !oNewMenu:IsPopUp

      If IS_IN(::oMenu:ClassName(), "TOPBARMENU|POPUPMENU|HB_POPUPMENU")
         SetPos(::nOldRow, ::nOldCol)
         SetCursor(::nOldCursor)
         Eval(oNewMenu:data, oNewMenu)
         SetCursor(SC_NONE)
         lPas := False
      EndIf

      // Pop the Menu:
      // ::oMenu:select(IIf(::PopMenu(), ::oMenu:current, 0))

      // Display newly selected current menu item:
      If IS_IN(::oMenu:ClassName(), "POPUPMENU|HB_POPUPMENU") .And. ::nMenuLevel == 1 .And. !::oMenu:isOpen

         ::oMenu:open()
      EndIf

      If lPas
         ::oMenu:close()
         SetPos(::nOldRow, ::nOldCol)
         SetCursor(::nOldCursor)
         Eval(oNewMenu:data, oNewMenu)
         SetCursor(SC_NONE)
      EndIf

      Return oNewMenu:Id
   EndIf

   Return 0

/* Test to find the Mouse location.
   NOTE: Formal parameters received here were passed by reference. */
METHOD HBMenuSys:MHitTest(oNewMenu, nNewLevel, nNewItem)

   For nNewLevel := ::nMenuLevel To 1 Step -1

      oNewMenu := ::aMenuList[nNewLevel]
      nNewItem := oNewMenu:hitTest(MRow(), MCol())

      Do Case
      Case nNewItem < 0
         Return False  // Test for the mouse on Menu separator or border
      Case nNewItem > 0 .And. oNewMenu:getItem(nNewItem):enabled
         Return True  // Test for the mouse on an enabled item in the menu
      EndCase
   Next

   Return False

/* Erase and Show Messages.
   Erase Message then ::ShowMsg() if lMode is True
   Only erases Menu Message if lMode is False
   SaveScreen()/RestScreen() is used for the
   Message area in both text or graphics mode. */
METHOD HBMenuSys:ShowMsg(lMode)

   Local nCurrent
   Local cMsg

   If hb_defaultValue(::lOldMsgFlag, False)
      RestScreen(::nMsgRow, ::nMsgLeft, ::nMsgRow, ::nMsgRight, ::cMsgSaveS)
   EndIf

   If lMode
      If !hb_IsString(::cMsgColor)
         ::cMsgColor := GetClrPair(SetColor(), 1)
      EndIf

      If ::lMsgFlag .And. (nCurrent := ::oMenu:current) != 0 .And. !Empty(cMsg := ::oMenu:getItem(nCurrent):message)

         hb_DispOutAt(::nMsgRow, ::nMsgLeft, PadC(cMsg, ::nMsgRight - ::nMsgLeft + 1), ::cMsgColor)
      EndIf

      ::cOldMessage := cMsg
      ::lOldMsgFlag := ::lMsgFlag
   EndIf

   Return True

/* NOTE: Generates the somewhat internal, yet widely used message line format of CA-Cl*pper 5.3
         This format contradicts the one in the official docs. */

METHOD HBMenuSys:GetMsgArray()
   Return {Nil, ::nMsgRow, ::nMsgLeft, ::nMsgRight, ::cMsgColor, Nil, Nil, Nil, Nil, Nil}

/* --- */

METHOD HBMenuSys:Init(oMenu)

   ::oMenu := oMenu

   Return Self

#endif
