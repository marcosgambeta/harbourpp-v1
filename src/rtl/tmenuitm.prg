//
// MenuItem class
//
// Copyright 2000 Jose Lalin <dezac@corevia.com>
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

#define IS_IN(str, list)  ("|" + (str) + "|" $ "|" + (list) + "|")

// NOTE: Harbour doesn't support CA-Cl*pper 5.3 GUI functionality, but
//       it has all related variables and methods.

#ifdef HB_COMPAT_C53

CREATE CLASS MenuItem Function HBMenuItem

   EXPORTED:

   VAR cargo

   METHOD caption(cCaption) SETGET
   METHOD checked(lChecked) SETGET
   METHOD data(boData) SETGET
   METHOD enabled(lEnabled) SETGET
   METHOD id(nID) SETGET
   METHOD message(cMessage) SETGET
   METHOD shortcut(nShortcut) SETGET
   METHOD style(cStyle) SETGET

   VAR __col      INIT -1  AS NUMERIC                   // NOTE: This is a Harbour extension.
   VAR __row      INIT -1  AS NUMERIC                   // NOTE: This is a Harbour extension.
   VAR __issep    INIT False AS LOGICAL                   // NOTE: This is a Harbour extension.

   METHOD isPopUp()

   METHOD Init(cCaption, boData, nShortcut, cMessage, nID) // NOTE: This method is a Harbour extension [vszakats]

   PROTECTED:

   VAR cCaption   INIT ""
   VAR lChecked   INIT False
   VAR boData
   VAR lEnabled   INIT True
   VAR nID
   VAR cMessage
   VAR nShortcut
   VAR cStyle     INIT hb_UTF8ToStr("√") + Chr(16) // LOW-ASCII "►"

ENDCLASS

METHOD MenuItem:caption(cCaption)

   If cCaption != NIL

      ::cCaption := __eInstVar53(Self, "CAPTION", cCaption, "C", 1001)

      If ::cCaption == HB_MENU_SEPARATOR_UNI
         ::__issep  := True
         ::boData   := NIL
         ::lChecked := ::lEnabled := False
      Else
         ::__issep  := False
      EndIf
   EndIf

   Return ::cCaption

METHOD MenuItem:checked(lChecked)

   If lChecked != NIL .AND. !::__issep
      ::lChecked := __eInstVar53(Self, "CHECKED", lChecked, "L", 1001)
   EndIf

   Return ::lChecked

METHOD MenuItem:data(boData)

   If boData != NIL
      If hb_IsEvalItem(boData)
         ::boData := boData
      Else
         ::boData := __eInstVar53(Self, "DATA", boData, "O", 1001, {||IS_IN(boData:ClassName(), "POPUPMENU|HB_POPUPMENU")})
      EndIf
   EndIf

   Return ::boData

METHOD MenuItem:enabled(lEnabled)

   If lEnabled != NIL .AND. !::__issep
      ::lEnabled := __eInstVar53(Self, "ENABLED", lEnabled, "L", 1001)
   EndIf

   Return ::lEnabled

METHOD MenuItem:id(nID)

   If nID != NIL
      ::nID := __eInstVar53(Self, "ID", nID, "N", 1001)
   EndIf

   Return ::nID

METHOD MenuItem:message(cMessage)

   If cMessage != NIL
      ::cMessage := __eInstVar53(Self, "MESSAGE", cMessage, "C", 1001)
   EndIf

   Return ::cMessage

METHOD MenuItem:shortcut(nShortcut)

   If nShortcut != NIL
      ::nShortcut := __eInstVar53(Self, "SHORTCUT", nShortcut, "N", 1001)
   EndIf

   Return ::nShortcut

METHOD MenuItem:style(cStyle)

   If cStyle != NIL
      ::cStyle := __eInstVar53(Self, "STYLE", cStyle, "C", 1001, {||Len(cStyle) == 2})
   EndIf

   Return ::cStyle

METHOD MenuItem:isPopUp()
   Return hb_IsObject(::data) .AND. IS_IN(::data:ClassName(), "POPUPMENU|HB_POPUPMENU")

METHOD MenuItem:Init(cCaption, boData, nShortcut, cMessage, nID)

   ::data      := boData
   ::nID       := hb_defaultValue(nID, 0)
   ::cMessage  := hb_defaultValue(cMessage, "")
   ::nShortcut := hb_defaultValue(nShortcut, 0)
   ::caption   := cCaption

   Return Self

Function MenuItem(cCaption, boData, nShortcut, cMessage, nID)
   Return HBMenuItem():New(cCaption, boData, nShortcut, cMessage, nID)

#ifdef HB_CLP_UNDOC

Function __MIColumn(o, nColumn)

   If hb_IsObject(o) .AND. o:ClassName() == "MENUITEM"

      If hb_IsNumeric(nColumn)
         o:__col := nColumn
      EndIf

      Return o:__col
   EndIf

   Return -1

Function __MIRow(o, nRow)

   If hb_IsObject(o) .AND. o:ClassName() == "MENUITEM"

      If hb_IsNumeric(nRow)
         o:__row := nRow
      EndIf

      Return o:__row
   EndIf

   Return -1

#endif

#endif
