//
// GET system module (default)
//
// Copyright 1999-2001 Antonio Linares <alinares@fivetech.com>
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

#ifdef HB_COMPAT_C53

#include "inkey.ch"

#define SLUPDATED       1
#define SOACTIVEGET     8
#define SXREADVAR       9

Function ReadModal(GetList, nPos, oMenu, nMsgRow, nMsgLeft, nMsgRight, cMsgColor)
#else
Function ReadModal(GetList)
#endif

   Local oGetList
   Local oSaveGetList

   If Empty(GetList)
      SetPos(MaxRow() - 1, 0)
      Return False
   EndIf

   oGetList := HBGetList():New(GetList)

   oSaveGetList := __GetListActive()
#ifdef HB_COMPAT_C53
// oSaveGetList:ReadStats(SLUPDATED, False)
// oSaveGetList:ReadStats(SXREADVAR, ReadVar(""))
// oSaveGetList:ReadStats(SOACTIVEGET, GetActive(NIL))
#endif

   __GetListSetActive(oGetList)
   __GetListLast(oGetList)

#ifdef HB_COMPAT_C53
   oGetList:ReadModal(nPos, oMenu, nMsgRow, nMsgLeft, nMsgRight, cMsgColor)
#else
   oGetList:ReadModal()
#endif

   __GetListSetActive(oSaveGetList)
#ifdef HB_COMPAT_C53
// oSaveGetList:ReadStats(SLUPDATED, oGetList:Updated())
// ReadVar(oSaveGetList:ReadStats(SXREADVAR))
// GetActive(oSaveGetList:ReadStats(SOACTIVEGET))
#endif

   SetPos(MaxRow() - 1, 0)

   Return oGetList:Updated()

#ifdef HB_COMPAT_C53
Procedure GetReader(oGet, oGetList, oMenu, aMsg)

   HB_SYMBOL_UNUSED(oGetList)

   oGet:Reader(oMenu, aMsg)

   Return
#else
Procedure GetReader(oGet)

   oGet:Reader()

   Return
#endif

Function GetActive(oGet)

   Local oGetList := __GetListActive()
   Local oGetActiveOld

   THREAD STATIC t_oGetActive

   If oGetList == NIL
      // NOTE: For complete compatibility we need to make sure this
      //       function works even if there is no active GetList.
      //       F.e. when 3rd party software manages GetLists on its
      //       own and still uses this function. [vszakats]
      If PCount() > 0
         oGetActiveOld := t_oGetActive
         t_oGetActive := oGet
         Return oGetActiveOld
      Else
         Return t_oGetActive
      EndIf
   Else
      If PCount() > 0
         Return oGetList:GetActive(oGet)
      Else
         Return oGetList:GetActive()
      EndIf
   EndIf

   Return Nil

Procedure GetDoSetKey(bKeyBlock, oGet)

   Local oGetList := __GetListActive()

   If oGetList != NIL
      oGetList:GetDoSetKey(bKeyBlock, oGet)
   EndIf

   Return

#ifdef HB_COMPAT_C53
Procedure GetApplyKey(oGet, nKey, oGetList, oMenu, aMsg)

   If !hb_IsObject(oGetList)
      oGetList := __GetListActive()
   EndIf
#else
Procedure GetApplyKey(oGet, nKey)

   Local oGetList := __GetListActive()
#endif

   If oGetList != NIL
#ifdef HB_COMPAT_C53
      oGetList:GetApplyKey(nKey, oGet, oMenu, aMsg)
#else
      oGetList:GetApplyKey(nKey, oGet)
#endif
   EndIf

   Return

#ifdef HB_COMPAT_C53
Function GetPreValidate(oGet, aMsg)
#else
Function GetPreValidate(oGet)
#endif
   Local oGetList := __GetListActive()

   If oGetList != NIL
#ifdef HB_COMPAT_C53
      Return oGetList:GetPreValidate(oGet, aMsg)
#else
      Return oGetList:GetPreValidate(oGet)
#endif
   EndIf

   Return False

#ifdef HB_COMPAT_C53
Function GetPostValidate(oGet, aMsg)
#else
Function GetPostValidate(oGet)
#endif

   Local oGetList := __GetListActive()

   If oGetList != NIL
#ifdef HB_COMPAT_C53
      Return oGetList:GetPostValidate(oGet, aMsg)
#else
      Return oGetList:GetPostValidate(oGet)
#endif
   EndIf

   Return False

Function ReadExit(lExit)
   Return Set(_SET_EXIT, lExit)

Function ReadInsert(lInsert)
   Return Set(_SET_INSERT, lInsert)

Function Updated()

   Local oGetList := __GetListLast()

   Return IIf(oGetList != NIL, oGetList:Updated(), False)

Procedure __KillRead()

   Local oGetList := __GetListActive()

   If oGetList != NIL
      oGetList:KillRead(True)
   EndIf

   Return

Function ReadUpdated(lUpdated)

   Local oGetList := __GetListLast()

   If oGetList != NIL
      If PCount() > 0
         Return oGetList:ReadUpdated(lUpdated)
      Else
         Return oGetList:ReadUpdated()
      EndIf
   EndIf

   Return False

Function ReadKill(lKill)

   Local oGetList := __GetListActive()

   If oGetList != NIL
      If PCount() > 0
         Return oGetList:KillRead(lKill)
      Else
         Return oGetList:KillRead()
      EndIf
   EndIf

   Return False

Function ReadFormat(bFormat)

   Local oGetList := __GetListActive()

   If oGetList != NIL
      If PCount() > 0
         Return oGetList:SetFormat(bFormat)
      Else
         Return oGetList:SetFormat()
      EndIf
   EndIf

   Return Nil

Procedure __SetFormat(bFormat)

   Local oGetList := __GetListActive()

   If oGetList != NIL
      If hb_IsEvalItem(bFormat)
         oGetList:SetFormat(bFormat)
      Else
         oGetList:SetFormat()
      EndIf
   EndIf

   Return

#define SCORE_ROW       0
#define SCORE_COL       60

#define _GET_RANGE_FROM 10
#define _GET_RANGE_TO   11

Function RangeCheck(oGet, xDummy, xLow, xHigh)

   Local xValue
   Local cMessage
   Local nKey

   HB_SYMBOL_UNUSED(xDummy)

   If !oGet:changed
      Return True
   EndIf

   xValue := oGet:varGet()

   If xValue >= xLow .AND. xValue <= xHigh
      Return True
   EndIf

   If Set(_SET_SCOREBOARD)

      cMessage := Left(__natMsg(_GET_RANGE_FROM) + LTrim(Transform(xLow, "")) + __natMsg(_GET_RANGE_TO) + LTrim(Transform(xHigh, "")), MaxCol())

      hb_DispOutAt(SCORE_ROW, Min(60, MaxCol() - Len(cMessage)), cMessage)

      Do While (nKey := Inkey(0)) == 0
      EndDo
      hb_keyIns(nKey)

      hb_DispOutAt(SCORE_ROW, Min(60, MaxCol() - Len(cMessage)), Space(Len(cMessage)))

   EndIf

   Return False
