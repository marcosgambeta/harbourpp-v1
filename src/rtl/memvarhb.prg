//
// MEMVAR save/restore functions with >10 long variable name support.
//
// Copyright 2010 Viktor Szakats (vszakats.net/harbour)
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

#include "hbmemvar.ch"
#include "error.ch"
#include "fileio.ch"

/*
 * 0xC0, 'H', 'B', 'V' followed two-byte version number in Little Endian order.
 * Corresponding magic(5) rule:
 *
 *    0       string          \xc0HBV         Harbour variable dump file
 *    >4      leshort         x               version %d
 *
 * Until such time that the serialized format changes, and handling of
 * previously-saved files is required, only a naive approach of using
 * version 1 is taken.
 */

#define _HBMEM_EXT       ".hbv"

#define _HBMEM_SIG_LEN   6
#define _HBMEM_SIGNATURE (hb_BChar(0xC0) + hb_BChar(0x48) + hb_BChar(0x42) + hb_BChar(0x56) + hb_BChar(0x01) + hb_BChar(0x00))

Procedure hb_mvSave(cFileName, cMask, lIncludeMask)

   Local nCount
   Local xValue
   Local cName
   Local nScope
   Local lMatch
   Local aVars
   Local fhnd
   Local tmp
   Local oError
   Local nRetries

   If hb_IsString(cFileName)

      If Set(_SET_DEFEXTENSIONS)
         cFileName := hb_FNameExtSetDef(cFileName, _HBMEM_EXT)
      EndIf

      If !hb_IsString(cMask) .OR. Empty(cMask) .OR. hb_LeftEq(cMask, "*")
         cMask := "*"
      EndIf

      hb_default(@lIncludeMask, True)

      aVars := {}

      For Each nScope In {HB_MV_PUBLIC, HB_MV_PRIVATE}
         nCount := __mvDbgInfo(nScope)
         For tmp := 1 To nCount
            xValue := __mvDbgInfo(nScope, tmp, @cName)
            If ValType(xValue) $ "CNDTL"
               lMatch := hb_WildMatchI(cMask, cName)
               If IIf(lIncludeMask, lMatch, !lMatch)
                  AAdd(aVars, {cName, xValue})
               EndIf
            EndIf
         Next
      Next

      nRetries := 0
      Do While True
         If (fhnd := hb_FCreate(cFileName, FC_NORMAL, FO_CREAT + FO_TRUNC + FO_READWRITE + FO_EXCLUSIVE)) == F_ERROR
            oError := ErrorNew()

            oError:severity    := ES_ERROR
            oError:genCode     := EG_OPEN
            oError:subSystem   := "BASE"
            oError:subCode     := 2006
            oError:canRetry    := True
            oError:canDefault  := True
            oError:fileName    := cFileName
            oError:osCode      := FError()
            oError:tries       := ++nRetries

            If hb_defaultValue(Eval(ErrorBlock(), oError), False)
               Loop
            EndIf
         EndIf
         Exit
      EndDo

      If fhnd != F_ERROR
         FWrite(fhnd, _HBMEM_SIGNATURE)
         FWrite(fhnd, hb_Serialize(aVars))
         FClose(fhnd)
      EndIf
   Else
      oError := ErrorNew()

      oError:severity    := ES_ERROR
      oError:genCode     := EG_ARG
      oError:subSystem   := "BASE"
      oError:subCode     := 2008
      oError:canRetry    := False
      oError:canDefault  := False
      oError:Args        := hb_AParams()
      oError:operation   := ProcName()

      Eval(ErrorBlock(), oError)
   EndIf

   Return

Function hb_mvRestore(cFileName, lAdditive, cMask, lIncludeMask)

   Local item
   Local cName
   Local lMatch
   Local aVars
   Local cBuffer
   Local xValue
   Local fhnd
   Local oError
   Local nRetries

   If hb_IsString(cFileName)

      If !hb_defaultValue(lAdditive, True)
         __mvClear()
      EndIf

      If Set(_SET_DEFEXTENSIONS)
         cFileName := hb_FNameExtSetDef(cFileName, _HBMEM_EXT)
      EndIf

      If !hb_IsString(cFileName) .OR. Empty(cMask) .OR. hb_LeftEq(cMask, "*")
         cMask := "*"
      EndIf

      hb_default(@lIncludeMask, True)

      nRetries := 0
      Do While True

         If (fhnd := FOpen(cFileName)) == F_ERROR
            oError := ErrorNew()

            oError:severity    := ES_ERROR
            oError:genCode     := EG_OPEN
            oError:subSystem   := "BASE"
            oError:subCode     := 2005
            oError:canRetry    := True
            oError:canDefault  := True
            oError:fileName    := cFileName
            oError:osCode      := FError()
            oError:tries       := ++nRetries

            If hb_defaultValue(Eval(ErrorBlock(), oError), False)
               Loop
            EndIf
         EndIf
         Exit
      EndDo

      If fhnd == F_ERROR
         Return False
      EndIf

      xValue := NIL

      If hb_FReadLen(fhnd, _HBMEM_SIG_LEN) == _HBMEM_SIGNATURE

         cBuffer := Space(FSeek(fhnd, 0, FS_END) - _HBMEM_SIG_LEN)
         FSeek(fhnd, _HBMEM_SIG_LEN, FS_SET)
         FRead(fhnd, @cBuffer, Len(cBuffer))
         FClose(fhnd)

         aVars := hb_Deserialize(cBuffer)
         cBuffer := NIL

         If hb_IsArray(aVars)
            For Each item In aVars
               If hb_IsArray(item) .AND. Len(item) == 2 .AND. hb_IsString(item[1]) .AND. !Empty(item[1])

                  cName := item[1]
                  lMatch := hb_WildMatchI(cMask, cName)
                  If IIf(lIncludeMask, lMatch, !lMatch)
                     If xValue == NIL
                        xValue := item[2]
                     EndIf
                     __mvPut(cName, item[2])
                  EndIf
               EndIf
            Next
            __mvSetBase()
         EndIf
      Else
         FClose(fhnd)
      EndIf

      Return xValue
   Else
      oError := ErrorNew()

      oError:severity    := ES_ERROR
      oError:genCode     := EG_ARG
      oError:subSystem   := "BASE"
      oError:subCode     := 2007
      oError:canRetry    := False
      oError:canDefault  := False
      oError:Args        := hb_AParams()
      oError:operation   := ProcName()

      Eval(ErrorBlock(), oError)
   EndIf

   Return Nil
