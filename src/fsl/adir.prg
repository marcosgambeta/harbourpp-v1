//
// ADir() function
//
// Copyright 1999-2001 Viktor Szakats (vszakats.net/harbour)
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

#include "directry.ch"

Function ADir(cFileMask, aName, aSize, aDate, aTime, aAttr)

   // CA-Cl*pper would fail on this case.
   If !hb_IsString(cFileMask)
      Return 0
   EndIf

   // If no drive/dir specified, use the SET DEFAULT setting.

   Local cDir
   Local cName
   Local cExt

   hb_FNameSplit(cFileMask, @cDir, @cName, @cExt)

   If Empty(cDir)
      cFileMask := hb_FNameMerge(__DefPath(), cName, cExt)
   EndIf

   //

   Local nNameLen
   Local nSizeLen
   Local nDateLen
   Local nTimeLen
   Local nAttrLen

   If hb_IsArray(aName)
      nNameLen := Len(aName)
   EndIf
   If hb_IsArray(aSize)
      nSizeLen := Len(aSize)
   EndIf
   If hb_IsArray(aDate)
      nDateLen := Len(aDate)
   EndIf
   If hb_IsArray(aTime)
      nTimeLen := Len(aTime)
   EndIf
   If hb_IsArray(aAttr)
      nAttrLen := Len(aAttr)
   EndIf

   //

   Local aDir := Directory(cFileMask, IIf(hb_IsArray(aAttr), "HSD", Nil))
   Local nDirLen := Len(aDir)

   Local nDirPos
   Local aFileInfo

   For nDirPos := 1 To nDirLen

      aFileInfo := aDir[nDirPos]

      If nNameLen != Nil .AND. nNameLen >= nDirPos
         aName[nDirPos] := aFileInfo[F_NAME]
      EndIf
      If nSizeLen != Nil .AND. nSizeLen >= nDirPos
         aSize[nDirPos] := aFileInfo[F_SIZE]
      EndIf
      If nDateLen != Nil .AND. nDateLen >= nDirPos
         aDate[nDirPos] := aFileInfo[F_DATE]
      EndIf
      If nTimeLen != Nil .AND. nTimeLen >= nDirPos
         aTime[nDirPos] := aFileInfo[F_TIME]
      EndIf
      If nAttrLen != Nil .AND. nAttrLen >= nDirPos
         aAttr[nDirPos] := aFileInfo[F_ATTR]
      EndIf

   Next

   Return nDirLen
