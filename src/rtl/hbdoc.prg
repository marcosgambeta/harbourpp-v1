//
// HBDOC reader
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

#include "directry.ch"
#include "fileio.ch"
#include "hbserial.ch"

#define _HBDOC_SRC_SUBDIR       "doc"
#define _HBDOC_SRC_EXT          ".txt"

#define _HBDOC_ADD_MSG(a, m)  If hb_IsArray(a); AAdd(a, m); EndIf

Request hb_ZCompress

Function __hbdoc_FromSource(cFile, aErrMsg)

   Local aEntry := {}

   If hb_IsString(cFile)
      __hbdoc__read_stream(aEntry, cFile, "(stream)", Nil, aErrMsg)
   EndIf

   Return aEntry

Function __hbdoc_DirLastModified(cDir)

   Local aFile
   Local cDocDir
   Local aDocFile
   Local tDoc
   Local tLast := 0d0

   If hb_IsString(cDir)

      cDir := hb_DirSepAdd(cDir)

      If hb_DirExists(cDir + _HBDOC_SRC_SUBDIR)

         For Each aFile In Directory(cDir + _HBDOC_SRC_SUBDIR + hb_ps() + hb_osFileMask(), "D")
            If "D" $ aFile[F_ATTR] .And. !(aFile[F_NAME] == ".") .And. !(aFile[F_NAME] == "..")

               cDocDir := cDir + _HBDOC_SRC_SUBDIR + hb_ps() + aFile[F_NAME]

               For Each aDocFile In Directory(cDocDir + hb_ps() + "*" + _HBDOC_SRC_EXT)
                  If hb_FGetDateTime(cDocDir + hb_ps() + aDocFile[F_NAME], @tDoc) .And. tLast < tDoc
                     tLast := tDoc
                  EndIf
               Next
            EndIf
         Next
      EndIf
   EndIf

   Return tLast

Function __hbdoc_LoadDir(cDir, cName, aErrMsg)

   Local hMeta
   Local nCount
   Local aFile
   Local aEntry

   If hb_IsString(cDir)

      cDir := hb_DirSepAdd(cDir)

      If hb_DirExists(cDir + _HBDOC_SRC_SUBDIR)

         aEntry := {}
         hMeta := {=>}

         If hb_IsString(cName)
            hMeta["_COMPONENT"] := cName
         EndIf

         nCount := 0
         For Each aFile In Directory(cDir + _HBDOC_SRC_SUBDIR + hb_ps() + hb_osFileMask(), "D")
            If "D" $ aFile[F_ATTR] .And. !(aFile[F_NAME] == ".") .And. !(aFile[F_NAME] == "..")

               __hbdoc__read_langdir(aEntry, cDir + _HBDOC_SRC_SUBDIR + hb_ps() + aFile[F_NAME], hMeta, aErrMsg)
               ++nCount
            EndIf
         Next

         If nCount == 0
            _HBDOC_ADD_MSG(aErrMsg, hb_StrFormat("Warning: Component (%1$s) has no language subdirs", cDir))
         EndIf
      EndIf
   EndIf

   Return aEntry

Static Procedure __hbdoc__read_langdir(aEntry, cDir, hMeta, aErrMsg)

   Local aFile
   Local nCount

   hMeta["_LANG"] := hb_FNameName(hb_DirSepDel(cDir))

   nCount := 0
   For Each aFile In Directory(cDir + hb_ps() + "*" + _HBDOC_SRC_EXT)
      __hbdoc__read_file(aEntry, cDir + hb_ps() + aFile[F_NAME], hMeta, aErrMsg)
      ++nCount
   Next

   If nCount == 0
      _HBDOC_ADD_MSG(aErrMsg, hb_StrFormat("Warning: Component (%1$s) has no documentation files", cDir))
   EndIf

   Return

Static Procedure __hbdoc__read_file(aEntry, cFileName, hMeta, aErrMsg)

   Local aFilenameTemplateMap := { ;
      "FUNCTION"   => "func_"  , ;
      "C FUNCTION" => "cfunc_" , ;
      "CLASS"      => "class_" , ;
      "COMMAND"    => "cmd_"   , ;
      "PP"         => "pp_"    }
   Local tmp

   If "TEMPLATE" $ hMeta
      hb_HDel(hMeta, "TEMPLATE")
   EndIf

   // Preselect the default template based on source filename
   For Each tmp In aFilenameTemplateMap
      If hb_LeftEqI(cFileName, tmp)
         hMeta["TEMPLATE"] := tmp:__enumKey()
      EndIf
   Next

   hMeta["_DOCSOURCE"] := cFileName

   __hbdoc__read_stream(aEntry, MemoRead(cFileName), cFileName, hMeta, aErrMsg)

   Return

Static Procedure __hbdoc__read_stream(aEntry, cFile, cFileName, hMeta, aErrMsg)

   Local hEntry := Nil
   Local cLine
   Local cSection
   Local tmp
   Local nLine
   Local nStartCol

   cFile := StrTran(cFile, Chr(13))
   cFile := StrTran(cFile, Chr(9), " ")

   nLine := 0
   For Each cLine In hb_ATokens(cFile, Chr(10))

      cLine := SubStr(cLine, 4)
      ++nLine

      Switch AllTrim(cLine)
      Case "$DOC$"
         If hEntry != Nil
            _HBDOC_ADD_MSG(aErrMsg, hb_StrFormat("Warning: %1$s: %2$d: $DOC$ without $END$", cFileName, nLine))
         ElseIf !Empty(hEntry)
            AAdd(aEntry, hEntry)
         EndIf
         hEntry := {=>}
         If hb_IsHash(hMeta)
            For Each tmp In hMeta
               hEntry[tmp:__enumKey()] := tmp
            Next
         EndIf
         Exit
      Case "$END$"
         If hEntry == Nil
            _HBDOC_ADD_MSG(aErrMsg, hb_StrFormat("Warning: %1$s: %2$d: $END$ without $DOC$", cFileName, nLine))
         ElseIf !Empty(hEntry)
            AAdd(aEntry, hEntry)
         EndIf
         hEntry := Nil
         Exit
      Otherwise
         If hEntry == Nil
            // Ignore line outside entry. Don't warn, this is normal.
         ElseIf Left(LTrim(cLine), 1) == "$" .And. Right(RTrim(cLine), 1) == "$"
            cLine := AllTrim(cLine)
            cSection := SubStr(cLine, 2, Len(cLine) - 2)
            If cSection $ hEntry
               _HBDOC_ADD_MSG(aErrMsg, hb_StrFormat("Warning: %1$s: %2$d: Duplicate sections inside the same entry", cFileName, nLine))
            Else
               hEntry[cSection] := ""
            EndIf
         ElseIf !Empty(cSection)
            If Empty(hEntry[cSection])
               // some "heuristics" to detect in which column the real content starts,
               // we assume the first line of content is correct, and use this with all
               // consecutive lines. [vszakats]
               nStartCol := Len(cLine) - Len(LTrim(cLine)) + 1
            Else
               hEntry[cSection] += Chr(10)
            EndIf
            hEntry[cSection] += SubStr(cLine, nStartCol)
         ElseIf !Empty(cLine)
            _HBDOC_ADD_MSG(aErrMsg, hb_StrFormat("Warning: %1$s: %2$d: Content outside section", cFileName, nLine))
         EndIf
      EndSwitch
   Next

   If hEntry != Nil
      _HBDOC_ADD_MSG(aErrMsg, hb_StrFormat("Warning: %1$s: %2$d: $DOC$ without $END$", cFileName, nLine))
   EndIf

   Return

Function __hbdoc_ToSource(aEntry)

   Local cSource := ""
   Local hEntry
   Local item
   Local cLine
   Local cLineOut

   If hb_IsArray(aEntry)
      For Each hEntry In aEntry
         cSource += hb_eol()
         cSource += "/* $DOC$" + hb_eol()
         For Each item In hEntry
            If hb_IsString(item) .And. !hb_LeftEq(item:__enumKey(), "_")
               cSource += "   $" + item:__enumKey() + "$" + hb_eol()
               For Each cLine In hb_ATokens(StrTran(item, Chr(13)), Chr(10))
                  cLineOut := IIf(Len(cLine) == 0, "", Space(4) + cLine)
                  cSource += IIf(Empty(cLineOut), "", "  " + cLineOut) + hb_eol()
               Next
            EndIf
         Next
         cSource += "   $END$" + hb_eol()
         cSource += " */" + hb_eol()
      Next
   EndIf

   Return cSource

Function __hbdoc_FilterOut(cFile)

   Local lEntry := False
   Local cLine
   Local cOK := ""
   Local nToSkip := 0
   Local nEmpty := 0

   cFile := StrTran(cFile, Chr(13))
   cFile := StrTran(cFile, Chr(9), " ")

   For Each cLine In hb_ATokens(cFile, Chr(10))

      Switch AllTrim(SubStr(cLine, 4))
      Case "$DOC$"
         lEntry := True
         Exit
      Case "$END$"
         lEntry := False
         nToSkip := 1
         Exit
      Otherwise
         If !lEntry
            If nToSkip > 0
               nToSkip--
            Else
               If Empty(cLine)
                  nEmpty++
               Else
                  nEmpty := 0
               EndIf
               If nEmpty < 2
                  cOK += cLine
                  If !cLine:__enumIsLast()
                     cOK += hb_eol()
                  EndIf
               EndIf
            EndIf
         EndIf
      EndSwitch
   Next

   Return cOK

// 0xC0, 'H', 'B', 'D' followed two-byte version number in Little Endian order.
// Corresponding magic(5) rule:
//
//    0       string          \xc0HBD         Harbour Documentation
//    >4      leshort         x               version %d
//
// Until such time that the serialized format changes, and handling of
// previously-saved files is required, only a naive approach of using
// version 1 is taken.

#define _HBDOC_EXT       ".hbd"

#define _HBDOC_SIG_LEN   6
#define _HBDOC_SIGNATURE (hb_BChar(0xC0) + hb_BChar(0x48) + hb_BChar(0x42) + hb_BChar(0x44) + hb_BChar(0x01) + hb_BChar(0x00))

Function __hbdoc_SaveHBD(cFileName, aEntry)

   Local fhnd

   If hb_IsString(cFileName) .And. hb_IsArray(aEntry)

      If Set(_SET_DEFEXTENSIONS)
         cFileName := hb_FNameExtSetDef(cFileName, _HBDOC_EXT)
      EndIf

      If (fhnd := hb_FCreate(cFileName, Nil, FO_CREAT + FO_TRUNC + FO_READWRITE + FO_EXCLUSIVE)) != F_ERROR
         FWrite(fhnd, _HBDOC_SIGNATURE)
         FWrite(fhnd, hb_Serialize(aEntry, HB_SERIALIZE_COMPRESS))
         FClose(fhnd)
         Return True
      EndIf
   EndIf

   Return False

Function __hbdoc_LoadHBD(cFileName)

   Local fhnd
   Local aEntry := Nil
   Local cBuffer

   If hb_IsString(cFileName)

      If Set(_SET_DEFEXTENSIONS)
         cFileName := hb_FNameExtSetDef(cFileName, _HBDOC_EXT)
      EndIf

      If (fhnd := FOpen(cFileName)) != F_ERROR

         If hb_FReadLen(fhnd, _HBDOC_SIG_LEN) == _HBDOC_SIGNATURE

            cBuffer := Space(FSeek(fhnd, 0, FS_END) - _HBDOC_SIG_LEN)
            FSeek(fhnd, _HBDOC_SIG_LEN, FS_SET)
            FRead(fhnd, @cBuffer, hb_BLen(cBuffer))
            FClose(fhnd)

            aEntry := hb_Deserialize(cBuffer)
            cBuffer := Nil

            If !hb_IsArray(aEntry)
               aEntry := Nil
            EndIf
         Else
            FClose(fhnd)
         EndIf
      EndIf
   EndIf

   Return aEntry
