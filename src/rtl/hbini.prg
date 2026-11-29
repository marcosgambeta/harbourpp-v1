//
// Handling .ini files
//
// Copyright 2002 Giancarlo Niccolai <gian@niccolai.ws>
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

// This small procedure reads a .ini file in the standard .ini format into
// an hash array:
//    ; A line starting with a ';' is a comment
//    # Also, a '#' marks a comment up to the end of the line
//    [NewSection]
//    Variable=Value
//    OtherVariable: Value
//
// You can pass a list of "potential" .ini files in a ';' separated path;
// the first readable file will be loaded.
//
// On error, the function returns NIL. On success, you will have an hash
// array of this form:
//
//    {"MAIN" => {"Key1" => "Val1", ... , "KeyN" => "ValN"},
//     "Section1" => {"Key1" => "Val1", ... , "KeyN" => "ValN"},
//     ...
//     "SectionN" => {"Key1" => "Val1", ... , "KeyN" => "ValN"}
//    }
//
// 'MAIN' is the default section (variables that are declared without a section).

#include "fileio.ch"

STATIC s_cLineComment := ";"
STATIC s_cHalfLineComment := "#"

Procedure hb_iniSetComment(cLc, cHlc)

   If hb_IsString(cLc)
      s_cLineComment := cLc
   EndIf

   If hb_IsString(cHlc)
      s_cHalfLineComment := cHlc
   EndIf

   Return

Function hb_iniNew(lAutoMain)

   Local hIni := {=>}

   If hb_defaultValue(lAutoMain, True)
      hIni["MAIN"] := {=>}
   EndIf

   Return hIni

Function hb_iniRead(cFileSpec, lKeyCaseSens, cSplitters, lAutoMain)
   Return hb_iniReadStr(IIf(hb_IsString(cFileSpec), hb_iniFileLow(cFileSpec), ""), lKeyCaseSens, cSplitters, lAutoMain)

Function hb_iniReadStr(cData, lKeyCaseSens, cSplitters, lAutoMain)

   Local hIni := {=>}

   // Default case sensitiveness for keys
   hb_default(@lKeyCaseSens, True)
   hb_default(@lAutoMain, True)

   hb_HCaseMatch(hIni, lKeyCaseSens)

   If lAutoMain
      hIni["MAIN"] := {=>}
   EndIf

   Return hb_iniStringLow(hIni, hb_defaultValue(cData, ""), lKeyCaseSens, hb_defaultValue(cSplitters, "="), lAutoMain)

Static Function hb_iniFileLow(cFileSpec)

   Local cFile
   Local nLen
   Local hFile
   Local cData
   Local aFiles := hb_ATokens(cFileSpec, hb_osPathListSeparator())

   If Empty(aFiles)
      aFiles := {cFileSpec}
   EndIf

   hFile := F_ERROR
   For Each cFile In aFiles
      If !Empty(cFile) .AND. hb_FileExists(cFile)
         If (hFile := FOpen(cFile)) != F_ERROR
            Exit
         EndIf
      EndIf
   Next

   If hFile == F_ERROR
      Return ""
   EndIf

   // we'll read the whole file, then we'll break it in lines.
   cData := Space(FSeek(hFile, 0, FS_END))
   FSeek(hFile, 0, FS_SET)
   nLen := FRead(hFile, @cData, hb_BLen(cData))
   cData := hb_BLeft(cData, nLen)
   FClose(hFile)

   Return cData

Static Function hb_iniStringLow(hIni, cData, lKeyCaseSens, cSplitters, lAutoMain)

   Local aKeyVal
   Local hCurrentSection
   Local cLine
   Local reComment
   Local reInclude
   Local reSection
   Local reSplitters

   reComment := hb_regexComp(s_cHalfLineComment + "|^[ \t]*" + s_cLineComment)
   reInclude := hb_regexComp("include (.*)")
   reSection := hb_regexComp("[[](.*)[]]")
   reSplitters := hb_regexComp(cSplitters)

   // Always begin with the 'MAIN' section
   hCurrentSection := IIf(lAutoMain, hIni["MAIN"], hIni)

   cLine := ""
   For Each cData In hb_ATokens(cData, True)
      cLine += AllTrim(cData)

      // Sum up lines terminating with "<space>||" ...
      If Right(cLine, 3) == " ||"
         cLine := hb_StrShrink(cLine, 2)
         // ... but proceed if stream over
         If !cData:__enumIsLast()
            Loop
         EndIf
      EndIf

      // Skip void lines
      If Empty(cLine)
         Loop
      EndIf

      // remove eventual comments
      If !Empty(aKeyVal := hb_regexSplit(reComment, cLine))
         If Empty(cLine := AllTrim(aKeyVal[1]))
            // Skip all comment lines
            Loop
         EndIf
      EndIf

      // Is it an "INCLUDE" statement ?
      If !Empty(aKeyVal := hb_regex(reInclude, cLine))
         // ignore void includes
         aKeyVal[2] := AllTrim(aKeyVal[2])
         If Len(aKeyVal[2]) == 0
            Loop
         EndIf
         hb_iniStringLow(hIni, hb_iniFileLow(aKeyVal[2]), lKeyCaseSens, cSplitters, lAutoMain)
      // Is it a NEW section?
      ElseIf !Empty(aKeyVal := hb_regex(reSection, cLine))
         cLine := AllTrim(aKeyVal[2])
         If Len(cLine) != 0
            hCurrentSection := {=>}
            If !lKeyCaseSens
               cLine := Upper(cLine)
            EndIf
            hIni[cLine] := hCurrentSection
         EndIf
      // Is it a valid key
      ElseIf Len(aKeyVal := hb_regexSplit(reSplitters, cLine, NIL, NIL, 1)) == 1
         // TODO: Signal error
      Else
         // If not case sensitive, use upper keys
         If !lKeyCaseSens
            aKeyVal[1] := Upper(aKeyVal[1])
         EndIf
         hCurrentSection[AllTrim(aKeyVal[1])] := AllTrim(aKeyVal[2])
      EndIf

      cLine := ""
   Next

   Return hIni

Function hb_iniWrite(xFileName, hIni, cCommentBegin, cCommentEnd, lAutoMain)

   Local hFile
   Local lClose
   Local cBuffer

   cBuffer := hb_iniWriteStr(hIni, cCommentBegin, cCommentEnd, lAutoMain)

   If !hb_IsString(cBuffer)
      Return False
   EndIf

   If hb_IsString(xFileName)
      hFile := FCreate(xFileName)
      lClose := True
   ElseIf hb_IsNumeric(xFileName)
      hFile := xFileName
      lClose := False
   Else
      Return False
   EndIf

   If hFile == F_ERROR
      Return False
   EndIf

   If FWrite(hFile, cBuffer) != hb_BLen(cBuffer)
      If lClose
         FClose(hFile)
      EndIf
      Return False
   EndIf

   If lClose
      FClose(hFile)
   EndIf

   Return True

Function hb_iniWriteStr(hIni, cCommentBegin, cCommentEnd, lAutoMain)

   Local cNewLine := hb_eol()
   Local cSection
   Local cBuffer := ""

   If !hb_IsHash(hIni)
      Return Nil
   EndIf

   If hb_IsString(cCommentBegin) .AND. !Empty(cCommentBegin)
      cBuffer += cCommentBegin + cNewLine
   EndIf

   hb_default(@lAutoMain, True)

   // Fix if lAutoMain is True but I haven't a MAIN section
   If lAutoMain .AND. !("MAIN" $ hIni)
      lAutoMain := False
   EndIf

   // Write top-level section
   If lAutoMain
      // When lAutoMain is on, write the 'main' section
      hb_HEval(hIni["MAIN"], {|cKey, xVal|cBuffer += hb_CStr(cKey) + "=" + hb_CStr(xVal) + cNewLine})
   Else
      // When lAutoMain is off, just write all the top-level variables.
      hb_HEval(hIni, {|cKey, xVal|IIf(hb_IsHash(xVal), /* nothing */, cBuffer += hb_CStr(cKey) + "=" + hb_CStr(xVal) + cNewLine)})
   EndIf

   For Each cSection In hIni

      // Avoid re-processing 'MAIN' section
      If lAutoMain
         // When lAutoMain is on, skip section named 'MAIN'
         If cSection:__enumKey == "MAIN"
            Loop
         EndIf
      Else
         // When lAutoMain is off, skip all the top-level variables.
         If !hb_IsHash(cSection)
            Loop
         EndIf
      EndIf

      cBuffer += cNewLine + "[" + hb_CStr(cSection:__enumKey) + "]" + cNewLine

      hb_HEval(cSection, {|cKey, xVal|cBuffer += hb_CStr(cKey) + "=" + hb_CStr(xVal) + cNewLine})
   Next

   If hb_IsString(cCommentEnd) .AND. !Empty(cCommentEnd)
      cBuffer += cCommentEnd + cNewLine
   EndIf

   Return IIf(Empty(cBuffer), NIL, cBuffer)
