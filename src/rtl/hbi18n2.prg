//
// I18N helper functions to manage .pot files
//
// Copyright 2009 Przemyslaw Czerpak <druzus / at / priv.onet.pl>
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

#include "fileio.ch"

#define _I18N_NONE         0
#define _I18N_CONTEXT      1
#define _I18N_MSGID        2
#define _I18N_MSGSTR       3
#define _I18N_PLURAL       4
#define _I18N_SOURCE       5

#define _I18N_ITEM         {"", {}, {}, False, Nil}

#define _I18N_EOL          Chr(10)
#define _I18N_DELIM        (Chr(0) + Chr(3) + Chr(0))

Static Function __i18n_fileName(cFileName)

   If Set(_SET_DEFEXTENSIONS)
      cFileName := hb_FNameExtSetDef(cFileName, ".pot")
   EndIf

   Return cFileName

Static Function __i18n_strEncode(cStr)
   Return SubStr(hb_StrToExp(cStr, True), 2)

Static Function __i18n_strDecode(cLine, cValue, lCont)

   Local lRet := False
   Local cText

   cText := hb_StrCDecode(cLine, @lCont)
   If cText != Nil
      lRet := True
      If cValue == Nil
         cValue := cText
      Else
         cValue += cText
      EndIf
   EndIf

   Return lRet

#define _BOM_VALUE      0xFEFF
#define _UTF8_BOM       hb_utf8Chr(_BOM_VALUE) // e"\xEF\xBB\xBF"

Function __i18n_potArrayLoad(cFile, /* @ */ cErrorMsg)

   Local cLine
   Local cValue
   Local nMode
   Local nIndex
   Local nOldIndex
   Local nLine
   Local n
   Local aTrans
   Local aItem
   Local aLines
   Local lCont
   Local hFile

   __i18n_fileName(@cFile)
   If (hFile := FOpen(cFile)) == F_ERROR
      cErrorMsg := hb_StrFormat("cannot open file: %1$s", cFile)
      Return Nil
   EndIf
   cValue := Space(FSeek(hFile, 0, FS_END))
   FSeek(hFile, 0, FS_SET)
   n := FRead(hFile, @cValue, hb_BLen(cValue))
   FClose(hFile)
   If n != hb_BLen(cValue)
      cErrorMsg := hb_StrFormat("cannot read from file: %1$s", cFile)
      Return Nil
   EndIf
   // Strip UTF-8 BOM
   If hb_utf8Asc(cValue) == _BOM_VALUE
      cValue := SubStr(cValue, Len(_UTF8_BOM) + 1)
   EndIf
   If !hb_eol() == _I18N_EOL
      cValue := StrTran(cValue, hb_eol(), _I18N_EOL)
   EndIf
   If !hb_eol() == Chr(13) + Chr(10)
      cValue := StrTran(cValue, Chr(13) + Chr(10), _I18N_EOL)
   EndIf
   aLines := hb_ATokens(cValue, _I18N_EOL)

   cErrorMsg := Nil
   lCont := False
   nLine := 0
   nIndex := 1
   nMode := _I18N_NONE
   aTrans := {}
   aItem := _I18N_ITEM
   cValue := Nil
   For Each cLine In aLines
      cLine := AllTrim(cLine)
      ++nLine
      If lCont
         cValue += hb_eol()
      Else
         If hb_LeftEq(cLine, "#") .AND. nMode == _I18N_NONE
            If hb_LeftEq(cLine, "#:")   // source code references
               If Empty(aItem[_I18N_SOURCE])
                  aItem[_I18N_SOURCE] := ""
               Else
                  aItem[_I18N_SOURCE] += " "
               EndIf
               aItem[_I18N_SOURCE] += StrTran(LTrim(SubStr(cLine, 3)), "\", "/")
#if 0
            ElseIf hb_LeftEq(cLine, "#,")  // flags
               cLine := LTrim(SubStr(cLine, 3))
               If cLine == "c-format"
               Else
                  cErrorMsg := hb_StrFormat("unsupported flag: %1$s", cLine)
                  Exit
               EndIf
#endif
            EndIf
            cLine := ""
         ElseIf hb_LeftEq(cLine, "msgctxt ") .AND. nMode == _I18N_NONE
            cLine := LTrim(SubStr(cLine, 9))
            nMode := _I18N_CONTEXT
            cValue := Nil
         ElseIf hb_LeftEq(cLine, "msgid ") .AND. (nMode == _I18N_NONE .OR. nMode == _I18N_CONTEXT)
            nIndex := 1
            cLine := LTrim(SubStr(cLine, 7))
            If nMode == _I18N_CONTEXT
               If cValue == Nil
                  cErrorMsg := "undefined msgctxt value"
                  Exit
               EndIf
               aItem[_I18N_CONTEXT] := cValue
            EndIf
            nMode := _I18N_MSGID
            cValue := Nil
         ElseIf hb_LeftEq(cLine, "msgid_plural") .AND. nMode == _I18N_MSGID
            nOldIndex := nIndex
            nIndex := 2
            n := 13
            If IsDigit(SubStr(cLine, n, 1))
               nIndex := Val(SubStr(cLine, n)) + 1
               If nIndex < 1
                  cErrorMsg := "wrong plural form index"
                  Exit
               EndIf
               Do While IsDigit(SubStr(cLine, n, 1))
                  ++n
               EndDo
            EndIf
            If nIndex != nOldIndex + 1
               cErrorMsg := "wrong plural form index"
               Exit
            EndIf
            If cValue == Nil
               cErrorMsg := "undefined msgid value"
               Exit
            EndIf
            aItem[_I18N_PLURAL] := True
            AAdd(aItem[_I18N_MSGID], cValue)
            cLine := LTrim(SubStr(cLine, n))
            cValue := Nil
         ElseIf hb_LeftEq(cLine, "msgstr ") .AND. nMode == _I18N_MSGID
            nIndex := 0
            cLine := LTrim(SubStr(cLine, 8))
            nMode := _I18N_MSGSTR
            If cValue == Nil
               cErrorMsg := "undefined msgid value"
               Exit
            EndIf
            AAdd(aItem[_I18N_MSGID], cValue)
            cValue := Nil
         ElseIf hb_LeftEq(cLine, "msgstr[") .AND. (nMode == _I18N_MSGID .OR. nMode == _I18N_MSGSTR)
            nOldIndex := IIf(nMode == _I18N_MSGSTR, nIndex, -1)
            nIndex := 0
            n := 8
            If IsDigit(SubStr(cLine, n, 1))
               nIndex := Val(SubStr(cLine, n))
               Do While IsDigit(SubStr(cLine, n, 1))
                  ++n
               EndDo
            EndIf
            Do While SubStr(cLine, n, 1) == " "
               ++n
            EndDo
            If !SubStr(cLine, n, 1) == "]"
               nIndex := -1
            EndIf
            cLine := LTrim(SubStr(cLine, n + 1))
            If nIndex < 0 .OR. nIndex != nOldIndex + 1
               cErrorMsg := "wrong translation index"
               Exit
            EndIf
            If cValue == Nil
               cErrorMsg := hb_StrFormat("undefined %1$s value", IIf(nMode == _I18N_MSGID, "msgid", "msgstr"))
               Exit
            EndIf
            aItem[_I18N_PLURAL] := True
            AAdd(aItem[nMode], cValue)
            nMode := _I18N_MSGSTR
            cValue := Nil
         ElseIf Empty(cLine) .AND. nMode == _I18N_MSGSTR
            If cValue == Nil
               cErrorMsg := "undefined msgstr value"
               Exit
            EndIf
            AAdd(aItem[_I18N_MSGSTR], cValue)
            AAdd(aTrans, aItem)
            aItem := _I18N_ITEM
            nMode := _I18N_NONE
            cValue := Nil
         EndIf
      EndIf

      If lCont .OR. !Empty(cLine)
         If (nMode != _I18N_CONTEXT .AND. nMode != _I18N_MSGID .AND. nMode != _I18N_MSGSTR) .OR. !__i18n_strDecode(cLine, @cValue, @lCont)
            cErrorMsg := "unrecognized line"
            Exit
         EndIf
      EndIf
   Next

   If cErrorMsg == Nil
      If lCont
         cErrorMsg := "unclosed string"
      ElseIf nMode == _I18N_MSGSTR
         If cValue == Nil
            cErrorMsg := "undefined msgstr value"
         Else
            AAdd(aItem[_I18N_MSGSTR], cValue)
            AAdd(aTrans, aItem)
         EndIf
      ElseIf nMode != _I18N_NONE
         cErrorMsg := "unclosed translation definition"
      EndIf
   EndIf
   If cErrorMsg == Nil .AND. Empty(aTrans)
      cErrorMsg := "cannot find any translation rules"
   EndIf

   If cErrorMsg != Nil
      cErrorMsg := hb_StrFormat("%1$s:%2$d;%3$s", cFile, nLine, cErrorMsg)
      aTrans := Nil
   EndIf

   Return aTrans

Static Function __i18n_IsBOM_UTF8(cFileName)

   Local fhnd
   Local cBuffer

   If (fhnd := FOpen(cFileName)) != F_ERROR
      cBuffer := hb_FReadLen(fhnd, hb_BLen(_UTF8_BOM))
      FClose(fhnd)
      If cBuffer == _UTF8_BOM
         Return True
      EndIf
   EndIf

   Return False

Function __i18n_potArraySort(aTrans)
   Return ASort(aTrans, Nil, Nil, {|item1, item2|__i18n_ItemToStr(item1) < __i18n_ItemToStr(item2)})

Static Function __i18n_ItemToStr(item)

   Local cSource := item[_I18N_SOURCE]
   Local tmp

   hb_default(@cSource, "")

   // first source occurrence
   If (tmp := At(" ", cSource)) > 0
      cSource := Left(cSource, tmp - 1)
   EndIf

   If (tmp := RAt(":", cSource)) > 0
      cSource := "~" + Left(cSource, tmp - 1) + Str(Val(SubStr(cSource, tmp + 1)), 10, 0)
   EndIf

   Return cSource + item[_I18N_MSGID][1]

Function __i18n_potArrayClean(aTrans, lKeepSource, lKeepVoidTranslations, bTransformTranslation)

   Local item
   Local cString
   Local lVoid
   Local tmp

   hb_default(@lKeepSource, True)
   hb_default(@lKeepVoidTranslations, True)

   For Each item In aTrans
      If hb_IsEvalItem(bTransformTranslation)
         For Each cString In item[_I18N_MSGSTR]
            tmp := Eval(bTransformTranslation, cString, item[_I18N_MSGID][cString:__enumIndex()])
            If hb_IsString(tmp)
               cString := tmp
            EndIf
         Next
      EndIf
      If !lKeepSource
         item[_I18N_SOURCE] := ""
      EndIf
   Next

   If !lKeepVoidTranslations
      For Each item In aTrans DESCEND
         lVoid := True
         For Each cString In item[_I18N_MSGSTR]
            If !Empty(cString) .AND. !cString == item[_I18N_MSGID][cString:__enumIndex()]
               lVoid := False
               Exit
            EndIf
         Next
         If lVoid
            hb_ADel(item:__enumBase(), item:__enumIndex(), True)
            Loop
         EndIf
      Next
   EndIf

   Return aTrans

Function __i18n_potArraySave(cFile, aTrans, /* @ */ cErrorMsg, lVersionNo, lSourceRef)

   Local aItem
   Local hFile
   Local lRet
   Local lPlural
   Local cEOL
   Local cPOT
   Local cFlg
   Local msg

   hb_default(@lVersionNo, True)
   hb_default(@lSourceRef, True)

   lRet := False
   cEOL := hb_eol()
   cFlg := "#, c-format" + cEOL
   cPOT := IIf(hb_FileExists(cFile) .AND. __i18n_IsBOM_UTF8(cFile), _UTF8_BOM + cEOL, "") + ; // Put it in separate line to less confuse non-BOM aware parsers
      "#" + cEOL + ;
      "# This file is generated by " + IIf(lVersionNo, hb_Version(), "Harbour") + cEOL + ;
      "#" + cEOL
   For Each aItem In aTrans
      cPOT += cEOL
      If lSourceRef .AND. !Empty(aItem[_I18N_SOURCE])
         cPOT += "#: "
         cPOT += aItem[_I18N_SOURCE]
         cPOT += cEOL
      EndIf
      cPOT += cFlg
      If !aItem[_I18N_CONTEXT] == ""
         cPOT += "msgctxt "
         cPOT += __i18n_strEncode(aItem[_I18N_CONTEXT])
         cPOT += cEOL
      EndIf
      For Each msg In aItem[_I18N_MSGID]
         Switch msg:__enumIndex()
         Case 1
            cPOT += "msgid "
            Exit
         Case 2
            cPOT += "msgid_plural "
            Exit
         Otherwise
            cPOT += "msgid_plural" + hb_ntos(msg:__enumIndex() - 1) + " "
         EndSwitch
         cPOT += __i18n_strEncode(msg)
         cPOT += cEOL
      Next
      lPlural := aItem[_I18N_PLURAL] .OR. Len(aItem[_I18N_MSGSTR]) > 1
      For Each msg In aItem[_I18N_MSGSTR]
         If lPlural
            cPOT += "msgstr[" + hb_ntos(msg:__enumIndex() - 1) + "] "
         Else
            cPOT += "msgstr "
         EndIf
         cPOT += __i18n_strEncode(msg)
         cPOT += cEOL
      Next
   Next

   __i18n_fileName(@cFile)
   If (hFile := FCreate(cFile)) == F_ERROR
      cErrorMsg := hb_StrFormat("cannot create translation file: %1$s", cFile)
   ElseIf FWrite(hFile, cPOT) != hb_BLen(cPOT)
      cErrorMsg := hb_StrFormat("cannot write to file: %1$s", cFile)
   Else
      cErrorMsg := Nil
      lRet := True
   EndIf
   FClose(hFile)

   Return lRet

Function __i18n_potArrayToHash(aTrans, lEmpty, hI18N)

   Local aItem
   Local cContext
   Local hTrans
   Local hContext

   hb_default(@lEmpty, False)
   If !hb_IsHash(hI18N)
      hI18N := {"CONTEXT" => {"" => {=>}}}
   EndIf
   hTrans := hI18N["CONTEXT"]

   For Each aItem In aTrans
      If lEmpty .OR. !Empty(aItem[_I18N_MSGSTR][1])
         cContext := aItem[_I18N_CONTEXT]
         If cContext $ hTrans
            hContext := hTrans[cContext]
         Else
            hTrans[cContext] := hContext := {=>}
         EndIf
         If Empty(aItem[_I18N_MSGSTR][1])
            If !aItem[_I18N_MSGID][1] $ hContext
               hContext[aItem[_I18N_MSGID][1]] := IIf(aItem[_I18N_PLURAL], AClone(aItem[_I18N_MSGID]), aItem[_I18N_MSGID][1])
            EndIf
         Else
            hContext[aItem[_I18N_MSGID][1]] := IIf(aItem[_I18N_PLURAL], AClone(aItem[_I18N_MSGSTR]), aItem[_I18N_MSGSTR][1])
         EndIf
      EndIf
   Next

   Return hI18N

Function __i18n_potArrayTrans(aTrans, hI18N)

   Local aItem
   Local hContext
   Local cContext
   Local hTrans
   Local xTrans

   hTrans := hI18N["CONTEXT"]

   For Each aItem In aTrans
      cContext := aItem[_I18N_CONTEXT]
      If cContext $ hTrans
         hContext := hTrans[cContext]
         If Empty(aItem[_I18N_MSGSTR][1])
            If aItem[_I18N_MSGID][1] $ hContext
               xTrans := hContext[aItem[_I18N_MSGID][1]]
               If aItem[_I18N_PLURAL]
                  aItem[_I18N_MSGSTR] := IIf(hb_IsArray(xTrans), AClone(xTrans), {xTrans})
               Else
                  aItem[_I18N_MSGSTR] := IIf(hb_IsArray(xTrans), {xTrans[1]}, {xTrans})
               EndIf
            EndIf
         EndIf
      EndIf
   Next

   Return aTrans

Function __i18n_hashJoin(hTrans, hTrans2)

   Local hContext
   Local hCtx
   Local hDstCtx
   Local xTrans

   hContext := hTrans["CONTEXT"]
   For Each hCtx In hTrans2["CONTEXT"]
      If hCtx:__enumKey() $ hContext
         hDstCtx := hContext[hCtx:__enumKey()]
         For Each xTrans In hCtx
            If !Empty(xTrans) .AND. (!xTrans:__enumKey() $ hDstCtx .OR. Empty(hDstCtx[xTrans:__enumKey()]))
               hDstCtx[xTrans:__enumKey()] := IIf(hb_IsArray(xTrans), AClone(xTrans), xTrans)
            EndIf
         Next
      Else
         hContext[hCtx:__enumKey()] := hb_HClone(hCtx)
      EndIf
   Next

   Return hTrans

Function __i18n_potArrayJoin(aTrans, aTrans2, hIndex)

   Local aItem
   Local aDest
   Local aSrc
   Local ctx

   If !hb_IsHash(hIndex)
      hIndex := {=>}
      For Each aItem In aTrans
         ctx := aItem[_I18N_CONTEXT] + _I18N_DELIM + aItem[_I18N_MSGID][1]
         hIndex[ctx] := aItem:__enumIndex()
      Next
   EndIf

   For Each aItem In aTrans2
      ctx := aItem[_I18N_CONTEXT] + _I18N_DELIM + aItem[_I18N_MSGID][1]
      If ctx $ hIndex
         aDest := aTrans[hIndex[ctx]]
         If aItem[_I18N_PLURAL]
            aDest[_I18N_PLURAL] := True
         EndIf
         If !Empty(aItem[_I18N_SOURCE])
            If Empty(aDest[_I18N_SOURCE])
               aDest[_I18N_SOURCE] := aItem[_I18N_SOURCE]
            Else
               aSrc := hb_ATokens(aDest[_I18N_SOURCE])
               For Each ctx In hb_ATokens(aItem[_I18N_SOURCE])
                  If hb_AScan(aSrc, ctx, Nil, Nil, True) == 0
                     aDest[_I18N_SOURCE] += " "
                     aDest[_I18N_SOURCE] += ctx
                  EndIf
               Next
            EndIf
         EndIf
         If !Empty(aItem[_I18N_MSGSTR]) .AND. (Empty(aDest[_I18N_MSGSTR]) .OR. (Len(aDest[_I18N_MSGSTR]) == 1 .AND. Empty(aDest[_I18N_MSGSTR][1])))
            aDest[_I18N_MSGSTR] := AClone(aItem[_I18N_MSGSTR])
         EndIf
      Else
         AAdd(aTrans, AClone(aItem))
         hIndex[ctx] := Len(aTrans)
      EndIf
   Next

   Return aTrans

Function hb_i18n_LoadPOT(cFile, pI18N, cErrorMsg)

   Local aTrans
   Local hI18N

   If (aTrans := __i18n_potArrayLoad(cFile, @cErrorMsg)) != Nil
      If hb_IsPointer(pI18N)
         hI18N := __i18n_hashTable(pI18N)
      EndIf
      If hI18N == Nil
         pI18N := __i18n_hashTable(__i18n_potArrayToHash(aTrans))
      Else
         __i18n_potArrayToHash(aTrans, __i18n_hashTable(pI18N))
      EndIf
   EndIf

   Return pI18N

Function hb_i18n_SavePOT(cFile, pI18N, /* @ */ cErrorMsg)

   Local hI18N
   Local hFile
   Local lRet := True
   Local cEOL
   Local cPOT
   Local cFlg
   Local context
   Local trans
   Local msgctxt
   Local msgstr

   If hb_IsPointer(pI18N)
      hI18N := __i18n_hashTable(pI18N)
   EndIf
   If hI18N == Nil
      cErrorMsg := "wrong translation set item"
      lRet := False
   Else
      cEOL := hb_eol()
      cFlg := "#, c-format" + cEOL
      cPOT := "#" + cEOL + "# This file is generated by " + hb_Version() + cEOL + "#" + cEOL
      For Each context In hI18N["CONTEXT"]
         msgctxt := IIf(context:__enumKey() == "", Nil, "msgctxt " + __i18n_strEncode(context:__enumKey()) + cEOL)
         For Each trans In context
            cPOT += cEOL + cFlg
            If msgctxt != Nil
               cPOT += msgctxt
            EndIf
            cPOT += "msgid "
            cPOT += __i18n_strEncode(trans:__enumKey())
            cPOT += cEOL
            If hb_IsArray(trans)
               For Each msgstr In trans
                  cPOT += "msgstr["
                  cPOT += hb_ntos(msgstr:__enumIndex() - 1)
                  cPOT += "] "
                  cPOT += __i18n_strEncode(msgstr)
                  cPOT += cEOL
               Next
            Else
               cPOT += "msgstr "
               cPOT += __i18n_strEncode(trans)
               cPOT += cEOL
            EndIf
         Next
      Next

      __i18n_fileName(@cFile)
      If (hFile := FCreate(cFile)) == F_ERROR
         cErrorMsg := hb_StrFormat("cannot create translation file: %1$s", cFile)
         lRet := False
      ElseIf FWrite(hFile, cPOT) != hb_BLen(cPOT)
         cErrorMsg := hb_StrFormat("cannot write to file: %1$s", cFile)
         lRet := False
      Else
         cErrorMsg := Nil
      EndIf
      FClose(hFile)

   EndIf

   Return lRet
