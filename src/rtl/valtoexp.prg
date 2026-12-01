//
// hb_ValToExp(), hb_CStr()
//
// Copyright 2007 Przemyslaw Czerpak <druzus / at / priv.onet.pl>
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

Function hb_CStr(xVal)

   Local v := ValType(xVal)

   Switch v
   Case "C"
   Case "M" ; Return xVal
   Case "N" ; Return Str(xVal)
   Case "D" ; Return IIf(Empty(xVal), "0d00000000", "0d" + DToS(xVal))
   Case "T" ; Return 't"' + hb_TSToStr(xVal, True) + '"'
   Case "L" ; Return IIf(xVal, ".T.", ".F.")
   Case "S" ; Return "@" + xVal:name + "()"
   Case "B" ; Return "{|| ... }"
   Case "O" ; Return "{ " + xVal:className() + " Object }"
   Case "A" ; Return "{ Array of " + hb_ntos(Len(xVal)) + " Items }"
   Case "H" ; Return "{ Hash of " + hb_ntos(Len(xVal)) + " Items }"
   Case "P" ; Return "<pointer>"
   Otherwise
      If xVal == Nil
         Return "NIL"
      EndIf
   EndSwitch

   Return "???:" + v

Function hb_ValToExp(xVal, lRaw)

   Return s_valToExp(xVal, hb_defaultValue(lRaw, False))

Static Function s_valToExp(xVal, lRaw, cInd, hRefs, cRefs, cObjs)

   Local cVal
   Local cKey
   Local cClass
   Local tmp
   Local v := ValType(xVal)

   Switch v
   Case "C"
   Case "M" ; Return hb_StrToExp(xVal)
   Case "N" ; Return hb_ntos(xVal)
   Case "D" ; Return IIf(Empty(xVal), "0d00000000", "0d" + DToS(xVal))
   Case "T" ; Return 't"' + hb_TSToStr(xVal, True) + '"'
   Case "L" ; Return IIf(xVal, ".T.", ".F.")
   Case "S" ; Return "@" + xVal:name + "()"
   Case "O"
      cClass := xVal:className()
   Case "A"
   Case "H"
      tmp := __vmItemID(xVal)
      If cInd == Nil
         cInd := cRefs := ""
         hRefs := {tmp => cInd}
      ElseIf tmp $ hRefs
         If !(cRefs == "")
            cRefs += ","
         EndIf
         cRefs += "{{" + cInd + "}," + hRefs[tmp] + "}"
         Return "NIL"
      Else
         hRefs[tmp] := "{" + cInd + "}"
         cInd += ","
      EndIf

      If v == "H"
         If Empty(xVal)
            cVal := "{=>}"
         Else
            cVal := "{"
            For Each tmp In xVal
               cKey := s_valToExp(tmp:__enumKey(), lRaw)
               cVal += IIf(tmp:__enumIsFirst(), "", ", ") + cKey + "=>" + s_valToExp(tmp, lRaw, cInd + cKey, hRefs, @cRefs, @cObjs)
            Next
            cVal += "}"
         EndIf
      Else
         cVal := "{"
         If !lRaw .And. v == "O"
            For Each tmp In __objGetIVars(xVal)
               cVal += IIf(tmp:__enumIsFirst(), '{"', ', {"') + ;
                       tmp[1] + '", ' + ;
                       s_valToExp(tmp[2], lRaw, cInd + hb_ntos(tmp:__enumIndex()) + ",2", hRefs, @cRefs, @cObjs) + "}"
            Next
         Else
            For Each tmp In xVal
               cVal += IIf(tmp:__enumIsFirst(), "", ", ") + s_valToExp(tmp, lRaw, cInd + hb_ntos(tmp:__enumIndex()), hRefs, @cRefs, @cObjs)
            Next
         EndIf
         cVal += "}"
      EndIf

      If v == "O"
         If cObjs == Nil
            cObjs := ""
         Else
            cObjs += ","
         EndIf
         cObjs += '{"' + cClass + '",'
         If !cInd == ""
            cObjs += "{" + hb_StrShrink(cInd) + "}"
         EndIf
         cObjs += "}"
      EndIf
      If cInd == ""
         If !Empty(cRefs)
            cVal := "__itemSetRef( " + cVal + ", {" + cRefs + "} )"
         EndIf
         If !Empty(cObjs)
            cVal := IIf(lRaw, "__itemSetObjRaw( ", "__itemSetObj( ") + cVal + ", {" + cObjs + "} )"
         EndIf
      EndIf
      Exit
   Case "P" ; Return "<pointer>"
   Case "B" ; Return "{|| ... }"
   Otherwise
      If xVal == Nil
         cVal := "NIL"
      Else
         cVal := "???:" + v
      EndIf
   EndSwitch

   Return cVal

Function __itemSetRef(xVal, aRefs)

   Local aRef

   For Each aRef In aRefs
      xVal[hb_ArrayToParams(aRef[1])] := IIf(aRef[2] == Nil, xVal, xVal[hb_ArrayToParams(aRef[2])])
   Next

   Return xVal

Function __itemSetObj(xVal, aObjs)

   Local aRef

   For Each aRef In aObjs
      __objRestoreIVars(IIf(aRef[2] == Nil, xVal, xVal[hb_ArrayToParams(aRef[2])]), aRef[1])
   Next

   Return xVal

Function __itemSetObjRaw(xVal, aObjs)

   Local aRef

   For Each aRef In aObjs
      __objSetClass(IIf(aRef[2] == Nil, xVal, xVal[hb_ArrayToParams(aRef[2])]), aRef[1])
   Next

   Return xVal
