//
// Get Class
//
// Copyright 2007-2008 Viktor Szakats (vszakats.net/harbour)
// Copyright 1999 Ignacio Ortiz de Zuniga <ignacio@fivetech.com>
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
#include "hblang.ch"

#include "color.ch"
#include "setcurs.ch"
#include "getexit.ch"
#include "inkey.ch"
#include "button.ch"

/* FIXME: ::Minus [vszakats] */

#define GET_CLR_UNSELECTED      0
#define GET_CLR_ENHANCED        1
#define GET_CLR_CAPTION         2
#define GET_CLR_ACCEL           3

/* NOTE: In CA-Cl*pper, TGET class does not inherit from any other classes. */

CREATE CLASS Get

   PROTECTED:

   /* === Start of CA-Cl*pper compatible TGet instance area === */
   VAR bBlock                           /* 01. */
   VAR xSubScript                       /* 02. */
   VAR cPicture                         /* 03. */
   VAR bPostBlock                       /* 04. */
   VAR bPreBlock                        /* 05. */
   VAR xCargo                           /* 06. */
   VAR cName                            /* 07. */
   VAR cInternal1     HIDDEN            /* 08. U2Bin(::nRow) + U2Bin(::nCol) + trash. Not implemented in Harbour. */
   VAR xExitState                       /* 09. */
   VAR bReader                          /* 10. */
#ifdef HB_COMPAT_C53
   VAR oControl                         /* 11. CA-Cl*pper 5.3 only. */
   VAR cCaption                 INIT "" /* 12. CA-Cl*pper 5.3 only. */
   VAR nCapCol                  INIT 0  /* 13. CA-Cl*pper 5.3 only. */
   VAR nCapRow                  INIT 0  /* 14. CA-Cl*pper 5.3 only. */
   VAR cMessage                 INIT "" /* 15. CA-Cl*pper 5.3 only. */
   VAR nDispLen                         /* 16. CA-Cl*pper 5.3 places it here. */
#endif
   VAR cType                            /* +1. Only accessible in CA-Cl*pper when ::hasFocus == True In CA-Cl*pper the field may contain random chars after the first one, which is the type. */
   VAR cBuffer                          /* +2. Only accessible in CA-Cl*pper when ::hasFocus == True */
   VAR xVarGet                          /* +3. Only accessible in CA-Cl*pper when ::hasFocus == True */
   /* === End of CA-Cl*pper compatible TGet instance area === */

   EXPORTED:

   VAR decPos         INIT 0   READONLY /* CA-Cl*pper NG says that it contains Nil, but in fact it contains zero. [vszakats] */
   VAR hasFocus       INIT False READONLY
   VAR original                READONLY
   VAR rejected       INIT False READONLY
   VAR typeOut        INIT False READONLY

   METHOD Init(nRow, nCol, bVarBlock, cVarName, cPicture, cColorSpec) /* NOTE: This method is a Harbour extension [vszakats] */

   METHOD assign()
   METHOD badDate()
   METHOD block(bBlock) SETGET
   ACCESS buffer METHOD getBuffer()
   ASSIGN buffer METHOD setBuffer(cBuffer)
   ACCESS changed METHOD getChanged()
   ASSIGN changed METHOD setChanged(lChanged)
   ACCESS clear METHOD getClear()
   ASSIGN clear METHOD setClear(lClear)
   ACCESS col METHOD getCol()
   ASSIGN col METHOD setCol(nCol)
   METHOD colorDisp(cColorSpec)
   ACCESS colorSpec METHOD getColorSpec()
   ASSIGN colorSpec METHOD setColorSpec(cColorSpec)
   METHOD display()
#ifdef HB_COMPAT_C53
   METHOD hitTest(nMRow, nMCol)
   METHOD control(oControl) SETGET    /* NOTE: Undocumented CA-Cl*pper 5.3 method. */
   METHOD message(cMessage) SETGET    /* NOTE: Undocumented CA-Cl*pper 5.3 method. */
   METHOD caption(cCaption) SETGET    /* NOTE: Undocumented CA-Cl*pper 5.3 method. */
   METHOD capRow(nCapRow) SETGET      /* NOTE: Undocumented CA-Cl*pper 5.3 method. */
   METHOD capCol(nCapCol) SETGET      /* NOTE: Undocumented CA-Cl*pper 5.3 method. */
#endif
   METHOD killFocus()
   ACCESS minus METHOD getMinus()
   ASSIGN minus METHOD setMinus(lMinus)
   METHOD name(cName) SETGET
   METHOD picture(cPicture) SETGET
   ACCESS pos METHOD getPos()
   ASSIGN pos METHOD setPos(nPos)
#ifdef HB_CLP_UNDOC
   METHOD reform()
#endif
   METHOD reset()
   ACCESS row METHOD getRow()
   ASSIGN row METHOD setRow(nRow)
   METHOD setFocus()
   METHOD type()
   METHOD undo()
   METHOD unTransform()
   METHOD updateBuffer()
   METHOD varGet()
   METHOD varPut(xValue)

   METHOD end()
   METHOD home()
   METHOD left()
   METHOD right()
   METHOD toDecPos()
   METHOD wordLeft()
   METHOD wordRight()

   METHOD backSpace()
   METHOD delete()
   METHOD delEnd()
   METHOD delLeft()
   METHOD delRight()
   METHOD delWordLeft()
   METHOD delWordRight()

   METHOD insert(cChar)
   METHOD overStrike(cChar)

   METHOD subScript(xValue) SETGET
   METHOD postBlock(xValue) SETGET
   METHOD preBlock(xValue) SETGET
   METHOD cargo(xValue) SETGET
   METHOD exitState(xValue) SETGET
   METHOD reader(xValue) SETGET

   PROTECTED:

#ifndef HB_COMPAT_C53
   VAR nDispLen                /* NOTE: This one is placed inside the instance area for CA-Cl*pper 5.3 [vszakats] */
#endif
   VAR cColorSpec
   VAR nPos           INIT 0
   VAR lChanged       INIT False
   VAR lClear         INIT False
   VAR nRow
   VAR nCol
   VAR lRejected      INIT False
   VAR lHideInput     INIT False
   VAR cStyle         INIT "*" /* NOTE: First char is to be used as mask character when :hideInput is True [vszakats] */
   VAR nMaxLen
   VAR lEdit          INIT False
   VAR nDispPos       INIT 1
   VAR nOldPos        INIT 0
   VAR nMaxEdit
   VAR lMinus         INIT False
   VAR lMinus2        INIT False
   VAR lMinusPrinted  INIT False
   VAR lSuppDisplay   INIT False

   VAR nPicLen
   VAR cPicMask       INIT ""
   VAR cPicFunc       INIT ""
   VAR lPicComplex    INIT False
   VAR lPicBlankZero  INIT False

   METHOD leftLow()
   METHOD rightLow()
   METHOD backSpaceLow()
   METHOD deleteLow()

   METHOD DeleteAll()
   METHOD IsEditable(nPos)
   METHOD Input(cChar)
   METHOD PutMask(xValue, lEdit)
   METHOD FirstEditable()
   METHOD LastEditable()

ENDCLASS

METHOD Get:assign()

   Local xValue

   If ::hasFocus
      xValue := ::unTransform()
      If ::cType == "C"
         xValue += SubStr(::original, Len(xValue) + 1)
      EndIf
      ::varPut(xValue)
   EndIf

   Return Self

METHOD Get:updateBuffer()

   If ::hasFocus
      ::cBuffer := ::PutMask(::varGet())
      ::xVarGet := ::original
      ::display()
   Else
      ::varGet()
   EndIf

   Return Self

METHOD Get:display()

   Local nOldCursor := SetCursor(SC_NONE)
   Local cBuffer
   Local nDispPos
   Local nRowPos
   Local nColPos
#ifdef HB_COMPAT_C53
   Local nPos
   Local cCaption
#endif

   If ::hasFocus
      cBuffer   := ::cBuffer
   Else
      ::cType   := ValType(::xVarGet := ::varGet())
      ::picture := ::cPicture
      cBuffer   := ::PutMask(::xVarGet)
   EndIf

   ::nMaxLen := Len(cBuffer)
   ::nDispLen := IIf(::nPicLen == Nil, ::nMaxLen, ::nPicLen)

   If ::cType == "N" .And. ::hasFocus .And. !::lMinusPrinted .And. ;
      ::decPos != 0 .And. ::lMinus2 .And. ;
      ::nPos > ::decPos .And. Val(Left(cBuffer, ::decPos - 1)) == 0

      /* Display "-." only in case when value on the left side of
         the decimal point is equal 0 */
      cBuffer := Stuff(cBuffer, ::decPos - 1, 2, "-.")
   EndIf

   If ::nDispLen != ::nMaxLen .And. ::nPos != 0 /* has scroll? */
      If ::nDispLen > 8
         nDispPos := Max(1, Min(::nPos - ::nDispLen + 4       , ::nMaxLen - ::nDispLen + 1))
      Else
         nDispPos := Max(1, Min(::nPos - Int(::nDispLen / 2), ::nMaxLen - ::nDispLen + 1))
      EndIf
   Else
      nDispPos := 1
   EndIf

#ifdef HB_COMPAT_C53

   /* Handle C5.3 caption. */

   If !Empty(::cCaption)

      cCaption := ::cCaption
      If (nPos := At("&", cCaption)) > 0
         If nPos == Len(cCaption)
            nPos := 0
         Else
            cCaption := Stuff(cCaption, nPos, 1, "")
         EndIf
      EndIf

      hb_DispOutAt(::nCapRow, ::nCapCol, cCaption, hb_ColorIndex(::cColorSpec, GET_CLR_CAPTION))
      If nPos > 0
         hb_DispOutAt(::nCapRow, ::nCapCol + nPos - 1, SubStr(cCaption, nPos, 1), hb_ColorIndex(::cColorSpec, GET_CLR_ACCEL))
      EndIf

      /* should we set fixed cursor position here?
       * The above code which can left cursor in the middle of shown screen
       * suggests that we shouldn't. If necessary please fix me.
       */
      /*
      nRowPos := ::nCapRow
      nColPos := ::nCapCol + Len(cCaption)
      */

   EndIf

#endif

   /* Display the GET */

   If !::lSuppDisplay .Or. nDispPos != ::nOldPos

      hb_DispOutAt(::nRow, ::nCol, ;
                   IIf(::lHideInput, PadR(Replicate(Left(::cStyle, 1), Len(RTrim(cBuffer))), ::nDispLen), SubStr(cBuffer, nDispPos, ::nDispLen)), ;
                   hb_ColorIndex(::cColorSpec, IIf(::hasFocus, GET_CLR_ENHANCED, GET_CLR_UNSELECTED)))

      nRowPos := ::nRow
      nColPos := ::nCol + Min(::nDispLen, Len(cBuffer))

      If Set(_SET_DELIMITERS) .And. !::hasFocus
#ifdef HB_COMPAT_C53
         hb_DispOutAt(nRowPos, ::nCol - 1, SubStr(Set(_SET_DELIMCHARS), 1, 1), hb_ColorIndex(::cColorSpec, GET_CLR_UNSELECTED))
         hb_DispOutAt(nRowPos, nColPos   , SubStr(Set(_SET_DELIMCHARS), 2, 1), hb_ColorIndex(::cColorSpec, GET_CLR_UNSELECTED))
#else
         /* NOTE: C5.2 will use the default color. We're replicating this here. [vszakats] */
         hb_DispOutAt(nRowPos, ::nCol - 1, SubStr(Set(_SET_DELIMCHARS), 1, 1))
         hb_DispOutAt(nRowPos, nColPos   , SubStr(Set(_SET_DELIMCHARS), 2, 1))
#endif
         ++nColPos
      EndIf
   EndIf

   If ::nPos != 0
      SetPos(::nRow, ::nCol + ::nPos - nDispPos)
   ElseIf nRowPos != Nil
      SetPos(nRowPos, nColPos)
   EndIf

   ::nOldPos := nDispPos
   ::lSuppDisplay := False

   SetCursor(nOldCursor)

   Return Self

/* ------------------------------------------------------------------------- */

METHOD Get:colorDisp(cColorSpec)

   ::colorSpec := cColorSpec
   ::display()

   Return Self

METHOD Get:end()

   Local nLastCharPos
   Local nPos
   Local nFor

   If ::hasFocus
      nLastCharPos := Len(RTrim(::cBuffer)) + 1
      /* check for spaces before non-template chars */
      If nLastCharPos > 2 .And. !::IsEditable(nLastCharPos - 1)
         For nFor := nLastCharPos - 2 To ::FirstEditable() Step -1
            If ::IsEditable(nFor)
               If Empty(SubStr(::cBuffer, nFor, 1))
                  nLastCharPos := nFor
               Else
                  Exit
               EndIf
            EndIf
         Next
      EndIf
      nLastCharPos := Min(nLastCharPos, ::nMaxEdit)
      If ::nPos < nLastCharPos .Or. ::nPos == ::LastEditable()
         nPos := nLastCharPos
      Else
         nPos := ::nMaxEdit
      EndIf
      For nFor := nPos To ::FirstEditable() Step -1
         If ::IsEditable(nFor)
            ::pos := nFor
            Exit
         EndIf
      Next
      ::lClear := False
      ::typeOut := (::nPos == 0)
      ::lSuppDisplay := True
      ::display()
   EndIf

   Return Self

METHOD Get:home()

   If ::hasFocus
      ::pos := ::FirstEditable()
      ::lClear := False
      ::typeOut := (::nPos == 0)
      ::lSuppDisplay := True
      ::display()
   EndIf

   Return Self

METHOD Get:reset()

   If ::hasFocus
      ::cBuffer  := ::PutMask(::varGet(), False)
      ::xVarGet  := ::original
      ::cType    := ValType(::xVarGet)
      ::pos      := ::FirstEditable() /* Simple 0 in CA-Cl*pper [vszakats] */
      ::lClear   := ("K" $ ::cPicFunc .Or. ::cType == "N")
      ::lEdit    := False
      ::lMinus   := False
      ::rejected := False
      ::typeOut  := !(::type $ "CNDTL") .Or. (::nPos == 0) /* Simple False in CA-Cl*pper [vszakats] */
      ::display()
   EndIf

   Return Self

METHOD Get:undo()

   If ::hasFocus
      If ::original != Nil
         ::varPut(::original)
      EndIf
      ::reset()
      ::lChanged := False
   EndIf

   Return Self

METHOD Get:setFocus()

   Local xVarGet

   If !::hasFocus

      xVarGet := ::xVarGet := ::varGet()

      ::hasFocus := True
      ::rejected := False

      ::original := xVarGet
      ::cType    := ValType(xVarGet)
      ::picture  := ::cPicture
      ::cBuffer  := ::PutMask(xVarGet, False)

      ::lChanged := False
      ::lClear   := ("K" $ ::cPicFunc .Or. ::cType == "N")
      ::lEdit    := False
      ::pos      := 1

      ::lMinusPrinted := False
      ::lMinus        := False

      If ::cType == "N"
         ::decPos := At(IIf("E" $ ::cPicFunc, ",", "."), ::cBuffer)
         If ::decPos == 0
            ::decPos := Len(::cBuffer) + 1
         EndIf
         ::lMinus2 := (::xVarGet < 0)
      Else
         ::decPos := 0 /* CA-Cl*pper NG says that it contains Nil, but in fact it contains zero. [vszakats] */
      EndIf

      ::display()
   EndIf

   Return Self

METHOD Get:killFocus()

   Local lHadFocus := ::hasFocus

   ::hasFocus := False
   ::nPos     := 0
   ::lClear   := False
   ::lMinus   := False
   ::lChanged := False
   ::decPos   := 0 /* CA-Cl*pper NG says that it contains Nil, but in fact it contains zero. [vszakats] */
   ::typeOut  := False

   If lHadFocus
      ::display()
   EndIf

   ::xVarGet  := Nil
   ::original := Nil
   ::cBuffer  := Nil

   Return Self

METHOD Get:varPut(xValue)

   Local aSubs
   Local nLen
   Local i
   Local aValue

   If hb_IsEvalItem(::bBlock) .And. ValType(xValue) $ "CNDTLU"
      aSubs := ::xSubScript
      If hb_IsArray(aSubs) .And. !Empty(aSubs)
         nLen := Len(aSubs)
         aValue := Eval(::bBlock)
         For i := 1 To nLen - 1
            If hb_IsNumeric(aSubs[i]) .Or. (hb_IsHash(aValue) .And. ValType(aSubs[i]) $ "CDT")
               aValue := aValue[aSubs[i]]
            Else
               Exit
            EndIf
         Next
         If hb_IsNumeric(aSubs[i]) .Or. (hb_IsHash(aValue) .And. ValType(aSubs[i]) $ "CDT")
            aValue[aSubs[i]] := xValue
         EndIf
      Else
         Eval(::bBlock, xValue)
      EndIf
   Else
      xValue := Nil
   EndIf

   Return xValue

METHOD Get:varGet()

   Local aSubs
   Local nLen
   Local i
   Local xValue

   If hb_IsEvalItem(::bBlock)
      aSubs := ::xSubScript
      If hb_IsArray(aSubs) .And. !Empty(aSubs)
         nLen := Len(aSubs)
         xValue := Eval(::bBlock)
         For i := 1 To nLen
            If hb_IsNumeric(aSubs[i]) .Or. (hb_IsHash(xValue) .And. ValType(aSubs[i]) $ "CDT")
               xValue := xValue[aSubs[i]]
            Else
               Exit
            EndIf
         Next
      Else
         xValue := Eval(::bBlock)
      EndIf
   Else
      xValue := ::xVarGet
   EndIf

   Return xValue

/* NOTE: CA-Cl*pper will corrupt memory if cChar contains
         multiple chars. [vszakats] */

METHOD Get:overStrike(cChar)

   If ::hasFocus .And. hb_IsString(cChar)

      If ::cType == "N" .And. !::lEdit .And. ::lClear
         ::pos := ::FirstEditable()
      EndIf

      If ::pos <= ::nMaxEdit

         cChar := ::Input(Left(cChar, 1))

         If cChar == ""
            ::rejected := True
         Else
            ::rejected := False

            If ::lClear .And. ::nPos == ::FirstEditable()
               ::DeleteAll()
               ::lClear := False
            EndIf

            ::lEdit := True

            If ::nPos == 0
               ::pos := 1
            EndIf

            Do While !::IsEditable(::nPos) .And. ::nPos <= ::nMaxEdit .And. !::typeOut
               ::pos++
            EndDo

            If ::nPos > ::nMaxEdit
               ::pos := ::FirstEditable()
            EndIf
            ::cBuffer := Stuff(::cBuffer, ::nPos, 1, cChar)

            ::lChanged := True

            ::rightLow()
         EndIf
      EndIf

      ::display()
   EndIf

   Return Self

/* NOTE: CA-Cl*pper will corrupt memory if cChar contains
         multiple chars. [vszakats] */

METHOD Get:insert(cChar)

   Local nFor
   Local nMaxEdit

   If ::hasFocus .And. hb_IsString(cChar)

      nMaxEdit := ::nMaxEdit

      If ::cType == "N" .And. !::lEdit .And. ::lClear
         ::pos := ::FirstEditable()
      EndIf

      If ::nPos <= ::nMaxEdit

         cChar := ::Input(Left(cChar, 1))

         If cChar == ""
            ::rejected := True
         Else
            ::rejected := False

            If ::lClear .And. ::nPos == ::FirstEditable()
               ::DeleteAll()
               ::lClear := False
            EndIf

            ::lEdit := True

            If ::nPos == 0
               ::pos := 1
            EndIf

            Do While !::IsEditable(::nPos) .And. ::nPos <= ::nMaxEdit .And. !::typeOut
               ::pos++
            EndDo

            If ::nPos > ::nMaxEdit
               ::pos := ::FirstEditable()
            EndIf

            If ::lPicComplex
               /* Calculating different nMaxEdit for ::lPicComplex */
               For nFor := ::nPos To nMaxEdit
                  If !::IsEditable(nFor)
                     Exit
                  EndIf
               Next
               nMaxEdit := nFor
               ::cBuffer := Left(Stuff(Left(::cBuffer, nMaxEdit - 2), ::nPos, 0, cChar) + SubStr(::cBuffer, nMaxEdit), ::nMaxLen)
            Else
               ::cBuffer := Left(Stuff(::cBuffer, ::nPos, 0, cChar), ::nMaxEdit)
            EndIf

            ::lChanged := True

            ::rightLow()
         EndIf
      EndIf

      ::display()
   EndIf

   Return Self

METHOD Get:right()

   If ::hasFocus .And. ::rightLow()

      ::lSuppDisplay := True
      ::display()
   EndIf

   Return Self

METHOD Get:left()

   If ::hasFocus .And. ::leftLow()

      ::lSuppDisplay := True
      ::display()
   EndIf

   Return Self

METHOD Get:wordLeft()

   Local nPos

   If ::hasFocus

      ::lClear := False

      If ::nPos == ::FirstEditable()
         ::typeOut := True
      Else
         ::typeOut := False

         nPos := IIf(SubStr(::cBuffer, ::nPos, 1) == " ", ::nPos, ::nPos - 1)

         Do While nPos > 1 .And. SubStr(::cBuffer, nPos, 1) == " "
            nPos--
         EndDo
         Do While nPos > 1 .And. !(SubStr(::cBuffer, nPos, 1) == " ")
            nPos--
         EndDo

         ::pos := IIf(nPos > 1, nPos + 1, 1)

         ::lSuppDisplay := True
         ::display()
      EndIf
   EndIf

   Return Self

METHOD Get:wordRight()

   Local nPos

   If ::hasFocus

      ::lClear := False

      If ::nPos == ::nMaxEdit
         ::typeOut := True
      Else
         ::typeOut := False

         nPos := ::nPos

         Do While nPos < ::nMaxEdit .And. !(SubStr(::cBuffer, nPos, 1) == " ")
            nPos++
         EndDo
         Do While nPos < ::nMaxEdit .And. SubStr(::cBuffer, nPos, 1) == " "
            nPos++
         EndDo

         ::pos := nPos

         ::lSuppDisplay := True
         ::display()
      EndIf
   EndIf

   Return Self

METHOD Get:toDecPos()

   If ::hasFocus

      If ::lClear
         ::delEnd()
      EndIf

      ::cBuffer := ::PutMask(::unTransform(), False)
      ::pos := ::decPos
      ::lChanged := True

      If ::type == "N" .And. ::lMinus .And. ::unTransform() == 0
         ::backSpace()
         ::overStrike("-")
      EndIf

      ::display()
   EndIf

   Return Self

METHOD Get:backSpace()

   If ::hasFocus .And. ::backSpaceLow()

      ::display()
   EndIf

   Return Self

METHOD Get:delete()

   If ::hasFocus
      ::deleteLow()
      ::display()
   EndIf EndIf

   Return Self

METHOD Get:delEnd()

   Local nPos

   If ::hasFocus

      nPos := ::nPos
      ::pos := ::nMaxEdit

      ::deleteLow()
      Do While ::nPos > nPos
         ::backSpaceLow()
      EndDo

      ::display()
   EndIf

   Return Self

METHOD Get:delLeft()

   ::leftLow()
   ::deleteLow()
   ::right()

   Return Self

METHOD Get:delRight()

   ::rightLow()
   ::deleteLow()
   ::left()

   Return Self

/* ::wordLeft()
   ::delWordRight() */

METHOD Get:delWordLeft()

   If ::hasFocus

      If !(SubStr(::cBuffer, ::nPos, 1) == " ")
         If SubStr(::cBuffer, ::nPos - 1, 1) == " "
            ::backSpaceLow()
         Else
            ::wordRight()
            ::left()
         EndIf
      EndIf

      If SubStr(::cBuffer, ::nPos, 1) == " "
         ::deleteLow()
      EndIf

      Do While ::nPos > 1 .And. !(SubStr(::cBuffer, ::nPos - 1, 1) == " ")
         ::backSpaceLow()
      EndDo

      ::display()
   EndIf

   Return Self

METHOD Get:delWordRight()

   If ::hasFocus

      ::lClear := False

      If ::nPos == ::nMaxEdit
         ::typeOut := True
      Else
         ::typeOut := False

         Do While ::nPos <= ::nMaxEdit .And. !(SubStr(::cBuffer, ::nPos, 1) == " ")
            ::deleteLow()
         EndDo

         If ::nPos <= ::nMaxEdit
            ::deleteLow()
         EndIf

         ::display()
      EndIf
   EndIf

   Return Self

/* The METHOD ColorSpec and VAR cColorSpec allow to replace the
 * property ColorSpec for a function to control the content and
 * to carry out certain actions to normalize the data.
 * The particular case is that the function receives a single color and
 * be used for GET_CLR_UNSELECTED and GET_CLR_ENHANCED.
 */

METHOD Get:getColorSpec()
   Return ::cColorSpec

METHOD Get:setColorSpec(cColorSpec)

   Local nClrUns
   Local nClrOth

   If hb_IsString(cColorSpec)

#ifdef HB_COMPAT_C53
      ::cColorSpec := hb_NToColor(nClrUns := Max(hb_ColorToN(hb_ColorIndex(cColorSpec, GET_CLR_UNSELECTED)), 0)) + ;
                      "," + hb_NToColor(IIf((nClrOth := hb_ColorToN(hb_ColorIndex(cColorSpec, GET_CLR_ENHANCED))) != -1, nClrOth, nClrUns)) + ;
                      "," + hb_NToColor(IIf((nClrOth := hb_ColorToN(hb_ColorIndex(cColorSpec, GET_CLR_CAPTION))) != -1, nClrOth, nClrUns)) + ;
                      "," + hb_NToColor(IIf((nClrOth := hb_ColorToN(hb_ColorIndex(cColorSpec, GET_CLR_ACCEL))) != -1, nClrOth, nClrUns))
#else
      ::cColorSpec := hb_NToColor(nClrUns := Max(hb_ColorToN(hb_ColorIndex(cColorSpec, GET_CLR_UNSELECTED)), 0)) + ;
                      "," + hb_NToColor(IIf((nClrOth := hb_ColorToN(hb_ColorIndex(cColorSpec, GET_CLR_ENHANCED))) != -1, nClrOth, nClrUns))
#endif

   /* NOTE: CA-Cl*pper oddity. [vszakats] */
   ElseIf ValType(cColorSpec) $ "UNDTBA"

      Return Nil

#ifdef HB_COMPAT_C53
   /* NOTE: This code doesn't seem to make any sense, but seems to
            replicate some original C5.3 behaviour. */
   Else
      If Set(_SET_INTENSITY)
         ::cColorSpec := ;
            hb_ColorIndex(SetColor(), CLR_UNSELECTED) + "," + ;
            hb_ColorIndex(SetColor(), CLR_ENHANCED) + "," + ;
            hb_ColorIndex(SetColor(), CLR_STANDARD) + "," + ;
            hb_ColorIndex(SetColor(), CLR_BACKGROUND)
      Else
         ::cColorSpec := ;
            hb_ColorIndex(SetColor(), CLR_STANDARD) + "," + ;
            hb_ColorIndex(SetColor(), CLR_STANDARD) + "," + ;
            hb_ColorIndex(SetColor(), CLR_STANDARD) + "," + ;
            hb_ColorIndex(SetColor(), CLR_STANDARD)
      EndIf
#endif
   EndIf

   Return cColorSpec

METHOD Get:getPos()
   Return ::nPos

METHOD Get:setPos(nPos)

   Local tmp

   If hb_IsNumeric(nPos)

      nPos := Int(nPos)

      If ::hasFocus

         Do Case
         Case nPos > ::nMaxLen

            ::nPos := IIf(::nMaxLen == 0, 1, ::nMaxLen)
            ::typeOut := True

         Case nPos > 0

            /* NOTE: CA-Cl*pper has a bug where negative nPos value will be translated to 16bit unsigned int,
                     so the behaviour will be different in this case. [vszakats] */

            For tmp := nPos To ::nMaxLen
               If ::IsEditable(tmp)
                  ::nPos := tmp
                  Return nPos
               EndIf
            Next
            For tmp := nPos - 1 To 1 Step -1
               If ::IsEditable(tmp)
                  ::nPos := tmp
                  Return nPos
               EndIf
            Next

            ::nPos := ::nMaxLen + 1
            ::typeOut := True

         EndCase
      EndIf

      Return nPos
   EndIf

   Return 0

/* The METHOD Picture and VAR cPicture allow to replace the
 * property Picture for a function to control the content and
 * to carry out certain actions to normalize the data.
 * The particular case is that the Picture is loaded later on
 * to the creation of the object, being necessary to carry out
 * several tasks to adjust the internal data of the object.
 */

METHOD Get:picture(cPicture)

   Local nAt
   Local nFor
   Local cNum
   Local cChar

   If PCount() > 0

      If cPicture != Nil

         ::cPicture      := cPicture
         ::nPicLen       := Nil
         ::cPicFunc      := ""
         ::cPicMask      := ""
         ::lPicBlankZero := False

         If hb_IsString(cPicture)

            cNum := ""

            If hb_LeftEq(cPicture, "@")

               If (nAt := At(" ", cPicture)) == 0
                  ::cPicFunc := hb_asciiUpper(cPicture)
                  ::cPicMask := ""
               Else
                  ::cPicFunc := hb_asciiUpper(Left(cPicture, nAt - 1))
                  ::cPicMask := SubStr(cPicture, nAt + 1)
               EndIf

               If "D" $ ::cPicFunc

                  ::cPicMask := Set(_SET_DATEFORMAT)
                  For Each cChar In "yYmMdD"
                     ::cPicMask := StrTran(::cPicMask, cChar, "9")
                  Next

               ElseIf "T" $ ::cPicFunc

                  ::cPicMask := Set(_SET_TIMEFORMAT)
                  For Each cChar In "yYmMdDhHsSfF"
                     ::cPicMask := StrTran(::cPicMask, cChar, "9")
                  Next

               EndIf

               If (nAt := At("S", ::cPicFunc)) > 0
                  For nFor := nAt + 1 To Len(::cPicFunc)
                     If IsDigit(SubStr(::cPicFunc, nFor, 1))
                        cNum += SubStr(::cPicFunc, nFor, 1)
                     Else
                        Exit
                     EndIf
                  Next
                  If Val(cNum) > 0
                     ::nPicLen := Val(cNum)
                  EndIf
                  ::cPicFunc := Left(::cPicFunc, nAt - 1) + SubStr(::cPicFunc, nFor)
               EndIf

               If "Z" $ ::cPicFunc
                  ::lPicBlankZero := True
                  ::cPicFunc := StrTran(::cPicFunc, "Z")
               EndIf

               If ::cPicFunc == "@"
                  ::cPicFunc := ""
               ElseIf "R" $ ::cPicFunc .And. "E" $ ::cPicFunc
                  ::cPicFunc := StrTran(::cPicFunc, "R")
               EndIf
            Else
               ::cPicMask := cPicture
            EndIf

            If ::cType == "D" .Or. ::cType == "T"
               ::cPicMask := LTrim(::cPicMask)
            EndIf
         EndIf
      EndIf

      /* Generate default picture mask if not specified. */

      If ::cType != Nil .And. (Empty(::cPicMask) .Or. ::cPicture == Nil .Or. ::cType == "D")

         Switch ::cType
         Case "D"

            ::cPicMask := Set(_SET_DATEFORMAT)
            For Each cChar In "yYmMdD"
               ::cPicMask := StrTran(::cPicMask, cChar, "9")
            Next
            Exit

         Case "T"

            ::cPicMask := Set(_SET_DATEFORMAT) + " " + Set(_SET_TIMEFORMAT)
            For Each cChar In "yYmMdDhHsSfF"
               ::cPicMask := StrTran(::cPicMask, cChar, "9")
            Next
            Exit

         Case "N"

            If ::xVarGet != Nil
               cNum := Str(::xVarGet)
               If (nAt := At(".", cNum)) > 0
                  ::cPicMask := Replicate("9", nAt - 1) + "."
                  ::cPicMask += Replicate("9", Len(cNum) - Len(::cPicMask))
               Else
                  ::cPicMask := Replicate("9", Len(cNum))
               EndIf
            EndIf
            Exit

         Case "C"

            If ::xVarGet != Nil
               If ::cPicFunc == "@9"
                  ::cPicMask := Replicate("9", Len(::xVarGet))
                  ::cPicFunc := ""
               EndIf
            EndIf
            Exit

         EndSwitch

      EndIf

      /* To verify if it has non-modifiable embedded characters in the group. */

      ::lPicComplex := False
      If !Empty(::cPicMask)
         For Each cChar In hb_asciiUpper(::cPicMask)
            If !(cChar $ "!ANX9#")
               ::lPicComplex := True
               Exit
            EndIf
         Next
      EndIf
   EndIf

   Return ::cPicture

METHOD Get:PutMask(xValue, lEdit)

   Local cChar
   Local cBuffer
   Local cPicFunc := ::cPicFunc
   Local cPicMask := ::cPicMask
   Local nFor

   hb_default(@lEdit, ::hasFocus)

   If !(ValType(xValue) $ "CNDTL")
      xValue := ""
   EndIf

   If ::hasFocus
      cPicFunc := StrTran(cPicfunc, "B")
      If cPicFunc == "@"
         cPicFunc := ""
      EndIf
   EndIf
   If lEdit .And. ::lEdit
      If "*" $ cPicMask .Or. "$" $ cPicMask
         cPicMask := hb_StrReplace(cPicMask, "*$", "99")
      EndIf
   EndIf

   cBuffer := Transform(xValue, ;
                        IIf(Empty(cPicFunc), ;
                            IIf(::lPicBlankZero .And. !::hasFocus, "@Z ", ""), ;
                            cPicFunc + IIf(::lPicBlankZero .And. !::hasFocus, "Z", "") + " ") + ;
                        cPicMask)

   If ::cType == "N"
      If ("(" $ cPicFunc .Or. ")" $ cPicFunc) .And. xValue >= 0
         cBuffer += " "
      EndIf

      If (("C" $ cPicFunc .And. xValue < 0) .Or. ("X" $ cPicFunc .And. xValue >= 0)) .And. !("X" $ cPicFunc .And. "C" $ cPicFunc)
         cBuffer += "   "
      EndIf

      ::lMinusPrinted := (xValue < 0)
   EndIf

   ::nMaxLen  := Len(cBuffer)
   ::nMaxEdit := ::nMaxLen

   If lEdit .And. ::cType == "N" .And. !Empty(cPicMask)
      For nFor := 1 To ::nMaxLen
         cChar := SubStr(cPicMask, nFor, 1)
         If cChar $ ",." .And. SubStr(cBuffer, nFor, 1) $ ",." // " " FIXME
            If "E" $ cPicFunc
               cChar := IIf(cChar == ",", ".", ",")
            EndIf
            cBuffer := Stuff(cBuffer, nFor, 1, cChar)
         EndIf
      Next
      If ::lEdit .And. Empty(xValue)
         cBuffer := StrTran(cBuffer, "0", " ")
      EndIf
   EndIf

   If ::cType == "N"
      If "(" $ ::cPicFunc .Or. ")" $ ::cPicFunc
         ::nMaxEdit--
      EndIf
      If "C" $ ::cPicFunc .Or. "X" $ ::cPicFunc
         ::nMaxEdit -= 3
      EndIf
   EndIf

   If (::cType == "D" .Or. ::cType == "T") .And. ::badDate
      cBuffer := ::cBuffer
   EndIf

   ::nMaxLen := Len(cBuffer)

   Return cBuffer

METHOD Get:unTransform()

   Local cBuffer
   Local xValue
   Local nFor
   Local lMinus
   Local lHasDec

   If ::hasFocus

      cBuffer := ::cBuffer

      If hb_IsString(cBuffer) .And. ::cType != Nil

         Switch ::cType
         Case "C"

            If "R" $ ::cPicFunc
               xValue := ""
               For nFor := 1 To Len(::cPicMask)
                  If hb_asciiUpper(SubStr(::cPicMask, nFor, 1)) $ "ANX9#!LY"
                     xValue += SubStr(cBuffer, nFor, 1)
                  EndIf
               Next
            Else
               xValue := cBuffer
            EndIf
            Exit

         Case "N"

            lMinus := False
            If "X" $ ::cPicFunc .And. Right(cBuffer, 2) == "DB"
               lMinus := True
            EndIf
            If !lMinus
               For nFor := 1 To ::nMaxLen
                  If ::IsEditable(nFor) .And. IsDigit(SubStr(cBuffer, nFor, 1))
                     Exit
                  EndIf
                  If SubStr(cBuffer, nFor, 1) $ "-(" .And. !(SubStr(cBuffer, nFor, 1) == SubStr(::cPicMask, nFor, 1))
                     lMinus := True
                     Exit
                  EndIf
               Next
            EndIf
            cBuffer := Space(::FirstEditable() - 1) + SubStr(cBuffer, ::FirstEditable(), ::LastEditable() - ::FirstEditable() + 1)

            /* Readd leading decimal point, if any */
            If ::decPos <= ::FirstEditable() - 1
               cBuffer := Left(cBuffer, ::decPos - 1) + "." + SubStr(cBuffer, ::decPos + 1)
            EndIf

            If "D" $ ::cPicFunc .Or. "T" $ ::cPicFunc
               For nFor := ::FirstEditable() To ::LastEditable()
                  If !::IsEditable(nFor)
                     cBuffer := Left(cBuffer, nFor - 1) + Chr(1) + SubStr(cBuffer, nFor + 1)
                  EndIf
               Next
            Else
               If "E" $ ::cPicFunc
                  cBuffer := Left(cBuffer, ::FirstEditable() - 1) + ;
                             hb_StrReplace(SubStr(cBuffer, ::FirstEditable(), ::LastEditable() - ::FirstEditable() + 1), ".,", " .") + ;
                             SubStr(cBuffer, ::LastEditable() + 1)
               Else
                  cBuffer := Left(cBuffer, ::FirstEditable() - 1) + ;
                             StrTran(SubStr(cBuffer, ::FirstEditable(), ::LastEditable() - ::FirstEditable() + 1), ",", " ") + ;
                             SubStr(cBuffer, ::LastEditable() + 1)
               EndIf

               lHasDec := False
               For nFor := ::FirstEditable() To ::LastEditable()
                  If ::IsEditable(nFor)
                     If lHasDec .And. SubStr(cBuffer, nFor, 1) == " "
                        cBuffer := Left(cBuffer, nFor - 1) + "0" + SubStr(cBuffer, nFor + 1)
                     EndIf
                  Else
                     If SubStr(cBuffer, nFor, 1) == "."
                        lHasDec := True
                     Else
                        cBuffer := Left(cBuffer, nFor - 1) + Chr(1) + SubStr(cBuffer, nFor + 1)
                     EndIf
                  EndIf
               Next
            EndIf

            cBuffer := StrTran(cBuffer, Chr(1))

            cBuffer := hb_StrReplace(cBuffer, "$*-()", "     ")

            cBuffer := PadL(StrTran(cBuffer, " "), Len(cBuffer))

            If lMinus
               For nFor := 1 To Len(cBuffer)
                  If IsDigit(SubStr(cBuffer, nFor, 1)) .Or. SubStr(cBuffer, nFor, 1) == "."
                     Exit
                  EndIf
               Next
               nFor--
               If nFor > 0
                  cBuffer := Left(cBuffer, nFor - 1) + "-" + SubStr(cBuffer, nFor + 1)
               Else
                  cBuffer := "-" + cBuffer
               EndIf
            EndIf

            xValue := hb_Val(cBuffer)

            Exit

         Case "L"

            cBuffer := Upper(cBuffer)
            xValue := "T" $ cBuffer .Or. "Y" $ cBuffer .Or. hb_langMessage(HB_LANG_ITEM_BASE_TEXT + 1) $ cBuffer
            Exit

         Case "D"

            If "E" $ ::cPicFunc
               cBuffer := SubStr(cBuffer, 4, 3) + SubStr(cBuffer, 1, 3) + SubStr(cBuffer, 7)
            EndIf
            xValue := CToD(cBuffer)
            Exit

         Case "T"

            xValue := hb_CToT(cBuffer)
            Exit

         EndSwitch

      Else
         ::lClear  := False
         ::decPos  := 0
         ::nPos    := 0
         ::typeOut := False
      EndIf
   EndIf

   Return xValue

METHOD Get:type()
   Return ::cType := ValType(IIf(::hasFocus, ::xVarGet, ::varGet()))

/* The METHOD Block and VAR bBlock allow to replace the
 * property Block for a function to control the content and
 * to carry out certain actions to normalize the data.
 * The particular case is that the Block is loaded later on
 * to the creation of the object, being necessary to carry out
 * several tasks to adjust the internal data of the object
 * to display correctly.
 */

METHOD Get:block(bBlock)

   If PCount() == 0 .Or. bBlock == Nil
      Return ::bBlock
   EndIf

   ::bBlock   := bBlock
   ::xVarGet  := ::original
   ::cType    := ValType(::xVarGet)

   Return bBlock

METHOD Get:firstEditable()

   Local nFor

   If ::nMaxLen != Nil

      If ::IsEditable(1)
         Return 1
      EndIf

      For nFor := 2 To ::nMaxLen
         If ::IsEditable(nFor)
            Return nFor
         EndIf
      Next
   EndIf

   Return 0

METHOD Get:lastEditable()

   Local nFor

   If ::nMaxLen != Nil

      For nFor := ::nMaxLen To 1 Step -1
         If ::IsEditable(nFor)
            Return nFor
         EndIf
      Next
   EndIf

   Return 0

METHOD Get:badDate()

   Local xValue

   If ::hasFocus
      Switch ::type
      Case "D"
         Return (xValue := ::unTransform()) == hb_SToD() .And. !(::cBuffer == Transform(xValue, ::cPicture))
      Case "T"
         Return (xValue := ::unTransform()) == hb_SToT() .And. !(::cBuffer == Transform(xValue, ::cPicture))
      EndSwitch
   EndIf

   Return False

#ifdef HB_CLP_UNDOC

METHOD Get:reform()

   If ::hasFocus
      ::cBuffer := ::PutMask(::unTransform(), False)
      ::nDispLen := IIf(::nPicLen == Nil, ::nMaxLen, ::nPicLen) // ?
   EndIf

   Return Self

#endif

#ifdef HB_COMPAT_C53

METHOD Get:hitTest(nMRow, nMCol)

   If hb_IsObject(::oControl)
      Return ::oControl:hitTest(nMRow, nMCol)
   Else
      Do Case
      Case nMRow == ::nRow .And. nMCol >= ::nCol .And. nMCol < ::nCol + IIf(::nDispLen == Nil, 0, ::nDispLen)
         Return HTCLIENT
      Case nMRow == ::nCapRow .And. nMCol >= ::nCapCol .And. nMCol < ::nCapCol + Len(::cCaption) /* NOTE: C5.3 doesn't care about the shortcut key. */
         Return HTCAPTION
      EndCase
   EndIf

   Return HTNOWHERE

METHOD Get:control(oControl)

   If PCount() == 1 .And. (oControl == Nil .Or. hb_IsObject(oControl))
      ::oControl := oControl
   EndIf

   Return ::oControl

METHOD Get:caption(cCaption)

   If hb_IsString(cCaption)
      ::cCaption := cCaption
   EndIf

   Return ::cCaption

METHOD Get:capRow(nCapRow)

   If hb_IsNumeric(nCapRow)
      ::nCapRow := Int(nCapRow)
   EndIf

   Return ::nCapRow

METHOD Get:capCol(nCapCol)

   If hb_IsNumeric(nCapCol)
      ::nCapCol := Int(nCapCol)
   EndIf

   Return ::nCapCol

METHOD Get:message(cMessage)

   If hb_IsString(cMessage)
      ::cMessage := cMessage
   EndIf

   Return ::cMessage

#endif

/* ------------------------------------------------------------------------- */

METHOD Get:rightLow()

   Local nPos

   ::typeOut := False
   ::lClear  := False

   If ::nPos == ::nMaxEdit
      ::typeOut := True
      Return False
   EndIf

   nPos := ::nPos + 1

   Do While !::IsEditable(nPos) .And. nPos <= ::nMaxEdit
      nPos++
   EndDo

   If nPos <= ::nMaxEdit
      ::pos := nPos
   Else
      ::typeOut := True
   EndIf

   Return True

METHOD Get:leftLow()

   Local nPos

   ::typeOut := False
   ::lClear  := False

   If ::nPos == ::FirstEditable()
      ::typeOut := True
      Return False
   EndIf

   nPos := ::nPos - 1

   Do While !::IsEditable(nPos) .And. nPos > 0
      nPos--
   EndDo

   If nPos > 0
      ::pos := nPos
   Else
      ::typeOut := True
   EndIf

   Return True

METHOD Get:backSpaceLow()

   Local nMinus
   Local nPos := ::nPos

   If nPos > 1 .And. nPos == ::FirstEditable() .And. ::lMinus2

      /* To delete the parenthesis (negative indicator) in a non editable position */

      If (nMinus := At("(", Left(::cBuffer, nPos - 1))) > 0 .And. !(SubStr(::cPicMask, nMinus, 1) == "(")

         ::cBuffer := Stuff(::cBuffer, nMinus, 1, " ")

         ::lEdit := True
         ::lChanged := True

         Return True
      EndIf
   EndIf

   ::left()

   If ::nPos < nPos
      ::deleteLow()
      Return True
   EndIf

   Return False

METHOD Get:deleteLow()

   Local nMaxLen := ::nMaxLen
   Local n

   ::lClear := False
   ::lEdit := True

   If ::lPicComplex
      /* Calculating different nMaxLen for ::lPicComplex */
      For n := ::nPos To nMaxLen
         If !::IsEditable(n)
            Exit
         EndIf
      Next
      nMaxLen := n - 1
   EndIf

   If ::cType == "N" .And. SubStr(::cBuffer, ::nPos, 1) $ "(-"
      ::lMinus2 := False
   EndIf

   ::cBuffer := PadR(Stuff(Stuff(::cBuffer, ::nPos, 1, ""), nMaxLen, 0, " "), ::nMaxLen)

   ::lChanged := True

   Return Nil

METHOD Get:DeleteAll()

   Local xValue

   If ::hasFocus

      ::lEdit := True

      Switch ::cType
      Case "C"
         xValue := Space(::nMaxlen)
         Exit
      Case "N"
         xValue := 0
         ::lMinus2 := False
         Exit
      Case "D"
         xValue := hb_SToD()
         Exit
      Case "T"
         xValue := hb_SToT()
         Exit
      Case "L"
         xValue := False
         Exit
      EndSwitch

      ::cBuffer := ::PutMask(xValue)
      ::pos     := ::FirstEditable()
   EndIf

   Return Self

METHOD Get:IsEditable(nPos)

   Local cChar

   If Empty(::cPicMask)
      Return True
   EndIf

   /* This odd behaviour helps to be more compatible with CA-Cl*pper in some rare situations.
      xVar := 98 ; o := _GET_(xVar, "xVar") ; o:SetFocus() ; o:picture := "99999" ; o:UnTransform() -> result
      We're still not 100% compatible in slighly different situations because the CA-Cl*pper
      behaviour is pretty much undefined here. [vszakats] */
   If nPos > Len(::cPicMask) .And. nPos <= ::nMaxLen
      Return True
   EndIf

   If ::cType != Nil
      cChar := SubStr(::cPicMask, nPos, 1)
      Switch ::cType
      Case "C" ; Return hb_asciiUpper(cChar) $ "!ANX9#LY"
      Case "N" ; Return cChar $ "9#$*"
      Case "D"
      Case "T" ; Return cChar == "9"
      Case "L" ; Return hb_asciiUpper(cChar) $ "LY#" /* CA-Cl*pper 5.2 undocumented: # allow T,F,Y,N for Logical [ckedem] */
      EndSwitch
   EndIf

   Return False

METHOD Get:Input(cChar)

   Local cPic

   If ::cType != Nil

      Switch ::cType
      Case "N"

         Do Case
         Case cChar == "-"
            ::lMinus2 := True  /* The minus symbol can be written in any place */
            ::lMinus := True

         Case cChar $ ".,"
            ::toDecPos()
            Return ""

         Case !(cChar $ "0123456789+")
            Return ""
         EndCase
         Exit

      Case "D"

         If !(cChar $ "0123456789")
            Return ""
         EndIf
         Exit

      Case "T"

         If !(cChar $ "0123456789")
            Return ""
         EndIf
         Exit

      Case "L"

         If !(Upper(cChar) $ "YNTF")
            Return ""
         EndIf
         Exit

      EndSwitch
   EndIf

   If !Empty(::cPicFunc)
      cChar := Left(Transform(cChar, ::cPicFunc), 1) /* Left needed for @D */
   EndIf

   If !Empty(::cPicMask)
      cPic  := hb_asciiUpper(SubStr(::cPicMask, ::nPos, 1))

      //    cChar := Transform(cChar, cPic)
      // Above line eliminated because some get picture template symbols for
      // numeric input not work in text input. eg: $ and *

      Do Case
      Case cPic == "A"
         If !IsAlpha(cChar)
            cChar := ""
         EndIf

      Case cPic == "N"
         If !IsAlpha(cChar) .And. !IsDigit(cChar)
            cChar := ""
         EndIf

      Case cPic == "9"
         If !IsDigit(cChar) .And. !cChar $ "-+"
            cChar := ""
         EndIf
         If !(::cType == "N") .And. cChar $ "-+"
            cChar := ""
         EndIf

      /* Clipper 5.2 undocumented: # allow T,F,Y,N for Logical [ckedem] */
      Case cPic == "L" .Or. (cPic == "#" .And. ::cType == "L")
         If !(Upper(cChar) $ "YNTF" + hb_langMessage(HB_LANG_ITEM_BASE_TEXT + 1) + hb_langMessage(HB_LANG_ITEM_BASE_TEXT + 2))
            cChar := ""
         EndIf

      Case cPic == "#"
         If !IsDigit(cChar) .And. !(cChar == " ") .And. !(cChar $ ".+-")
            cChar := ""
         EndIf

      Case cPic == "Y"
         cChar := Upper(cChar)
         If !(cChar $ "YN")
            cChar := ""
         EndIf

      Case (cPic == "$" .Or. cPic == "*") .And. ::cType == "N"
         If !IsDigit(cChar) .And. !(cChar == "-")
            cChar := ""
         EndIf
      Otherwise
         cChar := Transform(cChar, cPic)
      EndCase
   EndIf

   Return cChar

/* ------------------------------------------------------------------------- */

METHOD Get:getBuffer()
   Return ::cBuffer

METHOD Get:setBuffer(cBuffer)
   Return IIf(::hasFocus, ::cBuffer := cBuffer, cBuffer)

/* NOTE: In contrary to CA-Cl*pper docs, this var is assignable. [vszakats] */

METHOD Get:getChanged()
   Return ::lChanged

METHOD Get:setChanged(lChanged)

   If hb_IsLogical(lChanged)
      Return IIf(::hasFocus, ::lChanged := lChanged, lChanged)
   EndIf

   Return False

METHOD Get:getClear()
   Return ::lClear

METHOD Get:setClear(lClear)

   If hb_IsLogical(lClear)
      Return IIf(::hasFocus, ::lClear := lClear, lClear)
   EndIf

   Return False

METHOD Get:getMinus()
   Return ::lMinus

METHOD Get:setMinus(lMinus)

   If hb_IsLogical(lMinus)
      Return IIf(::hasFocus, ::lMinus := lMinus, lMinus)
   EndIf

   Return False

/* NOTE: CA-Cl*pper has a bug where negative nRow value will be translated to 16bit unsigned int,
         so the behaviour will be different in this case. [vszakats] */

METHOD Get:getRow()
   Return ::nRow

METHOD Get:setRow(nRow)
   Return ::nRow := IIf(hb_IsNumeric(nRow), Int(nRow), 0)

/* NOTE: CA-Cl*pper has a bug where negative nCol value will be translated to 16bit unsigned int,
         so the behaviour will be different in this case. [vszakats] */

METHOD Get:getCol()
   Return ::nCol

METHOD Get:setCol(nCol)
   Return ::nCol := IIf(hb_IsNumeric(nCol), Int(nCol), 0)

METHOD Get:name(cName)

   If PCount() > 0 .And. cName != Nil
      ::cName := cName
   EndIf

   Return ::cName

METHOD Get:SubScript(xValue)

   If xValue != Nil
      ::xSubScript := xValue
   EndIf

   Return ::xSubScript

METHOD Get:PostBlock(xValue)

   If xValue != Nil
      ::bPostBlock := xValue
   EndIf

   Return ::bPostBlock

METHOD Get:PreBlock(xValue)

   If xValue != Nil
      ::bPreBlock := xValue
   EndIf

   Return ::bPreBlock

METHOD Get:Cargo(xValue)

   If xValue != Nil
      ::xCargo := xValue
   EndIf

   Return ::xCargo

METHOD Get:ExitState(xValue)

   If xValue != Nil
      ::xExitState := xValue
   EndIf

   Return ::xExitState

METHOD Get:Reader(xValue)

   If xValue != Nil
      ::bReader := xValue
   EndIf

   Return ::bReader

/* ------------------------------------------------------------------------- */

METHOD Get:Init(nRow, nCol, bVarBlock, cVarName, cPicture, cColorSpec)

   If nRow == Nil
      nRow := Row()
   EndIf
   If nCol == Nil
      nCol := Col() + IIf(Set(_SET_DELIMITERS), 1, 0)
   EndIf
   __defaultNIL(@cVarName, "")
   If bVarBlock == Nil
      bVarBlock := IIf(hb_IsString(cVarName), MemVarBlock(cVarName), Nil)
   EndIf
   If cColorSpec == Nil
      cColorSpec := SetColor()
#ifdef HB_COMPAT_C53
      cColorSpec := ;
         hb_ColorIndex(cColorSpec, IIf(Set(_SET_INTENSITY), CLR_UNSELECTED, CLR_STANDARD)) + "," + ;
         hb_ColorIndex(cColorSpec, IIf(Set(_SET_INTENSITY), CLR_ENHANCED, CLR_STANDARD)) + "," + ;
         hb_ColorIndex(cColorSpec, CLR_STANDARD) + "," + ;
         IIf(IsDefColor(), IIf(Set(_SET_INTENSITY), "W+/N", "W/N"), hb_ColorIndex(cColorSpec, IIf(Set(_SET_INTENSITY), CLR_BACKGROUND, CLR_STANDARD)))
#else
      cColorSpec := ;
         hb_ColorIndex(cColorSpec, IIf(Set(_SET_INTENSITY), CLR_UNSELECTED, CLR_STANDARD)) + "," + ;
         hb_ColorIndex(cColorSpec, IIf(Set(_SET_INTENSITY), CLR_ENHANCED, CLR_STANDARD))
#endif
   EndIf

   ::nRow      := nRow
   ::nCol      := nCol
   ::bBlock    := bVarBlock
   ::cName     := cVarName
   ::picture   := cPicture
   ::colorSpec := cColorSpec

   Return Self

Function GetNew(nRow, nCol, bVarBlock, cVarName, cPicture, cColor)
   Return Get():New(nRow, nCol, bVarBlock, cVarName, cPicture, cColor)
