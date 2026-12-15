//
// Xbase++ Compatible xbpPartHandler Class
//
// Copyright 2008-2012 Pritpal Bedi <bedipritpal@hotmail.com>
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

//                               EkOnkar
//                         ( The LORD is ONE )

#include <hbclass.ch>
#include <inkey.ch>
#include <hbgtinfo.ch>

#include "hbgtwvg.ch"
#include "wvtwin.ch"
#include "wvgparts.ch"

// Class WvgFont()
CREATE CLASS WvgFont

   VAR hFont
   VAR oPS
   VAR hdc

   VAR familyName INIT ""
   VAR height INIT 0
   VAR nominalPointSize INIT 0

   VAR width INIT 0
   VAR widthClass INIT False

   VAR bold INIT False
   VAR weightClass INIT WIN_FW_DONTCARE

   VAR italic INIT False
   VAR strikeout INIT False
   VAR underscore INIT False
   VAR codePage INIT WIN_DEFAULT_CHARSET

   VAR fixed INIT False
   VAR antiAliased INIT False

   VAR compoundName INIT ""
   METHOD setCompoundName(cName) INLINE ::compoundName := cName

   VAR generic INIT True

   VAR baseLine INIT 0 READONLY
   VAR dbcs INIT False
   VAR kerning INIT False
   VAR mbcs INIT False
   VAR vector INIT False
   VAR outlined INIT False

   VAR aFontInfo INIT {}

   METHOD new(oPS)
   METHOD create(cFontName)
   METHOD configure(cFontName)
   METHOD list()
   METHOD createFont()

   DESTRUCTOR destroy()

ENDCLASS

METHOD WvgFont:new(oPS)

   __defaultNIL(@oPS, ::oPS)

   ::oPS := oPS

   Return Self

METHOD WvgFont:create(cFontName)

   __defaultNIL(@cFontName, ::familyName)

   ::familyName := cFontName

   ::createFont()

   Return Self

METHOD WvgFont:configure(cFontName)

   __defaultNIL(@cFontName, ::familyName)

   ::familyName := cFontName

   ::createFont()

   Return Self

METHOD WvgFont:destroy()

   If ::hFont != Nil
      wvg_DeleteObject(::hFont)
   EndIf

   Return Self

METHOD WvgFont:list()
   Return {}

METHOD WvgFont:createFont()

   Local aFont

   If ::hFont != Nil
      wvg_DeleteObject(::hFont)
      ::hFont := Nil
   EndIf

   If ::oPS != Nil
      ::height := wvg_PointSizeToHeight(::oPS:hdc, ::nominalPointSize)
   EndIf

   ::aFontInfo := Array(15)

   ::aFontInfo[1] := ::familyName
   ::aFontInfo[2] := ::height
   ::aFontInfo[3] := ::width
   ::aFontInfo[4] := IIf(::bold, FW_BOLD, 0)
   ::aFontInfo[5] := ::italic
   ::aFontInfo[6] := ::underscore
   ::aFontInfo[7] := ::strikeout
   ::aFontInfo[8] := ::codePage
   ::aFontInfo[9] := 0
   ::aFontInfo[10] := 0
   ::aFontInfo[11] := 0
   ::aFontInfo[12] := 0
   ::aFontInfo[13] := DEFAULT_QUALITY
   ::aFontInfo[14] := Nil

   aFont := wvg_FontCreate(::aFontInfo)

   If Empty(aFont[1])
      Return Nil
   EndIf

   ::hFont := aFont[15]
   ::aFontInfo := aFont

   Return ::hFont
