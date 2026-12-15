//
// Xbase++ Compatible xbpActiveXControl Class
//
// Copyright 2008 Andy Wos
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

#ifndef __DBG_PARTS__
#xtranslate hb_traceLog([<x,...>]) =>
#endif

CREATE CLASS WvgActiveXControl INHERIT WvgWindow

   VAR oOLE
   VAR CLSID INIT ""
   VAR server INIT Nil
   VAR license INIT Nil
   VAR controlFlags INIT 0
   VAR default INIT False
   VAR cancel INIT False

   VAR interface
   VAR interfaceName

   VAR lSubStdEvents INIT False

   VAR hEvents INIT {=>}
   VAR hContainer

   VAR ClassName

   METHOD new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)
   METHOD create(oParent, oOwner, aPos, aSize, aPresParams, lVisible, cCLSID, cLicense)
   METHOD Destroy()
   METHOD execEvent(nEvent, ...)
   METHOD handleEvent(nEvent, aNM)
   METHOD mapEvent(nEvent, bBlock)

   METHOD inheritPresParams()
   METHOD presParamsChanged()
   METHOD setInputFocus()
   METHOD subscribeStdEvents()
   METHOD unsubscribeStdEvents()
   METHOD keyDown()
   METHOD click()
   METHOD dblClick()
   METHOD mouseDown()
   METHOD mouseUp()
   METHOD mouseMove()
   METHOD activate()

   ERROR HANDLER OnError()

ENDCLASS

METHOD WvgActiveXControl:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::wvgWindow:new(oParent, oOwner, aPos, aSize, aPresParams, lVisible)

   ::style := WS_CHILD + WS_VISIBLE + WS_CLIPCHILDREN + WS_CLIPSIBLINGS
   ::exStyle := WS_EX_CLIENTEDGE
   ::objType := objTypeActiveX
   ::className := "WIN_OLEAUTO"

   Return Self

METHOD WvgActiveXControl:Create(oParent, oOwner, aPos, aSize, aPresParams, lVisible, cCLSID, cLicense)

   Local hObj
   Local hWnd

   ::WvgWindow:create(@oParent, @oOwner, aPos, aSize, aPresParams, lVisible)

   __defaultNIL(@cCLSID, ::CLSID)
   __defaultNIL(@cLicense, ::license)

   ::CLSID := cCLSID
   ::license := cLicense
   ::hContainer := IIf(hb_IsObject(::oParent), ::oParent:getHWND(), ::oParent)

   If !hb_IsNumeric(::hContainer) .Or. !hb_IsString(::CLSID)
      Return Nil
   EndIf

   ::hWnd := Nil
   ::nID := IIf(hb_IsObject(::oParent), ::oParent:GetControlId(), ::getControlID())
   ::oOLE := win_oleAuto()

   win_axInit()

   hWnd := wapi_CreateWindowEx(::exStyle, "AtlAxWin", ::CLSID, ::style, ::aPos[1], ::aPos[2], ::aSize[1], ::aSize[2], win_N2P(::hContainer), 0, Nil, Nil)
   If Empty(hWnd)
      Return Nil
   EndIf
   ::hWnd := win_P2N(hWnd)
   ::pWnd := hWnd

   hObj := __axGetControl(::pWnd)
   If Empty(hObj)
      Return Nil
   EndIf
   ::oOLE:__hObj := hObj
   __axDoVerb(::pWnd, -4)

   If !Empty(::hEvents)
      ::oOle:__hSink := __axRegisterHandler(::oOle:__hObj, {|nEvent, ...|::execEvent(nEvent, ...)})
   EndIf

#if 0
   ::SetWindowProcCallback()  // Is this needed to catch windowing events ? - NO
#endif

   If hb_IsObject(::oParent)
      ::oParent:addChild(Self)
   EndIf

   ::setPosAndSize()
   If ::visible
      ::show()
   Else
      ::hide()
   EndIf
   If ::isParentCrt()
      ::oParent:setFocus()
   EndIf

   Return Self

METHOD PROCEDURE WvgActiveXControl:execEvent(nEvent, ...)

#if 0
   Local cEvents := hb_ValToStr(nEvent) + ", "
   Local aEvents := {...}

   AEval(aEvents, {|xEvent|cEvents += hb_ValToStr(xEvent) + ", "})
   hb_traceLog(cEvents)
#endif

   If hb_HHasKey(::hEvents, nEvent)
      Eval(::hEvents[nEvent], ...)
   EndIf

   Return

METHOD WvgActiveXControl:handleEvent(nEvent, aNM)

   Local nHandled := 0

   HB_SYMBOL_UNUSED(aNM)

   Switch nEvent

   Case HB_GTE_RESIZED
      If ::isParentCrt()
         ::rePosition()
      EndIf
      If hb_IsBlock(::sl_resize)
         Eval(::sl_resize, , , Self)
      EndIf
      Exit

   Case HB_GTE_ANY
      Exit

   EndSwitch

   Return nHandled

METHOD WvgActiveXControl:OnError()

#if 0
   hb_traceLog("HI: " + hb_ValToStr(__GetMessage()) + " : " + Str(Len(hb_AParams())))
#endif

   Return hb_ExecFromArray(::oOLE, __GetMessage(), hb_AParams())

METHOD PROCEDURE WvgActiveXControl:Destroy()

   If !Empty(::oOLE)
      If !Empty(::oOLE:__hObj)
         If wapi_IsWindow(::pWnd)
            wapi_DestroyWindow(::pWnd)
         EndIf
         ::oOle := Nil
         ::hWnd := Nil
      EndIf
   EndIf
   Return

METHOD WvgActiveXControl:mapEvent(nEvent, bBlock)

   If hb_IsNumeric(nEvent) .And. hb_IsBlock(bBlock)
      ::hEvents[nEvent] := bBlock
   EndIf

   Return Self

METHOD WvgActiveXControl:inheritPresParams()
   Return True

METHOD WvgActiveXControl:presParamsChanged()
   Return Self

METHOD WvgActiveXControl:setInputFocus()
   Return Self

METHOD WvgActiveXControl:subscribeStdEvents()
   Return Nil

METHOD WvgActiveXControl:unsubscribeStdEvents()
   Return Self

METHOD WvgActiveXControl:keyDown()
   Return Self

METHOD WvgActiveXControl:click()
   Return Self

METHOD WvgActiveXControl:dblClick()
   Return Self

METHOD WvgActiveXControl:mouseDown()
   Return Self

METHOD WvgActiveXControl:mouseUp()
   Return Self

METHOD WvgActiveXControl:mouseMove()
   Return Self

METHOD WvgActiveXControl:activate()
   Return Self
