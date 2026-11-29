//
// The Debugger
//
// Copyright 1999 Antonio Linares <alinares@fivetechsoft.com>
// Copyright 2003-2006 Phil Krylov <phil@newstar.rinet.ru>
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

/* NOTE: Don't use SAY/DevOut()/DevPos() for screen output, otherwise
         the debugger output may interfere with the applications output
         redirection, and is also slower. [vszakats] */

#pragma -b-

#define HB_CLS_NOTOBJECT      // do not inherit from HBObject class
#include "hbclass.ch"

#include "hbdebug.ch"   // for "nMode" of __dbgEntry()
#include "hbgtinfo.ch"
#include "hbmemvar.ch"

#include "box.ch"
#include "getexit.ch"
#include "inkey.ch"
#include "setcurs.ch"


// Public or Private created in ::LoadVars(), value stored in HB_DBG_VAR_INDEX
#define HB_DBG_VAR_MVALUE       HB_DBG_VAR_INDEX

// Information structure stored in ::aWatch (watchpoints)
#define WP_TYPE                 1  // wp: watchpoint, tr: tracepoint
#define WP_EXPR                 2  // source of an expression

// The dimensions of the debugger window
#define DEBUGGER_MINROW         0
#define DEBUGGER_MINCOL         0
#define DEBUGGER_MAXROW         22
#define DEBUGGER_MAXCOL         77

// command window scroll history
#define DEBUGGER_CMDHIST_SIZE   128

THREAD STATIC t_oDebugger

// debugger entry point
Procedure __dbgEntry(nMode, uParam1, uParam2, uParam3, uParam4)

   Local lStartup

   Switch nMode
   Case HB_DBG_ACTIVATE

      If (lStartup := (t_oDebugger == Nil))
         t_oDebugger := HBDebugger():New()
         t_oDebugger:pInfo := uParam1
      EndIf
      t_oDebugger:nProcLevel := uParam2
      t_oDebugger:aCallStack := uParam3
      t_oDebugger:aModules := uParam4
      If lStartup
         If t_oDebugger:lRunAtStartup
            __dbgSetGo(uParam1)
            Return
         EndIf
      EndIf
      t_oDebugger:lGo := False
      t_oDebugger:Activate()
      Return

   Case HB_DBG_GETENTRY

      __dbgSetEntry()

   EndSwitch

   Return

CREATE CLASS HBDebugger

   VAR pInfo
   VAR aWindows          INIT {}
   VAR nCurrentWindow    INIT 1
   VAR oPullDown

   VAR oWndCode
   VAR oWndCommand
   VAR oWndStack
   VAR oWndVars

   VAR oBrwText
   VAR cPrgName
   VAR oBrwStack
   VAR oBrwVars
   VAR aVars             INIT {}

   VAR nAppDispCount

   VAR nAppDirCase
   VAR nAppFileCase
   VAR nAppTypeAhead
   VAR nAppLastKey

   VAR nMaxRow
   VAR nMaxCol

   VAR hUserWindow
   VAR hDebuggerWindow
   VAR lDebuggerWindowIsOpen INIT False

   VAR aCallStack        INIT {}    // stack of procedures with debug info
   VAR aProcStack        INIT {}    // stack of all procedures
   VAR nProcLevel                   // procedure level where the debugger is currently
   VAR aModules          INIT {}    // array of modules with static and GLOBAL variables
   VAR aWatch            INIT {}
   VAR aColors           INIT {"W+/BG", "N/BG", "R/BG", "N+/BG", "W+/B", "GR+/B", "W/B", "N/W", "R/W", "N/BG", "R/BG"}

   VAR aHistCommands
   VAR aLastCommands
   VAR nCommand
   VAR oGetCommand

   VAR lAnimate          INIT False
   VAR lEnd              INIT False
   VAR lCaseSensitive    INIT False
   VAR lMonoDisplay      INIT False
   VAR lSortVars         INIT False

   VAR cSearchString     INIT ""
   VAR cPathForFiles
   VAR cSettingsFileName INIT "init.cld"
   VAR aPathDirs

   VAR nTabWidth         INIT 4
   VAR nSpeed            INIT 0

   VAR lShowPublics      INIT False
   VAR lShowPrivates     INIT False
   VAR lShowStatics      INIT False
   VAR lShowLocals       INIT False
   VAR lShowGlobals      INIT False
   VAR lShowAllGlobals   INIT False
   VAR lAll              INIT False
   VAR lShowCallStack    INIT False
   VAR lGo                          // stores if GO was requested
   VAR lActive           INIT False
   VAR lCBTrace          INIT True   // stores if codeblock tracing is allowed
   VAR oBrwPnt
   VAR oWndPnt
   VAR lPPO              INIT False
   VAR lRunAtStartup     INIT True   // Clipper compatible
   VAR lLineNumbers      INIT True
   VAR nHelpPage         INIT 1
   VAR nWaFocus          INIT 1
   VAR nCmdWndHight      INIT 3
   VAR lWindowsAutoSized INIT True

   METHOD New()
   METHOD Activate()

   METHOD All()

   METHOD Animate() INLINE IIf(::lAnimate, ::Step(), Nil)

   METHOD BarDisplay()
   METHOD BuildCommandWindow()
   METHOD BuildBrowseStack()
   METHOD ResizeCmdWnd(nLines)

   METHOD CallStackProcessKey(nKey)
   METHOD ClrModal() INLINE IIf(::lMonoDisplay, "N/W, W+/W, W/N, W+/N", "N/W, R/W, N/BG, R/BG")
   METHOD GetColors() INLINE IIf(!::lMonoDisplay, ::aColors, { ;
      "W+/N", "W+/N", "N/W", "N/W", ;
      "N/W", "N/W", "W+/N", "N/W", ;
      "W+/W", "W/N", "W+/N" })
   METHOD CodeblockTrace()
   METHOD CodeWindowProcessKey(nKey)
   METHOD Colors()
   METHOD CommandWindowProcessKey(nKey)
   METHOD CommandWindowDisplay(cLine, lCmd)
   METHOD DoCommand(cCommand)
   METHOD DoScript(cFileName)
   METHOD EditColor(nColor, oBrwColors)
   METHOD EditSet(nSet, oBrwSets)
   METHOD EditVar(nVar)
   METHOD Exit() INLINE ::lEnd := True
   METHOD FindNext()
   METHOD FindPrevious()
   METHOD GetExprValue(xExpr, lValid)
   METHOD GetSourceFiles()
   METHOD ModuleMatch(cModuleName1, cModuleName2)

   METHOD Global()

   METHOD Go()
   METHOD GoToLine(nLine)
   METHOD HandleEvent()
   METHOD Hide()
   METHOD HideCallStack()
   METHOD HideVars()
   METHOD InputBox(cMsg, uValue, bValid, lEditable)
   METHOD Inspect(uValue, cValueName)
   METHOD IsValidStopLine(cName, nLine)
   METHOD ListBox(cCaption, aItems)
   METHOD LoadColors()
   METHOD LoadSettings()
   METHOD LoadVars()
   METHOD LoadCallStack()

   METHOD Local()

   METHOD Locate(nMode, cValue)

   METHOD MonoDisplay()
   METHOD NextWindow()
   METHOD Open(cFileName)
   METHOD OpenMenu(cName)
   METHOD OpenPPO()
   METHOD Resume() INLINE ::ShowCodeLine(1)
   METHOD OSShell()
   METHOD PathForFiles(cPathForFiles)

   METHOD PrevWindow()
   METHOD Private()
   METHOD Public()
   METHOD Quit()
   METHOD RefreshVars()
   METHOD RestoreAppScreen()
   METHOD RestoreAppState()
   METHOD RestoreSettings(cFileName)
   METHOD RunAtStartup(lRunAtStartup)
   METHOD SaveAppScreen()
   METHOD SaveAppState()
   METHOD SaveSettings(cFileName)
   METHOD Show()
   METHOD ShowAllGlobals()
   METHOD ShowAppScreen()
   METHOD ShowCallStack()
   METHOD ShowCodeLine(nProc)
   METHOD ShowHelp(cTopic)
   METHOD ShowVars()
   METHOD LocatePrgPath(cPrgName)
   METHOD Sort() INLINE ASort(::aVars, Nil, Nil, {|x, y|x[HB_DBG_VAR_NAME] < y[HB_DBG_VAR_NAME]}), ;
      ::lSortVars := True, ;
      IIf(::oBrwVars != Nil, ::oBrwVars:RefreshAll(), Nil), ;
      IIf(::oWndVars != Nil .AND. ::oWndVars:lVisible, IIf(!::lGo .AND. ::oBrwVars != Nil, ::oBrwVars:ForceStable(), Nil), Nil)

   METHOD Speed() INLINE ::nSpeed := ::InputBox("Step delay (in tenths of a second)", ::nSpeed)

   METHOD Stack(cParam)
   METHOD Static()

   METHOD Step()

   METHOD TabWidth() INLINE ::nTabWidth := ::InputBox("Tab width", ::nTabWidth), ::oBrwText:nTabWidth := ::nTabWidth, ::oBrwText:RefreshAll()

   METHOD BreakPointToggle(nLine, cFileName)
   METHOD BreakPointDelete(cPos)
   METHOD BreakPointFunc(cFuncName)
   METHOD BreakPointList()

   METHOD Trace()

   METHOD ToCursor()
   METHOD NextRoutine()
   METHOD ViewSets()
   METHOD WndVarsLButtonDown(nMRow, nMCol)
   METHOD LineNumbers(lLineNumbers) // Toggles numbering of source code lines
   METHOD RemoveWindow(oWnd)
   METHOD SearchLine(cLine)
   METHOD ToggleAnimate() INLINE ::oPullDown:GetItemByIdent("ANIMATE"):checked := ::lAnimate := !::lAnimate
   METHOD ToggleCaseSensitive() INLINE ::oPullDown:GetItemByIdent("CASE"):checked := ::lCaseSensitive := !::lCaseSensitive
   METHOD ShowWorkAreas() INLINE __dbgShowWorkAreas(Self)

   METHOD TracepointAdd(cExpr)
   METHOD WatchpointAdd(cExpr)
   METHOD WatchpointDel(xPos)
   METHOD WatchpointsShow()
   METHOD WatchpointsHide()
   METHOD WatchpointEdit(nPos)
   METHOD WatchpointInspect(nPos)
   METHOD WatchGetInfo(nWatch)
   METHOD WatchpointList()

   METHOD VarGetInfo(aVar)
   METHOD VarGetValue(aVar)
   METHOD VarSetValue(aVar, uValue)

   METHOD ResizeWindows(oWindow)
   METHOD NotSupported() INLINE __dbgAlert("Not implemented yet!")

   METHOD OpenDebuggerWindow()
   METHOD CloseDebuggerWindow()

ENDCLASS

METHOD HBDebugger:New()

   t_oDebugger := Self

   /* default the search path for files to the current directory
      that way if the source is in the same directory it will still be found even if the application
      changes the current directory with the SET DEFAULT command. */
   ::cPathForFiles := GetEnv("HB_DBG_PATH")
   If Empty(::cPathForFiles)
      ::cPathForFiles := GetEnv("PATH")
   EndIf
   ::aPathDirs := PathToArray(::cPathForFiles)

   ::lGo := ::lRunAtStartup

   // Store the initial screen dimensions for now
   ::nMaxRow := MaxRow()
   ::nMaxCol := MaxCol()

   ::oPullDown := __dbgBuildMenu(Self)

   ::oWndCode := HBDbWindow():New(1, 0, ::nMaxRow - ::nCmdWndHight - 3, ::nMaxCol)
   ::oWndCode:bKeyPressed := {|nKey|::CodeWindowProcessKey(nKey)}

   AAdd(::aWindows, ::oWndCode)

   ::BuildCommandWindow()
   ::BuildBrowseStack()

   If hb_FileExists(::cSettingsFileName)
      ::LoadSettings()
      ::lGo := ::lRunAtStartup // Once again after settings file is loaded
   EndIf

   Return Self

METHOD PROCEDURE HBDebugger:OpenDebuggerWindow()

   If !::lDebuggerWindowIsOpen
      ::hUserWindow := hb_gtInfo(HB_GTI_GETWIN)
      If ::hDebuggerWindow == Nil
         ::hDebuggerWindow := hb_gtInfo(HB_GTI_GETWIN, {"Debugger", DEBUGGER_MINROW, DEBUGGER_MINCOL, DEBUGGER_MAXROW, DEBUGGER_MAXCOL})
      Else
         hb_gtInfo(HB_GTI_SETWIN, ::hDebuggerWindow)
      EndIf
      ::lDebuggerWindowIsOpen := True
   EndIf

   Return

METHOD PROCEDURE HBDebugger:CloseDebuggerWindow()

   If ::lDebuggerWindowIsOpen
      ::hDebuggerWindow := hb_gtInfo(HB_GTI_GETWIN)
      hb_gtInfo(HB_GTI_SETWIN, ::hUserWindow)
      ::lDebuggerWindowIsOpen := False
   EndIf

   Return

METHOD PROCEDURE HBDebugger:Activate()

   Local lFirst := False

   ::LoadCallStack()
   ::SaveAppState()

   If ::lActive
      ::SaveAppScreen()
   Else
      ::lActive := True
      ::Show()
      If ::lShowCallStack
         ::ShowCallStack()
      EndIf
      lFirst := True
   EndIf
   If ::lShowCallStack
      ::oWndStack:Show()
   EndIf

   ::LoadVars()
   ::ShowVars()

   If ::oWndPnt != Nil
      ::WatchpointsShow()
   EndIf

   // show the topmost procedure
   ::ShowCodeLine(1) // ::aCallStack[1][HB_DBG_CS_LINE], ::aCallStack[1][HB_DBG_CS_MODULE])

   // Most commands can be executed only after activation
   If lFirst
      ::LoadSettings()
   EndIf

   ::HandleEvent()

   Return

METHOD PROCEDURE HBDebugger:All()

   ::lShowPublics := ::lShowPrivates := ::lShowStatics := ;
      ::lShowLocals := ::lShowGlobals := ::lAll := !::lAll

   ::RefreshVars()

   Return

METHOD PROCEDURE HBDebugger:BarDisplay()

   Local cClrItem   := __dbgColors()[8]
   Local cClrHotKey := __dbgColors()[9]

   DispBegin()

   hb_Scroll(::nMaxRow, 0, ::nMaxRow, ::nMaxCol, Nil, Nil, cClrItem)
   hb_DispOutAt(::nMaxRow,  0, "F1-Help F2-Zoom F3-Repeat F4-User F5-Go F6-WA F7-Here F8-Step F9-BkPt F10-Trace", cClrItem)
   hb_DispOutAt(::nMaxRow,  0, "F1", cClrHotKey)
   hb_DispOutAt(::nMaxRow,  8, "F2", cClrHotKey)
   hb_DispOutAt(::nMaxRow, 16, "F3", cClrHotKey)
   hb_DispOutAt(::nMaxRow, 26, "F4", cClrHotKey)
   hb_DispOutAt(::nMaxRow, 34, "F5", cClrHotKey)
   hb_DispOutAt(::nMaxRow, 40, "F6", cClrHotKey)
   hb_DispOutAt(::nMaxRow, 46, "F7", cClrHotKey)
   hb_DispOutAt(::nMaxRow, 54, "F8", cClrHotKey)
   hb_DispOutAt(::nMaxRow, 62, "F9", cClrHotKey)
   hb_DispOutAt(::nMaxRow, 70, "F10", cClrHotKey)

   DispEnd()

   Return

METHOD PROCEDURE HBDebugger:BuildBrowseStack()

   Local aColors

   If ::oBrwStack == Nil
      aColors := __dbgColors()
      ::oBrwStack := HBDbBrowser():New(2, ::nMaxCol - 14, ::nMaxRow - ::nCmdWndHight - 4, ::nMaxCol - 1)
      ::oBrwStack:ColorSpec := aColors[3] + "," + aColors[4] + "," + aColors[5] + "," + aColors[6]
      ::oBrwStack:goTopBlock := {||::oBrwStack:Cargo := 1}
      ::oBrwStack:goBottomBlock := {||::oBrwStack:Cargo := Len(::aProcStack)}
      ::oBrwStack:skipBlock := {|nSkip, nOld|nOld := ::oBrwStack:Cargo, ;
         ::oBrwStack:Cargo += nSkip, ;
         ::oBrwStack:Cargo := Min(Max(::oBrwStack:Cargo, 1), ;
         Len(::aProcStack)), ::oBrwStack:Cargo - nOld}

      ::oBrwStack:Cargo := 1 // Actual highlighted row

      ::oBrwStack:AddColumn(HBDbColumnNew("", {||IIf(Len(::aProcStack) > 0, ;
         PadC(::aProcStack[::oBrwStack:Cargo][HB_DBG_CS_FUNCTION], 14), Space(14))}))
   EndIf

   Return

METHOD PROCEDURE HBDebugger:BuildCommandWindow()

   Local nSize

   ::oWndCommand := HBDbWindow():New(::nMaxRow - ::nCmdWndHight - 2, 0, ::nMaxRow - 1, ::nMaxCol, "Command")

   ::oWndCommand:bKeyPressed := {|nKey|::CommandWindowProcessKey(nKey)}
   ::oWndCommand:bPainted    := {||::CommandWindowDisplay(), ;
       hb_DispOutAt(::oWndCommand:nBottom - 1, ::oWndCommand:nLeft + 1, ;
                    "> ", __dbgColors()[2]), ;
      ::oGetCommand:SetColor(__dbgColors()[2]):display()}
   AAdd(::aWindows, ::oWndCommand)

   ::aHistCommands := {""}
   ::aLastCommands := {""}
   ::nCommand := 1

   nSize := ::oWndCommand:nRight - ::oWndCommand:nLeft - 3
   ::oGetCommand := HbDbInput():new(::oWndCommand:nBottom - 1, ::oWndCommand:nLeft + 3, nSize, "", __dbgColors()[2], Max(nSize, 256))

   Return

METHOD PROCEDURE HBDebugger:CallStackProcessKey(nKey)

   Local n
   Local nSkip
   Local lUpdate := False

   Switch nKey
   Case K_HOME
   Case K_CTRL_PGUP
   Case K_CTRL_HOME

      If ::oBrwStack:Cargo > 1
         ::oBrwStack:GoTop()
         ::oBrwStack:ForceStable()
         lUpdate := True
      EndIf
      Exit

   Case K_END
   Case K_CTRL_PGDN
   Case K_CTRL_END

      If ::oBrwStack:Cargo < Len(::aProcStack)
         ::oBrwStack:GoBottom()
         ::oBrwStack:ForceStable()
         lUpdate := True
      EndIf
      Exit

   Case K_UP

      If ::oBrwStack:Cargo > 1
         ::oBrwStack:Up()
         ::oBrwStack:ForceStable()
         lUpdate := True
      EndIf
      Exit

   Case K_DOWN

      If ::oBrwStack:Cargo < Len(::aProcStack)
         ::oBrwStack:Down()
         ::oBrwStack:ForceStable()
         lUpdate := True
      EndIf
      Exit

   Case K_PGUP

      ::oBrwStack:PageUp()
      ::oBrwStack:ForceStable()
      lUpdate := True
      Exit

   Case K_PGDN

      ::oBrwStack:PageDown()
      ::oBrwStack:ForceStable()
      lUpdate := True
      Exit

   Case K_LBUTTONDOWN

      If (nSkip := MRow() - ::oWndStack:nTop - ::oBrwStack:RowPos) != 0
         If nSkip > 0
            For n := 1 To nSkip
               ::oBrwStack:Down()
               ::oBrwStack:Stabilize()
            Next
         Else
            For n := 1 To nSkip + 2 Step -1
               ::oBrwStack:Up()
               ::oBrwStack:Stabilize()
            Next
         EndIf
         ::oBrwStack:ForceStable()
      EndIf
      lUpdate := True
      Exit

   EndSwitch

   If lUpdate
      If ::oWndVars != Nil .AND. ::oWndVars:lVisible
         ::LoadVars()
         ::ShowVars()
      EndIf

      // jump to source line for a function

#if 0
      If ::aCallStack[::oBrwStack:Cargo][HB_DBG_CS_LINE] != Nil
         ::ShowCodeLine(::aCallStack[::oBrwStack:Cargo][HB_DBG_CS_LINE], ::aCallStack[::oBrwStack:Cargo][HB_DBG_CS_MODULE])
      Else
         ::GotoLine(1)
      EndIf
#endif

      ::ShowCodeLine(::oBrwStack:Cargo)
   EndIf

   Return

METHOD PROCEDURE HBDebugger:CodeblockTrace()

   ::oPullDown:GetItemByIdent("CODEBLOCK"):checked := ::lCBTrace := !::lCBTrace
   __dbgSetCBTrace(::pInfo, ::lCBTrace)

   Return

METHOD PROCEDURE HBDebugger:CodeWindowProcessKey(nKey)

   If ::oBrwText != Nil

      Switch nKey
      Case K_CTRL_PGUP
      Case K_CTRL_HOME

         ::oBrwText:GoTop()
         Exit

      Case K_CTRL_PGDN
      Case K_CTRL_END

         ::oBrwText:GoBottom()
         ::oBrwText:nCol := ::oWndCode:nLeft + 1
         ::oBrwText:nFirstCol := ::oWndCode:nLeft + 1
         Exit

      Case K_HOME
         ::oBrwText:Home()
         Exit

      Case K_END
         ::oBrwText:End()
         Exit

      Case K_LEFT
         ::oBrwText:Left()
         Exit

      Case K_RIGHT
         ::oBrwText:Right()
         Exit

      Case K_UP
         ::oBrwText:Up()
         Exit

      Case K_DOWN
         ::oBrwText:Down()
         Exit

      Case K_PGUP
         ::oBrwText:PageUp()
         Exit

      Case K_PGDN
         ::oBrwText:PageDown()
         Exit

      EndSwitch
   EndIf

   Return

METHOD PROCEDURE HBDebugger:Colors()

   Local oWndColors := HBDbWindow():New(4, 5, 16, ::nMaxCol - 5, "Debugger Colors[1..11]", ::ClrModal())
   Local aColors := { ;
      "Border", "Text", "Text High", "Text PPO", "Text Selected", ;
      "Text High Sel.", "Text PPO Sel.", "Menu", "Menu High", ;
      "Menu Selected", "Menu High Sel." }
   Local oBrwColors := HBDbBrowser():New(oWndColors:nTop + 1, oWndColors:nLeft + 1, oWndColors:nBottom - 1, oWndColors:nRight - 1)
   Local nWidth := oWndColors:nRight - oWndColors:nLeft - 1
   Local oCol

   If ::lMonoDisplay
      __dbgAlert("Monochrome display")
      Return
   EndIf

   oBrwColors:Cargo := {1, {}}  // Actual highlighted row
   oBrwColors:ColorSpec := ::ClrModal()
   oBrwColors:goTopBlock := {||oBrwColors:cargo[1] := 1}
   oBrwColors:goBottomBlock := {||oBrwColors:cargo[1] := Len(oBrwColors:cargo[2][1])}
   oBrwColors:skipBlock := {|nPos|(nPos := ArrayBrowseSkip(nPos, oBrwColors), oBrwColors:cargo[1] := oBrwColors:cargo[1] + nPos, nPos)}

   oBrwColors:AddColumn(oCol := HBDbColumnNew("", {||aColors[oBrwColors:Cargo[1]]}))
   oCol:Width := 14
   oCol:defColor := {1, 2}
   AAdd(oBrwColors:Cargo[2], aColors)
   oBrwColors:AddColumn(oCol := HBDbColumnNew("", {||PadR('"' + ::aColors[oBrwColors:Cargo[1]] + '"', nWidth - 15)}))
   AAdd(oBrwColors:Cargo[2], aColors)
   oCol:defColor := {1, 3}
   oCol:Width := 50
   oBrwColors:autolite := False

   oWndColors:bPainted := {||oBrwColors:ForceStable(), RefreshVarsS(oBrwColors)}

   oWndColors:bKeyPressed := {|nKey|SetsKeyPressed(nKey, oBrwColors, ;
      Len(aColors), oWndColors, "Debugger Colors", ;
      {||::EditColor(oBrwColors:Cargo[1], oBrwColors)})}

   oWndColors:ShowModal()

   ::LoadColors()

   Return

METHOD PROCEDURE HBDebugger:CommandWindowDisplay(cLine, lCmd)

   Local n
   Local nRow
   Local nSize

   If cLine != Nil
      cLine := IIf(lCmd, "> ", "      ") + cLine
      If Len(::aHistCommands) >= DEBUGGER_CMDHIST_SIZE
         ADel(::aHistCommands, 1)
         ::aHistCommands[Len(::aHistCommands)] := cLine
      Else
         AAdd(::aHistCommands, cLine)
      EndIf
   EndIf

   n := Len(::aHistCommands)
   nRow := ::oWndCommand:nBottom
   nSize := ::oWndCommand:nRight - ::oWndCommand:nLeft - 1
   hb_DispOutAt(--nRow, ::oWndCommand:nLeft + 1, PadR("> ", nSize), __dbgColors()[2])
   Do While --nRow > ::oWndCommand:nTop
      hb_DispOutAt(nRow, ::oWndCommand:nLeft + 1, PadR(IIf(n > 0, ::aHistCommands[n--], ""), nSize), __dbgColors()[2])
   EndDo

   Return

METHOD PROCEDURE HBDebugger:CommandWindowProcessKey(nKey)

   Local cCommand
   Local n

   Switch nKey
   Case K_UP
   Case K_F3
      If ::nCommand > 1
         ::aLastCommands[::nCommand] := RTrim(::oGetCommand:getValue())
         ::oGetCommand:setValue(::aLastCommands[--::nCommand]):display()
      EndIf
      Exit
   Case K_DOWN
      If ::nCommand < Len(::aLastCommands)
         ::aLastCommands[::nCommand] := RTrim(::oGetCommand:getValue())
         ::oGetCommand:setValue(::aLastCommands[++::nCommand]):display()
      EndIf
      Exit
   Case K_ENTER
      cCommand := RTrim(::oGetCommand:getValue())
      If !Empty(cCommand)
         If (n := hb_AScan(::aLastCommands, cCommand, Nil, Nil, True)) > 0 .AND. n < Len(::aLastCommands)
            hb_ADel(::aLastCommands, n, True)
         EndIf
         ::nCommand := Len(::aLastCommands)
         ::aLastCommands[::nCommand] := cCommand
         AAdd(::aLastCommands, "")
         ::nCommand := Len(::aLastCommands)
         ::CommandWindowDisplay(cCommand, True)
         ::DoCommand(cCommand)
      EndIf
      hb_DispOutAt(::oWndCommand:nBottom - 1, ::oWndCommand:nLeft + 1, PadR("> ", ::oWndCommand:nRight - ::oWndCommand:nLeft - 1), __dbgColors()[2])
      ::oGetCommand:setValue(""):display()
      Exit
   Otherwise
      ::oGetCommand:applyKey(nKey)
   EndSwitch

   Return

/*
 * ?? <expr>
 *      displays inspect window with value or display nothing on error
 * ? <expr>
 *      displays either result or error description in command window
 */
METHOD HBDebugger:DoCommand(cCommand)

   Local aCmnd[3]
   Local cParam1 := ""
   Local cParam2 := ""
   Local cParams := ""
   Local cResult
   Local lValid
   Local oWindow
   Local n

   cCommand := AllTrim(cCommand)

   Do Case
   Case Empty(cCommand)
      Return ""

   Case hb_LeftEq(cCommand, "??")
      cParams := AllTrim(SubStr(cCommand, 3))
      cCommand := "??"

   Case hb_LeftEq(cCommand, "?")
      cParams := SubStr(cCommand, 2)
      cCommand := "?"

   Otherwise
      If (n := At(" ", cCommand)) > 0
         cParam1 := cParams := AllTrim(SubStr(cCommand, n + 1))
         cCommand := Left(cCommand, n - 1)
         If (n := At(" ", cParam1)) > 0
            cParam2 := AllTrim(SubStr(cParam1, n + 1))
            cParam1 := Left(cParam1, n - 1)
         EndIf
      EndIf
      cCommand := Upper(cCommand)
      cParam1 := Upper(cParam1)
   EndCase

   Do Case
   Case cCommand == "??" .OR. cCommand == "?"
      aCmnd[WP_TYPE] := cCommand
      aCmnd[WP_EXPR] := cParams

      ::RestoreAppState()
      cResult := ::GetExprValue(cParams, @lValid)
      ::SaveAppState()

      If aCmnd[WP_TYPE] == "??"
         If lValid
            ::Inspect(aCmnd[WP_EXPR], cResult)
            cResult := ""  // discard result
         EndIf
      ElseIf lValid
         cResult := __dbgValToStr(cResult)
      EndIf
      ::RefreshVars()

   Case hb_LeftEqN("ANIMATE", cCommand, 4)
      If ::lActive
         ::lAnimate := True
         ::Animate()
      EndIf

   Case cCommand == "BP"
      If Empty(cParam1)
         ::BreakPointToggle()
      ElseIf IsDigit(cParam1)
         ::BreakPointToggle(Val(cParam1), IIf(Empty(cParam2), ::cPrgName, cParam2))
      ElseIf hb_asciiIsAlpha(cParam1) .OR. hb_LeftEq(cParam1, "_")
         ::BreakPointFunc(cParam1)
      EndIf

   Case hb_LeftEqN("CALLSTACK", cCommand, 4)
      ::Stack(cParam1)

   Case hb_LeftEqN("DELETE", cCommand, 3)
      Do Case
      Case cParam1 == "BP"
         ::BreakPointDelete(cParam2)
      Case cParam1 == "WP" .OR. cParam2 == "TP"
         ::WatchpointDel(cParam2)
      Case cParam1 == "ALL"
         Do Case
         Case Empty(cParam2)
            ::BreakPointDelete(cParam1)
            ::WatchpointDel(cParam1)
         Case hb_LeftEqI("BP", cParam2)
            ::BreakPointDelete(cParam1)
         Case hb_LeftEqI("WP", cParam2) .OR. hb_LeftEqI("TP", cParam2)
            ::WatchpointDel(cParam1)
         Otherwise
            // Cl*pper clears break and watch points in such case
            cResult := "Command error"
         EndCase
      Otherwise
         cResult := "Command error"
      EndCase

   Case cCommand == "DOS"
      ::OsShell()

   Case hb_LeftEq("FILE", cCommand)
      Do Case
      Case Empty(cParam1)
         ::OpenMenu(cCommand)
      Case hb_LeftEq("OPEN", cParam1)
         ::Open(cParam2)
      Case hb_LeftEq("RESUME", cParam1)
         ::Resume()
      Case hb_LeftEq("OS", cParam1) .OR. hb_LeftEq("DOS", cParam1)
         ::OSShell()
      Case hb_LeftEq("EXIT", cParam1)
         ::Quit()
      Otherwise
         cResult := "Command error"
      EndCase

   Case cCommand == "FIND"
      ::Locate(0, cParams)

   Case hb_LeftEqN("GOTO", cCommand, 4) .AND. (n := Val(cParam1)) > 0
      ::GoToLine(n)

   Case hb_LeftEq("GO", cCommand)
      ::Go()

   Case cCommand == "HELP"
      ::ShowHelp(cParam1)

   Case hb_LeftEqN("INPUT", cCommand, 4)
      If Empty(cParams)
         cParams := AllTrim(::InputBox("File name", Nil, {|cFile|hb_FileExists(cFile) .OR. (__dbgAlert("File unavailable"), False)}))
         If LastKey() == K_ESC
            cParams := ""
         EndIf
      EndIf
      If !Empty(cParams)
         ::DoScript(cParams)
      EndIf

   Case cCommand == "LIST"
      Switch cParam1
      Case "BP"
         ::BreakPointList()
         Exit
      Case "WP"
      Case "TP"
         ::WatchpointList()
         Exit
      Otherwise
         cResult := "Command error"
      EndSwitch

   Case hb_LeftEq("LOCATE", cCommand)
      Do Case
      Case Empty(cParam1)
         ::OpenMenu(cCommand)
      Case hb_LeftEq("FIND", cParam1)
         ::Locate(0, cParam2)
      Case hb_LeftEq("NEXT", cParam1)
         ::FindNext()
      Case hb_LeftEq("PREVIOUS", cParam1)
         ::FindPrevious()
      Case hb_LeftEq("GOTOLINE", cParam1)
         ::SearchLine(cParam2)
      Case hb_LeftEq("CASESENSITIVE", cParam1)
         ::ToggleCaseSensitive()
      Otherwise
         cResult := "Command error"
      EndCase

   Case hb_LeftEq("MONITOR", cCommand)

      /* Here the order of CASEs makes sense: M P is Public, while M Pr is
       * Private, etc. */
      Do Case
      Case hb_LeftEq("PUBLIC", cParam1)
         ::Public()
      Case hb_LeftEq("PRIVATE", cParam1)
         ::Private()
      Case hb_LeftEq("STATIC", cParam1)
         ::Static()
      Case hb_LeftEq("LOCAL", cParam1)
         ::Local()
      Case hb_LeftEq("GLOBAL", cParam1)
         ::Global()
      Case hb_LeftEq("ALL", cParam1)
         ::All()
      Case hb_LeftEq("SORT", cParam1)
         ::Sort()
      Case hb_LeftEq("SHOWALLGLOBALS", cParam1)
         ::ShowAllGlobals()
      Otherwise
         cResult := "Command error"
      EndCase

   Case cCommand == "NEXT"
      ::FindNext()

   Case cCommand == "NUM"
      Switch cParam1
      Case "OFF"
         ::LineNumbers(False)
         Exit
      Case "ON"
         ::LineNumbers(True)
         Exit
      Otherwise
         ::LineNumbers()
         Exit
      EndSwitch

   Case hb_LeftEq("OPTIONS", cCommand)
      Do Case
      Case Empty(cParam1)
         ::OpenMenu(cCommand)
      Case hb_LeftEq("PREPROCESSEDCODE", cParam1)
         ::OpenPPO()
      Case hb_LeftEq("LINENUMBERS", cParam1)
         ::LineNumbers()
      Case hb_LeftEq("EXCHANGESCREENS", cParam1) .OR. hb_LeftEq("SWAPONINPUT", cParam1) .OR. hb_LeftEq("MENUBAR", cParam1)
         ::NotSupported()
      Case hb_LeftEq("CODEBLOCKTRACE", cParam1)
         ::CodeblockTrace()
      Case hb_LeftEq("MONODISPLAY", cParam1)
         ::MonoDisplay()
      Case hb_LeftEq("COLORS", cParam1)
         If Empty(cParam2)
            ::Colors()
         Else
            cParam2 := SubStr(cParam2, At("{", cParam2) + 1)
            For n := 1 To 11
               If "," $ cParam2
                  ::aColors[n] := ;
                     StrTran(Left(cParam2, At(",", cParam2) - 1), '"')
                  cParam2 := SubStr(cParam2, At(",", cParam2) + 1)
               Else
                  ::aColors[n] := ;
                     StrTran(Left(cParam2, At("}", cParam2) - 1), '"')
               EndIf
            Next
            ::LoadColors()
         EndIf
      Case hb_LeftEq("TABWIDTH", cParam1)
         If IsDigit(cParam2)
            ::nTabWidth := Min(Val(cParam2), 16)
         Else
            ::TabWidth()
         EndIf
      Case hb_LeftEq("PATHFORFILES", cParam1)
         ::PathForFiles(AllTrim(cParam2))
      Case hb_LeftEq("RUNATSTARTUP", cParam1)
         ::RunAtStartup(True)
      Case hb_LeftEq("NORUNATSTARTUP", cParam1)
         ::RunAtStartup(False)
      Case hb_LeftEq("SAVESETTINGS", cParam1)
         ::SaveSettings(AllTrim(cParam2))
      Case hb_LeftEq("RESTORESETTINGS", cParam1)
         ::RestoreSettings(AllTrim(cParam2))
      Otherwise
         cResult := "Command error"
      EndCase

   Case hb_LeftEqN("OUTPUT", cCommand, 4)
      ::ShowAppScreen()

   Case hb_LeftEq("POINT", cCommand)
      Do Case
      Case Empty(cParam1)
         ::OpenMenu(cCommand)
      Case hb_LeftEq("WATCHPOINT", cParam1)
         ::WatchpointAdd()
      Case hb_LeftEq("TRACEPOINT", cParam1)
         ::TracepointAdd()
      Case hb_LeftEq("BREAKPOINT", cParam1)
         ::BreakPointToggle()
      Case hb_LeftEq("DELETE", cParam1)
         ::WatchpointDel()
      Otherwise
         cResult := "Command error"
      EndCase

   Case cCommand == "PREV"
      ::FindPrevious()

   Case hb_LeftEq("QUIT", cCommand)
      ::Quit()

   // TODO: Support RESTART

   Case hb_LeftEqN("RESUME", cCommand, 4)
      ::Resume()

   Case hb_LeftEq("RUN", cCommand)
      Do Case
      Case Empty(cParam1)
         ::OpenMenu(cCommand)
      Case hb_LeftEq("ANIMATE", cParam1)
         ::ToggleAnimate()
         ::Animate()
      Case hb_LeftEq("STEP", cParam1)
         ::Step()
      Case hb_LeftEq("TRACE", cParam1)
         ::Trace()
      Case hb_LeftEq("GO", cParam1)
         ::Go()
      Case hb_LeftEq("TOCURSOR", cParam1)
         ::ToCursor()
      Case hb_LeftEq("NEXTROUTINE", cParam1)
         ::NextRoutine()
      Case hb_LeftEq("SPEED", cParam1)
         If IsDigit(cParam2)
            ::nSpeed := Min(Val(cParam2), 65534)
         Else
            ::Speed()
         EndIf
      Otherwise
         cResult := "Command error"
      EndCase

   Case hb_LeftEqN("SPEED", cCommand, 4)
      If IsDigit(cParam1)
         ::nSpeed := Min(Val(cParam1), 65534)
      Else
         ::Speed()
      EndIf

   Case cCommand == "STEP"
      ::Step()

   Case cCommand == "TP"
      ::TracepointAdd(cParams)

   Case hb_LeftEq("VIEW", cCommand)
      Do Case
      Case Empty(cParam1)
         ::OpenMenu(cCommand)
      Case hb_LeftEq("SETS", cParam1)
         ::ViewSets()
      Case hb_LeftEq("WORKAREAS", cParam1)
         ::ShowWorkAreas()
      Case hb_LeftEq("APPSCREEN", cParam1)
         ::ShowAppScreen()
      Case hb_LeftEq("CALLSTACK", cParam1)
         ::Stack()
      Otherwise
         ::Open(cParams)
      EndCase

   Case hb_LeftEq("WINDOW", cCommand)
      Do Case
      Case Empty(cParam1)
         ::OpenMenu(cCommand)
      Case hb_LeftEq("NEXT", cParam1)
         ::NextWindow()
      Case hb_LeftEq("PREV", cParam1)
         ::PrevWindow()
      Case hb_LeftEq("MOVE", cParam1)
         If Empty(cParam2)
            ::NotSupported()
         Else
            oWindow := ::aWindows[::nCurrentWindow]
            If (n := At(" ", cParam2)) > 0
               n := Val(SubStr(cParam2, n))
            EndIf
            oWindow:Resize(Val(cParam2), n, oWindow:nBottom + Val(cParam2) - oWindow:nTop, oWindow:nRight + n - oWindow:nLeft)
            ::lWindowsAutoSized := False
         EndIf
      Case hb_LeftEq("SIZE", cParam1)
         If Empty(cParam2)
            ::NotSupported()
         Else
            If Val(cParam2) >= 2 .AND. ;
              (n := At(" ", cParam2)) > 0 .AND. Val(SubStr(cParam2, n)) > 0
               oWindow := ::aWindows[::nCurrentWindow]
               oWindow:Resize(oWindow:nTop, oWindow:nLeft, Val(cParam2) - 1 + oWindow:nTop, Val(SubStr(cParam2, n)) - 1 + oWindow:nLeft)
               ::lWindowsAutoSized := False
            EndIf
         EndIf
      Case hb_LeftEq("ZOOM", cParam1) .OR. hb_LeftEq("ICONIZE", cParam1) .OR. hb_LeftEq("TILE", cParam1)
         ::NotSupported()
      Otherwise
         cResult := "Command error"
      EndCase

   Case cCommand == "WP"
      ::WatchpointAdd(cParams)

   Otherwise
      cResult := "Command error"

   EndCase

   If ::lActive

      hb_DispOutAt(::oWndCommand:nBottom - 1, ::oWndCommand:nLeft + 1, Space(::oWndCommand:nRight - ::oWndCommand:nLeft - 1), __dbgColors()[2])
      If !Empty(cResult)
         ::CommandWindowDisplay(cResult, False)
      EndIf
   EndIf

   Return cResult

METHOD PROCEDURE HBDebugger:DoScript(cFileName)

   Local nPos
   Local cLine

   If hb_FileExists(cFileName)
      For Each cLine In __dbgTextToArray(MemoRead(cFileName))
         cLine := AllTrim(cLine)
         If ::lActive .OR. ((nPos := At(" ", cLine)) > 0 .AND. hb_LeftEqI("OPTIONS", Left(cLine, nPos - 1)))
            // In inactive debugger, only "OPTIONS" commands can be executed safely
            ::DoCommand(cLine)
         EndIf
      Next
   EndIf

   Return

METHOD PROCEDURE HBDebugger:EditColor(nColor, oBrwColors)

   Local cColor := '"' + ::aColors[nColor] + '"'

   oBrwColors:RefreshCurrent()
   oBrwColors:ForceStable()

   If __dbgInput(Row(), oBrwColors:nLeft + oBrwColors:GetColumn(1):width + 1, ;
                  oBrwColors:getColumn(2):Width, ;
                  @cColor, __dbgExprValidBlock("C"), ;
                  SubStr(::ClrModal(), 5))
      ::aColors[nColor] := &cColor
   EndIf

   oBrwColors:RefreshCurrent()
   oBrwColors:ForceStable()

   Return

METHOD PROCEDURE HBDebugger:EditSet(nSet, oBrwSets)

   Local cSet  := PadR(__dbgValToExp(Set(nSet)), oBrwSets:getColumn(2):Width)
   Local cType := ValType(Set(nSet))

   oBrwSets:RefreshCurrent()
   oBrwSets:ForceStable()

   If __dbgInput(Row(), oBrwSets:nLeft + oBrwSets:GetColumn(1):width + 1, ;
                  oBrwSets:getColumn(2):Width, ;
                  @cSet, __dbgExprValidBlock(cType), ;
                  SubStr(::ClrModal(), 5), 256)
      Set(nSet, &cSet)
   EndIf

   oBrwSets:RefreshCurrent()
   oBrwSets:ForceStable()

   Return

METHOD PROCEDURE HBDebugger:EditVar(nVar)

   Local cVarName := ::aVars[nVar][1]
   Local cVarStr
   Local oErr
   Local uVarValue := ::VarGetValue(::aVars[nVar])

   If ValType(uVarValue) $ "AHOPB"
      ::InputBox(cVarName, uVarValue, Nil, False)
   Else
      cVarStr := ::InputBox(cVarName, __dbgValToExp(uVarValue), __dbgExprValidBlock())

      If LastKey() != K_ESC
         BEGIN SEQUENCE WITH __BreakBlock()
            ::VarSetValue(::aVars[nVar], &cVarStr)
         RECOVER USING oErr
            __dbgAlert(oErr:description)
         END SEQUENCE
      EndIf
   EndIf

   ::oBrwVars:RefreshCurrent()
   ::oBrwVars:ForceStable()

   Return

METHOD HBDebugger:FindNext()
   Return ::Locate(1, ::cSearchString)

METHOD HBDebugger:FindPrevious()
   Return ::Locate(2, ::cSearchString)

METHOD HBDebugger:GetExprValue(xExpr, lValid)

   Local xResult
   Local oErr

   lValid := False

   xResult := __dbgGetExprValue(::pInfo, xExpr, @lValid)
   If !lValid
      oErr := xResult
      If oErr:ClassName() == "ERROR"
         xResult := oErr:operation + ": " + oErr:description
         If hb_IsArray(oErr:args)
            xResult += "; arguments:"
            AEval(oErr:args, {|x, i|xResult += IIf(i == 1, " ", ", ") + __dbgValToStr(x)})
         EndIf
      Else
         xResult := "Syntax error"
      EndIf
   EndIf

   Return xResult

METHOD HBDebugger:GetSourceFiles()
   Return __dbgGetSourceFiles(::pInfo)

METHOD HBDebugger:ModuleMatch(cModuleName1, cModuleName2)
   Return __dbgModuleMatch(::pInfo, cModuleName1, cModuleName2)

METHOD PROCEDURE HBDebugger:Global()

   ::lShowGlobals := !::lShowGlobals
   ::RefreshVars()

   Return

METHOD PROCEDURE HBDebugger:Go()

   // we are starting to run again so reset to the deepest call if
   // displaying stack
   If ::oBrwStack != Nil
      ::oBrwStack:GoTop()
   EndIf
   ::RestoreAppScreen()
   ::RestoreAppState()
   __dbgSetGo(::pInfo)
   ::Exit()

   Return

METHOD PROCEDURE HBDebugger:GotoLine(nLine)

   ::oBrwText:GotoLine(nLine)

   Return

METHOD PROCEDURE HBDebugger:HandleEvent()

   Local nPopup
   Local oWnd
   Local nKey
   Local nMRow
   Local nMCol

   If ::lAnimate
      If ::nSpeed != 0
         Inkey(::nSpeed / 10)
      EndIf
      If __dbgInvokeDebug()  // NextKey() == K_ALT_D
         ::lAnimate := False
      Else
         ::Step()
         Return
      EndIf
   EndIf

   ::lEnd := False

   Do While !::lEnd

      If ::oWndCommand:lFocused
         ::oGetCommand:showCursor()
      ElseIf ::oWndCode:lFocused .AND. ::oBrwText != Nil
         ::oBrwText:ForceStable()
         SetCursor(SC_SPECIAL1)
      Else
         SetCursor(SC_NONE)
      EndIf
      nKey := __dbgInkey()
      SetCursor(SC_NONE)

      If nKey == K_ALT_X
         t_oDebugger:Quit()
      ElseIf ::oPullDown:IsOpen()
         ::oPullDown:ProcessKey(nKey)
         If ::oPullDown:nOpenPopup == 0 // Closed
            ::aWindows[::nCurrentWindow]:Show(True)
         EndIf
      Else
         Switch nKey
         Case K_LDBLCLK

            If MRow() != 0 .AND. MRow() != ::nMaxRow

               nMRow := MRow()
               nMCol := MCol()
               For Each oWnd In ::aWindows
                  If oWnd:IsOver(nMRow, nMCol)
                     If !oWnd:lFocused
                        ::aWindows[::nCurrentWindow]:Show(False)
                        ::nCurrentWindow := oWnd:__enumIndex()
                        oWnd:Show(True)
                     EndIf
                     oWnd:LDblClick(nMRow, nMCol)
                     Exit
                  EndIf
               Next
            EndIf
            Exit

         Case K_LBUTTONDOWN

            If MRow() == 0

               If (nPopup := ::oPullDown:GetItemOrdByCoors(0, MCol())) != 0
                  ::oPullDown:ShowPopup(nPopup)
               EndIf

            ElseIf MRow() != ::nMaxRow

               nMRow := MRow()
               nMCol := MCol()
               For Each oWnd In ::aWindows
                  If oWnd:IsOver(nMRow, nMCol)
                     If !oWnd:lFocused
                        ::aWindows[::nCurrentWindow]:Show(False)
                        ::nCurrentWindow := oWnd:__enumIndex()
                        oWnd:Show(True)
                     EndIf
                     oWnd:LButtonDown(nMRow, nMCol)
                     Exit
                  EndIf
               Next
            EndIf
            Exit

         Case K_RBUTTONDOWN
            Exit
#if 0
         Case K_ESC
            ::RestoreAppStatus()
            t_oDebugger := Nil
            s_lExit := True
            DispEnd()
            ::Exit()
            Exit
#endif

         Case K_ENTER
            If !Empty(::oGetCommand:getValue())
               ::oWndCommand:KeyPressed(nKey)
               Exit
            EndIf
         Case K_UP
         Case K_DOWN
         Case K_LEFT
         Case K_RIGHT
         Case K_PGUP
         Case K_PGDN
         Case K_HOME
         Case K_END
         Case K_DEL
         Case K_CTRL_PGUP
         Case K_CTRL_PGDN
         Case K_CTRL_HOME
         Case K_CTRL_END
         Case K_CTRL_ENTER
            ::aWindows[::nCurrentWindow]:KeyPressed(nKey)
            Exit

         Case K_ALT_U // Move the border between Command and Code windows Up
            ::ResizeCmdWnd(1)
            Exit

         Case K_ALT_D // Move the border between Command and Code windows Down
            ::ResizeCmdWnd(-1)
            Exit

         Case K_ALT_G // Grow active window
         Case K_ALT_S // Shrink active window
            ::NotSupported()
            Exit

         Case K_F1
            ::ShowHelp()
            Exit

         Case K_F2
            ::NotSupported()
            Exit

         Case K_F4
            ::ShowAppScreen()
            Exit

         Case K_F5
            ::Go()
            Exit

         Case K_CTRL_F5
            ::NextRoutine()
            Exit

         Case K_F6
            ::ShowWorkAreas()
            Exit

         Case K_F7
            ::ToCursor()
            Exit

         Case K_F8
            ::Step()
            Exit

         Case K_F9
            ::BreakPointToggle()
            Exit

         Case K_F10
            ::Trace()
            Exit

         Case K_TAB
            ::NextWindow()
            Exit

         Case K_SH_TAB
            ::PrevWindow()
            Exit

         Otherwise
            If !::OpenMenu(__dbgAltToKey(nKey))
               ::oWndCommand:KeyPressed(nKey)
            EndIf
         EndSwitch
      EndIf
   EndDo

   Return

METHOD PROCEDURE HBDebugger:Hide()

   ::CloseDebuggerWindow()

   Return

METHOD PROCEDURE HBDebugger:HideCallStack()

   ::lShowCallStack := False

   If ::oWndStack != Nil
      DispBegin()
      ::oWndStack:Hide()
      If ::aWindows[::nCurrentWindow] == ::oWndStack
         ::NextWindow()
      EndIf
      ::RemoveWindow(::oWndStack)
      ::oWndStack := Nil

      ::oWndCode:Resize(Nil, Nil, Nil, ::oWndCode:nRight + 16)
      If ::oWndVars != Nil
         ::oWndVars:Resize(Nil, Nil, Nil, ::oWndVars:nRight + 16)
      EndIf
      If ::oWndPnt != Nil
         ::oWndPnt:Resize(Nil, Nil, Nil, ::oWndPnt:nRight + 16)
      EndIf
      DispEnd()
   EndIf

   Return

METHOD PROCEDURE HBDebugger:HideVars()

   Local nTop

   If ::oWndVars == Nil
      Return
   EndIf

   ::oWndVars:Hide()
   If ::oWndPnt == Nil
      nTop := 1
   Else
      ::oWndPnt:Resize(1, Nil, ::oWndPnt:nBottom - (::oWndPnt:nTop - 1))
      ::oBrwPnt:Resize(2, Nil, ::oWndPnt:nBottom - 1)
      nTop := ::oWndPnt:nBottom + 1
   EndIf
   ::oWndCode:Resize(nTop)
   If ::oBrwText != Nil
      ::oBrwText:Resize(::oWndCode:nTop + 1)
   EndIf

   If ::aWindows[::nCurrentWindow] == ::oWndVars
      ::NextWindow()
   EndIf

   Return

METHOD HBDebugger:InputBox(cMsg, uValue, bValid, lEditable)

   Local nTop    := Int((::nMaxRow / 2) - 5)
   Local nLeft   := Int((::nMaxCol / 2) - 25)
   Local nBottom := nTop + 2
   Local nRight  := nLeft + 50
   Local cType   := ValType(uValue)
   Local nWidth  := nRight - nLeft - 1
   Local uTemp
   Local lExit
   Local oWndInput := HBDbWindow():New(nTop, nLeft, nBottom, nRight, cMsg, ::oPullDown:cClrPopup)

   oWndInput:lShadow := True
   oWndInput:Show()

   uTemp := uValue

   If hb_defaultValue(lEditable, True)

      If !cType == "C" .OR. Len(uValue) < nWidth
         uTemp := PadR(IIf(cType == "N", hb_ntos(uValue), uValue), nWidth)
      EndIf
      If bValid == Nil .AND. cType $ "N"
         bValid := __dbgExprValidBlock(cType)
      EndIf
      __dbgInput(nTop + 1, nLeft + 1, nWidth, @uTemp, bValid, __dbgColors()[5], Max(Max(nWidth, Len(uTemp)), 256))
      Switch cType
      Case "C" ; uTemp := AllTrim(uTemp) ; Exit
      Case "N" ; uTemp := Val(uTemp)     ; Exit
      EndSwitch

   Else

      hb_DispOutAt(nTop + 1, nLeft + 1, left(__dbgValToStr(uValue), nRight - nLeft - 1), __dbgColors()[2] + "," + __dbgColors()[5])
      SetPos(nTop + 1, nLeft + 1)

      lExit := False

      Do While !lExit

         Switch __dbgInkey()
         Case K_ESC
            lExit := True
            Exit

         Case K_ENTER

            Switch cType
            Case "A"
               If Len(uValue) == 0
                  __dbgAlert("Array is empty")
               Else
                  __dbgArrays(uValue, cMsg)
               EndIf
               Loop
            Case "H"
               If Len(uValue) == 0
                  __dbgAlert("Hash is empty")
               Else
                  __dbgHashes(uValue, cMsg)
               EndIf
               Loop
            Case "O"
               __dbgObject(uValue, cMsg)
               Loop
            EndSwitch

         Otherwise
            __dbgAlert("Value cannot be edited")

         EndSwitch
      EndDo
   EndIf

   oWndInput:Hide()

   Return uTemp

METHOD PROCEDURE HBDebugger:Inspect(uValue, cValueName)

   ::InputBox(uValue, cValueName, Nil, False)

   Return

METHOD HBDebugger:IsValidStopLine(cName, nLine)
   Return __dbgIsValidStopLine(::pInfo, cName, nLine)

METHOD HBDebugger:RunAtStartup(lRunAtStartup)

   ::lRunAtStartup := hb_defaultValue(lRunAtStartup, !::lRunAtStartup)
   ::oPulldown:GetItemByIdent("ALTD"):checked := ::lRunAtStartup

   Return Self

METHOD HBDebugger:LineNumbers(lLineNumbers)

   ::lLineNumbers := hb_defaultValue(lLineNumbers, !::lLineNumbers)
   ::oPulldown:GetItemByIdent("LINE"):checked := ::lLineNumbers
   If ::oBrwText != Nil
      ::oBrwText:lLineNumbers := ::lLineNumbers
      ::oBrwText:RefreshAll()
   EndIf

   Return Self

METHOD HBDebugger:ListBox(cCaption, aItems)

   Local nItems
   Local nMaxWid
   Local nLeft
   Local nTop
   Local nBottom
   Local nRight
   Local oWndList
   Local aColors
   Local n

   nItems := Len(aItems)
   nMaxWid := Len(cCaption) + 2
   AEval(aItems, {|x|nMaxWid := Max(Len(x), nMaxWid)})
   nMaxWid += 2

   nTop    := Int((::nMaxRow / 2) - Min(nItems, ::nMaxRow - 5) / 2)
   nBottom := Int((::nMaxRow / 2) + Min(nItems, ::nMaxRow - 5) / 2 + 1)
   nLeft   := Int((::nMaxCol / 2) - Min(nMaxWid, ::nMaxCol * 3 / 2) / 2)
   nRight  := Int((::nMaxCol / 2) + Min(nMaxWid, ::nMaxCol * 3 / 2) / 2)
   oWndList := HBDbWindow():new(nTop, nLeft, nBottom, nRight, cCaption, ::oPullDown:cClrPopup)
   oWndList:lShadow := True
   oWndList:Show()

   aColors := __dbgColors()
   n := __dbgAChoice(nTop + 1, nLeft + 1, nBottom - 1, nRight - 1, aItems, aColors[8] + "," + aColors[10])
   oWndList:Hide()

   Return n

METHOD PROCEDURE HBDebugger:LoadCallStack()

   Local i
   Local nDebugLevel
   Local nCurrLevel
   Local nLevel
   Local nPos

   ::aProcStack := Array(::nProcLevel)

   nCurrLevel := __dbgProcLevel() - 1
   nDebugLevel := nCurrLevel - ::nProcLevel + 1

   For i := nDebugLevel To nCurrLevel
      nLevel := nCurrLevel - i + 1
      If (nPos := AScan(::aCallStack, {|a|a[HB_DBG_CS_LEVEL] == nLevel})) > 0
         // a procedure with debug info
         ::aProcStack[i - nDebugLevel + 1] := ::aCallStack[nPos]
      Else
         ::aProcStack[i - nDebugLevel + 1] := IIf(ProcLine(i) != 0, ;
            {ProcFile(i), ProcName(i), ProcLine(i), nLevel, {}, {}}, ;
            {, ProcName(i) + "(" + hb_ntos(ProcLine(i)) + ")", Nil, nLevel, Nil, })
      EndIf
   Next

   Return

METHOD PROCEDURE HBDebugger:LoadColors()

   Local oWnd

   ::oPullDown:LoadColors()
   If ::lActive
      ::oPullDown:Refresh()
      ::BarDisplay()
   EndIf
   For Each oWnd In ::aWindows
      oWnd:LoadColors()
      If ::lActive
         oWnd:Refresh()
      EndIf
   Next

   Return

METHOD PROCEDURE HBDebugger:LoadSettings()

   ::DoScript(::cSettingsFileName)

   Return

METHOD PROCEDURE HBDebugger:LoadVars() // updates monitored variables

   Local nCount
   Local n
   Local m
   Local xValue
   Local cName
   Local hSkip
   Local aBVars := {}

   If ::lShowPublics
      nCount := __mvDbgInfo(HB_MV_PUBLIC)
      For n := nCount To 1 Step -1
         xValue := __mvDbgInfo(HB_MV_PUBLIC, n, @cName)
         AAdd(aBVars, {cName, xValue, "Public"})
      Next
   EndIf

   If ::lShowPrivates
      /* CA-Cl*pper shows only local private variables in monitor
       * We are marking non local private variables with "^" character
       */
      nCount := __mvDbgInfo(HB_MV_PRIVATE)
      If nCount > 0
         m := __mvDbgInfo(HB_MV_PRIVATE_LOCAL, ::nProcLevel)
         hSkip := {=>}
         hb_HAllocate(hSkip, nCount)
         For n := nCount To 1 Step -1
            xValue := __mvDbgInfo(HB_MV_PRIVATE, n, @cName)
            If !cName $ hSkip
               AAdd(aBVars, {cName, xValue, IIf(m > 0, "Private", "Private^")})
               hSkip[cName] := Nil
            EndIf
            --m
         Next
      EndIf
   EndIf

   If ::aProcStack[::oBrwStack:Cargo][HB_DBG_CS_LINE] != Nil
      If ::lShowGlobals
         cName := ::aProcStack[::oBrwStack:Cargo][HB_DBG_CS_MODULE]
         For Each n In ::aModules
            If !::lShowAllGlobals
               If !::ModuleMatch(n[HB_DBG_MOD_NAME], cName)
                  Loop
               EndIf
            EndIf
            For Each m In n[HB_DBG_MOD_GLOBALS]
               AAdd(aBVars, m)
            Next
            If !::lShowAllGlobals
               For Each m In n[HB_DBG_MOD_EXTGLOBALS]
                  AAdd(aBVars, m)
               Next
            EndIf
         Next
      EndIf

      If ::lShowStatics
         cName := ::aProcStack[::oBrwStack:Cargo][HB_DBG_CS_MODULE]
         If (n := AScan(::aModules, {|a|::ModuleMatch(a[HB_DBG_MOD_NAME], cName)})) > 0
            For Each m In ::aModules[n][HB_DBG_MOD_STATICS]
               AAdd(aBVars, m)
            Next
         EndIf
         For Each n In ::aProcStack[::oBrwStack:Cargo][HB_DBG_CS_STATICS]
            AAdd(aBVars, n)
         Next
      EndIf

      If ::lShowLocals
         For Each n In ::aProcStack[::oBrwStack:Cargo][HB_DBG_CS_LOCALS]
            cName := n[HB_DBG_VAR_NAME]
            // Is there another var with this name ?
            If (m := AScan(aBVars, {|aVar|aVar[HB_DBG_VAR_NAME] == cName .AND. aVar[HB_DBG_VAR_TYPE] == "S"})) > 0
               aBVars[m] := n
            Else
               AAdd(aBVars, n)
            EndIf
         Next
      EndIf
   EndIf

   If ::oBrwVars != Nil .AND. ::oBrwVars:cargo[1] > Len(aBVars)
      ::oBrwVars:GoTop()
   EndIf
   ::aVars := aBVars
   If ::lSortVars .AND. !Empty(::aVars)
      ::Sort()
   EndIf

   Return

METHOD PROCEDURE HBDebugger:Local()

   ::lShowLocals := !::lShowLocals
   ::RefreshVars()

   Return

METHOD HBDebugger:Locate(nMode, cValue)

   Local lFound

   If Empty(cValue)
      cValue := ::InputBox("Search string", ::cSearchString)
      If Empty(cValue)
         Return Nil
      EndIf
   EndIf

   ::cSearchString := cValue

   lFound := ::oBrwText:Search(::cSearchString, ::lCaseSensitive, nMode)

   Return lFound

METHOD HBDebugger:LocatePrgPath(cPrgName)

   Local cRetPrgName
   Local cDir

   For Each cDir In ::aPathDirs
      cRetPrgName := cDir + hb_ps() + cPrgName
      If hb_FileExists(cRetPrgName)
         Return cRetPrgName
      EndIf
   Next

   Return Nil

METHOD PROCEDURE HBDebugger:MonoDisplay()

   ::lMonoDisplay := !::lMonoDisplay
   ::oPullDown:GetItemByIdent("MONO"):checked := ::lMonoDisplay
   ::LoadColors()

   Return

METHOD HBDebugger:NextRoutine()

   ::RestoreAppScreen()
   ::RestoreAppState()
   __dbgSetNextRoutine(::pInfo)
   ::Exit()

   Return Self

METHOD PROCEDURE HBDebugger:NextWindow()

   Local oWnd

   If Len(::aWindows) > 0

      oWnd := ::aWindows[::nCurrentWindow++]
      oWnd:Show(False)
      If ::nCurrentWindow > Len(::aWindows)
         ::nCurrentWindow := 1
      EndIf
      Do While !::aWindows[::nCurrentWindow]:lVisible
         ::nCurrentWindow++
         If ::nCurrentWindow > Len(::aWindows)
            ::nCurrentWindow := 1
         EndIf
      EndDo
      oWnd := ::aWindows[::nCurrentWindow]
      oWnd:Show(True)
   EndIf

   Return

METHOD PROCEDURE HBDebugger:Open(cFileName)

   Local nFileName
   Local cRealName
   Local aFiles

   If Empty(cFileName)
      aFiles := ::GetSourceFiles()
      ASort(aFiles)
      hb_AIns(aFiles, 1, "(Another file)", True)

      nFileName := ::ListBox("Please choose a source file", aFiles)
      Switch nFileName
      Case 0
         Return
      Case 1
         cFileName := AllTrim(::InputBox("Please enter the filename"))
         Exit
      Otherwise
         cFileName := aFiles[nFileName]
      EndSwitch
   EndIf

   If !Empty(cFileName) .AND. ;
      (!hb_IsString(::cPrgName) .OR. !hb_FileMatch(cFileName, ::cPrgName))

      If !hb_FileExists(cFileName) .AND. !Empty(::cPathForFiles)
         cRealName := ::LocatePrgPath(cFileName)
         If Empty(cRealName)
            __dbgAlert("File '" + cFileName + "' not found!")
            Return
         EndIf
         cFileName := cRealName
      EndIf
      ::cPrgName := cFileName
      ::lPPO := (Lower(hb_FNameExt(cFileName)) == ".ppo")
      ::oPulldown:GetItemByIdent("PPO"):Checked := ::lPPO
      ::oBrwText := HBBrwText():New(::oWndCode:nTop + 1, ::oWndCode:nLeft + 1, ;
         ::oWndCode:nBottom - 1, ::oWndCode:nRight - 1, cFileName, ;
         __dbgColors()[2] + "," + __dbgColors()[5] + "," + ;
         __dbgColors()[3] + "," + __dbgColors()[6], ;
         ::lLineNumbers, ::nTabWidth)
      ::oWndCode:Browser := ::oBrwText
      ::oWndCode:SetCaption(::cPrgName)
      ::oWndCode:Refresh()       // to force the window caption to update
   EndIf

   Return

METHOD HBDebugger:OpenMenu(cName)

   Local nPopup := ::oPullDown:GetHotKeyPos(Left(cName, 1))

   If nPopup == 0
      Return False
   EndIf
   If ::oPullDown:nOpenPopup != nPopup
      ::oPullDown:ShowPopup(nPopup)
   EndIf

   Return True

METHOD HBDebugger:OpenPPO()

   Local lSuccess

   If Empty(::cPrgName)
      Return False
   EndIf

   If Lower(hb_FNameExt(::cPrgName)) == ".ppo"
      ::cPrgName := hb_FNameExtSet(::cPrgName, ".prg")
      lSuccess := hb_FileExists(::cPrgName)
      ::lPPO := !lSuccess
   Else
      ::cPrgName := hb_FNameExtSet(::cPrgName, ".ppo")
      lSuccess := hb_FileExists(::cPrgName)
      ::lPPO := lSuccess
   EndIf

   If lSuccess
      ::oBrwText := HBBrwText():New(::oWndCode:nTop + 1, ::oWndCode:nLeft + 1, ;
         ::oWndCode:nBottom - 1, ::oWndCode:nRight - 1, ::cPrgName, ;
         __dbgColors()[2] + "," + __dbgColors()[5] + "," + ;
         __dbgColors()[3] + "," + __dbgColors()[6], ::lLineNumbers, ::nTabWidth)
      ::oWndCode:Browser := ::oBrwText
      ::oWndCode:SetCaption(::cPrgName)
      ::oWndCode:Refresh()  // to force the window caption to update
   EndIf

   ::oPullDown:GetItemByIdent("PPO"):checked := ::lPPO

   Return lSuccess

METHOD PROCEDURE HBDebugger:OSShell()

   Local cImage := __dbgSaveScreen()
   Local cColors := SetColor()
   Local oE

   SetColor("W/N")
   CLS
   QOut("Type 'exit' to RETURN to the Debugger")
   SetCursor(SC_NORMAL)     // standard cursor for OS shell

   BEGIN SEQUENCE WITH __BreakBlock()

#if defined(__PLATFORM__WINDOWS) .OR. ;
    defined(__PLATFORM__DOS) .OR. ;
    defined(__PLATFORM__OS2)
      hb_run(GetEnv("COMSPEC"))
#elif defined(__PLATFORM__UNIX)
      hb_run(GetEnv("SHELL"))
#else
      ::NotSupported()
#endif

   RECOVER USING oE

      __dbgAlert("Error: " + oE:description)

   END SEQUENCE

   SetCursor(SC_NONE)
   __dbgRestScreen(Nil, Nil, Nil, Nil, cImage)
   SetColor(cColors)

   Return

METHOD PROCEDURE HBDebugger:Quit()

   ::Exit()
   ::Hide()
   __dbgSetQuit(::pInfo)
   t_oDebugger := Nil

   __Quit()

   Return

METHOD HBDebugger:PathForFiles(cPathForFiles)

   If cPathForFiles == Nil
      cPathForFiles := ::InputBox("Search path for source files:", ::cPathForFiles)
   EndIf
   ::cPathForFiles := cPathForFiles
   ::aPathDirs := PathToArray(::cPathForFiles)

   ::Resume()

   Return Self

METHOD PROCEDURE HBDebugger:PrevWindow()

   Local oWnd

   If Len(::aWindows) > 0

      oWnd := ::aWindows[::nCurrentWindow--]
      oWnd:Show(False)
      If ::nCurrentWindow < 1
         ::nCurrentWindow := Len(::aWindows)
      EndIf
      Do While !::aWindows[::nCurrentWindow]:lVisible
         ::nCurrentWindow--
         If ::nCurrentWindow < 1
            ::nCurrentWindow := Len(::aWindows)
         EndIf
      EndDo
      oWnd := ::aWindows[::nCurrentWindow]
      oWnd:Show(True)
   EndIf

   Return

METHOD PROCEDURE HBDebugger:Private()

   ::lShowPrivates := !::lShowPrivates
   ::RefreshVars()

   Return

METHOD PROCEDURE HBDebugger:Public()

   ::lShowPublics := !::lShowPublics
   ::RefreshVars()

   Return

METHOD PROCEDURE HBDebugger:RefreshVars()

   ::oPulldown:GetItemByIdent("GLOBAL"):checked := ::lShowGlobals
   ::oPulldown:GetItemByIdent("LOCAL"):checked := ::lShowLocals
   ::oPulldown:GetItemByIdent("PRIVATE"):checked := ::lShowPrivates
   ::oPulldown:GetItemByIdent("PUBLIC"):checked := ::lShowPublics
   ::oPulldown:GetItemByIdent("STATIC"):checked := ::lShowStatics
   ::oPulldown:GetItemByIdent("ALL"):checked := ::lAll
   ::oPulldown:GetItemByIdent("SHOWALLGLOBALS"):checked := ::lShowAllGlobals

   If ::lActive
      If ::lShowGlobals .OR. ::lShowPublics .OR. ::lShowPrivates .OR. ::lShowStatics .OR. ::lShowLocals
         ::LoadVars()
         ::ShowVars()
      Else
         ::HideVars()
      EndIf
   EndIf

   Return

METHOD PROCEDURE HBDebugger:RemoveWindow(oWnd)

   Local n

   If (n := hb_AScan(::aWindows, oWnd, Nil, Nil, True)) > 0
      ::aWindows := hb_ADel(::aWindows, n, True)
   EndIf

   ::nCurrentWindow := 1

   Return

METHOD HBDebugger:ResizeWindows(oWindow)

   Local oWindow2
   Local nTop
   Local lVisible2 := False

   Do Case
   Case oWindow == ::oWndVars
      oWindow2 := ::oWndPnt
   Case oWindow == ::oWndPnt
      oWindow2 := ::oWndVars
   EndCase

   DispBegin()
   If oWindow2 == Nil
      nTop := oWindow:nBottom + 1
   Else
      lVisible2 := oWindow2:lVisible
      If oWindow2:lVisible
         If oWindow:nTop < oWindow2:nTop
            nTop := oWindow2:nBottom - oWindow2:nTop + 1
            oWindow2:Resize(oWindow:nBottom + 1, Nil, oWindow:nBottom + nTop)
         Else
            nTop := oWindow:nBottom - oWindow:nTop + 1
            oWindow:Resize(oWindow2:nBottom + 1, Nil, oWindow2:nBottom + nTop)
         EndIf
         nTop := Max(oWindow:nBottom, oWindow2:nBottom) + 1
      Else
         If oWindow:nTop > 1
            nTop := oWindow:nBottom - oWindow:nTop + 1
            oWindow:Resize(1, Nil, nTop)
         EndIf
         nTop := oWindow:nBottom + 1
      EndIf
   EndIf

   oWindow:hide()
   If oWindow2 != Nil
      oWindow2:hide()
   EndIf

   ::oWndCode:Resize(nTop)

   If oWindow2 != Nil .AND. lVisible2
      oWindow2:Show()
   EndIf
   oWindow:Show()
   DispEnd()

   Return Self

METHOD PROCEDURE HBDebugger:RestoreAppScreen()

   Local i

   ::CloseDebuggerWindow()

   For i := 1 To ::nAppDispCount
      DispBegin()
   Next

   Return

METHOD PROCEDURE HBDebugger:RestoreAppState()

   Set(_SET_DIRCASE, ::nAppDirCase)
   Set(_SET_FILECASE, ::nAppFileCase)
   Set(_SET_TYPEAHEAD, ::nAppTypeAhead)
   hb_keySetLast(::nAppLastKey)

   Return

METHOD PROCEDURE HBDebugger:RestoreSettings(cFileName)

   If Empty(cFileName)
      ::cSettingsFileName := ::InputBox("File name", ::cSettingsFileName)
      If LastKey() == K_ESC
         Return
      EndIf
   Else
      ::cSettingsFileName := cFileName
   EndIf

   ::LoadSettings()
   ::ShowVars()

   Return

METHOD PROCEDURE HBDebugger:SaveAppScreen()

   Local nRight
   Local nTop
   Local i

   ::nAppDispCount := DispCount()
   For i := 1 To ::nAppDispCount
      DispEnd()
   Next

   ::OpenDebuggerWindow()

   If ::nMaxRow != MaxRow() .OR. ::nMaxCol != MaxCol()
      DispBegin()
      ::nMaxRow := MaxRow()
      ::nMaxCol := MaxCol()
      nTop := 1
      nRight := ::nMaxCol
      ::oWndCommand:Resize(::nMaxRow - ::nCmdWndHight - 2, 0, ::nMaxRow - 1, ::nMaxCol)
      ::oGetCommand:newPos(::oWndCommand:nBottom - 1, ::oWndCommand:nLeft + 3)
      ::oBrwStack:nTop := 2
      ::oBrwStack:nLeft := ::nMaxCol - 14
      ::oBrwStack:nRight := ::nMaxCol - 1
      ::oBrwStack:nBottom := ::nMaxRow - ::nCmdWndHight - 4
      If ::oWndStack != Nil
         nRight -= 16
         ::oWndStack:Resize(Nil, nRight + 1, ::nMaxRow - ::nCmdWndHight - 3, ::nMaxCol)
      EndIf
      If ::oWndVars != Nil
         ::oWndVars:Resize(Nil, Nil, Nil, nRight)
         nTop := Max(nTop, ::oWndVars:nBottom + 1)
      EndIf
      If ::oWndPnt != Nil
         ::oWndPnt:Resize(Nil, Nil, Nil, nRight)
         nTop := Max(nTop, ::oWndPnt:nBottom + 1)
      EndIf
      ::oWndCode:Resize(nTop, 0, ::nMaxRow - ::nCmdWndHight - 3, nRight)
      ::oPullDown:Refresh()
      ::BarDisplay()
      DispEnd()
   EndIf

   Return

METHOD PROCEDURE HBDebugger:SaveAppState()

   ::nAppDirCase := Set(_SET_DIRCASE, HB_SET_CASE_MIXED)
   ::nAppFileCase := Set(_SET_FILECASE, HB_SET_CASE_MIXED)
   ::nAppTypeAhead := Set(_SET_TYPEAHEAD, 16)
   ::nAppLastKey := LastKey()

   Return

METHOD PROCEDURE HBDebugger:SaveSettings(cFileName)

   Local cInfo := ""
   Local n
   Local oWnd
   Local aBreak
   Local aWatch

   If Empty(cFileName)
      ::cSettingsFileName := ::InputBox("File name", ::cSettingsFileName)
      If LastKey() == K_ESC
         Return
      EndIf
   Else
      ::cSettingsFileName := cFileName
   EndIf

   If !Empty(::cPathForFiles)
      cInfo += "Options Path " + ::cPathForFiles + hb_eol()
   EndIf

   cInfo += "Options Colors {"
   For Each n In ::aColors
      cInfo += '"' + n + '"'
      If !n:__enumIsLast()
         cInfo += ","
      EndIf
   Next
   cInfo += "}" + hb_eol()

   If ::lMonoDisplay
      cInfo += "Options mono " + hb_eol()
   EndIf

   If !::lRunAtStartup
      cInfo += "Options NoRunAtStartup " + hb_eol()
   EndIf

   If ::nSpeed != 0
      cInfo += "Run Speed " + hb_ntos(::nSpeed) + hb_eol()
   EndIf

   If ::nTabWidth != 4
      cInfo += "Options Tab " + hb_ntos(::nTabWidth) + hb_eol()
   EndIf

   If ::lShowStatics
      cInfo += "Monitor Static" + hb_eol()
   EndIf

   If ::lShowPublics
      cInfo += "Monitor Public" + hb_eol()
   EndIf

   If ::lShowLocals
      cInfo += "Monitor Local" + hb_eol()
   EndIf

   If ::lShowPrivates
      cInfo += "Monitor Private" + hb_eol()
   EndIf

   If ::lShowGlobals
      cInfo += "Monitor Global" + hb_eol()
   EndIf

   If ::lSortVars
      cInfo += "Monitor Sort" + hb_eol()
   EndIf

   If ::lShowCallStack
      cInfo += "View CallStack" + hb_eol()
   EndIf

   If !::lLineNumbers
      cInfo += "Num Off" + hb_eol()
   EndIf

   For Each aBreak In __dbgGetBreakPoints(::pInfo)
      cInfo += "BP " + hb_ntos(aBreak[HB_DBG_BP_LINE]) + " " + aBreak[HB_DBG_BP_MODULE] + hb_eol()
   Next

   For Each aWatch In ::aWatch
      cInfo += Upper(aWatch[1]) + " " + aWatch[2] + hb_eol()
   Next

   If !::lWindowsAutoSized
      // This part of the script must be executed after all windows are created
      For Each oWnd In ::aWindows
         cInfo += ;
            "Window Size " + hb_ntos(oWnd:nBottom - oWnd:nTop + 1) + " " + ;
            hb_ntos(oWnd:nRight - oWnd:nLeft + 1) + hb_eol() + ;
            "Window Move " + hb_ntos(oWnd:nTop) + " " + ;
            hb_ntos(oWnd:nLeft) + hb_eol() + ;
            "Window Next" + hb_eol()
      Next
   EndIf

   hb_MemoWrit(::cSettingsFileName, cInfo)

   Return

METHOD HBDebugger:ResizeCmdWnd(nLines)

   Local nRight
   Local nTop
   Local aShow
   Local oWnd

   nTop := 1
   nRight := ::nMaxCol
   If ::oWndVars != Nil
      nTop := Max(nTop, ::oWndVars:nBottom + 1)
   EndIf
   If ::oWndPnt != Nil
      nTop := Max(nTop, ::oWndPnt:nBottom + 1)
   EndIf
   If ::oWndStack != Nil
      nRight -= 16
   EndIf

   If ::nCmdWndHight + nLines >= 2 .AND. ;
      ::nMaxRow - (::nCmdWndHight + nLines + 4) > nTop

      DispBegin()
      aShow := {}
      If ::oWndCode:lVisible
         ::oWndCode:Hide()
         AAdd(aShow, ::oWndCode)
      EndIf
      If ::oWndPnt != Nil .AND. ::oWndPnt:lVisible
         ::oWndPnt:Hide()
         AAdd(aShow, ::oWndPnt)
      EndIf
      If ::oWndVars != Nil .AND. ::oWndVars:lVisible
         ::oWndVars:Hide()
         AAdd(aShow, ::oWndVars)
      EndIf
      If ::oWndStack != Nil .AND. ::oWndStack:lVisible
         ::oWndStack:Hide()
         AAdd(aShow, ::oWndStack)
      EndIf
      If ::oWndCommand:lVisible
         ::oWndCommand:Hide()
         AAdd(aShow, ::oWndCommand)
      EndIf

      ::nCmdWndHight += nLines
      ::oWndCommand:Resize(::nMaxRow - ::nCmdWndHight - 2, 0, ::nMaxRow - 1, ::nMaxCol)
      ::oGetCommand:newPos(::oWndCommand:nBottom - 1, ::oWndCommand:nLeft + 3)
      ::oBrwStack:nTop := 2
      ::oBrwStack:nLeft := ::nMaxCol - 14
      ::oBrwStack:nRight := ::nMaxCol - 1
      ::oBrwStack:nBottom := ::nMaxRow - ::nCmdWndHight - 4
      ::oBrwStack:Configure()
      If ::oWndStack != Nil
         ::oWndStack:Resize(Nil, nRight + 1, ::nMaxRow - ::nCmdWndHight - 3, ::nMaxCol)
      EndIf
      If ::oWndVars != Nil
         ::oWndVars:Resize(Nil, Nil, Nil, nRight)
      EndIf
      If ::oWndPnt != Nil
         ::oWndPnt:Resize(Nil, Nil, Nil, nRight)
      EndIf
      ::oWndCode:Resize(nTop, 0, ::nMaxRow - ::nCmdWndHight - 3, nRight)
      For Each oWnd In aShow DESCEND
         oWnd:Show()
      Next
      DispEnd()

   EndIf

   Return Self

METHOD PROCEDURE HBDebugger:SearchLine(cLine)

   ::GotoLine(Max(1, IIf(hb_IsString(cLine) .AND. IsDigit(cLine), Val(cLine), ::InputBox("Line number", 1))))
   Return

METHOD PROCEDURE HBDebugger:Show()

   ::SaveAppScreen()
   ::oPullDown:Display()
   ::oWndCode:Show(True)
   ::oWndCommand:Show()
   hb_DispOutAt(::oWndCommand:nBottom - 1, ::oWndCommand:nLeft + 1, ">", __dbgColors()[2])

   ::BarDisplay()

   Return

METHOD PROCEDURE HBDebugger:ShowAllGlobals()

   ::lShowAllGlobals := !::lShowAllGlobals
   ::RefreshVars()

   Return

METHOD PROCEDURE HBDebugger:ShowAppScreen()

   ::CloseDebuggerWindow()

   If LastKey() == K_LBUTTONDOWN
      __dbgInkey()
   EndIf
   Do While __dbgInkey() == K_MOUSEMOVE
   EndDo

   ::OpenDebuggerWindow()

   Return

METHOD PROCEDURE HBDebugger:ShowCallStack()

   ::lShowCallStack := True

   If ::oWndStack == Nil

      DispBegin()
      // Resize code window
      ::oWndCode:Resize(Nil, Nil, Nil, ::oWndCode:nRight - 16)
      // Resize vars window
      If ::oWndVars != Nil
         ::oWndVars:Resize(Nil, Nil, Nil, ::oWndVars:nRight - 16)
      EndIf
      // Resize watchpoints window
      If ::oWndPnt != Nil
         ::oWndPnt:Resize(Nil, Nil, Nil, ::oWndPnt:nRight - 16)
      EndIf
      DispEnd()

      If ::aWindows[::nCurrentWindow]:lFocused
         ::aWindows[::nCurrentWindow]:Show(False)
      EndIf

      ::oWndStack := HBDbWindow():New(1, ::nMaxCol - 15, ::nMaxRow - ::nCmdWndHight - 3, ::nMaxCol, "Calls")
      ::oWndStack:bKeyPressed  := {|nKey|::CallStackProcessKey(nKey)}
      ::oWndStack:bLButtonDown := {||::CallStackProcessKey(K_LBUTTONDOWN)}

      // Maintain fixed window array order: code, monitor, watch, callstack, command
      If ::nCurrentWindow >= Len(::aWindows)
         ::nCurrentWindow++
      EndIf
      hb_AIns(::aWindows, Len(::aWindows), ::oWndStack, True)

      If ::oBrwStack == Nil
         ::BuildBrowseStack()
      EndIf

      ::oWndStack:bPainted := {||::oBrwStack:ColorSpec := __dbgColors()[2] + "," + ;
         __dbgColors()[5] + "," + __dbgColors()[4] + "," + __dbgColors()[6], ;
         ::oBrwStack:RefreshAll(), ::oBrwStack:ForceStable()}

      ::oWndStack:Show(False)
   EndIf

   Return

METHOD PROCEDURE HBDebugger:ShowCodeLine(nProc)

   Local nLine
   Local cPrgName

   // we only update the stack window and up a new browse
   // to view the code if we have just broken execution
   If !::lGo
      If ::oWndStack != Nil
         ::oBrwStack:RefreshAll()
      EndIf

      nLine := ::aProcStack[nProc][HB_DBG_CS_LINE]
      cPrgName := ::aProcStack[nProc][HB_DBG_CS_MODULE]
      If nLine == Nil
         ::oBrwText := Nil
         ::oWndCode:Browser := Nil
         ::oWndCode:SetCaption(::aProcStack[nProc][HB_DBG_CS_FUNCTION] + ": Code not available")
         ::oWndCode:Refresh() // to force the window caption to update
         Return
      EndIf

      If ::lPPO
         cPrgName := hb_FNameExtSet(cPrgName, ".ppo")
      EndIf

      If !Empty(cPrgName)

         If !::ModuleMatch(cPrgName, ::cPrgName) .OR. ;
            ::oBrwText == Nil

            If !hb_FileExists(cPrgName) .AND. !Empty(::cPathForFiles)
               cPrgName := ::LocatePrgPath(cPrgName)
            EndIf

            ::cPrgName := cPrgName

            If !hb_FileExists(cPrgName)
               ::oBrwText := Nil
               ::oWndCode:Browser := Nil
               ::oWndCode:SetCaption(::aProcStack[nProc][HB_DBG_CS_MODULE] + "  File not found")
               ::oWndCode:Refresh()
               Return
            EndIf

            If ::oBrwText == Nil
               ::oBrwText := HBBrwText():New(::oWndCode:nTop + 1, ::oWndCode:nLeft + 1, ;
                  ::oWndCode:nBottom - 1, ::oWndCode:nRight - 1, cPrgName, ;
                  __dbgColors()[2] + "," + __dbgColors()[5] + "," + ;
                  __dbgColors()[3] + "," + __dbgColors()[6], ;
                  ::lLineNumbers, ::nTabWidth)

               ::oWndCode:Browser := ::oBrwText
            Else
               ::oBrwText:LoadFile(cPrgName)
            EndIf

            ::oWndCode:bPainted := {||IIf(::oBrwText != Nil, ::oBrwText:RefreshAll():ForceStable(), ::oWndCode:Clear())}
            ::oWndCode:SetCaption(::cPrgName)
            ::oWndCode:Refresh()       // to force the window caption to update
         EndIf
         ::oBrwText:SetActiveLine(nLine)
         ::GotoLine(nLine)
      EndIf
   EndIf

   Return

METHOD PROCEDURE HBDebugger:ShowHelp(cTopic)

   __dbgHelp(cTopic)

   Return

#define MAX_VARS_HEIGHT  7

METHOD PROCEDURE HBDebugger:ShowVars()

   Local oCol
   Local lRepaint := False
   Local nTop
   Local nBottom
   Local lWindowCreated := False
   Local aColors

   If ::lGo
      Return
   EndIf

   If !(::lShowLocals .OR. ::lShowStatics .OR. ::lShowPrivates .OR. ::lShowPublics .OR. ::lShowGlobals)
      Return
   EndIf

   DispBegin()

   If ::oWndVars == Nil

      nTop := IIf(::oWndPnt != Nil .AND. ::oWndPnt:lVisible, ::oWndPnt:nBottom + 1, 1)
      nBottom := nTop + Min(MAX_VARS_HEIGHT, Len(::aVars) + 1)

      ::oWndVars := HBDbWindow():New(nTop, 0, nBottom, ;
         ::nMaxCol - IIf(::oWndStack != Nil, ::oWndStack:nWidth(), 0), ;
         "Monitor:" + ;
         IIf(::lShowGlobals, " Global", "") + IIf(::lShowLocals, " Local", "") + ;
         IIf(::lShowStatics, " Static", "") + IIf(::lShowPrivates, " Private", "") + ;
         IIf(::lShowPublics, " Public", ""))

      ::oWndVars:bLButtonDown := {|nMRow, nMCol|::WndVarsLButtonDown(nMRow, nMCol)}
      ::oWndVars:bLDblClick   := {||::EditVar(::oBrwVars:Cargo[1])}
      ::oWndVars:bPainted     := {||IIf(Len(::aVars) > 0, (::oBrwVars:RefreshAll():ForceStable(), RefreshVarsS(::oBrwVars)), Nil)}

      ::oWndVars:bKeyPressed := {|nKey|IIf(Len(::aVars) == 0, Nil, ( ;
         IIf(nKey == K_DOWN, ::oBrwVars:Down(), Nil), ;
         IIf(nKey == K_UP, ::oBrwVars:Up(), Nil), ;
         IIf(nKey == K_PGDN, ::oBrwVars:PageDown(), Nil), ;
         IIf(nKey == K_PGUP, ::oBrwVars:PageUp(), Nil), ;
         IIf(nKey == K_HOME, ::oBrwVars:GoTop(), Nil), ;
         IIf(nKey == K_END, ::oBrwVars:GoBottom(), Nil), ;
         IIf(nKey == K_ENTER, ::EditVar(::oBrwVars:Cargo[1]), Nil), ;
         IIf(Len(::aVars) > 0, ::oBrwVars:ForceStable(), Nil)))}

      // Maintain fixed window array order: code, monitor, watch, callstack, command
      hb_AIns(::aWindows, 2, ::oWndVars, True)
      If ::nCurrentWindow >= 2
         ::nCurrentWindow++
      EndIf

      lWindowCreated := True
   Else

      nTop := ::oWndVars:nTop
      ::oWndVars:cCaption := "Monitor:" + ;
         IIf(::lShowGlobals, " Global", "") + ;
         IIf(::lShowLocals, " Local", "") + ;
         IIf(::lShowStatics, " Static", "") + ;
         IIf(::lShowPrivates, " Private", "") + ;
         IIf(::lShowPublics, " Public", "")

      nBottom := ::oWndVars:nBottom
      Do Case
      Case Len(::aVars) == 0
         If ::oWndVars:nBottom - ::oWndVars:nTop > 1
            nBottom := nTop + 1
         EndIf
      Case Len(::aVars) > ::oWndVars:nBottom - ::oWndVars:nTop - 1
         nBottom := nTop + Min(Len(::aVars) + 1, MAX_VARS_HEIGHT)
      Case Len(::aVars) < ::oWndVars:nBottom - ::oWndVars:nTop - 1
         nBottom := nTop + Len(::aVars) + 1
      Otherwise
         nBottom := ::oWndVars:nBottom
      EndCase
   EndIf

   If Len(::aVars) > 0 .AND. ::oBrwVars == Nil
      ::oBrwVars := HBDbBrowser():New(nTop + 1, 1, nBottom - 1, ::nMaxCol - IIf(::oWndStack != Nil, ::oWndStack:nWidth(), 0) - 1)
      aColors := __dbgColors()
      ::oBrwVars:Cargo := {1, {}} // Actual highlighted row
      ::oBrwVars:ColorSpec := aColors[2] + "," + aColors[5] + "," + aColors[3] + "," + aColors[6]
      ::oBrwVars:goTopBlock := {||::oBrwVars:cargo[1] := Min(1, Len(::aVars))}
      ::oBrwVars:goBottomBlock := {||::oBrwVars:cargo[1] := Max(1, Len(::aVars))}
      ::oBrwVars:skipBlock := {|nSkip, nOld| ;
         nOld := ::oBrwVars:Cargo[1], ;
         ::oBrwVars:Cargo[1] += nSkip, ;
         ::oBrwVars:Cargo[1] := Min(Max(::oBrwVars:Cargo[1], 1), Len(::aVars)), ;
         ::oBrwVars:Cargo[1] - nOld}

      oCol := HBDbColumnNew("", ;
         {||PadR(hb_ntos(::oBrwVars:Cargo[1] - 1) + ") " + ;
         ::VarGetInfo(::aVars[Max(::oBrwVars:Cargo[1], 1)]), ;
         ::oWndVars:nWidth() - 2)})
      ::oBrwVars:AddColumn(oCol)
      AAdd(::oBrwVars:Cargo[2], ::aVars)
      oCol:DefColor := {1, 2}
      ::oBrwVars:ForceStable()
   ElseIf Len(::aVars) == 0
      ::oBrwVars := Nil
      ::oWndVars:Browser := Nil
   EndIf

   ::oWndVars:Browser := ::oBrwVars

   If lWindowCreated
      ::oWndVars:Show()
      ::ResizeWindows(::oWndVars)

   Else

      If ::oBrwVars != Nil
         If ::oBrwVars:cargo[1] <= 0
            ::oBrwVars:cargo[1] := 1
         EndIf
      EndIf

      If Len(::aVars) == 0
         If nBottom == ::oWndVars:nBottom
            // We still need to redraw window caption, it could have changed
            ::oWndVars:Refresh()
         EndIf
      EndIf
      If nBottom != ::oWndVars:nBottom
         ::oWndVars:Resize(Nil, Nil, nBottom)
         lRepaint := True
      Else
         If ::oBrwVars != Nil
            ::oBrwVars:RefreshAll():ForceStable()
         EndIf
         ::oWndVars:Refresh()
      EndIf
      If !::oWndVars:lVisible .OR. lRepaint
         ::ResizeWindows(::oWndVars)
      EndIf
   EndIf

   DispEnd()

   Return

METHOD PROCEDURE HBDebugger:Stack(cParam)

   Switch IIf(hb_IsString(cParam), cParam, "")
   Case "ON"
      ::lShowCallStack := True
      Exit
   Case "OFF"
      ::lShowCallStack := False
      Exit
   Otherwise
      ::lShowCallStack := !::lShowCallStack
   EndSwitch

   ::oPulldown:GetItemByIdent("CALLSTACK"):checked := ::lShowCallStack

   If ::lActive
      If ::lShowCallStack
         ::ShowCallStack()
      Else
         ::HideCallStack()
      EndIf
   EndIf

   Return

METHOD PROCEDURE HBDebugger:Static()

   ::lShowStatics := !::lShowStatics
   ::RefreshVars()

   Return

METHOD PROCEDURE HBDebugger:Step()

   // we are starting to run again so reset to the deepest call if displaying stack
   If ::oBrwStack != Nil
      ::oBrwStack:GoTop()
   EndIf

   ::RestoreAppScreen()
   ::RestoreAppState()
   ::Exit()

   Return

METHOD HBDebugger:ToCursor()

   If ::IsValidStopLine(::cPrgName, ::oBrwText:RowPos)
      __dbgSetToCursor(::pInfo, ::cPrgName, ::oBrwText:RowPos)
      ::RestoreAppScreen()
      ::RestoreAppState()
      ::Exit()
   EndIf

   Return Self

// Toggle a breakpoint at the cursor position in the currently viewed file
// which may be different from the file in which execution was broken
METHOD PROCEDURE HBDebugger:BreakPointToggle(nLine, cFileName)

   // look for a breakpoint which matches both line number and module name

   Local nAt

   If !::lActive
      Return
   EndIf

   If nLine == Nil
      cFileName := ::cPrgName
      nLine := ::oBrwText:RowPos
   EndIf

   If (nAt := __dbgIsBreak(::pInfo, cFileName, nLine)) >= 0
      __dbgDelBreak(::pInfo, nAt)
   ElseIf ::IsValidStopLine(cFileName, nLine)
      __dbgAddBreak(::pInfo, cFileName, nLine)
   EndIf

   ::oBrwText:RefreshAll():ForceStable()

   Return

METHOD HBDebugger:BreakPointDelete(cPos)

   Local nAt

   If Empty(cPos)
      cPos := AllTrim(::InputBox("Item number to delete", "0"))
      If LastKey() == K_ESC
         cPos := ""
      EndIf
   EndIf

   If IsDigit(cPos)
      __dbgDelBreak(::pInfo, Val(cPos))
   ElseIf Upper(cPos) == "ALL"
      For nAt := Len(__dbgGetBreakPoints(::pInfo)) - 1 To 0 Step -1
         __dbgDelBreak(::pInfo, nAt)
      Next
   EndIf

   ::oBrwText:RefreshAll():ForceStable()

   Return Self

METHOD HBDebugger:BreakPointFunc(cFuncName)

   __dbgAddBreak(::pInfo, Nil, Nil, cFuncName)

   Return Self

METHOD HBDebugger:BreakPointList()

   Local aBreak
   Local cType

   For Each aBreak In __dbgGetBreakPoints(::pInfo)
      cType := IIf(aBreak[HB_DBG_BP_FUNC] != Nil, ;
                   aBreak[HB_DBG_BP_FUNC], ;
                   hb_ntos(aBreak[HB_DBG_BP_LINE]) + " " + ;
                   aBreak[HB_DBG_BP_MODULE])
      ::CommandWindowDisplay(hb_ntos(aBreak:__enumIndex() - 1) + ") " + cType, False)
   Next

   Return Self

METHOD HBDebugger:Trace()

   __dbgSetTrace(::pInfo)
   ::Step() // forces a Step()

   Return Self

METHOD HBDebugger:TracepointAdd(cExpr)

   Local aWatch

   If cExpr == Nil
      cExpr := AllTrim(::InputBox("Enter Tracepoint", Nil, __dbgExprValidBlock()))
      If LastKey() == K_ESC
         Return Self
      EndIf
   EndIf

   cExpr := AllTrim(cExpr)

   If Empty(cExpr)
      Return Self
   EndIf

   aWatch := {"tp", cExpr, Nil}
   ::RestoreAppState()
   __dbgAddWatch(::pInfo, cExpr, True)
   ::SaveAppState()
   AAdd(::aWatch, aWatch)
   ::WatchpointsShow()

   Return Self

METHOD HBDebugger:VarGetInfo(aVar)

   Local uValue := ::VarGetValue(aVar)
   Local cType

   Switch aVar[HB_DBG_VAR_TYPE]
   Case "G"  ; cType := "Global" ; Exit
   Case "L"  ; cType := "Local" ; Exit
   Case "S"  ; cType := "Static" ; Exit
   Otherwise ; cType := aVar[HB_DBG_VAR_TYPE]
   EndSwitch

   Return aVar[HB_DBG_VAR_NAME] + " <" + cType + ", " + ValType(uValue) + ">: " + __dbgValToStr(uValue)

METHOD HBDebugger:VarGetValue(aVar)

   Switch aVar[HB_DBG_VAR_TYPE]
   Case "G" ; Return __dbgVMVarGGet(aVar[HB_DBG_VAR_FRAME], aVar[HB_DBG_VAR_INDEX])
   Case "L" ; Return __dbgVMVarLGet(__dbgProcLevel() - aVar[HB_DBG_VAR_FRAME], aVar[HB_DBG_VAR_INDEX])
   Case "S" ; Return __dbgVMVarSGet(aVar[HB_DBG_VAR_FRAME], aVar[HB_DBG_VAR_INDEX])
   EndSwitch

   // Public or Private created in ::LoadVars(), value stored in HB_DBG_VAR_INDEX
   Return aVar[HB_DBG_VAR_MVALUE]

METHOD HBDebugger:VarSetValue(aVar, uValue)

   Local nProcLevel

   Switch aVar[HB_DBG_VAR_TYPE]
   Case "G"
      __dbgVMVarGSet(aVar[HB_DBG_VAR_FRAME], aVar[HB_DBG_VAR_INDEX], uValue)
      Exit
   Case "L"
      nProcLevel := __dbgProcLevel() - aVar[HB_DBG_VAR_FRAME]  // skip debugger stack
      __dbgVMVarLSet(nProcLevel, aVar[HB_DBG_VAR_INDEX], uValue)
      Exit
   Case "S"
      __dbgVMVarSSet(aVar[HB_DBG_VAR_FRAME], aVar[HB_DBG_VAR_INDEX], uValue)
      Exit
   Otherwise
      // Public or Private created in ::LoadVars(), value stored in HB_DBG_VAR_INDEX
      aVar[HB_DBG_VAR_MVALUE] := uValue
      &(aVar[HB_DBG_VAR_NAME]) := uValue
   EndSwitch

   Return Self

METHOD PROCEDURE HBDebugger:ViewSets()

   Local aSets := __dbgGetSETs()
   Local oWndSets := HBDbWindow():New(1, 7, ::nMaxRow - 2, ::nMaxCol - 7, ;
      "System Settings[1.." + hb_ntos(aTail(aSets)[HB_DBG_SET_POS]) + "]", ::ClrModal())
   Local oBrwSets := HBDbBrowser():new(oWndSets:nTop + 1, oWndSets:nLeft + 1, oWndSets:nBottom - 1, oWndSets:nRight - 1)
   Local nWidth := oWndSets:nRight - oWndSets:nLeft - 1
   Local oCol

   oBrwSets:Cargo := {1, {}} // Actual highlighted row
   oBrwSets:autolite := False
   oBrwSets:ColorSpec := ::ClrModal()
   oBrwSets:goTopBlock := {||oBrwSets:cargo[1] := 1}
   oBrwSets:goBottomBlock := {||oBrwSets:cargo[1] := Len(oBrwSets:cargo[2][1])}
   oBrwSets:skipBlock := {|nPos|(nPos := ArrayBrowseSkip(nPos, oBrwSets), oBrwSets:cargo[1] := oBrwSets:cargo[1] + nPos, nPos)}
   oBrwSets:AddColumn(oCol := HBDbColumnNew("", {||aSets[oBrwSets:cargo[1]][HB_DBG_SET_NAME]}))
   AAdd(oBrwSets:Cargo[2], aSets)
   oCol:Width := 14
   oCol:defcolor := {1, 2}
   oBrwSets:AddColumn(oCol := HBDbColumnNew("", {||PadR(__dbgValToExp(Set(aSets[oBrwSets:cargo[1]][HB_DBG_SET_POS])), nWidth - 13)}))
   oCol:defcolor := {1, 3}
   oCol:width := 40
   oWndSets:bPainted := {||oBrwSets:ForceStable(), RefreshVarsS(oBrwSets)}
   oWndSets:bKeyPressed := {|nKey|SetsKeyPressed(nKey, oBrwSets, Len(aSets), oWndSets, "System Settings", ;
      {||::EditSet(aSets[oBrwSets:Cargo[1]][HB_DBG_SET_POS], oBrwSets)})}

   oWndSets:ShowModal()

   Return

METHOD HBDebugger:WatchGetInfo(nWatch)

   Local xVal
   Local cType
   Local lValid
   Local aWatch := ::aWatch[nWatch]

   ::RestoreAppState()
   xVal := ::GetExprValue(nWatch, @lValid)
   ::SaveAppState()

   If lValid
      cType := ValType(xVal)
      xVal  := __dbgValToStr(xVal)
   Else
      cType := "U"
      xVal := "Undefined"
   EndIf

   Return aWatch[WP_EXPR] + " <" + aWatch[WP_TYPE] + ", " + cType + ">: " + xVal

METHOD HBDebugger:WatchpointAdd(cExpr)

   Local aWatch

   If cExpr == Nil
      cExpr := ::InputBox("Enter Watchpoint", Nil, __dbgExprValidBlock())
      If LastKey() == K_ESC
         Return Self
      EndIf
   EndIf

   cExpr := AllTrim(cExpr)

   If Empty(cExpr)
      Return Self
   EndIf

   aWatch := {"wp", cExpr}
   __dbgAddWatch(::pInfo, cExpr, False)
   AAdd(::aWatch, aWatch)
   ::WatchpointsShow()

   Return Self

METHOD HBDebugger:WatchpointDel(xPos)

   Local nPos := -1
   Local lAll := False

   If ::oWndPnt != Nil .AND. ::oWndPnt:lVisible
      Do Case
      Case hb_IsString(xPos)
         If Upper(xPos) == "ALL"
            lAll := True
         ElseIf IsDigit(xPos)
            nPos := Val(xPos)
         EndIf
      Case hb_IsNumeric(xPos)
         nPos := xPos
      Otherwise
         nPos := ::InputBox("Enter item number to delete", ::oBrwPnt:cargo[1] - 1)
         If LastKey() == K_ESC
            nPos := -1
         EndIf
      EndCase

      If lAll .OR. (nPos >= 0 .AND. nPos < Len(::aWatch))
         ::oBrwPnt:gotop()
         If lAll
            For nPos := Len(::aWatch) - 1 To 0 Step -1
               __dbgDelWatch(::pInfo, nPos)
            Next
            ASize(::aWatch, 0)
         Else
            __dbgDelWatch(::pInfo, nPos)
            hb_ADel(::aWatch, nPos + 1, True)
         EndIf
         If Len(::aWatch) == 0
            ::WatchpointsHide()
         Else
            ::WatchpointsShow()
         EndIf
      EndIf
   EndIf

   Return Self

METHOD HBDebugger:WatchpointEdit(nPos)

   Local cExpr := ::InputBox("Enter Watchpoint", ::aWatch[nPos][WP_EXPR], __dbgExprValidBlock())
   Local aWatch

   If LastKey() == K_ESC
      Return Self
   EndIf

   cExpr := AllTrim(cExpr)

   If Empty(cExpr)
      Return Self
   EndIf

   aWatch := {"wp", cExpr}

   __dbgSetWatch(::pInfo, nPos - 1, cExpr, False)
   ::aWatch[nPos] := aWatch
   ::WatchpointsShow()

   Return Self

METHOD HBDebugger:WatchpointInspect(nPos)

   Local xValue
   Local lValid

   ::RestoreAppState()
   xValue := ::GetExprValue(::aWatch[nPos][WP_EXPR], @lValid)
   ::SaveAppState()

   ::InputBox(::aWatch[nPos][WP_EXPR], xValue, Nil, False)
   ::RefreshVars()

   Return Self

METHOD PROCEDURE HBDebugger:WatchpointsHide()

   ::oWndPnt:Hide()
   ::oWndCode:nTop := IIf(::oWndVars != Nil .AND. ::oWndVars:lVisible, ::oWndVars:nBottom + 1, 1)
   ::oBrwText:Resize(::oWndCode:nTop + 1)
   If ::aWindows[::nCurrentWindow] == ::oWndPnt
      ::NextWindow()
   EndIf

   Return

METHOD PROCEDURE HBDebugger:WatchpointsShow()

   Local oCol
   Local lRepaint := False
   Local nTop
   Local aColors
   Local nPos

   If ::lGo
      Return
   EndIf

   If Len(::aWatch) == 0
      Return
   EndIf

   If ::oWndPnt == Nil

      nTop := IIf(::oWndVars != Nil .AND. ::oWndVars:lVisible, ::oWndVars:nBottom, 0) + 1

      ::oWndPnt := HBDbWindow():New(nTop, ;
         0, ;
         nTop + Min(4, Len(::aWatch)) + 1, ;
         ::nMaxCol - IIf(::oWndStack != Nil, ::oWndStack:nWidth(), 0), ;
         "Watch")

#if 0
      ::oBrwText:Resize(::oWndPnt:nBottom + 1)
      ::oWndCode:nTop := ::oWndPnt:nBottom + 1
      ::oBrwText:Resize(::oWndCode:nTop + 1)
      ::oBrwText:RefreshAll()
      ::oWndCode:SetFocus(True)

      ::oWndPnt:bLButtonDown := {|nMRow, nMCol|::WndVarsLButtonDown(nMRow, nMCol)}
      ::oWndPnt:bLDblClick   := {|nMRow, nMCol| ::EditVar(::oBrwPnt:Cargo[1])}
#endif

      ::oBrwPnt := HBDbBrowser():New(nTop + 1, 1, ::oWndPnt:nBottom - 1, ::nMaxCol - IIf(::oWndStack != Nil, ::oWndStack:nWidth(), 0) - 1)

      ::oWndPnt:Browser := ::oBrwPnt

      ::oBrwPnt:Cargo := {1, {}} // Actual highlighted row
      aColors := __dbgColors()
      ::oBrwPnt:ColorSpec := aColors[2] + "," + aColors[5] + "," + aColors[3] + "," + aColors[6]
      ::oBrwPnt:goTopBlock := {||::oBrwPnt:cargo[1] := Min(1, Len(::aWatch))}
      ::oBrwPnt:goBottomBlock := {||::oBrwPnt:cargo[1] := Len(::aWatch)}
      ::oBrwPnt:skipBlock := {|nSkip, nOld|nOld := ::oBrwPnt:Cargo[1], ;
         ::oBrwPnt:Cargo[1] += nSkip, ;
         ::oBrwPnt:Cargo[1] := Min(Max(::oBrwPnt:Cargo[1], 1), ;
         Len(::aWatch)), ;
         IIf(Len(::aWatch) > 0, ::oBrwPnt:Cargo[1] - nOld, 0)}

      oCol := HBDbColumnNew("", ;
         {||PadR(IIf(Len(::aWatch) > 0, ;
                        hb_ntos(::oBrwPnt:Cargo[1] - 1) + ") " + ;
                           ::WatchGetInfo(Max(::oBrwPnt:Cargo[1], 1)), ;
                        " "), ::oWndPnt:nWidth() - 2)})
      ::oBrwPnt:AddColumn(oCol)
      AAdd(::oBrwPnt:Cargo[2], ::aWatch)
      oCol:DefColor := {1, 2}

      ::oWndPnt:bPainted := {||IIf(Len(::aWatch) > 0, (::oBrwPnt:RefreshAll():ForceStable(), RefreshVarsS(::oBrwPnt) /*, ::RefreshVars()*/) , Nil)}

      ::oWndPnt:bKeyPressed := {|nKey|( ;
         IIf(nKey == K_DOWN, ::oBrwPnt:Down(), Nil), ;
         IIf(nKey == K_UP, ::oBrwPnt:Up(), Nil), ;
         IIf(nKey == K_PGDN, ::oBrwPnt:PageDown(), Nil), ;
         IIf(nKey == K_PGUP, ::oBrwPnt:PageUp(), Nil), ;
         IIf(nKey == K_HOME, ::oBrwPnt:GoTop(), Nil), ;
         IIf(nKey == K_END, ::oBrwPnt:GoBottom(), Nil), ;
         IIf(nKey == K_DEL, ::WatchpointDel(::oBrwPnt:Cargo[1] - 1), Nil), ;
         IIf(nKey == K_ENTER, ::WatchpointEdit(::oBrwPnt:Cargo[1]), Nil), ;
         IIf(nKey == K_CTRL_ENTER, ::WatchpointInspect(::oBrwPnt:Cargo[1]), Nil), ;
         ::oBrwPnt:ForceStable())}

      // Maintain fixed window array order: code, monitor, watch, callstack, command
      nPos := IIf(::aWindows[2] == ::oWndVars, 3, 2)
      hb_AIns(::aWindows, nPos, ::oWndPnt, True)
      If ::nCurrentWindow >= nPos
         ::nCurrentWindow++
      EndIf

      ::oWndPnt:Show()
      ::ResizeWindows(::oWndPnt)
   Else
      If ::oBrwPnt:cargo[1] <= 0
         ::oBrwPnt:cargo[1] := 1
      EndIf
      DispBegin()
      Do Case
      Case Len(::aWatch) > ::oWndPnt:nBottom - ::oWndPnt:nTop - 1
         // Resize(top, left, bottom, right)
         ::oWndPnt:Resize(Nil, Nil, ::oWndPnt:nTop + Min(Len(::aWatch) + 1, 4))
         lRepaint := True
      Case Len(::aWatch) < ::oWndPnt:nBottom - ::oWndPnt:nTop - 1
         ::oWndPnt:Resize(Nil, Nil, ::oWndPnt:nTop + Len(::aWatch) + 1)
         lRepaint := True
      Otherwise
         ::oBrwPnt:RefreshAll():ForceStable()
      EndCase
      If !::oWndPnt:lVisible .OR. lRepaint
         ::ResizeWindows(::oWndPnt)
      EndIf
      DispEnd()
   EndIf

   Return

METHOD PROCEDURE HBDebugger:WatchpointList()

   Local aWatch
   Local cType

   For Each aWatch In ::aWatch
      Switch aWatch[WP_TYPE]
      Case "wp"
         cType := "WatchPoint"
         Exit
      Case "tp"
         cType := "TracePoint"
         Exit
      Otherwise
         cType := aWatch[WP_TYPE]
      EndSwitch
      ::CommandWindowDisplay(hb_ntos(aWatch:__enumIndex() - 1) + ") " + cType + " " + AllTrim(aWatch[WP_EXPR]), False)
   Next

   Return

METHOD PROCEDURE HBDebugger:WndVarsLButtonDown(nMRow, nMCol)

   If nMRow > ::oWndVars:nTop .AND. ;
      nMRow < ::oWndVars:nBottom .AND. ;
      nMCol > ::oWndVars:nLeft .AND. ;
      nMCol < ::oWndVars:nRight

      If nMRow - ::oWndVars:nTop >= 1 .AND. ;
         nMRow - ::oWndVars:nTop <= Len(::aVars)

         Do While ::oBrwVars:RowPos > nMRow - ::oWndVars:nTop
            ::oBrwVars:Up()
            ::oBrwVars:ForceStable()
         EndDo

         Do While ::oBrwVars:RowPos < nMRow - ::oWndVars:nTop
            ::oBrwVars:Down()
            ::oBrwVars:ForceStable()
         EndDo

      EndIf
   EndIf

   Return

Static Procedure SetsKeyPressed(nKey, oBrwSets, nSets, oWnd, cCaption, bEdit)

   Switch nKey
   Case K_UP
      oBrwSets:up()
      Exit

   Case K_DOWN
      oBrwSets:down()
      Exit

   Case K_HOME
   Case K_CTRL_PGUP
   Case K_CTRL_HOME
      oBrwSets:goTop()
      Exit

   Case K_END
   Case K_CTRL_PGDN
   Case K_CTRL_END
      oBrwSets:goBottom()
      Exit

   Case K_PGDN

      oBrwSets:pageDown()
      Exit

   Case K_PGUP

      oBrwSets:pageUp()
      Exit

   Case K_ENTER

      If bEdit != Nil
         Eval(bEdit)
      EndIf

      If LastKey() == K_ENTER
         hb_keyPut(K_DOWN)
      EndIf
      Exit

   EndSwitch

   RefreshVarsS(oBrwSets)

   oWnd:SetCaption(cCaption + "[" + hb_ntos(oBrwSets:Cargo[1]) + ".." + hb_ntos(nSets) + "]")

   Return

Function __dbgColors()
   Return t_oDebugger:GetColors()

Function __dbg()
   Return t_oDebugger

Static Procedure RefreshVarsS(oBrowse)

   Local nLen := oBrowse:colCount

   If nLen == 2
      oBrowse:deHilite():colPos := 2
   EndIf
   oBrowse:deHilite():forceStable()

   If nLen == 2
      oBrowse:hilite():colPos := 1
   EndIf
   oBrowse:hilite()

   Return

Static Function ArrayBrowseSkip(nPos, oBrwSets)
   Return IIf(oBrwSets:cargo[1] + nPos < 1, 0 - oBrwSets:cargo[1] + 1, ;
      IIf(oBrwSets:cargo[1] + nPos > Len(oBrwSets:cargo[2][1]), ;
      Len(oBrwSets:cargo[2][1]) - oBrwSets:cargo[1], nPos))

Static Function PathToArray(cList)

   Local aList := {}
   Local cSep := hb_osPathListSeparator()
   Local cDirSep := hb_osPathDelimiters()
   Local nPos

   If cList != Nil

      Do While (nPos := At(cSep, cList)) > 0
         AAdd(aList, Left(cList, nPos - 1))        // Add a new element
         cList := SubStr(cList, nPos + 1)
      EndDo

      AAdd(aList, cList)              // Add final element

      // Strip ending delimiters
      AEval(aList, {|x, i|IIf(Right(x, 1) $ cDirSep, aList[i] := hb_StrShrink(x), Nil)})
   EndIf

   Return aList

// Check if a string starts with another string with a min length
Static Function hb_LeftEqN(cLine, cStart, nMin)
   Return Len(cStart) >= nMin .AND. hb_LeftEq(cLine, cStart)

Function __dbgExprValidBlock(cType)

   Local cTypeName

   If hb_IsString(cType)
      Switch cType
      Case "N" ; cTypeName := "numeric"   ; Exit
      Case "C" ; cTypeName := "srtring"   ; Exit
      Case "L" ; cTypeName := "logical"   ; Exit
      Case "D" ; cTypeName := "date"      ; Exit
      Case "T" ; cTypeName := "timestamp" ; Exit
      Case "S" ; cTypeName := "symbol"    ; Exit
      Case "A" ; cTypeName := "array"     ; Exit
      Case "H" ; cTypeName := "hash"      ; Exit
      Case "P" ; cTypeName := "pointer"
      EndSwitch
   EndIf

   If cTypeName != Nil
      Return {|u|IIf(Type(u) == "UE", (__dbgAlert("Expression error"), False), Type(u) == cType .OR. (__dbgAlert("Must be " + cTypeName), False))}
   EndIf

   Return {|u|!Type(u) == "UE" .OR. (__dbgAlert("Expression error"), False)}

Function __dbgInput(nRow, nCol, nWidth, cValue, bValid, cColor, nSize)

   Local lOK := False
   Local nKey
   Local oGet

   If !hb_IsNumeric(nWidth)
      nWidth := Len(cValue)
   EndIf
   oGet := HbDbInput():new(nRow, nCol, nWidth, cValue, cColor, nSize)

   oGet:display()

   Do While True
      oGet:showCursor()
      nKey := __dbgInkey()
      Do Case
      Case nKey == K_ESC
         Exit
      Case nKey == K_ENTER
         If bValid == Nil .OR. Eval(bValid, oGet:getValue())
            cValue := oGet:getValue()
            lOK := True
            Exit
         EndIf
      Otherwise
         oGet:applyKey(nKey)
      EndCase
   EndDo

   SetCursor(SC_NONE)

   Return lOK

Function __dbgAChoice(nTop, nLeft, nBottom, nRight, aItems, cColors)

   Local oBrw
   Local oCol
   Local nRow
   Local nLen

   oBrw := HBDbBrowser():New(nTop, nLeft, nBottom, nRight)
   oBrw:colorSpec := cColors
   nLen := nRight - nLeft + 1
   nRow := 1
   oCol := HBDbColumnNew("", {||PadR(aItems[nRow], nLen)})
   oBrw:AddColumn(oCol)
   oBrw:goTopBlock := {||nRow := 1}
   oBrw:goBottomBlock := {||nRow := Len(aItems)}
   oBrw:skipBlock := {|n|n := IIf(n < 0, Max(n, 1 - nRow), Min(Len(aItems) - nRow, n)), nRow += n, n}
   Do While True
      oBrw:forceStable()
      Switch __dbgInkey()
      Case K_UP;     oBrw:up();        Exit
      Case K_DOWN;   oBrw:down();      Exit
      Case K_PGUP;   oBrw:pageUp();    Exit
      Case K_PGDN;   oBrw:pageDown();  Exit
      Case K_HOME;   oBrw:goTop();     Exit
      Case K_END;    oBrw:goBottom();  Exit
      Case K_ESC;    nRow := 0
      Case K_ENTER;  Return nRow
      EndSwitch
   EndDo

   Return 0

Function __dbgAlert(cMessage)
   Return hb_gtAlert(cMessage, {"Ok"}, "W+/R", "W+/B")

Function __dbgInkey()

   Local nKey
   Local lDebug
   Local lCancel

   lDebug := Set(_SET_DEBUG, False)
   lCancel := Set(_SET_CANCEL, False)
   nKey := Inkey(0, INKEY_ALL)
   Set(_SET_CANCEL, lCancel)
   Set(_SET_DEBUG, lDebug)

   Return nKey

Function __dbgSaveScreen(...)

   Local lAppCompatBuffer := hb_gtInfo(HB_GTI_COMPATBUFFER, False)
   Local cScreen := SaveScreen(...)

   hb_gtInfo(HB_GTI_COMPATBUFFER, lAppCompatBuffer)

   Return cScreen

Function __dbgRestScreen(...)

   Local lAppCompatBuffer := hb_gtInfo(HB_GTI_COMPATBUFFER, False)

   RestScreen(...)
   hb_gtInfo(HB_GTI_COMPATBUFFER, lAppCompatBuffer)

   Return Nil

Function __dbgTextToArray(cString)
   Return hb_ATokens(cString, True)

Function __dbgValToStr(uVal)

   Switch ValType(uVal)
#ifdef HB_CLP_STRICT
   Case "C"
   Case "M" ; Return '"' + uVal + '"'
   Case "D" ; Return DToC(uVal)
   Case "T" ; Return hb_TToC(uVal)
   Case "O" ; Return "{ ... }"
#else
   Case "C"
   Case "M" ; Return hb_StrToExp(uVal)
   Case "D" ; Return Left(hb_TSToStr(uVal, False), 10)
   Case "T" ; Return hb_TSToStr(uVal, True)
   Case "O" ; Return "Class " + uVal:ClassName() + " object"
#endif
   Case "N" ; Return Str(uVal)
   Case "L" ; Return IIf(uVal, ".T.", ".F.")
   Case "S" ; Return "@" + uVal:name + "()"
   Case "B" ; Return "{|| ... }"
   Case "A" ; Return "{ ... }"
   Case "H" ; Return "{ => }"
   Case "P" ; Return "<pointer>"
   Otherwise
      If uVal == Nil
         Return "NIL"
      EndIf
   EndSwitch

   Return "U"

Function __dbgValToExp(uVal)

   Switch ValType(uVal)
#ifdef HB_CLP_STRICT
   Case "C"
   Case "M" ; Return '"' + uVal + '"'
   Case "D" ; Return 'CToD("' + DToC(uVal) + '")'
   Case "T" ; Return 'hb_CToT("' + hb_TToC(uVal) + '")'
   Case "O" ; Return "Object"
#else
   Case "C"
   Case "M" ; Return hb_StrToExp(uVal)
   Case "D" ; Return 'd"' + Left(hb_TSToStr(uVal, False), 10) + '"'
   Case "T" ; Return 't"' + hb_TSToStr(uVal, True) + '"'
   Case "O" ; Return "{ " + uVal:className() + " Object }"
#endif
   Case "N" ; Return hb_ntos(uVal)
   Case "L" ; Return IIf(uVal, ".T.", ".F.")
   Case "S" ; Return "@" + uVal:name + "()"
   Case "B" ; Return "{|| ... }"
   Case "A" ; Return "{ ... }"
   Case "H" ; Return "{ => }"
   Case "P" ; Return "<pointer>"
   Otherwise
      If uVal == Nil
         Return "NIL"
      EndIf
   EndSwitch

   Return "U"
