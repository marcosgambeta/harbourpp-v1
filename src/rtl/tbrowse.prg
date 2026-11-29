//
// TBrowse Class
//
// Copyright 2008 Przemyslaw Czerpak <druzus / at / priv.onet.pl>
// This implementation contains code and notes by:
// Copyright 2008 Viktor Szakats (vszakats.net/harbour)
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

//#define HB_CLS_NOTOBJECT

#include "hbclass.ch"

#include "button.ch"
#include "color.ch"
#include "error.ch"
#include "inkey.ch"
#include "setcurs.ch"
#include "tbrowse.ch"

/* HB_BRW_STATICMOUSE controls if mouse position is static
 * and set by call to HitTest() method or dynamic calculated
 * by calls to MPOS() / MCol(). CL53 uses dynamic mouse but
 * I guess that some Harbour GUI libraries inherit from TBrowse
 * and because they do not support MCol()/MRow() (when someone
 * will create GUI library integrated with GT system?) then they
 * need static mouse with positions passed by GUI code. [druzus]
 */
/* #define HB_BRW_STATICMOUSE */


#define _TBCI_COLOBJECT       1   // column object
#define _TBCI_COLWIDTH        2   // width of the column
#define _TBCI_COLPOS          3   // column position on screen
#define _TBCI_CELLWIDTH       4   // width of the cell
#define _TBCI_CELLPOS         5   // cell position in column
#define _TBCI_COLSEP          6   // column separator
#define _TBCI_SEPWIDTH        7   // width of the separator
#define _TBCI_HEADING         8   // column heading
#define _TBCI_FOOTING         9   // column footing
#define _TBCI_HEADSEP        10   // heading separator
#define _TBCI_FOOTSEP        11   // footing separator
#define _TBCI_DEFCOLOR       12   // default color
#define _TBCI_FROZENSPACE    13   // space after frozen columns
#define _TBCI_LASTSPACE      14   // space after last visible column
#define _TBCI_SIZE           14   // size of array with TBrowse column data

#define _TBC_SETKEY_KEY       1
#define _TBC_SETKEY_BLOCK     2

#define _TBC_CLR_STANDARD     1
#define _TBC_CLR_SELECTED     2
#define _TBC_CLR_HEADING      3
#define _TBC_CLR_FOOTING      4
#define _TBC_CLR_MAX          4

#define _TBR_CONF_COLORS      1
#define _TBR_CONF_COLUMNS     2
#define _TBR_CONF_ALL         3

/* Footing/heading line separator. */
#define _TBR_CHR_LINEDELIMITER ";"

#define _TBR_COORD(n)       Int(n)

CREATE CLASS TBrowse

/* The first 18 instance variables are exactly the same as in Clipper
 * so also some code which access them directly by array indexes should work
 */

   /* === Start of CA-Cl*pper compatible TBrowse instance area === */
   VAR cargo      AS USUAL          EXPORTED    // 01. User-definable variable

   PROTECTED:

   VAR n_Top      AS NUMERIC INIT 0             // 02. Top row number for the TBrowse display
   VAR n_Left     AS NUMERIC INIT 0             // 03. Leftmost column for the TBrowse display
   VAR n_Bottom   AS NUMERIC INIT 0             // 04. Bottom row number for the TBrowse display
   VAR n_Right    AS NUMERIC INIT 0             // 05. Rightmost column for the TBrowse display

   VAR columns    AS ARRAY INIT {}              // 06. Array of TBrowse columns

   VAR cHeadSep   AS CHARACTER INIT ""          // 07. Heading separator characters
   VAR cColSep    AS CHARACTER INIT " "         // 08. Column separator characters
   VAR cFootSep   AS CHARACTER INIT ""          // 09. Footing separator characters

   VAR cColorSpec AS CHARACTER                  // 10. Color table for the TBrowse display

   VAR bSkipBlock     AS BLOCK INIT {||Nil}     // 11. Code block used to reposition data source
   VAR bGoTopBlock    AS BLOCK INIT {||Nil}     // 12. Code block executed by TBrowse:goTop()
   VAR bGoBottomBlock AS BLOCK INIT {||Nil}     // 13. Code block executed by TBrowse:goBottom()

   VAR dummy                   INIT ""          // 14. ??? In Clipper it's character variable with internal C level structure containing browse data

#ifdef HB_COMPAT_C53
   VAR cBorder    AS CHARACTER                  // 15. character value defining characters drawn around object
   VAR cMessage                                 // 16. character string displayed on status bar
   VAR keys       AS ARRAY                      // 17. array with SetKey() method values
   VAR styles     AS ARRAY                      // 18. array with SetStyle() method values
#endif
   /* === End of CA-Cl*pper compatible TBrowse instance area === */

   EXPORTED:

#ifdef HB_COMPAT_C53
#ifdef HB_BRW_STATICMOUSE
   VAR mRowPos    AS INTEGER INIT 0             // numeric value indicating the data row of the mouse position
   VAR mColPos    AS INTEGER INIT 0             // numeric value indicating the data column of the mouse position
#else
   METHOD mRowPos SETGET                        // numeric value indicating the data row of the mouse position
   METHOD mColPos SETGET                        // numeric value indicating the data column of the mouse position
#endif

   METHOD setStyle(nStyle, lNewValue)         // maintains a dictionary within an object
   METHOD setKey(nKey, bBlock)                  // get/set a code block associated with an Inkey() value
   METHOD applyKey(nKey)                        // evaluate the code block associated with given Inkey() value
   METHOD hitTest(mRow, mCol)                   // indicate position of mouse cursor relative to TBrowse
   METHOD nRow SETGET                           // screen row number for the actual cell
   METHOD nCol SETGET                           // screen column number for the actual cell
   METHOD border(cBorder) SETGET              // get/set character value used for TBrowse are border
   METHOD message(cMessage) SETGET            // get/set character string displayed on status bar
#endif

   METHOD nTop(nTop) SETGET                   // get/set top row number for the TBrowse display
   METHOD nLeft(nLeft) SETGET                   // get/set leftmost column for the TBrowse display
   METHOD nBottom(nBottom) SETGET             // get/set bottom row number for the TBrowse display
   METHOD nRight(nRight) SETGET                 // get/set rightmost column for the TBrowse display

   METHOD headSep(cHeadSep) SETGET            // get/set heading separator characters
   METHOD colSep(cColSep) SETGET              // get/set column separator characters
   METHOD footSep(cFootSep) SETGET            // get/set footing separator characters
   METHOD skipBlock(bSkipBlock) SETGET        // get/set code block used to reposition data source
   METHOD goTopBlock(bBlock) SETGET           // get/set code block executed by TBrowse:goTop()
   METHOD goBottomBlock(bBlock) SETGET        // get/set code block executed by TBrowse:goBottom()

   METHOD colorSpec(cColorSpec) SETGET        // get/set string value with color table for the TBrowse display

   ACCESS rowPos    METHOD getRowPos            // get current cursor row position
   ASSIGN rowPos    METHOD setRowPos            // set current cursor row position

   ACCESS colPos    METHOD getColPos            // get current cursor column position
   ASSIGN colPos    METHOD setColPos            // set current cursor column position

   ACCESS freeze    METHOD getFrozen            // get number of frozen columns
   ASSIGN freeze    METHOD freeze               // set number of columns to freeze

   ACCESS hitTop    METHOD getTopFlag           // get the beginning of available data flag
   ASSIGN hitTop    METHOD setTopFlag           // set the beginning of available data flag

   ACCESS hitBottom METHOD getBottomFlag        // get the end of available data flag
   ASSIGN hitBottom METHOD setBottomFlag        // set the end of available data flag

   ACCESS autoLite  METHOD getAutoLite          // get automatic highlighting state
   ASSIGN autoLite  METHOD setAutoLite          // set automatic highlighting

   ACCESS stable    METHOD getStableFlag        // get flag indicating if the TBrowse object is stable
   ASSIGN stable    METHOD setStableFlag        // set flag indicating if the TBrowse object is stable

   METHOD addColumn(oCol)                     // adds a TBColumn object to the TBrowse object
   METHOD delColumn(nColumn)                  // delete a column object from a browse
   METHOD insColumn(nColumn, oCol)            // insert a column object in a browse
   METHOD setColumn(nColumn, oCol)            // replaces one TBColumn object with another
   METHOD getColumn(nColumn)                  // gets a specific TBColumn object

   METHOD rowCount()                            // number of visible data rows in the TBrowse display
   METHOD colCount()                            // number of browse columns

   METHOD colWidth(nColumn)                   // returns the display width of a particular column

   METHOD leftVisible()                         // indicates position of leftmost unfrozen column in display
   METHOD rightVisible()                        // indicates position of rightmost unfrozen column in display

   METHOD hilite()                              // highlights the current cell
   METHOD deHilite()                            // de-highlights the current cell
   METHOD refreshAll()                          // causes all data to be recalculated during the next stabilize
   METHOD refreshCurrent()                      // causes the current row to be refilled and repainted on next stabilize
   METHOD forceStable()                         // performs a full stabilization
   METHOD invalidate()                          // forces entire redraw during next stabilization

   METHOD up()                                  // moves the cursor up one row
   METHOD down()                                // moves the cursor down one row
   METHOD left()                                // moves the cursor left one column
   METHOD right()                               // moves the cursor right one column
   METHOD pageUp()                              // repositions the data source upward
   METHOD pageDown()                            // repositions the data source downward
   METHOD home()                                // moves the cursor to the leftmost visible data column
   METHOD end()                                 // moves the cursor to the rightmost visible data column

   METHOD goTop()                               // repositions the data source to the top of file
   METHOD goBottom()                            // repositions the data source to the bottom of file

   METHOD panLeft()                             // pans left without changing the cursor position
   METHOD panRight()                            // pans right without changing the cursor position
   METHOD panHome()                             // moves the cursor to the leftmost visible data column
   METHOD panEnd()                              // moves the cursor to the rightmost data column

   METHOD stabilize()                           // performs incremental stabilization
   METHOD colorRect(aRect, aColors)             // alters the color of a rectangular group of cells

   /* NOTE: nMode is an undocumented parameter in CA-Cl*pper */
   METHOD configure(nMode)                    // mark that the internal settings of the TBrowse object should be reconfigured

   METHOD init(nTop, nLeft, nBottom, nRight)   // constructor, NOTE: This method is a Harbour extension [vszakats]

   PROTECTED:

   VAR nRowPos       AS INTEGER INIT 1          // current cursor row position
   VAR nColPos       AS INTEGER INIT 1          // current cursor column position
   VAR nLeftVisible  AS INTEGER INIT 0          // indicates position of leftmost unfrozen column in display
   VAR nRightVisible AS INTEGER INIT 0          // indicates position of rightmost unfrozen column in display
   VAR n_Row         AS INTEGER INIT 0          // current cursor screen row position
   VAR n_Col         AS INTEGER INIT 0          // current cursor screen column position
   VAR nHeadHeight   AS INTEGER INIT 0          // heading vertical size
   VAR nFootHeight   AS INTEGER INIT 0          // footing vertical size
   VAR nFrozen       AS INTEGER INIT 0          // number of frozen columns
   VAR nBufferPos    AS INTEGER INIT 1          // position in row buffer
   VAR nMoveOffset   AS INTEGER INIT 0          // requested repositioning
   VAR nLastRow      AS INTEGER INIT 0          // last row in the buffer
   VAR nLastScroll   AS INTEGER INIT 0          // last scroll value
   VAR nConfigure    AS INTEGER INIT _TBR_CONF_ALL // configuration status
   VAR nLastPos      AS INTEGER INIT 0          // last calculated column position
   VAR lHitTop       AS LOGICAL INIT False        // indicates the beginning of available data
   VAR lHitBottom    AS LOGICAL INIT False        // indicates the end of available data
   VAR lHiLited      AS LOGICAL INIT False        // indicates if current cell is highlighted
   VAR lAutoLite     AS LOGICAL INIT True        // logical value to control highlighting
   VAR lStable       AS LOGICAL INIT False        // indicates if the TBrowse object is stable
   VAR lInvalid      AS LOGICAL INIT True        // indicates that TBrowse object data should be fully redrawn
   VAR lRefresh      AS LOGICAL INIT False        // indicates that record buffer should be discarded in next stabilization
   VAR lFrames       AS LOGICAL INIT False        // indicates that headings and footings should be redrawn
   VAR lHeadSep      AS LOGICAL INIT False        // indicates if heading separator exists
   VAR lFootSep      AS LOGICAL INIT False        // indicates if footing separator exists
   VAR aColData      AS ARRAY   INIT {}         // column information, see _TBCI_*
   VAR aColors       AS ARRAY   INIT {}         // array with TBrowse colors, see _TBC_CLR_*
   VAR aDispStatus   AS ARRAY   INIT {}         // record buffer status
   VAR aCellStatus   AS ARRAY   INIT {}         // record buffer status
   VAR aCellValues   AS ARRAY   INIT {}         // cell values buffers for each record
   VAR aCellColors   AS ARRAY   INIT {}         // cell colors buffers for each record

   METHOD doConfigure()                         // reconfigures the internal settings of the TBrowse object
   METHOD setUnstable()                         // set TBrowse in unstable mode resetting flags
   METHOD setPosition()                         // synchronize record position with the buffer
   METHOD readRecord(nRow)                    // read current record into the buffer

   METHOD setVisible()                          // set visible columns
   METHOD setCursorPos()                        // set screen cursor position at current cell
   METHOD scrollBuffer(nRows)                 // scroll internal buffer for given row numbers
   METHOD colorValue(nColorIndex)             // get color value for given index
   METHOD cellValue(nRow, nCol)               // get cell color indexes
   METHOD cellColor(nRow, nCol)               // get cell formatted value
   METHOD dispFrames()                          // display TBrowse border, columns' headings, footings and separators
   METHOD dispRow(nRow)                       // display TBrowse data

#ifndef HB_BRW_STATICMOUSE
   FRIEND Function _mBrwPos                     // helper function for MRow() and MCol() methods
#endif

ENDCLASS



Function TBrowseNew(nTop, nLeft, nBottom, nRight)
   Return TBrowse():new(nTop, nLeft, nBottom, nRight)


METHOD TBrowse:init(nTop, nLeft, nBottom, nRight)

   __defaultNIL(@nTop, 0)
   __defaultNIL(@nLeft, 0)

   If nBottom == Nil
      nBottom := MaxRow()
   EndIf
   If nRight == Nil
      nRight := MaxCol()
   EndIf

   ::nTop    := nTop
   ::nLeft   := nLeft
   ::nBottom := nBottom
   ::nRight  := nRight

   ::colorSpec := SetColor()

   Return Self

Static Function _SKIP_RESULT(xResult)
   Return IIf(hb_IsNumeric(xResult), Int(xResult), 0)


Static Procedure _DISP_FHSEP(nRow, nType, cColor, aColData)

   Local aCol
   Local cSep
   Local nLen
   Local nWidth
   Local lFirst := True
   Local lFirstVisible := True

   For Each aCol In aColData
      If aCol[_TBCI_COLPOS] != Nil
         cSep := aCol[nType]
         nWidth := aCol[_TBCI_COLWIDTH]

         /* This is in my opinion bug which should be fixed
          * and the First column should be shown with the
          * same conditions as first visible column.
          * Now I replicated exact CA-Cl*pper behavior but
          * probably in the future it will be changed. [druzus]
          */
         If lFirst
            lFirst := lFirstVisible := False
            cSep := Replicate(Right(cSep, 1), nWidth + aCol[_TBCI_FROZENSPACE])
         ElseIf lFirstVisible
            lFirstVisible := False
            nLen := Len(cSep)
            If nLen <= aCol[_TBCI_SEPWIDTH]
               cSep := Replicate(Right(cSep, 1), nWidth + aCol[_TBCI_FROZENSPACE])
            Else
               cSep := SubStr(cSep, aCol[_TBCI_SEPWIDTH] + 1, nWidth)
               If (nLen -= aCol[_TBCI_SEPWIDTH] + nWidth) < 0
                  cSep += Replicate(Right(cSep, 1), -nLen)
               EndIf
               If aCol[_TBCI_FROZENSPACE] > 0
                  cSep := Replicate(Left(cSep, 1), aCol[_TBCI_FROZENSPACE]) + cSep
               EndIf
            EndIf
         Else
            nLen := Len(cSep) - aCol[_TBCI_SEPWIDTH] - nWidth
            If nLen > 0
               cSep := Left(cSep, aCol[_TBCI_SEPWIDTH] + nWidth)
            ElseIf nLen < 0
               cSep += Replicate(Right(cSep, 1), -nLen)
            EndIf
            If aCol[_TBCI_FROZENSPACE] > 0
               cSep := Stuff(cSep, aCol[_TBCI_SEPWIDTH] + 1, 0, Replicate(SubStr(cSep, aCol[_TBCI_SEPWIDTH] + 1, 1), aCol[_TBCI_FROZENSPACE]), cSep)
            EndIf
         EndIf
         If aCol[_TBCI_LASTSPACE] > 0
            cSep += Replicate(Right(cSep, 1), aCol[_TBCI_LASTSPACE])
         ElseIf aCol[_TBCI_LASTSPACE] < 0
            cSep := Left(cSep, Len(cSep) + aCol[_TBCI_LASTSPACE])
         EndIf
         hb_DispOutAtBox(nRow, aCol[_TBCI_COLPOS] - aCol[_TBCI_FROZENSPACE], cSep, cColor)
      ElseIf aCol[_TBCI_CELLWIDTH] > 0
         lFirst := False
      EndIf
   Next

   Return


Static Procedure _DISP_FHNAME(nRow, nHeight, nLeft, nRight, nType, nColor, aColors, aColData)

   Local aCol
   Local cName
   Local nPos
   Local nCol
   Local nWidth
   Local lFirst := True

   hb_DispBox(nRow, nLeft, nRow + nHeight - 1, nRight, Space(9), aColors[_TBC_CLR_STANDARD])

   For Each aCol In aColData
      If aCol[_TBCI_COLPOS] != Nil
         cName := aCol[nType]
         nCol := aCol[_TBCI_COLPOS]
         If lFirst
            lFirst := False
         Else
            nCol += aCol[_TBCI_SEPWIDTH]
         EndIf
         nWidth := aCol[_TBCI_COLWIDTH]
         If aCol[_TBCI_LASTSPACE] < 0
            nWidth += aCol[_TBCI_LASTSPACE]
         EndIf
         For nPos := 1 To nHeight
            hb_DispOutAt(nRow + nPos - 1, nCol, ;
                          PadR(hb_tokenGet(cName, nPos, _TBR_CHR_LINEDELIMITER), nWidth), ;
                          IIf(aCol[_TBCI_DEFCOLOR][nColor] == 0, "N/N", aColors[aCol[_TBCI_DEFCOLOR][nColor]]))
         Next
      EndIf
   Next

   Return


METHOD TBrowse:dispFrames()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   DispBegin()

   If ::lInvalid .AND. !Empty(::cBorder)
      hb_DispBox(::nTop, ::nLeft, ::nBottom, ::nRight, ::cBorder, ::colorValue(_TBC_CLR_STANDARD))
   EndIf

   If ::nHeadHeight > 0
      _DISP_FHNAME(::n_Top, ::nHeadHeight, ::n_Left, ::n_Right, _TBCI_HEADING, IIf(::lHeadSep, _TBC_CLR_HEADING, _TBC_CLR_STANDARD), ::aColors, ::aColData)
   EndIf
   If ::lHeadSep
      _DISP_FHSEP(::n_Top + ::nHeadHeight, _TBCI_HEADSEP, ::colorValue(_TBC_CLR_STANDARD), ::aColData)
   EndIf
   If ::lFootSep
      _DISP_FHSEP(::n_Bottom - ::nFootHeight, _TBCI_FOOTSEP, ::colorValue(_TBC_CLR_STANDARD), ::aColData)
   EndIf
   If ::nFootHeight > 0
      _DISP_FHNAME(::n_Bottom - ::nFootHeight + 1, ::nFootHeight, ::n_Left, ::n_Right, _TBCI_FOOTING, IIf(::lFootSep, _TBC_CLR_FOOTING, _TBC_CLR_STANDARD), ::aColors, ::aColData)
   EndIf

   DispEnd()

   ::lFrames := False

   Return Self


METHOD TBrowse:dispRow(nRow)

   Local nRowPos
   Local nColPos
   Local aCol
   Local lFirst
   Local cValue
   Local cColor
   Local cStdColor
   Local aColors

   If nRow >= 1 .AND. nRow <= ::rowCount

      DispBegin()

      nRowPos := ::n_Top + ::nHeadHeight + IIf(::lHeadSep, 1, 0) + nRow - 1
      cStdColor := ::colorValue(_TBC_CLR_STANDARD)

      hb_DispBox(nRowPos, ::n_Left, nRowPos, ::n_Right, Space(9), cStdColor)

      lFirst := True
      For Each aCol, cValue, aColors In ::aColData, ::aCellValues[nRow], ::aCellColors[nRow]
         If aCol[_TBCI_COLPOS] != Nil
            nColPos := aCol[_TBCI_COLPOS]
            If lFirst
               lFirst := False
            ElseIf aCol[_TBCI_SEPWIDTH] > 0
               hb_DispOutAtBox(nRowPos, aCol[_TBCI_COLPOS] - aCol[_TBCI_FROZENSPACE], aCol[_TBCI_COLSEP], cStdColor)
               nColPos += aCol[_TBCI_SEPWIDTH]
            EndIf
            nColPos += aCol[_TBCI_CELLPOS]
            cColor := ::colorValue(aColors[_TBC_CLR_STANDARD])
            If aCol[_TBCI_LASTSPACE] < 0
               hb_DispOutAt(nRowPos, nColPos, Left(cValue, ::n_Right - nColPos + 1), cColor)
            Else
#ifdef HB_CLP_STRICT
               hb_DispOutAt(nRowPos, nColPos, Left(cValue, aCol[_TBCI_COLWIDTH] - aCol[_TBCI_CELLPOS]), cColor)
#else
               hb_DispOutAt(nRowPos, nColPos, cValue, cColor)
#endif
            EndIf
         EndIf
      Next

      ::aDispStatus[nRow] := False

      DispEnd()
   EndIf

   Return Self


METHOD TBrowse:colorRect(aRect, aColors)

   Local nRow := ::rowCount
   Local nCol := ::colCount

   /* CA-Cl*pper checks all this conditions */
   If hb_IsArray(aRect) .AND. Len(aRect) >= 4 .AND. ;
      hb_IsNumeric(aRect[1]) .AND. hb_IsNumeric(aRect[2]) .AND. ;
      hb_IsNumeric(aRect[3]) .AND. hb_IsNumeric(aRect[4]) .AND. ;
      aRect[1] >= 1 .AND. aRect[1] <= nRow .AND. ;
      aRect[2] >= 1 .AND. aRect[2] <= nCol .AND. ;
      aRect[3] >= aRect[1] .AND. aRect[3] <= nRow .AND. ;
      aRect[4] >= aRect[2] .AND. aRect[4] <= nCol .AND. ;
      ;
      hb_IsArray(aColors) .AND. Len(aColors) >= 2 .AND. ;
      hb_IsNumeric(aColors[1]) .AND. hb_IsNumeric(aColors[2]) .AND. ;
      ; /* in colorRect() index 0 is not supported */
      aColors[1] >= 1 .AND. aColors[1] <= Len(::aColors) .AND. ;
      aColors[2] >= 1 .AND. aColors[2] <= Len(::aColors)

      ::setVisible()

      For nRow := aRect[1] To aRect[3]
         ::readRecord(nRow)
         For nCol := aRect[2] To aRect[4]
            ::aCellColors[nRow][nCol][1] := aColors[1]
            ::aCellColors[nRow][nCol][2] := aColors[2]
         Next
         ::dispRow(nRow)
      Next
   EndIf

   Return Self


METHOD TBrowse:scrollBuffer(nRows)

   Local nRowCount := ::rowCount
   Local aValues
   Local aColors

   /* Store last scroll value to chose refresh order. [druzus] */
   ::nLastScroll := nRows

   If nRows >= nRowCount .OR. nRows <= -nRowCount
      AFill(::aCellStatus, False)
   Else
      hb_Scroll(::n_Top + ::nHeadHeight + IIf(::lHeadSep, 1, 0), ::n_Left, ;
                ::n_Bottom - ::nFootHeight - IIf(::lFootSep, 1, 0), ::n_Right, ;
                nRows, Nil, ::colorValue(_TBC_CLR_STANDARD))
      If nRows > 0
         Do While --nRows >= 0
            aValues := ::aCellValues[1]
            aColors := ::aCellColors[1]
            ADel(::aCellValues, 1)
            ADel(::aCellColors, 1)
            ADel(::aCellStatus, 1)
            ADel(::aDispStatus, 1)
            ::aCellValues[nRowCount] := aValues
            ::aCellColors[nRowCount] := aColors
            ::aCellStatus[nRowCount] := False
            ::aDispStatus[nRowCount] := True
         EndDo
      ElseIf nRows < 0
         Do While ++nRows <= 0
            hb_AIns(::aCellValues, 1, ATail(::aCellValues), False)
            hb_AIns(::aCellColors, 1, ATail(::aCellColors), False)
            hb_AIns(::aCellStatus, 1, False, False)
            hb_AIns(::aDispStatus, 1, True, False)
         EndDo
      EndIf
   EndIf

   Return Self


METHOD TBrowse:readRecord(nRow)

   Local aCol
   Local oCol
   Local cValue
   Local aColor
   Local nColors
   Local nToMove
   Local nMoved
   Local nRowCount := ::rowCount
   Local lRead := False

   If nRow >= 1 .AND. nRow <= nRowCount .AND. !::aCellStatus[nRow]

      If nRow <= ::nLastRow
         nToMove := nRow - ::nBufferPos
         nMoved := _SKIP_RESULT(Eval(::bSkipBlock, nToMove))
         /* FIXME: add protection against unexpected results
          *        CA-Cl*pper does not fully respect here the returned
          *        value and current code below replicates what Clipper
          *        seems to do but it means that in network environment
          *        with concurrent modifications wrong records can be
          *        shown. [druzus]
          */
         If nToMove > 0
            If nMoved < 0
               nMoved := 0
            EndIf
         ElseIf nToMove < 0
            nMoved := nToMove
         Else
            nMoved := 0
         EndIf
         ::nBufferPos += nMoved
         If nToMove > 0 .AND. nMoved < nToMove
            ::nLastRow := ::nBufferPos
         Else
            lRead := True
         EndIf
      EndIf

      nColors := Len(::aColors)
      If nRow <= ::nLastRow
         For Each aCol, cValue, aColor In ::aColData, ::aCellValues[nRow], ::aCellColors[nRow]
            oCol := aCol[_TBCI_COLOBJECT]
            cValue := Eval(oCol:block)
            aColor := _CELLCOLORS(aCol, cValue, nColors)
            If ValType(cValue) $ "CMNDTL"
               cValue := PadR(Transform(cValue, IIf(hb_IsString(oCol:picture), oCol:picture, Nil)), aCol[_TBCI_CELLWIDTH])
            Else
               cValue := Space(aCol[_TBCI_CELLWIDTH])
            EndIf
         Next
      Else
         For Each aCol, cValue, aColor In ::aColData, ::aCellValues[nRow], ::aCellColors[nRow]
            aColor := {aCol[_TBCI_DEFCOLOR][1], aCol[_TBCI_DEFCOLOR][2]}
            cValue := Space(aCol[_TBCI_CELLWIDTH])
         Next
      EndIf

      ::aCellStatus[nRow] := True
      ::aDispStatus[nRow] := True

   EndIf

   Return lRead


METHOD TBrowse:setPosition()

   Local nMoved
   Local nRowCount := ::rowCount
   Local nMoveOffset := ::nMoveOffset + (::nRowPos - ::nBufferPos)
   Local nNewPos := ::nBufferPos + nMoveOffset
   Local lSetPos := True

   If nNewPos < 1
      If ::nMoveOffset < -1
         nMoveOffset -= ::nRowPos - 1
      EndIf
   ElseIf nNewPos > ::nLastRow
      If ::nMoveOffset > 1
         nMoveOffset += ::nLastRow - ::nRowPos
      EndIf
   ElseIf lSetPos
      ::nRowPos := nNewPos
   EndIf

   nMoved := _SKIP_RESULT(Eval(::bSkipBlock, nMoveOffset))

   If nMoved > 0
      ::nBufferPos += nMoved
      If ::nBufferPos > ::nLastRow
         AFill(::aCellStatus, False, ::nLastRow + 1, ::nBufferPos - ::nLastRow)
      EndIf
      If ::nBufferPos > nRowCount
         ::scrollBuffer(::nBufferPos - nRowCount)
         ::nBufferPos := nRowCount
         lSetPos := False
      EndIf
      If ::nBufferPos > ::nLastRow
         ::nLastRow := ::nBufferPos
         If nMoved != nMoveOffset
            lSetPos := False
         EndIf
      EndIf
   ElseIf nMoved < 0
      ::nBufferPos += nMoved
      If ::nBufferPos < 1
         ::nLastRow := Min(nRowCount, ::nLastRow - ::nBufferPos + 1)
         ::scrollBuffer(::nBufferPos - 1)
         ::nBufferPos := 1
         lSetPos := False
      EndIf
   Else  /* nMoved == 0 */
      If nMoveOffset > 0
         If nMoveOffset != 0 .AND. ::nBufferPos == ::nRowPos
            ::lHitBottom := True
         EndIf
         ::nLastRow := ::nBufferPos
         /* CA-Cl*pper does not do that */
         AFill(::aCellStatus, False, ::nLastRow + 1)
      ElseIf nMoveOffset < 0
         If nMoveOffset != 0 .AND. ::nBufferPos == ::nRowPos
            ::lHitTop := True
         EndIf
         /* CA-Cl*pper does not do that */
         If ::nBufferPos > 1
            ::scrollBuffer(::nBufferPos - 1)
            ::nBufferPos := 1
         EndIf
      EndIf
   EndIf

   If lSetPos
      ::nRowPos := ::nBufferPos
   EndIf

   ::nMoveOffset := 0

   Return Self


METHOD TBrowse:stabilize()

   Local nRowCount
   Local nToMove
   Local nMoved
   Local lDisp
   Local lRead
   Local lStat

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   If !::lStable .OR. ::lInvalid .OR. ::lFrames .OR. ::lRefresh .OR. ::nMoveOffset != 0 .OR. ::nBufferPos != ::nRowPos

      nRowCount := ::rowCount

      If ::lRefresh
         AFill(::aCellStatus, False)
         ::nLastRow := nRowCount
         ::nLastScroll := 0
         ::lRefresh := False
      EndIf

      ::setVisible()

      If ::lFrames
         ::dispFrames()
         AFill(::aDispStatus, True)
      EndIf

      lRead := False
      If ::nMoveOffset != 0
         ::setPosition()
         lRead := True
      EndIf

      If ::nLastScroll > 0
         For Each lStat, lDisp In ::aCellStatus, ::aDispStatus DESCEND
            If !lStat
               If lRead
                  Return False
               EndIf
               lRead := ::readRecord(lStat:__enumIndex())
            EndIf
            If lDisp
               ::dispRow(lDisp:__enumIndex())
            EndIf
         Next
      Else
         For Each lStat, lDisp In ::aCellStatus, ::aDispStatus
            If !lStat
               If lRead
                  Return False
               EndIf
               lRead := ::readRecord(lStat:__enumIndex())
            EndIf
            If lDisp
               ::dispRow(lDisp:__enumIndex())
            EndIf
         Next
      EndIf

      If ::nRowPos > ::nLastRow
         ::nRowPos := ::nLastRow
      EndIf
      If ::nBufferPos != ::nRowPos
         /* FIXME: add protection against unexpected results
          *        CA-Cl*pper does not fully respect here the returned
          *        value and current code below replicates what Clipper
          *        seems to do but it means that in network environment
          *        with concurrent modifications wrong records can be
          *        shown. [druzus]
          */
         nToMove := ::nRowPos - ::nBufferPos
         nMoved := _SKIP_RESULT(Eval(::bSkipBlock, nToMove))
         If nToMove > 0
            If nMoved < 0
               nMoved := 0
            EndIf
         ElseIf nToMove < 0
            nMoved := nToMove
         Else
            nMoved := 0
         EndIf
         ::nBufferPos += nMoved
         ::nRowPos := ::nBufferPos
      EndIf
      ::lStable := True
      ::lInvalid := False
   EndIf

   If ::autoLite
      ::hilite()
   Else
      ::setCursorPos()
   EndIf

   Return True


METHOD TBrowse:forceStable()

   /* TODO: CA-Cl*pper does not call ::stabilize() if TBrowse object
    *       is stable and does not need screen update. It may be important
    *       for applications which do not expect that cursor position may
    *       be changed. I'll change it in the future but first I will have
    *       to revert my stupid modifications in Harbour core code. Looking
    *       at old TBrowse implementation I replaced some:
    *             Do While !oBrw:stabilize(); EndDo
    *       with:
    *             oBrw:forceStable()
    *       In Clipper it's not the same because oBrw:forceStable()
    *       may not set cursor position and only ::stabilize() does it.
    *       [druzus]
    */
   Do While !::stabilize()
   EndDo

   Return Self


METHOD TBrowse:colorValue(nColorIndex)

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   If hb_IsNumeric(nColorIndex)
      If nColorIndex >= 1 .AND. nColorIndex <= Len(::aColors)
         Return ::aColors[nColorIndex]
      /* In CA-Cl*pper index 0 has special meaning - it's always N/N color */
      ElseIf nColorIndex == 0
         Return "N/N"
      EndIf
   EndIf

   Return ::aColors[_TBC_CLR_STANDARD]


METHOD TBrowse:cellValue(nRow, nCol)

   If nRow >= 1 .AND. nRow <= ::rowCount .AND. nCol >= 1 .AND. nCol <= ::colCount .AND. ::aCellStatus[nRow]

      Return ::aCellValues[nRow][nCol]
   EndIf

   Return Nil


METHOD TBrowse:cellColor(nRow, nCol)

   If nRow >= 1 .AND. nRow <= ::rowCount .AND. nCol >= 1 .AND. nCol <= ::colCount .AND. ::aCellStatus[nRow]

      Return ::aCellColors[nRow][nCol]
   EndIf

   Return Nil


Static Function _DECODECOLORS(cColorSpec)

   Local aColors := {}
   Local nColors := hb_tokenCount(cColorSpec, ",")
   Local cColor
   Local nPos

   For nPos := 1 To nColors
      cColor := hb_tokenGet(cColorSpec, nPos, ",")
      /* For 1st two colors CA-Cl*pper checks if given color
       * definition has at least one of the following characters:
       * "*+/bBgGrRwWnNiIxXuU0123456789"
       * If not then it takes default color value.
       * In Harbour this validation is redirected to GT system which
       * decides if passed string is valid color definition. The default
       * GT implementation accepts exactly the same color definitions
       * as CA-Cl*pper but some new GTs may accept extended color
       * definitions and use a little bit different rules. [druzus]
       */
      If nPos <= 2 .AND. hb_ColorToN(cColor) == -1
         cColor := IIf(nPos == 1, "W/N", "N/W")
      EndIf
      AAdd(aColors, cColor)
   Next
   If Empty(aColors)
      AAdd(aColors, "W/N")
   EndIf
   If Len(aColors) < 2
      AAdd(aColors, "N/W")
   EndIf
   Do While Len(aColors) < _TBC_CLR_MAX
      AAdd(aColors, aColors[_TBC_CLR_STANDARD])
   EndDo

   Return aColors


/* Color indexes returned by oCol:defColor are adopted to existing
 * TBrowse colors and buffered during configuration.
 * When index is greater then size of colorspec the default index is used
 * Index 0 has special meaning - it's color "N/N"
 * In CL5.3 headings and footings can have separated indexes (3 and 4)
 * but only when browser shows head/foot separator(s). [druzus]
 */
Static Function _COLDEFCOLORS(aDefColorsIdx, nMaxColorIndex)

   Local aColorsIdx := {_TBC_CLR_STANDARD, _TBC_CLR_SELECTED, _TBC_CLR_STANDARD, _TBC_CLR_STANDARD}
   Local nColorIndex
   Local nPos

   If hb_IsArray(aDefColorsIdx)
      For nPos := 1 To _TBC_CLR_MAX
         If nPos <= Len(aDefColorsIdx) .AND. ;
            hb_IsNumeric(nColorIndex := aDefColorsIdx[nPos]) .AND. ;
            (nColorIndex := Int(nColorIndex)) >= 0 .AND. ;
            nColorIndex <= nMaxColorIndex

            aColorsIdx[nPos] := nColorIndex
         ElseIf nPos > 2
            aColorsIdx[nPos] := aColorsIdx[1]
         EndIf
      Next
   EndIf

   Return aColorsIdx


/* If oCol:colorBlock does not return array length enough then colors
 * are taken from preprocessed during configuration oCol:defColor array.
 * oCol:colorBlock is used only for cells so only 1st two color indexes
 * are significant. [druzus]
 */
Static Function _CELLCOLORS(aCol, xValue, nMaxColorIndex)

   Local aColors := {aCol[_TBCI_DEFCOLOR][_TBC_CLR_STANDARD], aCol[_TBCI_DEFCOLOR][_TBC_CLR_SELECTED]}
   Local xColor := Eval(aCol[_TBCI_COLOBJECT]:colorBlock, xValue)
   Local nColorIndex
   Local nPos
   Local nMax

   If hb_IsArray(xColor)
      nMax := Min(Len(xColor), 2)
      For nPos := 1 To nMax
         nColorIndex := xColor[nPos]
         If hb_IsNumeric(nColorIndex)
            nColorIndex := Int(nColorIndex)
            If nColorIndex >= 0 .AND. nColorIndex <= nMaxColorIndex
               aColors[nPos] := nColorIndex
            EndIf
         EndIf
      Next
   EndIf

   Return aColors


METHOD TBrowse:setCursorPos()

   Local aCol
   Local nRow
   Local nCol

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   nRow := ::nRowPos
   nCol := ::nColPos

   If nRow >= 1 .AND. nRow <= ::rowCount .AND. ;
      nCol >= 1 .AND. nCol <= ::colCount .AND. ;
      (aCol := ::aColData[nCol])[_TBCI_COLPOS] != Nil

      ::n_Row := ::n_Top + ::nHeadHeight + IIf(::lHeadSep, 0, -1) + nRow
      ::n_Col := ::aColData[nCol][_TBCI_COLPOS] + ::aColData[nCol][_TBCI_CELLPOS]
      If aCol[_TBCI_SEPWIDTH] > 0
         Do While --nCol >= 1
            If ::aColData[nCol][_TBCI_COLPOS] != Nil
               ::n_Col += aCol[_TBCI_SEPWIDTH]
               Exit
            EndIf
         EndDo
      EndIf
      SetPos(::n_Row, ::n_Col)
      Return True
   EndIf

   Return False


METHOD TBrowse:setUnstable()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   /* CA-Cl*pper de-highlights the current cell */
   If ::lHiLited
      ::deHilite()
   EndIf

   ::lHitTop    := False
   ::lHitBottom := False
   ::lStable    := False

   Return Self


METHOD TBrowse:invalidate()

   ::setUnstable()
   ::lInvalid := True
   ::lFrames := True

   Return Self


METHOD TBrowse:refreshAll()

   ::setUnstable()

   Eval(::bSkipBlock, 1 - ::nBufferPos)
   ::nBufferPos := 1
   ::lFrames := True
   /* In CA-Cl*pper refreshAll() method does not discards
    * record buffer here but only set's flag that the record
    * buffer should be reloaded in stabilize method. [druzus]
    */
   ::lRefresh := True

   Return Self


METHOD TBrowse:refreshCurrent()

   ::setUnstable()

   If ::nRowPos >= 1 .AND. ::nRowPos <= ::rowCount
      ::aCellStatus[::nRowPos] := False
   EndIf

   Return Self


METHOD TBrowse:up()

   ::setUnstable()
   ::nMoveOffset--

   Return Self


METHOD TBrowse:down()

   ::setUnstable()
   ::nMoveOffset++

   Return Self


METHOD TBrowse:pageUp()

   ::setUnstable()
   ::nMoveOffset -= ::rowCount

   Return Self


METHOD TBrowse:pageDown()

   ::setUnstable()
   ::nMoveOffset += ::rowCount

   Return Self


METHOD TBrowse:left()

   ::setUnstable()
   Do While True
      ::nColPos--
      If ::nColPos < 1 .OR. ::nColPos > ::colCount .OR. ::aColData[::nColPos][_TBCI_CELLWIDTH] != 0
         Exit
      EndIf
   EndDo

   Return Self


METHOD TBrowse:right()

   ::setUnstable()
   Do While True
      ::nColPos++
      If ::nColPos < 1 .OR. ::nColPos > ::colCount .OR. ::aColData[::nColPos][_TBCI_CELLWIDTH] != 0
         Exit
      EndIf
   EndDo

   Return Self


METHOD TBrowse:home()

   ::setUnstable()
   ::nColPos := IIf(::nLeftVisible < ::nRightVisible, ::nLeftVisible, ::nRightVisible)
   Return Self


METHOD TBrowse:end()

   ::setUnstable()
   ::nColPos := ::nRightVisible

   Return Self


METHOD TBrowse:panLeft()

   Local nNewPos

   ::setUnstable()
   nNewPos := _PREVCOLUMN(::aColData, Min(::colCount, ::nLeftVisible - 1))

   If nNewPos != 0 .AND. nNewPos != ::nLeftVisible
      /* It's replicated CA-Cl*pper behavior */
      ::nRightVisible := 0
      ::nLeftVisible := nNewPos
   EndIf

   Return Self


METHOD TBrowse:panRight()

   Local nNewPos

   ::setUnstable()
   nNewPos := _NEXTCOLUMN(::aColData, Max(1, ::nRightVisible + 1))

   If nNewPos != 0 .AND. nNewPos != ::nRightVisible
      /* It's replicated CA-Cl*pper behavior */
      ::nLeftVisible := 0
      ::nRightVisible := nNewPos
   EndIf

   Return Self


METHOD TBrowse:panHome()

   ::setUnstable()
   ::nColPos := _NEXTCOLUMN(::aColData, 1)

   Return Self


METHOD TBrowse:panEnd()

   ::setUnstable()
   ::nColPos := _PREVCOLUMN(::aColData, ::colCount)

   Return Self


METHOD TBrowse:goTop()

   ::setUnstable()

   Eval(::bGoTopBlock)
   /* In CA-Cl*pper goTop() method does not discards
    * record buffer here but only set's flag that the record
    * buffer should be reloaded in stabilize method. [druzus]
    */
   ::lRefresh := True
   ::nRowPos := 1
   ::nBufferPos := 1
   ::nMoveOffset := 0
   Eval(::bSkipBlock, 0)

   Return Self


METHOD TBrowse:goBottom()

   Local nMoved

   ::setUnstable()

   Eval(::bGoBottomBlock)
   nMoved := _SKIP_RESULT(Eval(::bSkipBlock, -(::rowCount - 1)))
   /* In CA-Cl*pper goBottom() method does not discards
    * record buffer here but only set's flag that the record
    * buffer should be reloaded in stabilize method. [druzus]
    */
   ::lRefresh := True
   ::nRowPos := 1
   ::nBufferPos := 1
   ::nMoveOffset := -nMoved
   Eval(::bSkipBlock, 0)

   Return Self


METHOD TBrowse:configure(nMode)

   /* method configure() does not touch the screen contents or
    * cursor position. In CA-Cl*pper it only sets flag indicating
    * that some internal data should be recalculated before
    * accessing [druzus]
    */

   If !hb_IsNumeric(nMode) .OR. nMode == 0 .OR. nMode > _TBR_CONF_ALL
      nMode := _TBR_CONF_ALL
   EndIf
   ::nConfigure := hb_bitOr(::nConfigure, nMode)

   Return Self


METHOD TBrowse:doConfigure()

   Local oCol
   Local aCol
   Local aVal
   Local nWidth
   Local nHeight
   Local nColCount
   Local nRowCount
   Local xValue
   Local cType
   Local cColSep
   Local cHeadSep
   Local cHeading
   Local nHeadHeight
   Local cFootSep
   Local cFooting
   Local nFootHeight
   Local lHeadSep
   Local lFootSep

   /* TODO: I do not know yet the exact flags behavior (::nConfigure)
    *       and internal conditions so I'll reconfigure all elements.
    *       [druzus]
    */

   ::nConfigure := 0

   /* update color table */
   ::aColors := _DECODECOLORS(::cColorSpec)

   /* update column data */
   nHeadHeight := nFootHeight := 0
   lHeadSep := lFootSep := False
   nColCount := Len(::columns)
   ASize(::aColData, nColCount)
   For Each oCol, aCol In ::columns, ::aColData
      /* CA-Cl*pper always evaluates column block even if column is
       * hidden by setting :width to 0. [druzus]
       */
      xValue := Eval(oCol:block)
      cType  := ValType(xValue)
      nWidth := IIf(cType $ "CMNDTL", Len(Transform(xValue, IIf(hb_IsString(oCol:picture), oCol:picture, Nil))), 0)
      cColSep := oCol:colSep
      If cColSep == Nil
         cColSep := ::cColSep
      EndIf
      cHeadSep := hb_defaultValue(oCol:headSep, "")
      If cHeadSep == ""
         cHeadSep := hb_defaultValue(::cHeadSep, "")
      EndIf
      cFootSep := hb_defaultValue(oCol:footSep, "")
      If cFootSep == ""
         cFootSep := hb_defaultValue(::cFootSep, "")
      EndIf
      aCol := Array(_TBCI_SIZE)
      aCol[_TBCI_COLOBJECT  ] := oCol
      aCol[_TBCI_COLWIDTH   ] := nWidth
      aCol[_TBCI_COLPOS     ] := Nil
      aCol[_TBCI_CELLWIDTH  ] := nWidth
      aCol[_TBCI_CELLPOS    ] := 0
      aCol[_TBCI_COLSEP     ] := cColSep
      aCol[_TBCI_SEPWIDTH   ] := Len(cColSep)
      aCol[_TBCI_HEADSEP    ] := cHeadSep
      aCol[_TBCI_FOOTSEP    ] := cFootSep
      aCol[_TBCI_DEFCOLOR   ] := _COLDEFCOLORS(oCol:defColor, Len(::aColors))
      aCol[_TBCI_FROZENSPACE] := 0
      aCol[_TBCI_LASTSPACE  ] := 0
      If Len(cHeadSep) > 0
         lHeadSep := True
      EndIf
      If Len(cFootSep) > 0
         lFootSep := True
      EndIf
      cHeading := oCol:heading
      If _DECODE_FH(@cHeading, @nHeight, @nWidth)
         aCol[_TBCI_COLWIDTH] := Max(aCol[_TBCI_COLWIDTH], nWidth)
         If nHeight > nHeadHeight
            nHeadHeight := nHeight
         EndIf
      EndIf
      aCol[_TBCI_HEADING] := cHeading
      cFooting := oCol:footing
      If _DECODE_FH(@cFooting, @nHeight, @nWidth)
         aCol[_TBCI_COLWIDTH] := Max(aCol[_TBCI_COLWIDTH], nWidth)
         If nHeight > nFootHeight
            nFootHeight := nHeight
         EndIf
      EndIf
      aCol[_TBCI_FOOTING] := cFooting
      nWidth := oCol:width
      If nWidth != Nil
         If nWidth > 0
            aCol[_TBCI_COLWIDTH] := nWidth
            If nWidth < aCol[_TBCI_CELLWIDTH] .OR. cType == "C"
               aCol[_TBCI_CELLWIDTH] := nWidth
            EndIf
         Else
            aCol[_TBCI_CELLWIDTH] := 0
         EndIf
      EndIf
      If aCol[_TBCI_CELLWIDTH] > 0
         If aCol[_TBCI_COLWIDTH] > aCol[_TBCI_CELLWIDTH]
            If cType == "N"
               aCol[_TBCI_CELLPOS] := aCol[_TBCI_COLWIDTH] - aCol[_TBCI_CELLWIDTH]
            ElseIf cType == "L"
               aCol[_TBCI_CELLPOS] := Int((aCol[_TBCI_COLWIDTH] - aCol[_TBCI_CELLWIDTH]) / 2)
            EndIf
         EndIf
#ifdef HB_CLP_STRICT
         /* This is bug in CA-Cl*pper TBrowse. It causes that column
          * is not well centered when picture increase the field size
          * it also has other bad side effects in Clipper. :hiLite()
          * method does not check for the cell size and shows the whole
          * formatted string starting from the middle of column. When
          * string is long enough it causes buffer overflow and other
          * TBrowse data becomes corrupted. I do not want to replicate
          * it. [druzus]
          */
         If cType == "L"
            aCol[_TBCI_CELLPOS] := Int(aCol[_TBCI_COLWIDTH] / 2)
         EndIf
#endif
      EndIf
   Next

   nHeight := Max(_TBR_COORD(::n_Bottom) - _TBR_COORD(::n_Top), 0)
   If lHeadSep .AND. nHeight > 0
      --nHeight
   Else
      lHeadSep := False
   EndIf
   If lFootSep .AND. nHeight > 0
      --nHeight
   Else
      lFootSep := False
   EndIf
   If nHeadHeight >= nHeight
      nHeadHeight := nHeight
      nHeight := 0
   Else
      nHeight -= nHeadHeight
   EndIf
   If nFootHeight >= nHeight
      nFootHeight := nHeight
      nHeight := 0
   EndIf
   ::lHeadSep := lHeadSep
   ::nHeadHeight := nHeadHeight
   ::nFootHeight := nFootHeight
   ::lFootSep := lFootSep

   /* update headings to maximum size and missing head/foot separators */
   For Each aCol In ::aColData
      aCol[_TBCI_HEADING] := Replicate(_TBR_CHR_LINEDELIMITER, nHeadHeight - hb_tokenCount(aCol[_TBCI_HEADING], _TBR_CHR_LINEDELIMITER)) + aCol[_TBCI_HEADING]
      If lHeadSep .AND. aCol[_TBCI_HEADSEP] == ""
         aCol[_TBCI_HEADSEP] := " "
      EndIf
      If lFootSep .AND. aCol[_TBCI_FOOTSEP] == ""
         aCol[_TBCI_FOOTSEP] := " "
      EndIf
   Next

   nRowCount := ::rowCount
   If nRowCount == 0
      _GENLIMITRTE()
   EndIf

   /* create new record buffer */
   ASize(::aCellStatus, nRowCount)
   ASize(::aDispStatus, nRowCount)
   ASize(::aCellValues, nRowCount)
   ASize(::aCellColors, nRowCount)
   AFill(::aCellStatus, False)
   AFill(::aDispStatus, True)
   For Each aVal, aCol In ::aCellValues, ::aCellColors
      If aVal == Nil
         aVal := Array(nColCount)
      Else
         ASize(aVal, nColCount)
      EndIf
      If aCol == Nil
         aCol := Array(nColCount)
      Else
         ASize(aCol, nColCount)
      EndIf
   Next

   ::lStable := False
   ::lFrames := True

   /* Clipper does not set refreshAll flag in Configure */
   /* ::lRefresh := True */

   ::nLastRow := nRowCount
   ::nLastScroll := 0

   /* CA-Cl*pper update visible columns here but without
    * colPos repositioning. [druzus]
    */
   _SETVISIBLE(::aColData, _TBR_COORD(::n_Right) - _TBR_COORD(::n_Left) + 1, @::nFrozen, @::nLeftVisible, @::nRightVisible)

   ::nLastPos := 0

   If ::nRowPos > nRowCount
      ::nRowPos := nRowCount
   ElseIf ::nRowPos < 1
      ::nRowPos := 1
   EndIf

   ::nBufferPos := ::nRowPos

   Return Self


Static Procedure _GENLIMITRTE()

   Local oError := ErrorNew()

   oError:severity    := ES_ERROR
   oError:genCode     := EG_LIMIT
   oError:subSystem   := "TBROWSE"
   oError:subCode     := 0
   oError:description := hb_langErrMsg(EG_LIMIT)
   oError:canRetry    := False
   oError:canDefault  := False
   oError:fileName    := ""
   oError:osCode      := 0

   Eval(ErrorBlock(), oError)
   __errInHandler()

   Return


/* helper function to take headings and footing data */
Static Function _DECODE_FH(cName, nHeight, nWidth)

   Local i

   nHeight := nWidth := 0
   If hb_IsString(cName)

      If Len(cName) > 0
         /* When last character of heading/footing is ';' then CA-Cl*pper
          * does not calculate it as separator
          */
         If Right(cName, 1) == _TBR_CHR_LINEDELIMITER
            cName := hb_StrShrink(cName)
         EndIf
         nHeight := hb_tokenCount(cName, _TBR_CHR_LINEDELIMITER)
         For i := 1 To nHeight
            nWidth := Max(nWidth, Len(hb_tokenGet(cName, i, _TBR_CHR_LINEDELIMITER)))
         Next
      EndIf

   Else
      /* CA-Cl*per bug, it accepts non character values though cannot
       * display them properly
       */
      /* nHeight := 1 */
      cName := ""
   EndIf

   Return nHeight != 0


Static Function _MAXFREEZE(nColumns, aColData, nWidth)

   Local aCol
   Local lFirst
   Local nCol
   Local nColWidth
   Local nTot

   If nColumns > Len(aColData) .OR. nColumns < 1
      Return 0
   EndIf

   nTot := nWidth
   lFirst := True
   For nCol := 1 To nColumns
      aCol := aColData[nCol]
      If aCol[_TBCI_CELLWIDTH] > 0
         nColWidth := aCol[_TBCI_COLWIDTH]
         If lFirst
            lFirst := False
         Else
            nColWidth += aCol[_TBCI_SEPWIDTH]
         EndIf
         If (nWidth -= nColWidth) < 0
            Exit
         EndIf
      EndIf
   Next

   /* CA-Cl*pper allows to freeze all columns only when they
    * are fully visible, otherwise it reserves at least one
    * character for 1st unfrozen column [druzus]
    */
   If nWidth > 0 .OR. nWidth == 0 .AND. _NEXTCOLUMN(aColData, nColumns + 1) == 0

      Return nColumns
   EndIf

   nWidth := nTot

   Return 0


Static Function _NEXTCOLUMN(aColData, nCol)

   Local aCol

   Do While nCol <= Len(aColData)
      aCol := aColData[nCol]
      If aCol[_TBCI_CELLWIDTH] > 0
         Return nCol
      EndIf
      ++nCol
   EndDo

   Return 0


Static Function _PREVCOLUMN(aColData, nCol)

   Local aCol

   Do While nCol >= 1
      aCol := aColData[nCol]
      If aCol[_TBCI_CELLWIDTH] > 0
         Return nCol
      EndIf
      --nCol
   EndDo

   Return 0


Static Function _SETCOLUMNS(nFrom, nTo, nStep, aColData, nFirst, nWidth, lFirst)

   Local aCol
   Local nCol
   Local nColWidth
   Local nLast := 0

   If nWidth > 0
      For nCol := nFrom To nTo Step nStep
         aCol := aColData[nCol]
         If aCol[_TBCI_CELLWIDTH] > 0
            If nFirst == 0 .OR. nCol == nFirst
               nColWidth := aCol[_TBCI_COLWIDTH]
            ElseIf nCol < nFirst
               nColWidth := aCol[_TBCI_COLWIDTH] + aColData[nFirst][_TBCI_SEPWIDTH]
            Else
               nColWidth := aCol[_TBCI_COLWIDTH] + aCol[_TBCI_SEPWIDTH]
            EndIf
            If nWidth >= nColWidth
               nLast := nCol
               nWidth -= nColWidth
               lFirst := False
               If nFirst == 0 .OR. nCol < nFirst
                  nFirst := nCol
               EndIf
            Else
               If lFirst
                  nLast := nCol
                  nWidth := 0
                  lFirst := False
               EndIf
               Exit
            EndIf
         EndIf
      Next
   EndIf

   Return IIf(nLast == 0, nFrom - nStep, nLast)


Static Procedure _SETVISIBLE(aColData, nWidth, nFrozen, nLeft, nRight)

   Local nPos
   Local nFirst
   Local lLeft
   Local lRight
   Local lFirst
   Local nColCount := Len(aColData)

   /* Check if frozen columns are still valid, if not reset it to 0
    * It also calculates the size left for unfrozen columns [druzus]
    */
   nFrozen := _MAXFREEZE(nFrozen, aColData, @nWidth)

   /* CA-Cl*pper checks here only for columns number and does not check
    * if at least one column is visible (oCol:width > 0) and if not then
    * wrongly calculates visible columns and some internal indexes.
    * Using linkers like EXOSPACE with memory protection it causes
    * application crash with GPF. [druzus]
    */
   If nColCount == 0 .OR. _NEXTCOLUMN(aColData, 1) == 0
      nLeft := nRight := 0
   Else
      /* This algorithms keeps CA-Cl*pper precedence in visible column
       * updating. It's also important for proper working panLeft and
       * panRight methods which use leftVisible and rightVisible values
       * for horizontal scrolling just like in CA-Cl*pper. [druzus]
       */
      If nWidth >= 1
         lRight := nRight > nFrozen .AND. nRight <= nColCount .AND. aColData[nRight][_TBCI_CELLWIDTH] > 0
         lLeft  := nLeft > nFrozen .AND. nLeft <= nColCount .AND. aColData[nLeft][_TBCI_CELLWIDTH] > 0
         If !lLeft
            If lRight
               If (nLeft := _PREVCOLUMN(aColData, nRight)) < nFrozen
                  nLeft := nRight
               EndIf
            Else
               nPos := _NEXTCOLUMN(aColData, Max(nLeft + 1, nFrozen + 1))
               If nPos == 0
                  nPos := _PREVCOLUMN(aColData, Min(nColCount, nLeft - 1))
               EndIf
               If nPos > nFrozen
                  nLeft := nPos
                  lLeft := True
               EndIf
            EndIf
         EndIf
         lFirst := True
         nFirst := _PREVCOLUMN(aColData, nFrozen)
      Else
         lLeft := lRight := False
      EndIf
      If lLeft
         nRight := _SETCOLUMNS(nLeft, nColCount, 1, aColData, @nFirst, @nWidth, @lFirst)
         nLeft := _SETCOLUMNS(nLeft - 1, nFrozen + 1, -1, aColData, @nFirst, @nWidth, @lFirst)
      ElseIf lRight
         nLeft := _SETCOLUMNS(nRight, nFrozen + 1, -1, aColData, @nFirst, @nWidth, @lFirst)
         nRight := _SETCOLUMNS(nRight + 1, nColCount, 1, aColData, @nFirst, @nWidth, @lFirst)
      Else
         nLeft := nFrozen + 1
         nRight := nFrozen
      EndIf
   EndIf

   Return


/* set visible columns */
METHOD TBrowse:setVisible()

   Local nCol
   Local nLeft
   Local nFrozen
   Local nLast
   Local nColumns
   Local nWidth
   Local nColPos
   Local lFirst
   Local lFrames
   Local aCol

   nColPos := ::nColPos
   If nColPos < 1 .OR. nColPos > ::colCount .OR. ::nLastPos != nColPos .OR. ;
      ::lFrames .OR. ::nLeftVisible == 0 .OR. ::nRightVisible == 0 .OR. ;
      ::aColData[nColPos][_TBCI_COLPOS] == Nil

      lFrames := False
      nWidth := _TBR_COORD(::n_Right) - _TBR_COORD(::n_Left) + 1
      nColumns := Len(::aColData)

      If nColPos > nColumns
         ::nColPos := nColumns
         ::nLeftVisible := nColumns
         ::nRightVisible := nColumns
      ElseIf ::nColPos < 1
         ::nColPos := 1
         ::nLeftVisible := 1
         ::nRightVisible := 1
      ElseIf nColPos != ::nLastPos
         If nColPos > ::nRightVisible
            ::nRightVisible := ::nColPos
            ::nLeftVisible := 0
         ElseIf nColPos < ::nLeftVisible
            ::nLeftVisible := ::nColPos
            ::nRightVisible := 0
         EndIf
      ElseIf ::nColPos <= ::nFrozen .AND. ::nLeftVisible == 0
         nCol := _NEXTCOLUMN(::aColData, ::nFrozen + 1)
         ::nColPos := IIf(nCol == 0, nColumns, nCol)
      EndIf

      _SETVISIBLE(::aColData, @nWidth, @::nFrozen, @::nLeftVisible, @::nRightVisible)

      If ::nColPos > ::nRightVisible
         ::nColPos := ::nRightVisible
      ElseIf ::nColPos > ::nFrozen .AND. ::nColPos < ::nLeftVisible
         ::nColPos := ::nLeftVisible
      EndIf

#if 0
      /* Always try to locate visible column.
       * CA-Cl*pper does not have such condition. [druzus]
       */
      If ::nColPos >= 1 .AND. ::aColData[::nColPos][_TBCI_CELLWIDTH] <= 0
         nCol := _PREVCOLUMN(::aColData, ::nColPos - 1)
         ::nColPos := IIf(nCol == 0, _NEXTCOLUMN(::aColData, ::nColPos + 1), nCol)
      EndIf
#endif

      /* update column size and positions on the screen */
      nLeft := _TBR_COORD(::n_Left)
      lFirst := True
      For nCol := 1 To ::nRightVisible
         aCol := ::aColData[nCol]
         If aCol[_TBCI_CELLWIDTH] > 0 .AND. (nCol <= ::nFrozen .OR. nCol >= ::nLeftVisible)

            nFrozen := IIf(nCol == ::nLeftVisible, Int(nWidth / 2), 0)
            nColPos := nLeft += nFrozen
            nLeft += aCol[_TBCI_COLWIDTH]
            If lFirst
               lFirst := False
            Else
               nLeft += aCol[_TBCI_SEPWIDTH]
            EndIf
            nLast := IIf(nCol == ::nRightVisible, _TBR_COORD(::n_Right) - nLeft + 1, 0)

            If aCol[_TBCI_COLPOS] != nColPos .OR. aCol[_TBCI_FROZENSPACE] != nFrozen .OR. aCol[_TBCI_LASTSPACE] != nLast

               lFrames := True
               aCol[_TBCI_COLPOS     ] := nColPos
               aCol[_TBCI_FROZENSPACE] := nFrozen
               aCol[_TBCI_LASTSPACE  ] := nLast
            EndIf
         Else
            If aCol[_TBCI_COLPOS] != Nil
               lFrames := True
            EndIf
            aCol[_TBCI_COLPOS] := Nil
         EndIf
      Next
      For nCol := ::nRightVisible + 1 To nColumns
         aCol := ::aColData[nCol]
         If aCol[_TBCI_COLPOS] != Nil
            lFrames := True
         EndIf
         aCol[_TBCI_COLPOS] := Nil
      Next

      ::nLastPos := ::nColPos

      If lFrames
         ::lFrames := True
      EndIf

   EndIf

   Return Self


METHOD TBrowse:hiLite()

   Local cValue
   Local cColor

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   DispBegin()

   If ::setCursorPos()
      If (cValue := ::cellValue(::nRowPos, ::nColPos)) != Nil
         cColor := ::colorValue(::cellColor(::nRowPos, ::nColPos)[_TBC_CLR_SELECTED])
         If ::n_Col + Len(cValue) > _TBR_COORD(::n_Right)
            cValue := Left(cValue, _TBR_COORD(::n_Right) - ::n_Col + 1)
         EndIf
         hb_DispOutAt(::n_Row, ::n_Col, cValue, cColor)
         SetPos(::n_Row, ::n_Col)
         ::lHiLited := True
      EndIf
   EndIf

   DispEnd()

   Return Self


METHOD TBrowse:deHilite()

   Local cValue
   Local cColor

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   DispBegin()

   If ::setCursorPos()
      If (cValue := ::cellValue(::nRowPos, ::nColPos)) != Nil
         cColor := ::colorValue(::cellColor(::nRowPos, ::nColPos)[_TBC_CLR_STANDARD])
         If ::n_Col + Len(cValue) > _TBR_COORD(::n_Right)
            cValue := Left(cValue, _TBR_COORD(::n_Right) - ::n_Col + 1)
         EndIf
         hb_DispOutAt(::n_Row, ::n_Col, cValue, cColor)
         SetPos(::n_Row, ::n_Col)
      EndIf
   EndIf
   ::lHiLited := False

   DispEnd()

   Return Self


/* Returns the display width of a particular column */
METHOD TBrowse:colWidth(nColumn)

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   If hb_IsNumeric(nColumn) .AND. nColumn >= 1 .AND. nColumn <= ::colCount
      Return ::aColData[nColumn][_TBCI_COLWIDTH]
   EndIf

   Return 0


/* get number of frozen columns */
METHOD TBrowse:getFrozen()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   Return ::nFrozen


/* set number of columns to freeze */
METHOD TBrowse:freeze(nColumns)

   Local nCols

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   If hb_IsNumeric(nColumns)

      nCols := Int(nColumns)
      If _MAXFREEZE(nCols, ::aColData, _TBR_COORD(::n_Right) - _TBR_COORD(::n_Left) + 1) == nCols

         ::nFrozen := nCols
         ::lFrames := True
         ::nLastPos := 0
         /* CA-Cl*pper update visible columns here but without
          * colPos repositioning. [druzus]
          */
         _SETVISIBLE(::aColData, _TBR_COORD(::n_Right) - _TBR_COORD(::n_Left) + 1, @::nFrozen, @::nLeftVisible, @::nRightVisible)
      EndIf
      /* NOTE: CA-Cl*pper compatible behaviour. [vszakats] */
      Return nCols
   EndIf

   Return ::nFrozen


/* get/set string value with color table for the TBrowse display */
METHOD TBrowse:colorSpec(cColorSpec)

   If cColorSpec != Nil
      ::cColorSpec := __eInstVar53(Self, "COLORSPEC", cColorSpec, "C", 1001)
      ::configure(_TBR_CONF_COLORS)
   EndIf

   Return ::cColorSpec


METHOD TBrowse:colCount()
   Return Len(::columns)


METHOD TBrowse:rowCount()

   Local nRows

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   nRows := _TBR_COORD(::n_Bottom) - _TBR_COORD(::n_Top) + 1 - ;
            ::nHeadHeight - IIf(::lHeadSep, 1, 0) - ;
            ::nFootHeight - IIf(::lFootSep, 1, 0)

   Return IIf(nRows > 0, nRows, 0)


/* NOTE: CA-Cl*pper has a bug where negative nRowPos value will be translated
         to 16-bit unsigned int, so the behaviour will be different in this case.
         [vszakats] */
METHOD TBrowse:setRowPos(nRowPos)

   Local nRow
   Local nRowCount := ::rowCount    /* executes doConfigure internally */

   If hb_IsNumeric(nRowPos)
      nRow := Int(nRowPos)
      ::nRowPos := IIf(nRow > nRowCount, nRowCount, IIf(nRow < 1, 1, nRow))
      Return nRow
   Else
      ::nRowPos := Min(nRowCount, 1)
      Return 0
   EndIf

   Return ::nRowPos


METHOD TBrowse:getRowPos()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   Return ::nRowPos


/* NOTE: CA-Cl*pper has a bug where negative nRowPos value will be translated
         to 16-bit unsigned int, so the behaviour will be different in this case.
         [vszakats] */
METHOD TBrowse:setColPos(nColPos)

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   If hb_IsNumeric(nColPos)
      ::nColPos := nColPos
   Else
      ::nColPos := 0
   EndIf

   Return ::nColPos


METHOD TBrowse:getColPos()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   Return ::nColPos


METHOD TBrowse:getTopFlag()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   Return ::lHitTop


METHOD TBrowse:setTopFlag(lTop)

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   If !hb_IsLogical(lTop)
      Return True
   EndIf

   ::lHitTop := lTop

   Return lTop


METHOD TBrowse:getBottomFlag()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   Return ::lHitBottom


METHOD TBrowse:setBottomFlag(lBottom)

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   If !hb_IsLogical(lBottom)
      Return True
   EndIf

   ::lHitBottom := lBottom

   Return lBottom


METHOD TBrowse:getAutoLite()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   Return ::lAutoLite


METHOD TBrowse:setAutoLite(lAutoLite)

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   If !hb_IsLogical(lAutoLite)
      Return True
   EndIf

   ::lAutoLite := lAutoLite

   Return lAutoLite


METHOD TBrowse:getStableFlag()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   Return ::lStable


METHOD TBrowse:setStableFlag(lStable)

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   If !hb_IsLogical(lStable)
      Return True
   EndIf

   ::lStable := lStable

   Return lStable


METHOD TBrowse:leftVisible()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   Return ::nLeftVisible


METHOD TBrowse:rightVisible()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   Return ::nRightVisible


/* Adds a TBColumn object to the TBrowse object */
METHOD TBrowse:addColumn(oCol)

   /* NOTE: CA-Cl*pper doesn't check the parameters. */

   AAdd(::columns, oCol)
   ::configure(_TBR_CONF_COLUMNS)

   Return Self


/* Delete a column object from a browse */
METHOD TBrowse:delColumn(nColumn)

   Local oCol

   /* NOTE: CA-Cl*pper doesn't check the parameters. */
#ifndef HB_CLP_STRICT
   If nColumn >= 1 .AND. nColumn <= ::colCount
#endif
      oCol := ::columns[nColumn]
      hb_ADel(::columns, nColumn, True)
      ::configure(_TBR_CONF_COLUMNS)
#ifndef HB_CLP_STRICT
   EndIf
#endif

   Return oCol


/* Insert a column object in a browse */
METHOD TBrowse:insColumn(nColumn, oCol)

   /* NOTE: CA-Cl*pper doesn't check the parameters. */
#ifndef HB_CLP_STRICT
   If nColumn >= 1 .AND. nColumn <= ::colCount + 1
#endif
      hb_AIns(::columns, nColumn, oCol, True)
      ::configure(_TBR_CONF_COLUMNS)
#ifndef HB_CLP_STRICT
   EndIf
#endif

   Return oCol


/* Replaces one TBColumn object with another */
METHOD TBrowse:setColumn(nColumn, oCol)

   Local oPrevCol

   If nColumn != Nil .AND. oCol != Nil

      nColumn := __eInstVar53(Self, "COLUMN", nColumn, "N", 1001)
      oCol := __eInstVar53(Self, "COLUMN", oCol, "O", 1001)

      /* NOTE: CA-Cl*pper doesn't check nColumn range (and type in C5.3 - I didn't implement this behaviour),
               but crashes instead. */

#ifndef HB_CLP_STRICT
      If nColumn >= 1 .AND. nColumn <= ::colCount
#endif
         oPrevCol := ::columns[nColumn]
         ::columns[nColumn] := oCol
         ::configure(_TBR_CONF_COLUMNS)
#ifndef HB_CLP_STRICT
      EndIf
#endif
   EndIf

   /* NOTE: CA-Cl*pper 5.2 NG says this will return the previously set
            column, but it's returning Self instead. In C5.3 this bug
            was fixed and it works as expected (except when wrong
            parameter is passed, when it returns Nil). [vszakats] */
#ifdef HB_CLP_STRICT
   Return Self
#else
   Return oPrevCol
#endif


/* Gets a specific TBColumn object */
METHOD TBrowse:getColumn(nColumn)
#ifdef HB_CLP_STRICT
   Return ::columns[nColumn]
#else
   Return IIf(nColumn >= 1 .AND. nColumn <= ::colCount, ::columns[nColumn], Nil)
#endif


METHOD TBrowse:footSep(cFootSep)

   If cFootSep != Nil
      ::cFootSep := __eInstVar53(Self, "FOOTSEP", cFootSep, "C", 1001)
   EndIf

   Return ::cFootSep


METHOD TBrowse:colSep(cColSep)

   If cColSep != Nil
      ::cColSep := __eInstVar53(Self, "COLSEP", cColSep, "C", 1001)
   EndIf

   Return ::cColSep


METHOD TBrowse:headSep(cHeadSep)

   If cHeadSep != Nil
      ::cHeadSep := __eInstVar53(Self, "HEADSEP", cHeadSep, "C", 1001)
   EndIf

   Return ::cHeadSep


METHOD TBrowse:skipBlock(bSkipBlock)

   If bSkipBlock != Nil
      ::bSkipBlock := __eInstVar53(Self, "SKIPBLOCK", bSkipBlock, "B", 1001)
   EndIf

   Return ::bSkipBlock


METHOD TBrowse:goTopBlock(bBlock)

   If bBlock != Nil
      ::bGoTopBlock := __eInstVar53(Self, "GOTOPBLOCK", bBlock, "B", 1001)
   EndIf

   Return ::bGoTopBlock


METHOD TBrowse:goBottomBlock(bBlock)

   If bBlock != Nil
      /* NOTE: In CA-Cl*pper the string is: "GOBOTTOMBL" */
      ::bGoBottomBlock := __eInstVar53(Self, "GOBOTTOMBLOCK", bBlock, "B", 1001)
   EndIf

   Return ::bGoBottomBlock


METHOD TBrowse:nTop(nTop)

   If nTop != Nil
#ifdef HB_COMPAT_C53
      ::n_Top := __eInstVar53(Self, "NTOP", nTop, "N", 1001)
      If !Empty(::cBorder)
         ::n_Top++
      EndIf
#else
      ::n_Top := __eInstVar53(Self, "NTOP", nTop, "N", 1001, {|o, x|HB_SYMBOL_UNUSED(o), x >= 0})
#endif
      ::configure(_TBR_CONF_COLUMNS)
   EndIf

#ifdef HB_COMPAT_C53
   If !Empty(::cBorder)
      Return ::n_Top - 1
   EndIf
#endif

   Return ::n_Top


METHOD TBrowse:nLeft(nLeft)

   If nLeft != Nil
#ifdef HB_COMPAT_C53
      ::n_Left := __eInstVar53(Self, "NLEFT", nLeft, "N", 1001)
      If !Empty(::cBorder)
         ::n_Left++
      EndIf
#else
      ::n_Left := __eInstVar53(Self, "NLEFT", nLeft, "N", 1001, {|o, x|HB_SYMBOL_UNUSED(o), x >= 0})
#endif
      ::configure(_TBR_CONF_COLUMNS)
   EndIf

#ifdef HB_COMPAT_C53
   If !Empty(::cBorder)
      Return ::n_Left - 1
   EndIf
#endif

   Return ::n_Left


METHOD TBrowse:nBottom(nBottom)

   If nBottom != Nil
      ::n_Bottom := __eInstVar53(Self, "NBOTTOM", nBottom, "N", 1001, {|o, x|x >= o:nTop})
#ifdef HB_COMPAT_C53
      If !Empty(::cBorder)
         ::n_Bottom--
      EndIf
#endif
      ::configure(_TBR_CONF_COLUMNS)
   EndIf

#ifdef HB_COMPAT_C53
   If !Empty(::cBorder)
      Return ::n_Bottom + 1
   EndIf
#endif

   Return ::n_Bottom


METHOD TBrowse:nRight(nRight)

   If nRight != Nil
      ::n_Right := __eInstVar53(Self, "NRIGHT", nRight, "N", 1001, {|o, x|x >= o:nLeft})
#ifdef HB_COMPAT_C53
      If !Empty(::cBorder)
         ::n_Right--
      EndIf
#endif
      ::configure(_TBR_CONF_COLUMNS)
   EndIf

#ifdef HB_COMPAT_C53
   If !Empty(::cBorder)
      Return ::n_Right + 1
   EndIf
#endif

   Return ::n_Right

#ifdef HB_COMPAT_C53
METHOD TBrowse:nRow()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   Return ::n_Row


METHOD TBrowse:nCol()

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   Return ::n_Col


METHOD TBrowse:hitTest(mRow, mCol)

   Local nTop
   Local nLeft
   Local nBottom
   Local nRight
   Local nRet
   Local nCol
   Local lFirst
   Local aCol

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

#ifdef HB_BRW_STATICMOUSE
   /* This is not CA-Cl*pper compatible, in Clipper ::mRowPos and ::mColPos
    * is calculated dynamically by call to MCol() and MRow()
    */
   ::mRowPos := ::mColPos := 0
#endif

   If !hb_IsNumeric(mRow) .OR. !hb_IsNumeric(mCol) .OR. ;
      mRow < (nTop    := _TBR_COORD(::n_Top)) .OR. ;
      mRow > (nBottom := _TBR_COORD(::n_Bottom)) .OR. ;
      mCol < (nLeft   := _TBR_COORD(::n_Left)) .OR. ;
      mCol > (nRight  := _TBR_COORD(::n_Right))
      Return HTNOWHERE
   EndIf

   nRet := HTNOWHERE

   If !Empty(::cBorder)
      If mRow == nTop - 1
         If mCol == nLeft - 1
            nRet := HTTOPLEFT
         ElseIf mCol == nRight + 1
            nRet := HTTOPRIGHT
         Else
            nRet := HTTOP
         EndIf
      ElseIf mRow == nBottom + 1
         If mCol == nLeft - 1
            nRet := HTBOTTOMLEFT
         ElseIf mCol == nRight + 1
            nRet := HTBOTTOMRIGHT
         Else
            nRet := HTBOTTOM
         EndIf
      ElseIf mCol == nLeft - 1
         nRet := HTLEFT
      ElseIf mCol == nRight + 1
         nRet := HTRIGHT
      EndIf
   EndIf

   If nRet == HTNOWHERE
      If mRow < nTop + ::nHeadHeight
         nRet := HTHEADING
      ElseIf ::lHeadSep .AND. mRow == nTop + ::nHeadHeight
         nRet := HTHEADSEP
      ElseIf ::lFootSep .AND. mRow == nBottom - ::nFootHeight
         nRet := HTFOOTSEP
      ElseIf mRow > nBottom - ::nFootHeight
         nRet := HTFOOTING
      Else
         nRet := HTCELL
#ifdef HB_BRW_STATICMOUSE
         ::mRowPos := mRow - nTop - ::nHeadHeight - IIf(::lHeadSep, 1, 0)
#endif
         lFirst := True
         nCol := 1
         Do While nCol <= ::nRightVisible
            aCol := ::aColData[nCol]
            If aCol[_TBCI_COLPOS] != Nil
               If lFirst
                  lFirst := False
               Else
                  /* NOTE: CA-Cl*pper has bug here, it takes the size of
                   *       next column separator instead of the current one
                   */
                  If (nLeft += aCol[_TBCI_SEPWIDTH]) > mCol
                     nRet := HTCOLSEP
                     Exit
                  EndIf
               EndIf
#ifdef HB_BRW_STATICMOUSE
               ::mColPos := nCol
#endif
               If (nLeft += aCol[_TBCI_COLWIDTH] + aCol[_TBCI_FROZENSPACE] + aCol[_TBCI_LASTSPACE]) > mCol
                  Exit
               EndIf
            EndIf
            If nCol == ::nFrozen .AND. nCol < ::nLeftVisible
               nCol := ::nLeftVisible
            Else
               nCol++
            EndIf
         EndDo
      EndIf
   EndIf

   Return nRet


#ifndef HB_BRW_STATICMOUSE
Static Procedure _mBrwPos(oBrw, mRow, mCol)

   Local nTop
   Local nLeft
   Local nBottom
   Local nPos
   Local nCol
   Local aCol

   mRow := MRow()
   mCol := MCol()

   If mRow >= (nTop    := _TBR_COORD(oBrw:n_Top)) .AND. ;
      mRow <= (nBottom := _TBR_COORD(oBrw:n_Bottom)) .AND. ;
      mCol >= (nLeft   := _TBR_COORD(oBrw:n_Left)) .AND. ;
      mCol <= (           _TBR_COORD(oBrw:n_Right))

      If mRow < nTop + oBrw:nHeadHeight + IIf(oBrw:lHeadSep, 1, 0) .OR. mRow > nBottom - oBrw:nFootHeight - IIf(oBrw:lFootSep, 1, 0)
         mRow := 0
      Else
         mRow -= nTop + oBrw:nHeadHeight - IIf(oBrw:lHeadSep, 0, 1)
      EndIf

      nPos := 0
      nCol := 1
      Do While nCol <= oBrw:nRightVisible
         aCol := oBrw:aColData[nCol]
         If aCol[_TBCI_COLPOS] != Nil
            If nPos != 0
               If (nLeft += aCol[_TBCI_SEPWIDTH]) > mCol
                  Exit
               EndIf
            EndIf
            nPos := nCol
            If (nLeft += aCol[_TBCI_COLWIDTH] + aCol[_TBCI_FROZENSPACE] + aCol[_TBCI_LASTSPACE]) > mCol
               Exit
            EndIf
         EndIf
         If nCol == oBrw:nFrozen .AND. nCol < oBrw:nLeftVisible
            nCol := oBrw:nLeftVisible
         Else
            nCol++
         EndIf
      EndDo
      mCol := nPos
      If nPos == 0
         mRow := 0
      EndIf
   Else
      mRow := mCol := 0
   EndIf

   Return


METHOD TBrowse:mRowPos()

   Local mRow
   Local mCol

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   _mBrwPos(Self, @mRow, @mCol)

   Return mRow


METHOD TBrowse:mColPos()

   Local mRow
   Local mCol

   If ::nConfigure != 0
      ::doConfigure()
   EndIf

   _mBrwPos(Self, @mRow, @mCol)

   Return mCol
#endif


METHOD TBrowse:border(cBorder)

   If cBorder != Nil

      cBorder := __eInstVar53(Self, "BORDER", cBorder, "C", 1001)

      If Len(cBorder) == 0 .OR. Len(cBorder) == 8

         If Empty(::cBorder) .AND. !Empty(cBorder)
            ::n_Top++
            ::n_Left++
            ::n_Bottom--
            ::n_Right--
            ::configure(_TBR_CONF_COLUMNS)
         ElseIf !Empty(::cBorder) .AND. Empty(cBorder)
            ::n_Top--
            ::n_Left--
            ::n_Bottom++
            ::n_Right++
            ::configure(_TBR_CONF_COLUMNS)
         EndIf

         ::cBorder := cBorder
      EndIf
   EndIf

   Return ::cBorder


METHOD TBrowse:message(cMessage)

   If cMessage != Nil
      ::cMessage := __eInstVar53(Self, "MESSAGE", cMessage, "C", 1001)
   EndIf

   Return ::cMessage


METHOD TBrowse:applyKey(nKey)

   Local bBlock := ::SetKey(nKey)

   If bBlock == Nil
      bBlock := ::SetKey(0)

      If bBlock == Nil
         Return TBR_EXCEPTION
      EndIf
   EndIf

   Return Eval(bBlock, Self, nKey)


METHOD TBrowse:setKey(nKey, bBlock)

   Local bReturn
   Local nPos

   /* NOTE: Assigned codeblock receives two parameters:
            {|oTBrowse, nKey|<action>} */

   If ::keys == Nil
      ::keys := { ;
         {K_DOWN       , {|o|o:Down()    , TBR_CONTINUE}}, ;
         {K_END        , {|o|o:End()     , TBR_CONTINUE}}, ;
         {K_CTRL_PGDN  , {|o|o:GoBottom(), TBR_CONTINUE}}, ;
         {K_CTRL_PGUP  , {|o|o:GoTop()   , TBR_CONTINUE}}, ;
         {K_HOME       , {|o|o:Home()    , TBR_CONTINUE}}, ;
         {K_LEFT       , {|o|o:Left()    , TBR_CONTINUE}}, ;
         {K_PGDN       , {|o|o:PageDown(), TBR_CONTINUE}}, ;
         {K_PGUP       , {|o|o:PageUp()  , TBR_CONTINUE}}, ;
         {K_CTRL_END   , {|o|o:PanEnd()  , TBR_CONTINUE}}, ;
         {K_CTRL_HOME  , {|o|o:PanHome() , TBR_CONTINUE}}, ;
         {K_CTRL_LEFT  , {|o|o:PanLeft() , TBR_CONTINUE}}, ;
         {K_CTRL_RIGHT , {|o|o:PanRight(), TBR_CONTINUE}}, ;
         {K_RIGHT      , {|o|o:Right()   , TBR_CONTINUE}}, ;
         {K_UP         , {|o|o:Up()      , TBR_CONTINUE}}, ;
         {K_ESC        , {| |              TBR_EXIT    }}, ;
         {K_LBUTTONDOWN, {|o|TBMouse(o, MRow(), MCol())}}}

      #ifndef HB_CLP_STRICT
         AAdd(::keys, {K_MWFORWARD  , {|o|o:Up()  , TBR_CONTINUE}})
         AAdd(::keys, {K_MWBACKWARD , {|o|o:Down(), TBR_CONTINUE}})
      #endif
   EndIf

   If (nPos := AScan(::keys, {|x|x[_TBC_SETKEY_KEY] == nKey})) == 0
      If hb_IsEvalItem(bBlock)
         AAdd(::keys, {nKey, bBlock})
      EndIf
      bReturn := bBlock
   ElseIf hb_IsEvalItem(bBlock)
      ::keys[nPos][_TBC_SETKEY_BLOCK] := bBlock
      bReturn := bBlock
   ElseIf PCount() == 1
      bReturn := ::keys[nPos][_TBC_SETKEY_BLOCK]
   Else
      bReturn := ::keys[nPos][_TBC_SETKEY_BLOCK]
      If PCount() == 2 .AND. bBlock == Nil .AND. nKey != 0
         hb_ADel(::keys, nPos, True)
      EndIf
   EndIf

   Return bReturn


METHOD TBrowse:setStyle(nStyle, lNewValue)

   /* NOTE: CA-Cl*pper 5.3 will initialize this var on the first
            :setStyle() method call. [vszakats] */

   hb_default(@::styles, {False, False, False, False, False, Nil})

   /* NOTE: CA-Cl*pper 5.3 does no checks on the value of nStyle, so in case
            it is zero or non-numeric, a regular RTE will happen. [vszakats] */

   If nStyle > Len(::styles) .AND. nStyle <= 4096 /* some reasonable limit for maximum number of styles */
      ASize(::styles, nStyle)
   EndIf

   If hb_IsLogical(lNewValue)
      ::styles[nStyle] := lNewValue
   EndIf

   Return ::styles[nStyle]


Function TBMouse(oBrw, nMRow, nMCol)

   Local n

   If oBrw:hitTest(nMRow, nMCol) == HTCELL

      Do Case
      Case (n := oBrw:mRowPos - oBrw:rowPos) < 0
         Do While ++n <= 0
            oBrw:up()
         EndDo
      Case n > 0
         Do While --n >= 0
            oBrw:down()
         EndDo
      EndCase

      Do Case
      Case (n := oBrw:mColPos - oBrw:colPos) < 0
         Do While ++n <= 0
            oBrw:left()
         EndDo
      Case n > 0
         Do While --n >= 0
            oBrw:right()
         EndDo
      EndCase

      Return TBR_CONTINUE
   EndIf

   Return TBR_EXCEPTION
#endif
