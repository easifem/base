! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Settings, formats and boxes of the display modules
!
! This module helps `DisplayValue_Method` and the modules for each type,
! such as `DisplayInt32_Method` and `DisplayReal64_Method`.
! Its public names are for those modules, not for user programs.
!
! The module started as a copy of `DISPMODULE_UTIL` by Kristjan Jonasson.
! The original is part of DISPMODULE 1.03, which is Algorithm 892 in ACM
! TOMS.
! EASIFEM renamed its procedures, and added colors, cuts and cards.

MODULE DisplayBoxUtility
USE DisplayCardUtility, ONLY: CARD_BORDER
USE DisplayCardUtility, ONLY: CARD_COLNUM
USE DisplayCardUtility, ONLY: CARD_ROWNUM
USE DisplayCardUtility, ONLY: CARD_RULE
USE DisplayCardUtility, ONLY: CARD_ZEBRA
USE DisplayCardUtility, ONLY: CARD_ZEBRA_BG
USE DisplayCardUtility, ONLY: UTF8_BL
USE DisplayCardUtility, ONLY: UTF8_BR
USE DisplayCardUtility, ONLY: UTF8_DASH
USE DisplayCardUtility, ONLY: UTF8_DDOTS
USE DisplayCardUtility, ONLY: UTF8_ELLIPSIS
USE DisplayCardUtility, ONLY: UTF8_HLINE
USE DisplayCardUtility, ONLY: UTF8_TL
USE DisplayCardUtility, ONLY: UTF8_TR
USE DisplayCardUtility, ONLY: UTF8_VDOTS
USE DisplayCardUtility, ONLY: UTF8_VLINE
USE DisplayCardUtility, ONLY: GetCardCap
USE DisplayCardUtility, ONLY: IsCardShape
USE DisplayCardUtility, ONLY: GetTextWidth
USE DisplayColorUtility, ONLY: DISPCOLOR_CELL_PLAIN
USE DisplayColorUtility, ONLY: DISPCOLOR_ELLIPSIS
USE DisplayColorUtility, ONLY: DISPCOLOR_INFO
USE DisplayColorUtility, ONLY: DISPCOLOR_RULE
USE DisplayColorUtility, ONLY: DISPCOLOR_TITLE
USE DisplayColorUtility, ONLY: ApplyColorStyle
USE DisplayColorUtility, ONLY: GetEntryStyle
USE DisplayColorUtility, ONLY: GetEntryKind
USE DisplayColorUtility, ONLY: IsColorEnabled
USE DisplayColorUtility, ONLY: IsColorMode
USE DisplayColorUtility, ONLY: DisplayColorStyle_
USE DisplayOutputUtility, ONLY: DEFAULT_UNIT
USE DisplayOutputUtility, ONLY: WriteNewLine
USE DisplayOutputUtility, ONLY: WriteString
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

PRIVATE

PUBLIC :: DisplaySettings_, defset, factory_settings, tosset0, tosfac, &
          errormsg, ToStringSettings_
PUBLIC :: LastNonBlank, UpperString, ReadFormat, ReplaceFormatWidth, &
          TrimReal, GetBoxSettings, PrepareBox, CopyToBox, &
          BoxList_, BoxNode_
PUBLIC :: CopySepToBox, FinishBox, JoinComplexStrings, DisplayErrorMsg, &
          JoinStrings, FindRealEditDesc
PUBLIC :: CheckDisplaySettings, CheckToStringSettings, ReplaceZeroNaNInf, &
          BoxSettings_, TrimScalarReal
PUBLIC :: SetNextStyle, SetNextCut, SetNextCard
PUBLIC :: IsItemWaiting
PUBLIC :: GetScaleWidth

!----------------------------------------------------------------------------
!                                                           DisplaySettings_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Settings of `DisplayValue`
!
! The variable `defset` holds the settings in use.
! See `SetDisplayProfile` to change them.

TYPE DisplaySettings_
  CHARACTER(6) :: advance = 'YES'
  !! `YES`, `NO` or `DOUBLE`; `NO` puts the next item on the right
  CHARACTER(9) :: matsep = '   '
  !! separator between items on the same line
  CHARACTER(3) :: orient = 'COL'
  !! orientation of vectors: `ROW` or `COL`
  CHARACTER(9) :: sep = '  '
  !! separator between the columns of a matrix
  CHARACTER(22) :: style = 'LEFT'
  !! style of the title; the length holds combined styles such as
  !! `xUNDERLINE & NUMBER`
  CHARACTER(4) :: trim = 'AUTO'
  !! trimming of blanks: `YES`, `NO` or `AUTO`
  CHARACTER(9) :: zeroas = ''
  !! string that replaces zeros; empty to show them as numbers
  INTEGER(I4B) :: digmax = 6
  !! number of significant digits, from 1 to 89
  INTEGER(I4B) :: matseplen = 3
  !! number of characters of `matsep` in use
  INTEGER(I4B) :: seplen = 2
  !! number of characters of `sep` in use
  INTEGER(I4B) :: unit = DEFAULT_UNIT
  !! unit number of the output
  INTEGER(I4B) :: zaslen = 0
  !! number of characters of `zeroas` in use
  CHARACTER(6) :: color = 'NEVER'
  !! ANSI colors: `AUTO`, `ALWAYS` or `NEVER`
  CHARACTER(5) :: layout = 'PLAIN'
  !! `CARD` or `PLAIN`; cards appear only where colors are on
  CHARACTER(6) :: shape = 'AUTO'
  !! ends of the parts of a card: `AUTO`, `ROUND` or `SQUARE`
END TYPE DisplaySettings_

!----------------------------------------------------------------------------
!                                                          ToStringSettings_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Settings of `ToString`
!
! The variable `tosset0` holds the settings in use.
! See `SetToStringSettings` to change them.

TYPE ToStringSettings_
  CHARACTER(10) :: ifmt = 'I0'
  !! format of integers
  CHARACTER(16) :: rfmt = '1PG12.5'
  !! format of reals; `SP,1P,G20.11E3` is about the longest one
  CHARACTER(9) :: sep = ', '
  !! separator between the entries of a vector
  INTEGER(I4B) :: seplen = 2
  !! number of characters of `sep` in use
  CHARACTER(3) :: trimb = 'YES'
  !! if `YES`, blanks on the left are removed
  CHARACTER(4) :: trimz = 'G'
  !! trimming of zeros: `NONE`, `ALL`, or `G` for `G` editing only
END TYPE ToStringSettings_

!----------------------------------------------------------------------------
!                                                               BoxSettings_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Settings of one item
!
! `GetBoxSettings` creates these settings for each call of `DisplayValue`.

TYPE BoxSettings_
  CHARACTER(22) :: ed
  !! edit descriptor of the entries
  CHARACTER(9) :: sep
  !! separator between the columns
  CHARACTER(9) :: tsty
  !! style of the title: `LEFT`, `PAD` or `UNDERLINE`
  CHARACTER(9) :: zas
  !! string that replaces zeros
  CHARACTER(1) :: tch
  !! line character of the title
  INTEGER(I4B) :: lun
  !! unit number of the output
  INTEGER(I4B) :: dmx
  !! number of significant digits
  INTEGER(I4B) :: w
  !! width of the format; negative if it has none
  INTEGER(I4B) :: d
  !! number of decimals of the format
  INTEGER(I4B) :: lsep
  !! number of characters of `sep` in use
  INTEGER(I4B) :: lzas
  !! number of characters of `zas` in use
  INTEGER(I4B) :: m1
  !! number of the first row
  INTEGER(I4B) :: n1
  !! number of the first column
  INTEGER(I4B) :: adv
  !! 0 to stay on the line, 1 to advance, 2 to add an empty line
  LOGICAL(LGT) :: trm
  !! true if the columns are trimmed
  LOGICAL(LGT) :: number
  !! true if rows and columns are numbered
  LOGICAL(LGT) :: vec
  !! true if the item is a vector
  LOGICAL(LGT) :: row
  !! true if the vector is written as one row
  LOGICAL(LGT) :: gedit
  !! true for `G` editing
END TYPE BoxSettings_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE(DisplaySettings_) :: defset
!$OMP THREADPRIVATE(defset)
!! Current default settings for DisplayValue
TYPE(DisplaySettings_) :: factory_settings
!$OMP THREADPRIVATE(factory_settings)
!! Original (factory) settings for DisplayValue
TYPE(ToStringSettings_), SAVE :: tosset0
!$OMP THREADPRIVATE(tosset0)
!! Current settings for ToString
TYPE(ToStringSettings_) :: tosfac
!$OMP THREADPRIVATE(tosfac)
!! Factory settings for ToString

CHARACTER(*), PARAMETER :: errormsg = 'Illegal format'
!! Text shown instead of a value with an illegal format

!----------------------------------------------------------------------------
!                                                                   BoxSpan_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: A colored part of one row of a box

TYPE BoxSpan_
  INTEGER(I4B) :: row = 0
  !! box row
  INTEGER(I4B) :: c1 = 0
  !! first box column
  INTEGER(I4B) :: c2 = 0
  !! last box column
  TYPE(DisplayColorStyle_) :: st
  !! color style
END TYPE BoxSpan_

!----------------------------------------------------------------------------
!                                                                   BoxNode_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: A box with the characters of one displayed item
!
! The boxes of a unit form a linked list. See [[BoxList_]].

TYPE BoxNode_
  CHARACTER, POINTER :: box(:, :)
  !! characters of the box, indexed as (column, row)
  TYPE(BoxSpan_), ALLOCATABLE :: spans(:)
  !! colored parts of the box; the array grows by doubling
  INTEGER(I4B) :: nspan = 0
  !! number of `spans` in use
  TYPE(BoxNode_), POINTER :: nextbox => NULL()
  !! next box of the same unit
END TYPE BoxNode_

!----------------------------------------------------------------------------
!                                                                   BoxList_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: The boxes that wait on one unit
!
! Each unit with waiting items has one list of boxes.

TYPE BoxList_
  INTEGER(I4B) :: unit = 1
  !! unit number of the output
  TYPE(BoxNode_), POINTER :: firstbox => NULL()
  !! first box of the unit
  TYPE(BoxNode_), POINTER :: lastbox => NULL()
  !! last box of the unit
  TYPE(BoxList_), POINTER :: nextboxlist => NULL()
  !! list of the next unit
END TYPE BoxList_

! Each thread has its own copy of the variables below, so threads do not
! share their boxes.

TYPE(BoxList_), POINTER :: firstboxlist => NULL()
!! first list of boxes

TYPE(DisplayColorStyle_) :: nextboxstyle
!! style of the whole next box, set by `SetNextStyle`
LOGICAL(LGT) :: nextboxstyled = .FALSE.
!! true if `nextboxstyle` is set

INTEGER(I4B) :: cutrow = 0
!! matrix row before the cut of the next box, set by `SetNextCut`
INTEGER(I4B) :: cutcol = 0
!! matrix column before the cut of the next box
INTEGER(I4B), ALLOCATABLE :: cutrlab(:)
!! row numbers of the next box, for the style `NUMBER`
INTEGER(I4B), ALLOCATABLE :: cutclab(:)
!! column numbers of the next box, for the style `NUMBER`
INTEGER(I4B) :: titleinfo = 0
!! number of characters at the end of the next title in the info style

LOGICAL(LGT) :: cardon = .FALSE.
!! true if the next box is a card, set by `SetNextCard`
LOGICAL(LGT) :: cardround = .FALSE.
!! true if the bands of the card have round ends
CHARACTER(:), ALLOCATABLE :: cardhead
!! header line of the card
CHARACTER(:), ALLOCATABLE :: cardfoot
!! line of chips of the card; it can be empty

! Layout of the matrix in the last box made by `PrepareBox`

INTEGER(I4B) :: layrow1 = 0
!! box row of the first row of the matrix
INTEGER(I4B) :: laym = 0
!! number of rows of the matrix
INTEGER(I4B) :: layn = 0
!! number of columns of the matrix
INTEGER(I4B) :: layrowins = 0
!! box row of the dots of a cut; 0 for no cut
INTEGER(I4B), ALLOCATABLE :: laycs(:)
!! first box column of each column of the matrix
INTEGER(I4B), ALLOCATABLE :: layce(:)
!! last box column of each column of the matrix
!$OMP THREADPRIVATE(firstboxlist)
!$OMP THREADPRIVATE(nextboxstyle, nextboxstyled, cutrow, cutcol)
!$OMP THREADPRIVATE(cutrlab, cutclab, titleinfo)
!$OMP THREADPRIVATE(layrow1, laym, layn, layrowins, laycs, layce)
!$OMP THREADPRIVATE(cardon, cardround, cardhead, cardfoot)

CONTAINS

!----------------------------------------------------------------------------
!                                                       CheckDisplaySettings
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Checks the display settings in `defset`
!
! Reports each illegal value and replaces it by its default.
!
! The fields `trim`, `color`, `layout` and `shape` are changed to upper case.
!
! See also: [[CheckToStringSettings]]

SUBROUTINE CheckDisplaySettings()
  CHARACTER(9) :: tsty
  CHARACTER :: tch
  LOGICAL(LGT) :: number, ok, dmxerr, orierr, styerr, adverr
  LOGICAL(LGT) :: trmerr, colerr, layerr, shperr
  CHARACTER(6), PARAMETER :: ADVOK(3) = ['NO    ', 'YES   ', 'DOUBLE']
  CHARACTER(4), PARAMETER :: TRMOK(3) = ['YES ', 'NO  ', 'AUTO']
  TYPE(DisplaySettings_) :: ds

  ds = defset
  CALL GetStyles(ds%style, tsty, tch, number, ok)

  styerr = .NOT. ok
  dmxerr = (ds%digmax .LT. 1) .OR. (ds%digmax .GT. 89)
  orierr = ALL(ds%orient .NE. ['ROW', 'COL'])
  adverr = ALL(ds%advance .NE. ADVOK)
  trmerr = ALL(UpperString(ds%trim) .NE. TRMOK)
  colerr = .NOT. IsColorMode(UpperString(ds%color))

  IF (dmxerr) defset%digmax = 6
  IF (orierr) defset%orient = 'COL'
  IF (styerr) defset%style = 'LEFT'
  IF (adverr) defset%advance = 'YES'
  IF (trmerr) defset%trim = 'AUTO'
  IF (.NOT. trmerr) defset%trim = UpperString(ds%trim)

  IF (trmerr) THEN
    CALL DisplayErrorMsg( &
      'SetDisplaySettings: error, illegal trim: ' &
      //TRIM(ds%trim)//', set to "AUTO"')
  END IF

  IF (colerr) defset%color = 'NEVER'
  IF (.NOT. colerr) defset%color = UpperString(ds%color)

  IF (colerr) THEN
    CALL DisplayErrorMsg( &
      'SetDisplaySettings: error, illegal color: ' &
      //TRIM(ds%color)//', set to "NEVER"')
  END IF

  layerr = (UpperString(ds%layout) .NE. 'CARD') &
           .AND. (UpperString(ds%layout) .NE. 'PLAIN')

  shperr = .NOT. IsCardShape(UpperString(ds%shape))
  defset%layout = UpperString(ds%layout)
  defset%shape = UpperString(ds%shape)

  IF (layerr) defset%layout = 'PLAIN'
  IF (shperr) defset%shape = 'AUTO'

  IF (layerr) THEN
    CALL DisplayErrorMsg( &
      'SetDisplaySettings: error, illegal layout: ' &
      //TRIM(ds%layout)//', set to "PLAIN"')
  END IF

  IF (shperr) THEN
    CALL DisplayErrorMsg( &
      'SetDisplaySettings: error, illegal shape: ' &
      //TRIM(ds%shape)//', set to "AUTO"')
  END IF

  IF (dmxerr) THEN
    CALL DisplayErrorMsg('SetDisplaySettings: error, illegal digmax '// &
                         '(must be 1-89), set to 6')
  END IF

  IF (orierr) THEN
    CALL DisplayErrorMsg('SetDisplaySettings: error, illegal orient: '// &
                         TRIM(ds%orient)//', set to "COL"')
  END IF

  IF (styerr) THEN
    CALL DisplayErrorMsg('SetDisplaySettings: error, illegal style: '// &
                         TRIM(ds%style)//', set to "LEFT"')
  END IF

  IF (adverr) THEN
    CALL DisplayErrorMsg('SetDisplaySettings: error, illegal advance: '// &
                         TRIM(ds%advance)//', set to "YES"')
  END IF
END SUBROUTINE CheckDisplaySettings

!----------------------------------------------------------------------------
!                                                                 NumberRows
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns true if the rows of the box are numbered
!
! Rows are numbered if the style has `NUMBER`. A vector written as one row
! gets no row numbers.
!
! Returns:
!   nbr : LOGICAL(LGT) - true if the rows have numbers
!
! See also: [[NumberCols]]

FUNCTION NumberRows(SE) RESULT(nbr)
  TYPE(BoxSettings_), INTENT(IN) :: SE
  !! settings of the item
  LOGICAL(LGT) :: nbr
  !! true if the rows have numbers

  nbr = .FALSE.
  IF (.NOT. SE%number) RETURN
  IF (SE%vec .AND. SE%row) RETURN
  nbr = .TRUE.
END FUNCTION NumberRows

!----------------------------------------------------------------------------
!                                                                 NumberCols
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns true if the columns of the box are numbered
!
! Columns are numbered if the style has `NUMBER`. A vector written as one
! column gets no column numbers.
!
! Returns:
!   nbr : LOGICAL(LGT) - true if the columns have numbers
!
! See also: [[NumberRows]]

FUNCTION NumberCols(SE) RESULT(nbr)
  TYPE(BoxSettings_), INTENT(IN) :: SE
  !! settings of the item
  LOGICAL(LGT) :: nbr
  !! true if the columns have numbers

  nbr = .FALSE.
  IF (.NOT. SE%number) RETURN
  IF (SE%vec .AND. .NOT. SE%row) RETURN
  nbr = .TRUE.
END FUNCTION NumberCols

!----------------------------------------------------------------------------
!                                                                 PrepareBox
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Creates the box of a matrix
!
! Creates a box that has room for a matrix and its title.
!
! If the style has `NUMBER`, it writes the row and column numbers into the
! box. The caller then copies the columns of the matrix, and calls `FinishBox`
! to add the title.
!
! It also records where the matrix lies in the box. `FinishBox` needs this
! layout for cuts and colors.
!
! See also: [[CopyToBox]], [[CopySepToBox]], [[FinishBox]]

SUBROUTINE PrepareBox(title, SE, m, n, wid, widp, lin1, wleft, boxp)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the matrix
  TYPE(BoxSettings_), INTENT(IN) :: SE
  !! settings of the item
  INTEGER(I4B), INTENT(IN) :: m
  !! number of rows of the matrix
  INTEGER(I4B), INTENT(IN) :: n
  !! number of columns of the matrix
  INTEGER(I4B), INTENT(INOUT) :: wid(:)
  !! widths of the columns of the matrix, `SIZE(wid) = n`
  INTEGER(I4B), INTENT(OUT) :: widp(:)
  !! widths of the columns of the box, `SIZE(widp) = n`; a column is at least
  !! as wide as its number
  INTEGER(I4B), INTENT(OUT) :: lin1
  !! box row of the first row of the matrix
  INTEGER(I4B), INTENT(OUT) :: wleft
  !! number of box columns to the left of the matrix
  CHARACTER, POINTER, INTENT(OUT) :: boxp(:, :)
  !! the new box, indexed as (column, row)

  !! Internal variables
  INTEGER(I4B) :: wt, wa
  ! Char count of title, idth of matrix in characters (wbox = lm + wa + rm)
  INTEGER(I4B) :: wbox, wrow
  ! Width of box in characters, width of row numbers in characters
  INTEGER(I4B) :: lm
  ! Left margin
  INTEGER(I4B) :: h, ws
  ! Height of box in characters, length of column separator
  INTEGER(I4B) :: m1, n1, i
  ! lower bounds (for numbering), index
  CHARACTER(RANGE(0_I4B) + 2) :: sn(2), row_nums(m), col_nums(n)
  CHARACTER(10) :: fmt

  ! ----------wbox---------    -----------wbox----------     -----wbox------
  ! ---lm---                   --wleft-                             --wt-
  ! ----wleft---                lm wrow    wa       rm       wrow    wa
  !    wt   wrow    wa         ----====-----------======     ----===========
  ! --------====-----------    THIS-IS-A-VERY-LONG-TITLE            TITLE
  !               1     2                1     2                   1     2
  ! MATRIX = 1   4.50  6.80         1   4.50  6.80            1   4.50  6.80
  !          2   6.88  9.22         2   6.88  9.22            2   6.88  9.22
  !          3  19.44  0.08         3  19.44  0.08            3  19.44  0.08
  !          ...                    ...                       ...
  !         10   6.18  4.22        10   6.18  4.22           10   6.18  4.22
  ! rm = 0                     wt = wbox               lm = rm = 0,
  !                                                    wleft = wrow

  m1 = SE%m1
  n1 = SE%n1
  ws = SE%lsep
  wt = LEN(title)
  wrow = 0
  widp = wid

  IF (SE%number) THEN
    fmt = '(SS,I0)'

    IF (NumberCols(SE)) THEN
      IF (HasCutLab(cutclab, n)) THEN
        WRITE (col_nums, fmt) cutclab + (n1 - 1)
      ELSE
        WRITE (col_nums, fmt) [(i, i=n1, n1 + n - 1)]
      END IF
      widp = MAX(wid, LEN_TRIM(col_nums))
    END IF

    IF (NumberRows(SE)) THEN

      IF (HasCutLab(cutrlab, m)) THEN
        WRITE (sn, fmt) MINVAL(cutrlab) + (m1 - 1), &
          MAXVAL(cutrlab) + (m1 - 1)
      ELSE
        WRITE (sn, fmt) m1, m1 + m - 1
      END IF

      wrow = MAXVAL(LEN_TRIM(sn)) + ws
      ! determine max width of row numbers
      CALL ReplaceFormatWidth(fmt, wrow - ws)
      ! to create e.g. 'I5' from 'I0'

      IF (HasCutLab(cutrlab, m)) THEN
        WRITE (row_nums, fmt) cutrlab + (m1 - 1)
      ELSE
        WRITE (row_nums, fmt) [(i, i=m1, m1 + m - 1)]
      END IF

    END IF
  END IF

  wa = MAX(0, n - 1) * ws + SUM(widp)

  SELECT CASE (UpperString(SE%tsty))
  CASE ('LEFT')
    lin1 = 1
    wbox = wt + wrow + wa
    h = MAX(1, m)
    lm = wt
  CASE ('PAD')
    lin1 = 2
    wbox = MAX(wt, wa + wrow)
    h = m + 1
    lm = MAX(0, (wt - wa - wrow) / 2)
  CASE ('UNDERLINE')
    lin1 = 3
    wbox = MAX(wt, wa + wrow)
    h = m + 2
    lm = MAX(0, (wt - wa - wrow) / 2)
  CASE DEFAULT
    ! should not happen
    lin1 = 1
    wbox = 0
    h = 0
    lm = 0
  END SELECT

  wleft = lm
  IF (NumberCols(SE)) h = h + 1

  CALL NewBox(SE%lun, h, wbox, boxp)

  IF (NumberCols(SE)) THEN
    CALL CopyColumnNumbersToBox(col_nums, wleft + wrow, wid, widp, &
                                ws, boxp, lin1)
  END IF

  IF (NumberRows(SE)) THEN
    CALL CopyToBox(row_nums, lin1, wrow - ws, wrow - ws, nblj=0, &
                   boxp=boxp, wleft=wleft)
    CALL CopySepToBox(SE%sep(1:SE%lsep), m, lin1, boxp, wleft)
  END IF

  ! Record the layout of the matrix for FinishBox
  laym = m
  layn = n
  layrow1 = lin1
  layrowins = 0

  IF (ALLOCATED(laycs)) THEN
    DEALLOCATE (laycs, layce)
  END IF

  ALLOCATE (laycs(n), layce(n))
  DO i = 1, n
    laycs(i) = wleft + SUM(widp(1:i - 1)) + (i - 1) * ws + 1
    layce(i) = laycs(i) + widp(i) - 1
  END DO
END SUBROUTINE PrepareBox

!----------------------------------------------------------------------------
!                                                                  CopyToBox
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Copies one column of strings into a box
!
! Writes the string `s(j)` into the box row `lin1 + j - 1`.
!
! The strings end at the right edge of the column. `wleft` moves to the last
! box column that it writes.
!
! See also: [[CopySepToBox]]

SUBROUTINE CopyToBox(s, lin1, widj, widpj, nblj, boxp, wleft)
  CHARACTER(*), INTENT(IN) :: s(:)
  !! strings to copy, one for each row
  INTEGER(I4B), INTENT(IN) :: lin1
  !! box row of the first string
  INTEGER(I4B), INTENT(IN) :: widj
  !! number of characters to copy from each string
  INTEGER(I4B), INTENT(IN) :: widpj
  !! width of the column in the box
  INTEGER(I4B), INTENT(IN) :: nblj
  !! number of blanks to skip on the left of each string
  CHARACTER, INTENT(INOUT) :: boxp(:, :)
  !! characters of the box, indexed as (column, row)
  INTEGER(I4B), INTENT(INOUT) :: wleft
  !! number of box columns already written

  INTEGER(I4B) :: i, j

  wleft = wleft + widpj - widj
  ! forall(i = 1:widj, j=1:size(s))
  !   boxp(wleft+i, j+lin1-1) = s(j)(i+nblj:i+nblj)
  DO CONCURRENT(i=1:widj, j=1:SIZE(s))
    boxp(wleft + i, j + lin1 - 1) = s(j) (i + nblj:i + nblj)
  END DO
  wleft = wleft + widj
END SUBROUTINE CopyToBox

!----------------------------------------------------------------------------
!                                                               CopySepToBox
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Copies the column separator into a box
!
! Writes `sep` into `m` rows of the box, from the row `lin1`. `wleft` moves
! past the separator.
!
! See also: [[CopyToBox]]

SUBROUTINE CopySepToBox(sep, m, lin1, boxp, wleft)
  CHARACTER(*), INTENT(IN) :: sep
  !! column separator
  INTEGER(I4B), INTENT(IN) :: m
  !! number of rows
  INTEGER(I4B), INTENT(IN) :: lin1
  !! box row of the first separator
  CHARACTER, INTENT(INOUT) :: boxp(:, :)
  !! characters of the box, indexed as (column, row)
  INTEGER(I4B), INTENT(INOUT) :: wleft
  !! number of box columns already written

  INTEGER(I4B) :: i, j
  ! forall(i = 1:len(sep), j=1:m) boxp(wleft+i, j+lin1-1) = sep(i:i)

  DO CONCURRENT(i=1:LEN(sep), j=1:m)
    boxp(wleft + i, j + lin1 - 1) = sep(i:i)
  END DO
  wleft = wleft + LEN(sep)
END SUBROUTINE CopySepToBox

!----------------------------------------------------------------------------
!                                                     CopyColumnNumbersToBox
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Copies the column numbers into a box
!
! Writes the column numbers above their columns, in the row `lin1`. `lin1`
! then moves to the next row.
!
! See also: [[PrepareBox]]

SUBROUTINE CopyColumnNumbersToBox(s, wleft, wid, widp, lsep, boxp, lin1)
  CHARACTER(*), INTENT(IN) :: s(:)
  !! column numbers as left adjusted strings, one for each column
  INTEGER(I4B), INTENT(IN) :: wleft
  !! number of box columns to the left of the first column
  INTEGER(I4B), INTENT(IN) :: wid(:)
  !! widths of the columns of the matrix
  INTEGER(I4B), INTENT(IN) :: widp(:)
  !! widths of the columns of the box
  INTEGER(I4B), INTENT(IN) :: lsep
  !! width of the column separator
  CHARACTER, INTENT(INOUT) :: boxp(:, :)
  !! characters of the box, indexed as (column, row)
  INTEGER(I4B), INTENT(INOUT) :: lin1
  !! box row of the numbers

  INTEGER(I4B) :: ls(SIZE(s)), rmargmax, k, i, lmargin, j
  !

  ls = LEN_TRIM(s)
  rmargmax = (MAX(0, MINVAL(wid) - MAXVAL(ls))) / 2
  ! locate according to narrowest column, widest number
  k = wleft
  DO i = 1, SIZE(wid)
    lmargin = MAX(0, widp(i) - ls(i) - rmargmax)
    k = k + lmargin
    DO CONCURRENT(j=1:ls(i))
      boxp(k + j, lin1) = s(i) (j:j)
    END DO
    k = k + widp(i) - lmargin + lsep
  END DO
  lin1 = lin1 + 1
END SUBROUTINE CopyColumnNumbersToBox

!----------------------------------------------------------------------------
!                                                                  FinishBox
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Finishes the box of a matrix
!
! Completes the box that `PrepareBox` created.
!
! 1. Cuts the matrix, if `SetNextCut` asked for it.
! 2. Writes the title.
! 3. Adds the colors, if they are on for the unit.
! 4. Writes the output, if the item advances.
!
! The output is a card if `SetNextCard` asked for one. Otherwise it is all
! boxes that wait on the unit, side by side.
!
! See also: [[PrepareBox]], [[SetNextCard]], [[SetNextCut]], [[SetNextStyle]]

SUBROUTINE FinishBox(title, SE, boxp)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the matrix
  TYPE(BoxSettings_), INTENT(IN) :: SE
  !! settings of the item
  CHARACTER, POINTER, INTENT(INOUT) :: boxp(:, :)
  !! the box to finish, indexed as (column, row); a cut replaces it by a new
  !! box

  ! Internal variables
  INTEGER(I4B) :: i, wt, w, wpadright, wpadleft
  ! index, width of title, width of box and spacing on either side of it
  INTEGER(I4B) :: lin1
  ! line to put left title
  INTEGER(I4B) :: colins, dcol
  ! a cut inserts dcol columns after box column colins
  LOGICAL(LGT) :: usecard
  ! write the box as a card

  colins = 0
  dcol = 0
  IF ((cutrow .GT. 0) .OR. (cutcol .GT. 0)) THEN
    CALL CutBox(SE, boxp, colins, dcol)
  END IF

  wt = LEN(title)
  w = SIZE(boxp, 1)

  IF (UpperString(SE%tsty) .EQ. 'LEFT') THEN
    lin1 = 1
    IF (NumberCols(SE)) lin1 = MIN(2, SIZE(boxp, 2))
    ! forall(i=1:wt) boxp(i,lin1) = title(i:i)
    DO CONCURRENT(i=1:wt)
      boxp(i, lin1) = title(i:i)
    END DO
  ELSE
    wpadright = (w - wt) / 2
    wpadleft = w - wpadright - wt
    ! forall(i=1:wt) boxp(wpadleft+i, 1) = title(i:i)
    DO CONCURRENT(i=1:wt)
      boxp(wpadleft + i, 1) = title(i:i)
    END DO
    IF (UpperString(SE%tsty) .EQ. 'PAD') THEN
      boxp(1:wpadleft, 1) = SE%tch
      boxp(w - wpadright + 1:w, 1) = SE%tch
    ELSE
      ! tsty is 'UNDERLINE'
      boxp(:, 2) = SE%tch
    END IF
  END IF

  IF (IsColorEnabled(defset%color, SE%lun)) THEN

    IF (nextboxstyled) THEN

      DO i = 1, SIZE(boxp, 2)
        CALL AddSpan(SE%lun, i, 1, w, nextboxstyle)
      END DO

    ELSE IF (wt .GT. 0) THEN

      IF (UpperString(SE%tsty) .EQ. 'LEFT') THEN

        CALL TitleSpans(SE%lun, lin1, 1, wt)

      ELSE IF (UpperString(SE%tsty) .EQ. 'PAD') THEN

        CALL AddSpan(SE%lun, 1, 1, wpadleft, DISPCOLOR_RULE)
        CALL TitleSpans(SE%lun, 1, wpadleft + 1, wt)
        CALL AddSpan(SE%lun, 1, w - wpadright + 1, w, &
                     DISPCOLOR_RULE)

      ELSE

        CALL TitleSpans(SE%lun, 1, wpadleft + 1, wt)
        CALL AddSpan(SE%lun, 2, 1, w, DISPCOLOR_RULE)

      END IF

    END IF

    IF (.NOT. nextboxstyled) THEN
      CALL ColoredCuts(SE%lun, colins, dcol)
      IF (IsNumericEd(SE%ed)) CALL ColoredCells(SE, boxp)
    END IF

  END IF

  usecard = CardReady(SE)
  IF (usecard) THEN
    CALL WriteCard(SE, boxp, colins, dcol)
  END IF

  CALL ResetNext

  IF (usecard) THEN
    CALL ClearBoxList(SE%lun)
  ELSE IF (SE%adv .GE. 1) THEN
    CALL DisplayBoxList(SE%lun, defset%matsep(1:defset%matseplen))
  END IF

  IF (SE%adv .GE. 2) CALL DisplayNewLine(SE%lun)
END SUBROUTINE FinishBox

!----------------------------------------------------------------------------
!                                                           FindRealEditDesc
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Finds the edit descriptor of a real matrix
!
! Selects `F` editing if the exponents fit in `dmx` digits. Otherwise it
! selects `ES` editing.
!
! See also: [[ReadFormat]]

SUBROUTINE FindRealEditDesc(exp, expm, dmx, edesc, flen, ndec, posit)
  INTEGER(I4B), INTENT(INOUT) :: exp
  !! largest exponent of the entries; raised to `expm` if it is smaller
  INTEGER(I4B), INTENT(IN) :: expm
  !! smallest exponent of the entries
  INTEGER(I4B), INTENT(IN) :: dmx
  !! number of significant digits
  CHARACTER(14), INTENT(OUT) :: edesc
  !! edit descriptor, such as `(SS,F08.3)`
  INTEGER(I4B), INTENT(OUT) :: flen
  !! width of the field
  INTEGER(I4B), INTENT(OUT) :: ndec
  !! number of decimals
  LOGICAL(LGT), INTENT(IN) :: posit
  !! true if no entry is negative

  INTEGER(I4B) :: neg, nxp

  exp = MAX(exp, expm)
  neg = 1
  IF (exp .LT. dmx .AND. exp .GE. -1) THEN
    IF (posit .OR. exp .GT. MAX(0, expm)) neg = 0
    edesc = '(SS,Fxx.yy)'
    ndec = MAX(0, dmx - exp - 1)
    flen = neg + 2 + ndec + MAX(0, exp)
    ! -X.YYYYY (2 covers X and .)
    WRITE (edesc(6:10), '(SS,I2,".",I2)') flen, ndec
  ELSE
    IF (posit) neg = 0
    IF (ABS(exp) .GT. 999) THEN
      nxp = 4
    ELSE IF (ABS(exp) .GT. 99) THEN
      nxp = 3
    ELSE IF (ABS(exp) .GT. 9) THEN
      nxp = 2
    ELSE
      nxp = 1
    END IF
    flen = neg + 3 + dmx + nxp
    edesc = '(SS,ESxx.yyEz)'
    WRITE (edesc(7:13), '(SS,I2,".",I2,"E",I1)') flen, dmx - 1, nxp
    ndec = dmx - 1
  END IF
END SUBROUTINE FindRealEditDesc

!----------------------------------------------------------------------------
!                                                                 ReadFormat
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Reads the width and the decimals of a format
!
! Reads `w` and `d` from a format such as `F8.2` or `I5`.
!
! Blanks in `fmt` have no effect. A format without decimals gives `d = 0`. An
! illegal format gives `w = -1`.
!
! See also: [[ReplaceFormatWidth]]

PURE SUBROUTINE ReadFormat(fmt, fmt1, w, d, gedit)
  CHARACTER(*), INTENT(IN) :: fmt
  !! format to read, such as `F8.2`
  CHARACTER(*), INTENT(OUT) :: fmt1
  !! the format without blanks, such as `(SS,F8.2)`
  INTEGER(I4B), INTENT(OUT) :: w
  !! width of the field; -1 if `fmt` is illegal
  INTEGER(I4B), INTENT(OUT) :: d
  !! number of decimals
  LOGICAL(LGT), INTENT(OUT) :: gedit
  !! true for `G` editing

  CHARACTER :: ch
  INTEGER(I4B) :: k0, k1, k2, k3, k4

  CALL RemoveFormatBlanks(fmt, fmt1)
  w = -1
  d = 0
  gedit = .FALSE.
  k1 = VERIFY(fmt1(2:), '0123456789') + 1
  IF (k1 .EQ. 0) RETURN
  ! only digits

  k2 = VERIFY(fmt1(k1:), 'ABDEFGILNOPSZabdefgilnopsz,') + k1 - 1
  ! , for "1P,G12.3"
  IF (k2 .LE. k1) RETURN
  ! no letter or only letters

  ch = UpperString(fmt1(k2 - 1:k2 - 1))
  IF (ch .EQ. ',') THEN
    ! deal with SS,1PG13.5
    k0 = k2
    k1 = VERIFY(fmt1(k0:), '0123456789') + k0 - 1
    IF (k1 .EQ. 0) RETURN
    k2 = VERIFY(fmt1(k1:), 'ABDEFGILNOPSZabdefgilnopsz,') + k1 - 1
    IF (k2 .LE. k1) RETURN
    ch = UpperString(fmt1(k2 - 1:k2 - 1))
  END IF

  gedit = ch .EQ. 'G' .OR. ch .EQ. 'g'
  k3 = VERIFY(fmt1(k2:), '0123456789') + k2 - 1
  IF (k3 .EQ. k2) RETURN
  ! no digits

  READ (fmt1(k2:k3 - 1), *) w
  IF (k3 .GT. LEN(fmt1)) RETURN
  IF (fmt1(k3:k3) .NE. '.') RETURN
  ! not . after w

  k4 = VERIFY(fmt1(k3 + 1:), '0123456789') + k3
  IF (k4 .EQ. k3 + 1) RETURN
  ! no digits
  READ (fmt1(k3 + 1:k4 - 1), *) d
END SUBROUTINE ReadFormat

!----------------------------------------------------------------------------
!                                                         ReplaceFormatWidth
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Replaces the width in a format
!
! Replaces the width of `fmt` by `wnew`. For example, `(F0.3)` becomes
! `(F5.3)` if `wnew` is 5.
!
! Without a letter or a width, `fmt` does not change.
! A scale factor stays the same: `(1PF0.3)` becomes `(1PF5.3)`.
!
! Changes:
!   - 2026-12-16: fixed formats with a scale factor, such as `1PF0.3`
!
! Examples
!
! - [test 1](|base|Display/examples/ReplaceFormatWidth_test_1.F90)
!
! See also: [[ReadFormat]], [[GetScaleWidth]]

PURE SUBROUTINE ReplaceFormatWidth(fmt, wnew)
  CHARACTER(*), INTENT(INOUT) :: fmt
  !! format to change
  INTEGER(I4B), INTENT(IN) :: wnew
  !! new width; a width above 999 counts as 999

  INTEGER(I4B) :: k0, k1, k2, k3
  CHARACTER(3) :: rw

  k1 = VERIFY(fmt(2:), '0123456789') + 1
  k2 = VERIFY(fmt(k1:), 'ABDEFGILNOPSZabdefgilnopsz,') + k1 - 1
  IF (k2 .EQ. k1) RETURN ! no letter
  IF (fmt(k2 - 1:k2 - 1) .EQ. ',') THEN ! Handle (SS,1PF10.3)
    k0 = k2
    k1 = VERIFY(fmt(k0:), '0123456789') + k0 - 1
    IF (k1 .LT. k0) RETURN ! only digits after the comma
    k2 = VERIFY(fmt(k1:), 'ABDEFGILNOPSZabdefgilnopsz,') + k1 - 1
    IF (k2 .LE. k1) RETURN
  END IF
  k3 = VERIFY(fmt(k2:), '0123456789') + k2 - 1
  IF (k3 .EQ. k2) RETURN ! no digits
  WRITE (rw, '(SS,I0)') MIN(999, wnew)
  fmt = fmt(1:k2 - 1)//TRIM(rw)//fmt(k3:)
END SUBROUTINE ReplaceFormatWidth

!----------------------------------------------------------------------------
!                                                              GetScaleWidth
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Returns the extra width that a scale factor needs
!
! The scale factor `kP` multiplies a value by `10**k` in `F` editing.
! The value then has up to `k` more digits before the decimal point.
! Add this number to the width of the unscaled value.
!
! If `fmt` has several scale factors, the last one counts.
!
! Returns:
!   ans : INTEGER(I4B) - scale factor of `fmt`; 0 if it has none
!
! See also: [[ReplaceFormatWidth]]

PURE FUNCTION GetScaleWidth(fmt) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fmt
  !! format without blanks, such as `(SS,1PF0.3)`
  INTEGER(I4B) :: ans
  !! scale factor of `fmt`; 0 if it has none

  INTEGER(I4B) :: i, k

  ans = 0
  k = 0
  DO i = 1, LEN(fmt)
    SELECT CASE (fmt(i:i))
    CASE ('0':'9')
      k = 10 * k + INDEX('123456789', fmt(i:i))
    CASE ('P', 'p')
      ! SP has no digits before the P
      IF (k .GT. 0) ans = k
      k = 0
    CASE DEFAULT
      k = 0
    END SELECT
  END DO
END FUNCTION GetScaleWidth

!----------------------------------------------------------------------------
!                                                             GetBoxSettings
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Collects the settings of one item
!
! Converts the optional arguments of `DisplayValue` into `SE`.
!
! An absent argument takes its value from `defset`. An illegal value is
! reported and replaced by a default.
!
! See also: [[CheckDisplaySettings]], [[GetStyles]]

SUBROUTINE GetBoxSettings(SE, title, shapex, fmt, advance, lbound, &
                          seperator, style, trim, unit, orient, zeroas, &
                          digmax)
  TYPE(BoxSettings_), INTENT(OUT) :: SE
  !! settings of the item
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item; an empty title gives the style `LEFT`
  INTEGER(I4B), INTENT(IN) :: shapex(:)
  !! shape of the item; its size is the rank
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: LBOUND(:)
  !! lower bounds for the row and column numbers; its presence switches the
  !! numbers on
  CHARACTER(*), OPTIONAL, INTENT(IN) :: seperator
  !! column separator, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: style
  !! style of the title
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trim
  !! `YES`, `NO` or `AUTO`
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number of the output
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `ROW` or `COL`; used only for vectors
  CHARACTER(*), OPTIONAL, INTENT(IN) :: zeroas
  !! string that replaces zeros, at most 9 characters
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; ignored if `fmt` is present

  LOGICAL(LGT) :: ok
  !
  CHARACTER(22) :: ed
  CHARACTER(9) :: sep, tsty, zas
  CHARACTER(1) :: tch
  CHARACTER(6) :: advchr
  INTEGER(I4B) :: lun, dmx, w, d, lsep, lzas, m1, n1, adv
  LOGICAL(LGT) :: trm, number, vec, row, is_scalar, gedit
  !

  vec = (SIZE(shapex) .EQ. 1)
  is_scalar = SIZE(shapex) .EQ. 0
  IF (vec .AND. PRESENT(orient)) THEN
    SELECT CASE (UpperString(orient))
    CASE ('ROW')
      row = .TRUE.
    CASE ('COL')
      row = .FALSE.
    CASE DEFAULT
      CALL DisplayErrorMsg('DisplayValue: error, wrong value of orient: '// &
                           orient(1:LEN_TRIM(orient))//', using "COL"')
      row = .FALSE.
    END SELECT
  ELSE IF (vec) THEN
    row = defset%orient .EQ. 'ROW'
  ELSE
    row = .FALSE.
  END IF
  IF (PRESENT(fmt)) THEN
    CALL ReadFormat(fmt, ed, w, d, gedit)
  ELSE
    ed = '()'
    w = -1
    d = 0
    gedit = .FALSE.
  END IF
  IF (PRESENT(unit)) THEN
    lun = unit
  ELSE
    lun = defset%unit
  END IF
  IF (.NOT. PRESENT(digmax)) THEN
    dmx = defset%digmax
  ELSE IF (PRESENT(fmt)) THEN
    CALL &
      DisplayErrorMsg('DisplayValue: error, both FMT and DIGMAX present, '// &
                      'ignoring DIGMAX')
    dmx = 1
  ELSE IF (digmax .LT. 1 .OR. digmax .GT. 89) THEN
    CALL DisplayErrorMsg('DisplayValue: error, digmax must be >= 1 and '// &
                         '< 90, using 6')
    dmx = 6
  ELSE
    dmx = digmax
  END IF
  IF (PRESENT(advance)) THEN
    advchr = UpperString(advance)
  ELSE
    advchr = defset%advance
  END IF
  SELECT CASE (TrimString(advchr))
  CASE ('NO')
    adv = 0
  CASE ('YES')
    adv = 1
  CASE ('DOUBLE')
    adv = 2
  CASE DEFAULT
    CALL DisplayErrorMsg('DisplayValue: error, illegal advance: '// &
                         TrimString(advance)//', using "YES"')
    adv = 1
  END SELECT
  IF (PRESENT(trim)) THEN
    IF (UpperString(trim) .NE. 'YES' .AND. UpperString(trim) .NE. 'NO' .AND. &
        UpperString(trim) .NE. 'AUTO') THEN
      CALL DisplayErrorMsg('DisplayValue: error, illegal trim: '// &
                           TrimString(trim)//', using "YES"')
      trm = .TRUE.
    ELSE
      trm = UpperString(trim) .EQ. 'YES' .OR. UpperString(trim) .EQ. 'AUTO' &
            .AND. .NOT. PRESENT(fmt)
    END IF
  ELSE IF (w .EQ. 0) THEN
    trm = .TRUE.
  ELSE
    trm = defset%trim .EQ. 'YES' .OR. defset%trim .EQ. 'AUTO' .AND. &
          .NOT. PRESENT(fmt)
  END IF
  IF (PRESENT(seperator)) THEN
    sep = seperator
    ! sep has 9 characters; a longer separator is cut,
    ! as in SetDisplaySettings
    lsep = MIN(9, LEN(seperator))
  ELSE
    sep = defset%sep
    lsep = defset%seplen
  END IF
  IF (PRESENT(style)) THEN
    CALL GetStyles(style, tsty, tch, number, ok)
    IF (.NOT. ok) CALL &
      DisplayErrorMsg('DisplayValue: error, illegal style: '// &
                      style//'. Using default instead')
  ELSE
    CALL GetStyles(defset%style, tsty, tch, number, ok)
  END IF
  IF (title .EQ. '') tsty = 'LEFT'
  IF (is_scalar) number = .FALSE.
  IF (PRESENT(zeroas)) THEN
    zas = zeroas
    ! zas has 9 characters; a longer zeroas is cut, as in SetDisplaySettings
    lzas = MIN(9, LEN(zeroas))
  ELSE
    zas = defset%zeroas
    lzas = defset%zaslen
  END IF
  IF (w .GT. 0) lzas = MIN(w, lzas)
  zas = zas(1:lzas)
  m1 = 1
  n1 = 1
  IF (PRESENT(lbound)) THEN
    number = .TRUE.
    IF (SIZE(lbound) .EQ. 1) THEN
      IF (vec .AND. row) THEN
        n1 = LBOUND(1)
      ELSE
        m1 = LBOUND(1)
      END IF
    ELSE IF (SIZE(lbound) .GE. 2) THEN
      m1 = LBOUND(1)
      n1 = LBOUND(2)
    END IF
  END IF
  SE = BoxSettings_(ed, sep, tsty, zas, tch, lun, dmx, w, d, lsep, lzas, &
                    m1, n1, adv, trm, number, vec, row, gedit)
CONTAINS
  FUNCTION TrimString(s) RESULT(t)
    CHARACTER(*), INTENT(IN) :: s
    !! string to trim
    CHARACTER(LEN_TRIM(s)) :: t
    !! `s` without the blanks at its end
    INTRINSIC trim

    t = TRIM(s)
  END FUNCTION TrimString
END SUBROUTINE GetBoxSettings

!----------------------------------------------------------------------------
!                                                                  GetStyles
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Splits a style into its parts
!
! Reads a style such as `UNDERLINE` or `ABOVE & NUMBER`.
!
! A character before `PAD` or `UNDERLINE` sets the line character, as in
! `*PAD`. The style `ABOVE` is `PAD` with a blank.
!
! See also: [[GetBoxSettings]]

SUBROUTINE GetStyles(style, tsty, tch, number, ok)
  CHARACTER(*), INTENT(IN) :: style
  !! style to read, in any case
  CHARACTER(9), INTENT(OUT) :: tsty
  !! style of the title: `LEFT`, `PAD` or `UNDERLINE`
  CHARACTER(1), INTENT(OUT) :: tch
  !! line character of the title; default is `-`
  LOGICAL(LGT), INTENT(OUT) :: number
  !! true if the style has `NUMBER`
  LOGICAL(LGT), INTENT(OUT) :: ok
  !! false if the style is illegal

  INTEGER(I4B) :: kamp, i, nsty
  CHARACTER(LEN(style)) :: sty(2)
  CHARACTER(9), PARAMETER :: LPUA(4) = ['LEFT     ', 'PAD      ', &
                                        'UNDERLINE', 'ABOVE    ']
  CHARACTER(9), PARAMETER :: PU(2) = ['PAD      ', 'UNDERLINE']

  kamp = SCAN(UpperString(style), '&')
  ok = .TRUE.
  IF (kamp .GT. 0) THEN
    sty(1) = ADJUSTL(UpperString(style(1:kamp - 1)))
    sty(2) = ADJUSTL(UpperString(style(kamp + 1:)))
    nsty = 2
  ELSE
    sty(1) = ADJUSTL(UpperString(style))
    nsty = 1
  END IF
  number = .FALSE.
  tsty = 'LEFT'
  tch = '-'
  DO i = 1, nsty
    IF (sty(i) .EQ. 'NUMBER') THEN
      number = .TRUE.
    ELSE IF (sty(i) .EQ. 'ABOVE') THEN
      tsty = 'PAD'
      tch = ' '
    ELSE IF (ANY(sty(i) .EQ. LPUA)) THEN
      tsty = sty(i)
    ELSE IF (ANY(sty(i) (2:) .EQ. PU)) THEN
      tsty = sty(i) (2:)
      tch = sty(i) (1:1)
    ELSE
      ok = .FALSE.
      RETURN
    END IF
  END DO
  ok = .TRUE.
END SUBROUTINE GetStyles

!----------------------------------------------------------------------------
!                                                          ReplaceZeroNaNInf
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Replaces the strings of zeros, NaN and Inf
!
! Writes `zas` into each string whose entry is zero. It aligns `zas` on the
! decimal point if both strings have one. Otherwise it aligns `zas` on the
! right.
!
! If `masknan` is present, it also writes `NaN`, `-Inf` and `+Inf`. Strings
! with fewer than 4 characters get a shorter text or stars.
!
! @note
! Pass `masknan`, `maskminf` and `maskinf` together, or none of them.
! @endnote

SUBROUTINE ReplaceZeroNaNInf(s, zas, maskz, masknan, maskminf, maskinf)
  CHARACTER(*), INTENT(INOUT) :: s(:)
  !! strings of the entries
  CHARACTER(*), INTENT(IN) :: zas
  !! string that replaces zeros; an empty string changes nothing
  LOGICAL(LGT), INTENT(IN) :: maskz(:)
  !! true where the entry is zero, `SIZE(maskz) = SIZE(s)`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: masknan(:)
  !! true where the entry is NaN
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: maskminf(:)
  !! true where the entry is -Inf
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: maskinf(:)
  !! true where the entry is +Inf

  CHARACTER(LEN(s)) :: z, nan, minf, inf
  INTEGER(I4B) :: w, wz, n, i, k, zasdot

  w = LEN(s)
  wz = LEN(zas)
  n = SIZE(maskz)
  IF (wz .NE. 0 .AND. wz .LE. w) THEN ! zas not empty and not too wide
    zasdot = INDEX(zas, '.')
    z = ''
    IF (zasdot .GT. 0) THEN
      DO i = 1, n
        IF (maskz(i)) EXIT
      END DO
      IF (i .LE. n) THEN ! some zeros
        k = INDEX(s(i), '.')
        IF (k .EQ. 0 .OR. zasdot .GT. k .OR. wz - &
            zasdot .GT. w - k) THEN
          ! cannot align .'s
          z(w - wz + 1:) = zas ! align right
        ELSE
          z(k - zasdot + 1:k - zasdot + wz) = zas
        END IF
      END IF
    ELSE
      z(w - wz + 1:) = zas
    END IF
    ! s = merge(z, s, maskz)
    DO i = 1, n
      IF (maskz(i)) s(i) = z
    END DO
  END IF
  IF (PRESENT(masknan)) THEN
    IF (w .GE. 4) THEN
      nan = REPEAT(' ', w - 4)//' NaN'
      minf = REPEAT(' ', w - 4)//'-Inf'
      inf = REPEAT(' ', w - 4)//'+Inf'
    ELSE IF (w .EQ. 3) THEN
      nan = 'NaN'
      minf = '***'
      inf = 'Inf'
    ELSE
      nan = REPEAT('*', w)
      minf = nan
      inf = nan
    END IF
    ! s = merge(nan, s, masknan)
    ! s = merge(minf, s, maskminf)
    ! s = merge(inf, s, maskinf)
    DO i = 1, n
      IF (masknan(i)) s(i) = nan
      IF (maskminf(i)) s(i) = minf
      IF (maskinf(i)) s(i) = inf
    END DO
  END IF
END SUBROUTINE ReplaceZeroNaNInf

!----------------------------------------------------------------------------
!                                                                UpperString
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns a string in upper case
!
! Changes the letters `a` to `z`. Other characters stay the same.
!
! Returns:
!   su : CHARACTER(LEN(s)) - `s` in upper case

PURE FUNCTION UpperString(s) RESULT(su)
  CHARACTER(*), INTENT(IN) :: s
  !! string to change
  CHARACTER(LEN(s)) :: su
  !! `s` in upper case

  CHARACTER(26), PARAMETER :: ll = 'abcdefghijklmnopqrstuvwxyz', &
                              ul = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
  INTEGER(I4B) :: i, k

  su = s
  DO i = 1, LEN(s)
    k = INDEX(ll, s(i:i))
    IF (k .GT. 0) su(i:i) = ul(k:k)
  END DO
END FUNCTION UpperString

!----------------------------------------------------------------------------
!                                                         RemoveFormatBlanks
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Removes the blanks of a format
!
! Returns `fmt` without blanks, as `(SS,fmt)`.
!
! @note
! `fmt1` needs room for the nonblank characters of `fmt` and 5 more.
! @endnote
!
! See also: [[ReadFormat]]

PURE SUBROUTINE RemoveFormatBlanks(fmt, fmt1)
  CHARACTER(*), INTENT(IN) :: fmt
  !! format without outer parentheses
  CHARACTER(*), INTENT(OUT) :: fmt1
  !! the format without blanks

  INTEGER(I4B) :: i, j

  fmt1 = '(SS,'
  j = 5
  DO i = 1, LEN(fmt)
    IF (fmt(i:i) .NE. ' ') THEN
      fmt1(j:j) = fmt(i:i)
      j = j + 1
    END IF
  END DO
  fmt1(j:j) = ')'
END SUBROUTINE RemoveFormatBlanks

!----------------------------------------------------------------------------
!                                                               LastNonBlank
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Counts the nonblank characters of a string
!
! Blanks between other characters do not count.
!
! Returns:
!   n : INTEGER(I4B) - number of nonblank characters

PURE FUNCTION LastNonBlank(s) RESULT(n)
  CHARACTER(*), INTENT(IN) :: s
  !! string to count
  INTEGER(I4B) :: n
  !! number of nonblank characters

  INTEGER(I4B) :: i

  n = 0
  DO i = 1, LEN(s)
    IF (s(i:i) .NE. ' ') n = n + 1
  END DO
END FUNCTION LastNonBlank

!----------------------------------------------------------------------------
!                                                            DisplayErrorMsg
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Writes an error message
!
! Writes `s` on the default unit. Boxes that wait there are written too, to
! the left of the message.
!
! See also: [[DisplayBoxList]]

SUBROUTINE DisplayErrorMsg(s)
  CHARACTER(*), INTENT(IN) :: s
  !! message to write

  INTEGER(I4B) :: wleft
  CHARACTER(1), POINTER :: boxp(:, :)

  wleft = 0
  CALL NewBox(DEFAULT_UNIT, 1, LEN(s), boxp)
  CALL CopyToBox([s], lin1=1, widj=LEN(s), widpj=LEN(s), nblj=0, &
                 boxp=boxp, wleft=wleft)
  CALL DisplayBoxList(DEFAULT_UNIT, sep='')
END SUBROUTINE DisplayErrorMsg
! *********************** END OF GENERAL PROCEDURES ************************

! ************************** ToString PROCEDURES ***************************

!----------------------------------------------------------------------------
!                                                      CheckToStringSettings
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Checks the settings of `ToString` in `tosset0`
!
! Reports each illegal value and replaces it by its factory value.
!
! See also: [[CheckDisplaySettings]]

SUBROUTINE CheckToStringSettings
  TYPE(ToStringSettings_) :: ts
  INTEGER(I4B) :: wi, wr, d
  CHARACTER(MAX(LEN(tosset0%rfmt), LEN(tosset0%ifmt)) + 5) :: fmt1
  LOGICAL(LGT) :: gedit

  ts = tosset0
  IF (ALL(ts%trimb .NE. ['YES', 'NO '])) tosset0%trimb = tosfac%trimb
  IF (ALL(ts%trimz .NE. ['NONE', 'ALL ', 'G   '])) tosset0%trimz = &
    tosfac%trimz
  CALL ReadFormat(tosset0%rfmt, fmt1, wr, d, gedit)
  CALL ReadFormat(tosset0%ifmt, fmt1, wi, d, gedit)
  IF (wr .LT. 0) tosset0%rfmt = tosfac%rfmt
  IF (wi .LT. 0) tosset0%ifmt = tosfac%ifmt
  IF (ALL(ts%trimb .NE. ['YES ', 'NO  ', 'AUTO'])) CALL DisplayErrorMsg( &
    'SetToStringSettings: error, illegal trimb: '// &
    TRIM(ts%trimb)//', set to '//TRIM(tosfac%trimb))
  IF (ALL(ts%trimz .NE. ['NONE', 'ALL ', 'G   '])) CALL DisplayErrorMsg( &
    'SetToStringSettings: error, illegal trimz: '// &
    TRIM(ts%trimz)//', set to '//TRIM(tosfac%trimz))
  IF (wr .LT. 0) CALL DisplayErrorMsg( &
    'SetToStringSettings: error, illegal rfmt: '// &
    TRIM(ts%rfmt)//', set to '//TRIM(tosfac%rfmt))
  IF (wi .LT. 0) CALL DisplayErrorMsg( &
    'SetToStringSettings: error, illegal ifmt: '// &
    TRIM(ts%ifmt)//', set to '//TRIM(tosfac%ifmt))
END SUBROUTINE CheckToStringSettings

!----------------------------------------------------------------------------
!                                                             TrimScalarReal
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Trims the string of one real number
!
! Removes the zeros at the end of the fraction. It also removes a decimal
! point with no digits after it. For example, `52.2000E12` becomes `52.2E12`.
!
! The settings `trimz` and `trimb` of `tosset0` control the trimming:
!
! - `trimz = ALL` trims the zeros of every format.
! - `trimz = G` trims the zeros of `G` editing only.
! - `trimb = YES` removes the blanks on the left. A zero `w` does the same.
!
! See also: [[TrimReal]]

PURE SUBROUTINE TrimScalarReal(sa, gedit, w)
  CHARACTER(*), INTENT(INOUT) :: sa
  !! string to trim
  LOGICAL(LGT), INTENT(IN) :: gedit
  !! true for `G` editing
  INTEGER(I4B), INTENT(IN) :: w
  !! width of the format

  INTEGER(I4B) :: k, k2, k3

  IF (tosset0%trimb .EQ. 'YES' .OR. w .EQ. 0) sa = ADJUSTL(sa)
  IF (tosset0%trimz .EQ. 'ALL' .OR. tosset0%trimz .EQ. 'G' .AND. &
      gedit) THEN
    k = SCAN(sa, '.')
    IF (k .GT. 0) THEN
      k2 = VERIFY(sa(k + 1:), '0123456789') + k
      IF (k2 .EQ. k) k2 = LEN(sa) + 1
      k3 = VERIFY(sa(k:k2 - 1), '0.', back=.TRUE.) + k - 1
      sa(k3 + 1:) = sa(k2:)
    END IF
  END IF
END SUBROUTINE TrimScalarReal

!----------------------------------------------------------------------------
!                                                                   TrimReal
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Trims the strings of real numbers
!
! Trims each string in the same way as `TrimScalarReal`.
!
! See also: [[TrimScalarReal]]

PURE SUBROUTINE TrimReal(sa, gedit, w)
  CHARACTER(*), INTENT(INOUT) :: sa(:)
  !! strings to trim
  LOGICAL(LGT), INTENT(IN) :: gedit
  !! true for `G` editing
  INTEGER(I4B), INTENT(IN) :: w
  !! width of the format

  INTEGER(I4B) :: i

  IF (tosset0%trimb .EQ. 'YES' .OR. w .EQ. 0) sa = ADJUSTL(sa)
  IF (tosset0%trimz .EQ. 'ALL' .OR. tosset0%trimz .EQ. 'G' .AND. &
      gedit) THEN
    DO i = 1, SIZE(sa) ! trim trailing zeros from fractional part
      CALL TrimScalarReal(sa(i), gedit, w)
    END DO
  END IF
END SUBROUTINE TrimReal

!----------------------------------------------------------------------------
!                                                                JoinStrings
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Joins strings into one string
!
! Writes the strings one after the other, without their last blanks. The
! separator of `SetToStringSettings` goes between them.
!
! See also: [[JoinComplexStrings]]

PURE SUBROUTINE JoinStrings(sa, st)
  CHARACTER(*), INTENT(IN) :: sa(:)
  !! strings to join
  CHARACTER(*), INTENT(OUT) :: st
  !! the joined string

  INTEGER(I4B) :: i, k, n, sepl

  sepl = tosset0%seplen
  k = 0
  DO i = 1, SIZE(sa)
    IF (k .GT. 0) st(k + 1:k + sepl) = tosset0%sep(1:sepl)
    IF (k .GT. 0) k = k + sepl
    n = LEN_TRIM(sa(i))
    st(k + 1:k + n) = TRIM(sa(i))
    k = k + n
  END DO
END SUBROUTINE JoinStrings

!----------------------------------------------------------------------------
!                                                         JoinComplexStrings
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Joins the strings of complex numbers
!
! Writes each number as its real part, sign and imaginary part. An `i` follows
! the imaginary part, as in `1.5 + 2.0i`.
!
! The separator of `SetToStringSettings` goes between the numbers.
!
! See also: [[JoinStrings]]

PURE SUBROUTINE JoinComplexStrings(sar, sgn, sai, st)
  CHARACTER(*), INTENT(IN) :: sar(:)
  !! real parts
  CHARACTER(*), INTENT(IN) :: sgn(*)
  !! signs of the imaginary parts, `+` or `-`
  CHARACTER(*), INTENT(IN) :: sai(:)
  !! imaginary parts without sign
  CHARACTER(*), INTENT(OUT) :: st
  !! the joined string

  INTEGER(I4B) :: i, k, n, sepl

  sepl = tosset0%seplen
  k = 0
  DO i = 1, SIZE(sar)
    IF (k .GT. 0) st(k + 1:k + sepl) = tosset0%sep(1:sepl)
    IF (k .GT. 0) k = k + sepl
    n = LEN_TRIM(sar(i))
    st(k + 1:k + n) = TRIM(sar(i))
    st(k + n + 1:k + n + 3) = ' '//sgn(i)//' '
    k = k + n + 3
    n = LEN_TRIM(sai(i))
    st(k + 1:k + n) = TRIM(sai(i))
    st(k + n + 1:k + n + 1) = 'i'
    k = k + n + 1
  END DO
END SUBROUTINE JoinComplexStrings

! *********************** END OF ToString PROCEDURES ***********************

! ****************************** BOX-PACKAGE *******************************
!
! A "box" is a variable dimension character matrix that can be created
! dynamically. There are linked lists of boxes, one for each logical unit.
! When DisplayValue is called the item to be displayed is written to a box.
! If advance = 'no' is in effect, the writing out of the items is delayed
! until DisplayValue is called on the same unit with advance = 'yes' in
! effect; then all the boxes in the relevant list are written to the unit.
! There are two subroutines that are meant to be called from outside the
! Box-package: NewBox and DisplayBoxList:
!
! CALL NewBox(UNIT, M, N, BOXP) creates a box on unit UNIT. BOXP returns a
! pointer to the created box which is of type CHARACTER and DIMENSION (M,N).
!
! CALL DisplayBoxList(UNIT, SEP) writes all the boxes in the list associated
! with UNIT to the file on UNIT, separated with the string SEP. The
! following example makes this clear: let SEP = ' : ' and let the first box
! contain XXX and the second have two rows, both equal to YYYY. Then the
! text written will be: XXX : YYYY : YYYY
!
! To obtain tab-separated boxes when using ASCII, let SEP = char(9). After
! writing the boxes, the complete list is deallocated. If UNIT = -3 the
! asterisk unit (usually command window) is written to. If UNIT = -2 the
! routine WriteString from the disp_where unit is used for writing. If UNIT
! = -1 all output will be discarded. With the iso_fortran_env module of
! Fortran 2003, unit may also equal OUTPUT_UNIT, unless the compiler sets
! that to -2.

!----------------------------------------------------------------------------
!                                                                 GetBoxList
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns the list of boxes of a unit
!
! Starts a new empty list if the unit has none.
!
! Returns:
!   p : TYPE(BoxList_), POINTER - list of boxes of `unit`
!
! See also: [[ClearBoxList]], [[NewBox]]

FUNCTION GetBoxList(unit) RESULT(p)
  INTEGER(I4B), INTENT(IN) :: unit
  !! unit number of the output
  TYPE(BoxList_), POINTER :: p
  !! list of boxes of `unit`

  p => firstboxlist
  DO WHILE (ASSOCIATED(p))
    IF (p%unit .EQ. unit) RETURN
    p => p%nextboxlist
  END DO
  ALLOCATE (p)
  p%nextboxlist => firstboxlist ! put at head of list
  p%unit = unit
  firstboxlist => p
END FUNCTION GetBoxList

!----------------------------------------------------------------------------
!                                                               ClearBoxList
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Deletes the list of boxes of a unit
!
! Deallocates all boxes of the unit and then their list. Nothing happens if
! the unit has no list.
!
! See also: [[GetBoxList]]

SUBROUTINE ClearBoxList(unit)
  INTEGER(I4B), INTENT(IN) :: unit
  !! unit number of the output

  TYPE(BoxNode_), POINTER :: p, q
  TYPE(BoxList_), POINTER :: blp, prev

  NULLIFY (prev)
  blp => firstboxlist
  searchLoop: DO WHILE (ASSOCIATED(blp))
    IF (blp%unit .EQ. unit) EXIT searchLoop
    prev => blp
    blp => blp%nextboxlist
  END DO searchLoop
  IF (.NOT. ASSOCIATED(blp)) RETURN
  p => blp%firstbox
  DO WHILE (ASSOCIATED(p))
    q => p
    p => p%nextbox
    DEALLOCATE (q%box)
    DEALLOCATE (q)
  END DO
  ! Unlink blp from the list before freeing it
  IF (ASSOCIATED(prev)) THEN
    prev%nextboxlist => blp%nextboxlist
  ELSE
    firstboxlist => blp%nextboxlist
  END IF
  DEALLOCATE (blp)
END SUBROUTINE ClearBoxList

!----------------------------------------------------------------------------
!                                                                     NewBox
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Creates a blank box
!
! Adds a box to the end of the list of `unit`.
!
! See also: [[GetBoxList]]

SUBROUTINE NewBox(unit, m, n, boxp)
  INTEGER(I4B), INTENT(IN) :: unit
  !! unit number of the output
  INTEGER(I4B), INTENT(IN) :: m
  !! number of rows
  INTEGER(I4B), INTENT(IN) :: n
  !! number of columns
  CHARACTER, POINTER, INTENT(OUT) :: boxp(:, :)
  !! the new box, indexed as (column, row)

  TYPE(BoxNode_), POINTER :: p
  TYPE(BoxList_), POINTER :: blp

  ALLOCATE (p)
  ALLOCATE (p%box(n, m))
  blp => GetBoxList(unit)
  IF (.NOT. ASSOCIATED(blp%firstbox)) THEN
    blp%firstbox => p
  ELSE
    blp%lastbox%nextbox => p
  END IF
  blp%lastbox => p
  boxp => p%box
  boxp = ' '
END SUBROUTINE NewBox

!----------------------------------------------------------------------------
!                                                                IntToString
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Joins an array of characters into one string
!
! Copies the character `a(i)` to the position `i` of the string.
!
! Returns:
!   s : CHARACTER(SIZE(a)) - the string, `LEN(s) = SIZE(a)`

FUNCTION IntToString(a) RESULT(s)
  CHARACTER, INTENT(IN) :: a(:)
  !! characters to join
  CHARACTER(SIZE(a)) :: s
  !! the string, `LEN(s) = SIZE(a)`

  INTEGER(I4B) :: i

  DO i = 1, SIZE(a)
    s(i:i) = a(i)
  END DO
END FUNCTION IntToString

!----------------------------------------------------------------------------
!                                                               SetNextStyle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the color style of the next box
!
! Colors the whole next box in the style `st`. Its title gets no other style.
!
! The style is used once, by the next call of `FinishBox`. It has no effect if
! colors are off for the unit.
!
! See also: [[FinishBox]]

SUBROUTINE SetNextStyle(st)
  TYPE(DisplayColorStyle_), INTENT(IN) :: st
  !! color style

  nextboxstyle = st
  nextboxstyled = .TRUE.
END SUBROUTINE SetNextStyle

!----------------------------------------------------------------------------
!                                                                 SetNextCut
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Cuts the next matrix
!
! Adds a row and a column of dots to the next matrix. The dots stand for the
! rows and columns that the caller left out.
!
! The cut is used once, by the next call of `FinishBox`.
!
! See also: [[FinishBox]], [[CutBox]]

SUBROUTINE SetNextCut(rowcut, colcut, rowlab, collab, ninfo)
  INTEGER(I4B), INTENT(IN) :: rowcut
  !! matrix row before the dots; 0 for no row of dots
  INTEGER(I4B), INTENT(IN) :: colcut
  !! matrix column before the dots; 0 for no column of dots
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: rowlab(:)
  !! numbers of the rows, for the style `NUMBER`
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: collab(:)
  !! numbers of the columns, for the style `NUMBER`
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: ninfo
  !! number of characters at the end of the title that get the info style;
  !! default is 0

  cutrow = MAX(0, rowcut)
  cutcol = MAX(0, colcut)
  IF (ALLOCATED(cutrlab)) DEALLOCATE (cutrlab)
  IF (ALLOCATED(cutclab)) DEALLOCATE (cutclab)
  IF (PRESENT(rowlab)) cutrlab = rowlab
  IF (PRESENT(collab)) cutclab = collab
  titleinfo = 0
  IF (PRESENT(ninfo)) titleinfo = MAX(0, ninfo)
END SUBROUTINE SetNextCut

!----------------------------------------------------------------------------
!                                                                SetNextCard
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes the next box as a card
!
! Asks `FinishBox` to write the next box as a card.
!
! This has an effect only if:
!
! - colors are on for the unit,
! - the item advances,
! - no style is set with `SetNextStyle`,
! - no other box waits on the unit.
!
! See also: [[FinishBox]], [[WriteCard]]

SUBROUTINE SetNextCard(head, foot, round)
  CHARACTER(*), INTENT(IN) :: head
  !! header line with its escape codes
  CHARACTER(*), INTENT(IN) :: foot
  !! line of chips with its escape codes; an empty string gives no line
  LOGICAL(LGT), INTENT(IN) :: round
  !! if true, the bands of the rows have round ends

  cardon = .TRUE.
  cardround = round
  cardhead = head
  cardfoot = foot
END SUBROUTINE SetNextCard

!----------------------------------------------------------------------------
!                                                                  CardReady
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns true if the box is written as a card
!
! Checks the conditions that [[SetNextCard]] lists.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `FinishBox` writes a card
!
! See also: [[SetNextCard]]

FUNCTION CardReady(SE) RESULT(ans)
  TYPE(BoxSettings_), INTENT(IN) :: SE
  !! settings of the item
  LOGICAL(LGT) :: ans
  !! true if `FinishBox` writes a card

  ans = cardon .AND. SE%adv .GE. 1 .AND. (.NOT. nextboxstyled)
  IF (ans) ans = IsColorEnabled(defset%color, SE%lun)
  IF (ans) ans = OnlyBox(SE%lun)
END FUNCTION CardReady

!----------------------------------------------------------------------------
!                                                                  ResetNext
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Clears the settings of the next box
!
! Clears the style, the cut and the card of the next box.
!
! See also: [[SetNextCard]], [[SetNextCut]], [[SetNextStyle]]

SUBROUTINE ResetNext
  nextboxstyled = .FALSE.
  cutrow = 0
  cutcol = 0
  titleinfo = 0
  cardon = .FALSE.
  IF (ALLOCATED(cardhead)) DEALLOCATE (cardhead)
  IF (ALLOCATED(cardfoot)) DEALLOCATE (cardfoot)
  IF (ALLOCATED(cutrlab)) DEALLOCATE (cutrlab)
  IF (ALLOCATED(cutclab)) DEALLOCATE (cutclab)
END SUBROUTINE ResetNext

!----------------------------------------------------------------------------
!                                                                    OnlyBox
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns true if a unit has a single box
!
! Returns true if the last box of `unit` is also its first box.
!
! Returns:
!   ans : LOGICAL(LGT) - true if no other box waits on `unit`
!
! See also: [[IsItemWaiting]]

FUNCTION OnlyBox(unit) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unit
  !! unit number of the output
  LOGICAL(LGT) :: ans
  !! true if no other box waits on `unit`

  TYPE(BoxList_), POINTER :: blp

  blp => GetBoxList(unit)
  ans = ASSOCIATED(blp%firstbox, blp%lastbox)
END FUNCTION OnlyBox

!----------------------------------------------------------------------------
!                                                              IsItemWaiting
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Returns true if an item waits on a unit
!
! An item waits if it was displayed with `advance = "NO"`, and no later item
! has advanced.
!
! It does not start a list of boxes for the unit.
!
! Returns:
!   ans : LOGICAL(LGT) - true if an item waits on `unit`
!
! See also: [[OnlyBox]]

FUNCTION IsItemWaiting(unit) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unit
  !! unit number of the output
  LOGICAL(LGT) :: ans
  !! true if an item waits on `unit`

  TYPE(BoxList_), POINTER :: blp

  ans = .FALSE.
  blp => firstboxlist
  searchLoop: DO WHILE (ASSOCIATED(blp))
    IF (blp%unit .EQ. unit) THEN
      ans = ASSOCIATED(blp%firstbox)
      EXIT searchLoop
    END IF
    blp => blp%nextboxlist
  END DO searchLoop
END FUNCTION IsItemWaiting

!----------------------------------------------------------------------------
!                                                                ColNumSpans
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Colors the column numbers of a card
!
! Colors the first row of the box, which has the column numbers. It writes
! dots above the column of dots of a cut.
!
! See also: [[CardSpans]]

SUBROUTINE ColNumSpans(SE, boxp, colins, dcol)
  TYPE(BoxSettings_), INTENT(IN) :: SE
  !! settings of the item
  CHARACTER, POINTER, INTENT(IN) :: boxp(:, :)
  !! characters of the box, indexed as (column, row)
  INTEGER(I4B), INTENT(IN) :: colins
  !! box column after which the cut adds its dots
  INTEGER(I4B), INTENT(IN) :: dcol
  !! number of box columns that the cut adds; 0 for no cut

  INTEGER(I4B) :: w

  w = SIZE(boxp, 1)
  IF (dcol .GT. 0) THEN
    boxp(colins + SE%lsep + 1:colins + dcol, 1) = '.'
    CALL AddSpan(SE%lun, 1, 1, colins, CARD_COLNUM)
    CALL AddSpan(SE%lun, 1, colins + 1, colins + dcol, &
                 DISPCOLOR_ELLIPSIS)
    CALL AddSpan(SE%lun, 1, colins + dcol + 1, w, CARD_COLNUM)
  ELSE
    CALL AddSpan(SE%lun, 1, 1, w, CARD_COLNUM)
  END IF
END SUBROUTINE ColNumSpans

!----------------------------------------------------------------------------
!                                                                  CardSpans
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Colors the row and column numbers of a card
!
! Colors the numbers, and writes the dots of a cut next to them.
!
! See also: [[ColNumSpans]], [[WriteCard]]

SUBROUTINE CardSpans(SE, boxp, colins, dcol)
  TYPE(BoxSettings_), INTENT(IN) :: SE
  !! settings of the item
  CHARACTER, POINTER, INTENT(IN) :: boxp(:, :)
  !! characters of the box, indexed as (column, row)
  INTEGER(I4B), INTENT(IN) :: colins
  !! box column after which the cut adds its dots
  INTEGER(I4B), INTENT(IN) :: dcol
  !! number of box columns that the cut adds; 0 for no cut

  INTEGER(I4B) :: k, klast, gw, unit
  LOGICAL(LGT) :: hascol

  unit = SE%lun
  hascol = NumberCols(SE)
  klast = layrow1 + laym - 1 + MIN(1, layrowins)
  IF (hascol) CALL ColNumSpans(SE, boxp, colins, dcol)
  gw = 0
  IF (layn .GT. 0) gw = laycs(1) - 1
  IF (layrowins .GT. 0) THEN
    IF (gw .GT. SE%lsep) boxp(gw - SE%lsep, layrowins) = ':'
    IF (dcol .GT. 0) boxp(colins + SE%lsep + 2, layrowins) = ACHAR(1)
  END IF
  IF (NumberRows(SE) .AND. gw .GT. 0) THEN
    DO k = layrow1, klast
      IF (k .EQ. layrowins) THEN
        CALL AddSpan(unit, k, 1, gw, DISPCOLOR_ELLIPSIS)
      ELSE
        CALL AddSpan(unit, k, 1, gw, CARD_ROWNUM)
      END IF
    END DO
  END IF
END SUBROUTINE CardSpans

!----------------------------------------------------------------------------
!                                                                  WriteCard
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes the last box of a unit as a card
!
! Writes these parts, from top to bottom:
!
! 1. The header line.
! 2. A frame with round corners that holds the entries. Every second row lies
!    on a band.
! 3. The line of chips, inside the frame, if there is one.
! 4. A blank line.
!
! See also: [[CardRow]], [[SetNextCard]]

SUBROUTINE WriteCard(SE, boxp, colins, dcol)
  TYPE(BoxSettings_), INTENT(IN) :: SE
  !! settings of the item
  CHARACTER, POINTER, INTENT(IN) :: boxp(:, :)
  !! characters of the box, indexed as (column, row)
  INTEGER(I4B), INTENT(IN) :: colins
  !! box column after which the cut adds its dots
  INTEGER(I4B), INTENT(IN) :: dcol
  !! number of box columns that the cut adds; 0 for no cut

  TYPE(BoxList_), POINTER :: blp
  TYPE(BoxNode_), POINTER :: p
  INTEGER(I4B) :: h, w, c, k, klast, unit
  LOGICAL(LGT) :: hascol

  unit = SE%lun
  blp => GetBoxList(unit)
  p => blp%lastbox
  h = SIZE(boxp, 2)
  w = SIZE(boxp, 1)
  hascol = NumberCols(SE)
  klast = layrow1 + laym - 1 + MIN(1, layrowins)
  CALL CardSpans(SE, boxp, colins, dcol)
  c = MAX(w + 2, GetTextWidth(cardfoot))
  CALL PutLine(unit, cardhead)
  CALL PutLine(unit, '')
  CALL PutLine(unit, &
               ApplyColorStyle(UTF8_TL//REPEAT(UTF8_HLINE, c + 4) &
                               //UTF8_TR, CARD_BORDER))
  CALL PutLine(unit, CardRow('', 0, c))
  DO k = 1, h
    IF (hascol .AND. k .EQ. 1) THEN
      CALL PutLine(unit, CardRow(' '//BoxLine(p, k, &
                                              .TRUE.)//' ', w + 2, &
                                 c))
      CALL PutLine(unit, &
                   CardRow(' '//ApplyColorStyle(REPEAT(UTF8_DASH, w), &
                                                CARD_RULE)//' ', w + 2, c))
    ELSE IF (IsZebra(k)) THEN
      ! The band fills the width of the card
      CALL PutLine(unit, CardRow(GetCardCap('L', CARD_ZEBRA_BG, &
                                            cardround) &
                                 //BoxLine(p, k, .TRUE., CARD_ZEBRA) &
                                 //ApplyColorStyle(REPEAT(' ', c - w - 2), &
                                                   CARD_ZEBRA) &
                                 //GetCardCap('R', CARD_ZEBRA_BG, &
                                              cardround), c, c))
    ELSE
      CALL PutLine(unit, CardRow(' '//BoxLine(p, k, &
                                              .TRUE.)//' ', w + 2, &
                                 c))
    END IF
  END DO
  IF (LEN(cardfoot) .GT. 0) THEN
    CALL PutLine(unit, CardRow('', 0, c))
    CALL PutLine(unit, CardRow(' '//ApplyColorStyle(REPEAT(UTF8_DASH, &
                                                           MAX(0, c - 2)), &
                                                    CARD_RULE)//' ', &
                               c, c))
    CALL PutLine(unit, CardRow(cardfoot, GetTextWidth(cardfoot), c))
  END IF
  CALL PutLine(unit, CardRow('', 0, c))
  CALL PutLine(unit, &
               ApplyColorStyle(UTF8_BL//REPEAT(UTF8_HLINE, c + 4) &
                               //UTF8_BR, CARD_BORDER))
  CALL PutLine(unit, '')
  IF (SE%adv .GE. 2) CALL PutLine(unit, '')
CONTAINS
  FUNCTION IsZebra(k) RESULT(ans)
    ! Row k is an entry row with an even number
    INTEGER(I4B), INTENT(IN) :: k
    !! box row
    LOGICAL(LGT) :: ans
    !! true if the row lies on a band
    INTEGER(I4B) :: idata

    ans = .FALSE.
    IF (k .LT. layrow1 .OR. k .GT. klast .OR. k .EQ. layrowins) RETURN
    idata = k - layrow1 + 1
    IF (layrowins .GT. 0 .AND. k .GT. layrowins) idata = idata - 1
    ans = MOD(idata, 2) .EQ. 0
  END FUNCTION IsZebra
END SUBROUTINE WriteCard

!----------------------------------------------------------------------------
!                                                                    CardRow
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns one line of a card
!
! Returns `s` between the two sides of the frame. It adds blanks after `s` up
! to the width `c`.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - line of the card
!
! See also: [[WriteCard]]

FUNCTION CardRow(s, ws, c) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: s
  !! text of the line, with its escape codes
  INTEGER(I4B), INTENT(IN) :: ws
  !! width of `s` on the screen
  INTEGER(I4B), INTENT(IN) :: c
  !! width of the text area
  CHARACTER(:), ALLOCATABLE :: ans
  !! line of the card

  ans = ApplyColorStyle(UTF8_VLINE, CARD_BORDER)//'  '//s// &
        REPEAT(' ', MAX(0, c - ws))//'  '// &
        ApplyColorStyle(UTF8_VLINE, CARD_BORDER)
END FUNCTION CardRow

!----------------------------------------------------------------------------
!                                                                    PutLine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes one line on a unit
!
! Some units have a special meaning:
!
! - `-1` discards the line.
! - `-2` writes the line with `WriteString`.
! - `-3` is the asterisk unit, normally the screen.
!
! See also: [[DisplayNewLine]]

SUBROUTINE PutLine(unit, s)
  INTEGER(I4B), INTENT(IN) :: unit
  !! unit number of the output
  CHARACTER(*), INTENT(IN) :: s
  !! line to write

  SELECT CASE (unit)
  CASE (-1)
    CONTINUE
  CASE (-2)
    CALL WriteString(s)
    CALL WriteNewLine
  CASE (-3)
    WRITE (*, '(A)') s
  CASE DEFAULT
    WRITE (unit, '(A)') s
  END SELECT
END SUBROUTINE PutLine

!----------------------------------------------------------------------------
!                                                                  FancyDots
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the dots of a cut in Unicode
!
! Replaces these parts of `t`:
!
! - `...` by a horizontal ellipsis between two blanks.
! - `:` by a vertical ellipsis.
! - `ACHAR(1)` by a diagonal ellipsis.
!
! Returns:
!   s : CHARACTER(:), ALLOCATABLE - text with Unicode ellipses
!
! See also: [[BoxLine]]

PURE FUNCTION FancyDots(t) RESULT(s)
  CHARACTER(*), INTENT(IN) :: t
  !! text with dots
  CHARACTER(:), ALLOCATABLE :: s
  !! text with Unicode ellipses

  INTEGER(I4B) :: i

  s = ''
  i = 1
  charLoop: DO WHILE (i .LE. LEN(t))
    IF (i + 2 .LE. LEN(t)) THEN
      IF (t(i:i + 2) .EQ. '...') THEN
        s = s//' '//UTF8_ELLIPSIS//' '
        i = i + 3
        CYCLE charLoop
      END IF
    END IF
    SELECT CASE (t(i:i))
    CASE (':')
      s = s//UTF8_VDOTS
    CASE (ACHAR(1))
      s = s//UTF8_DDOTS
    CASE DEFAULT
      s = s//t(i:i)
    END SELECT
    i = i + 1
  END DO charLoop
END FUNCTION FancyDots

!----------------------------------------------------------------------------
!                                                                  HasCutLab
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns true if a cut has its own labels
!
! Compares the size of `lab` with `n`, if `lab` is allocated.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `lab` is allocated and has the size `n`
!
! See also: [[SetNextCut]]

PURE FUNCTION HasCutLab(lab, n) RESULT(ans)
  INTEGER(I4B), ALLOCATABLE, INTENT(IN) :: lab(:)
  !! numbers of the rows or columns
  INTEGER(I4B), INTENT(IN) :: n
  !! number of rows or columns of the matrix
  LOGICAL(LGT) :: ans
  !! true if `lab` is allocated and has the size `n`

  ans = .FALSE.
  IF (ALLOCATED(lab)) ans = SIZE(lab) .EQ. n
END FUNCTION HasCutLab

!----------------------------------------------------------------------------
!                                                                 TitleSpans
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Colors a title
!
! Gives the title the title style. Its last `titleinfo` characters get the
! info style.
!
! See also: [[AddSpan]]

SUBROUTINE TitleSpans(unit, row, c1, wt)
  INTEGER(I4B), INTENT(IN) :: unit
  !! unit number of the output
  INTEGER(I4B), INTENT(IN) :: row
  !! box row of the title
  INTEGER(I4B), INTENT(IN) :: c1
  !! first box column of the title
  INTEGER(I4B), INTENT(IN) :: wt
  !! number of characters of the title

  INTEGER(I4B) :: ni

  ni = MIN(titleinfo, wt)
  CALL AddSpan(unit, row, c1, c1 + wt - ni - 1, DISPCOLOR_TITLE)
  CALL AddSpan(unit, row, c1 + wt - ni, c1 + wt - 1, DISPCOLOR_INFO)
END SUBROUTINE TitleSpans

!----------------------------------------------------------------------------
!                                                                     CutBox
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds the dots of a cut to a box
!
! Replaces the last box of the unit by a larger one with dots.
!
! - The column of dots has the separator and `...`.
! - The row of dots has `:` at the right end of each column.
!
! It also updates the recorded layout of the matrix.
!
! See also: [[SetNextCut]]

SUBROUTINE CutBox(SE, boxp, colins, dcol)
  TYPE(BoxSettings_), INTENT(IN) :: SE
  !! settings of the item
  CHARACTER, POINTER, INTENT(INOUT) :: boxp(:, :)
  !! the box to cut, indexed as (column, row); it points to the new box on
  !! return
  INTEGER(I4B), INTENT(OUT) :: colins
  !! box column after which the cut adds its dots
  INTEGER(I4B), INTENT(OUT) :: dcol
  !! number of box columns that the cut adds; 0 for no cut

  CHARACTER, POINTER :: nb(:, :)
  TYPE(BoxList_), POINTER :: blp
  INTEGER(I4B) :: rc, cc, w, h, drow, rowcut, k, knew, i, j

  colins = 0
  dcol = 0
  rc = cutrow
  IF (rc .GE. laym) rc = 0
  cc = cutcol
  IF (cc .GE. layn) cc = 0
  IF (rc .EQ. 0 .AND. cc .EQ. 0) RETURN
  w = SIZE(boxp, 1)
  h = SIZE(boxp, 2)
  IF (cc .GT. 0) THEN
    colins = layce(cc)
    dcol = SE%lsep + 3
  END IF
  drow = 0
  rowcut = 0
  IF (rc .GT. 0) THEN
    drow = 1
    rowcut = layrow1 + rc - 1
  END IF
  ALLOCATE (nb(w + dcol, h + drow))
  nb = ' '
  rowLoop: DO k = 1, h
    knew = k
    IF (drow .GT. 0 .AND. k .GT. rowcut) knew = k + 1
    IF (dcol .EQ. 0) THEN
      nb(:, knew) = boxp(:, k)
      CYCLE rowLoop
    END IF
    nb(1:colins, knew) = boxp(1:colins, k)
    nb(colins + dcol + 1:w + dcol, knew) = boxp(colins + 1:w, k)
    IF (k .GE. layrow1 .AND. k .LE. layrow1 + laym - 1) THEN
      DO i = 1, SE%lsep
        nb(colins + i, knew) = SE%sep(i:i)
      END DO
      nb(colins + SE%lsep + 1:colins + dcol, knew) = '.'
    END IF
  END DO rowLoop
  IF (dcol .GT. 0) THEN
    laycs(cc + 1:) = laycs(cc + 1:) + dcol
    layce(cc + 1:) = layce(cc + 1:) + dcol
  END IF
  IF (drow .GT. 0) THEN
    layrowins = rowcut + 1
    DO j = 1, layn
      nb(layce(j), layrowins) = ':'
    END DO
  END IF
  blp => GetBoxList(SE%lun)
  DEALLOCATE (blp%lastbox%box)
  blp%lastbox%box => nb
  boxp => blp%lastbox%box
END SUBROUTINE CutBox

!----------------------------------------------------------------------------
!                                                                ColoredCuts
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Colors the dots of a cut
!
! Gives the dots that `CutBox` added the ellipsis style.
!
! See also: [[CutBox]]

SUBROUTINE ColoredCuts(unit, colins, dcol)
  INTEGER(I4B), INTENT(IN) :: unit
  !! unit number of the output
  INTEGER(I4B), INTENT(IN) :: colins
  !! box column after which the cut adds its dots
  INTEGER(I4B), INTENT(IN) :: dcol
  !! number of box columns that the cut adds; 0 for no cut

  INTEGER(I4B) :: k

  IF (dcol .GT. 0) THEN
    dotLoop: DO k = layrow1, layrow1 + laym - 1 + MIN(1, layrowins)
      IF (k .EQ. layrowins) CYCLE dotLoop
      CALL AddSpan(unit, k, colins + 1, colins + dcol, &
                   DISPCOLOR_ELLIPSIS)
    END DO dotLoop
  END IF
  IF (layrowins .GT. 0 .AND. layn .GT. 0) THEN
    CALL AddSpan(unit, layrowins, laycs(1), layce(layn), &
                 DISPCOLOR_ELLIPSIS)
  END IF
END SUBROUTINE ColoredCuts

!----------------------------------------------------------------------------
!                                                               ColoredCells
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Colors the special entries of a matrix
!
! Colors each entry that is negative, zero, NaN or Inf.
!
! See also: [[AddSpan]]

SUBROUTINE ColoredCells(SE, boxp)
  TYPE(BoxSettings_), INTENT(IN) :: SE
  !! settings of the item
  CHARACTER, INTENT(IN) :: boxp(:, :)
  !! characters of the box, indexed as (column, row)

  INTEGER(I4B) :: i, j, k, ck

  DO j = 1, layn
    DO i = 1, laym
      k = layrow1 + i - 1
      IF (layrowins .GT. 0 .AND. k .GE. layrowins) k = k + 1
      ck = GetEntryKind(IntToString(boxp(laycs(j):layce(j), k)), &
                        SE%zas(1:SE%lzas))
      IF (ck .NE. DISPCOLOR_CELL_PLAIN) THEN
        CALL AddSpan(SE%lun, k, laycs(j), layce(j), &
                     GetEntryStyle(ck))
      END IF
    END DO
  END DO
END SUBROUTINE ColoredCells

!----------------------------------------------------------------------------
!                                                                IsNumericEd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns true if an edit descriptor writes numbers
!
! Edit descriptors for text and logical values return false. So does the empty
! descriptor `()`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `ed` writes numbers

PURE FUNCTION IsNumericEd(ed) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: ed
  !! edit descriptor
  LOGICAL(LGT) :: ans
  !! true if `ed` writes numbers

  ans = SCAN(ed, 'AaLl') .EQ. 0 .AND. TRIM(ed) .NE. '()'
END FUNCTION IsNumericEd

!----------------------------------------------------------------------------
!                                                                    AddSpan
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a colored part to a box
!
! Colors the columns `c1` to `c2` of one row of the last box. Nothing happens
! if `c1` is larger than `c2`, or if the unit has no box.
!
! See also: [[BoxLine]]

SUBROUTINE AddSpan(unit, row, c1, c2, st)
  INTEGER(I4B), INTENT(IN) :: unit
  !! unit number of the output
  INTEGER(I4B), INTENT(IN) :: row
  !! box row
  INTEGER(I4B), INTENT(IN) :: c1
  !! first box column
  INTEGER(I4B), INTENT(IN) :: c2
  !! last box column
  TYPE(DisplayColorStyle_), INTENT(IN) :: st
  !! color style

  TYPE(BoxList_), POINTER :: blp
  TYPE(BoxNode_), POINTER :: p

  IF (c1 .GT. c2) RETURN
  blp => GetBoxList(unit)
  p => blp%lastbox
  IF (.NOT. ASSOCIATED(p)) RETURN
  IF (.NOT. ALLOCATED(p%spans)) THEN
    ALLOCATE (p%spans(16))
  ELSE IF (p%nspan .EQ. SIZE(p%spans)) THEN
    BLOCK
      TYPE(BoxSpan_), ALLOCATABLE :: tmp(:)
      ALLOCATE (tmp(2 * SIZE(p%spans)))
      tmp(1:p%nspan) = p%spans(1:p%nspan)
      CALL MOVE_ALLOC(tmp, p%spans)
    END BLOCK
  END IF
  p%nspan = p%nspan + 1
  p%spans(p%nspan) = BoxSpan_(row, c1, c2, st)
END SUBROUTINE AddSpan

!----------------------------------------------------------------------------
!                                                                    BoxLine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns one row of a box with its colors
!
! Returns the characters of the row `k`, with the escape codes of its spans.
!
! If two spans overlap, the one that starts further right is shortened.
!
! Returns:
!   s : CHARACTER(:), ALLOCATABLE - the row with its escape codes
!
! See also: [[AddSpan]], [[FancyDots]]

FUNCTION BoxLine(p, k, fancy, rowst) RESULT(s)
  TYPE(BoxNode_), INTENT(IN) :: p
  !! box to read
  INTEGER(I4B), INTENT(IN) :: k
  !! box row
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: fancy
  !! if true, the dots of a cut become Unicode ellipses; default is false
  TYPE(DisplayColorStyle_), OPTIONAL, INTENT(IN) :: rowst
  !! style of the text outside the spans; it also fills the blank colors of
  !! the spans
  CHARACTER(:), ALLOCATABLE :: s
  !! the row with its escape codes

  CHARACTER(SIZE(p%box, 1)) :: plain
  INTEGER(I4B) :: i, j, nk, pos, c1, c2, tmp
  INTEGER(I4B), ALLOCATABLE :: idx(:)
  LOGICAL(LGT) :: fy
  TYPE(DisplayColorStyle_) :: st

  plain = IntToString(p%box(:, k))
  fy = .FALSE.
  IF (PRESENT(fancy)) fy = fancy
  IF (p%nspan .EQ. 0 .AND. .NOT. PRESENT(rowst)) THEN
    s = plain
    RETURN
  END IF
  ! Spans of row k, sorted by insertion (few per row, mostly in order)
  IF (p%nspan .EQ. 0) THEN
    ALLOCATE (idx(0))
  ELSE
    idx = PACK([(i, i=1, p%nspan)], p%spans(1:p%nspan)%row .EQ. k)
  END IF
  nk = SIZE(idx)
  DO i = 2, nk
    tmp = idx(i)
    j = i - 1
    sortLoop: DO WHILE (j .GE. 1)
      IF (p%spans(idx(j))%c1 .LE. p%spans(tmp)%c1) EXIT sortLoop
      idx(j + 1) = idx(j)
      j = j - 1
    END DO sortLoop
    idx(j + 1) = tmp
  END DO
  s = ''
  pos = 1
  spanLoop: DO i = 1, nk
    c1 = MAX(p%spans(idx(i))%c1, pos)
    c2 = MIN(p%spans(idx(i))%c2, LEN(plain))
    IF (c1 .GT. c2) CYCLE spanLoop
    st = SpanStyle(p%spans(idx(i))%st)
    s = s//gap(plain(pos:c1 - 1))
    IF (fy .AND. IsDots(p%spans(idx(i))%st)) THEN
      s = s//ApplyColorStyle(FancyDots(plain(c1:c2)), st)
    ELSE
      s = s//ApplyColorStyle(plain(c1:c2), st)
    END IF
    pos = c2 + 1
  END DO spanLoop
  s = s//gap(plain(pos:))

CONTAINS

  FUNCTION SpanStyle(a) RESULT(b)
    ! The style a, with its blank colors taken from rowst
    TYPE(DisplayColorStyle_), INTENT(IN) :: a
    !! style of a span
    TYPE(DisplayColorStyle_) :: b
    !! the style, with its blank colors taken from `rowst`

    b = a
    IF (.NOT. PRESENT(rowst)) RETURN
    IF (LEN_TRIM(b%fg) .EQ. 0) b%fg = rowst%fg
    IF (LEN_TRIM(b%bg) .EQ. 0) b%bg = rowst%bg
  END FUNCTION SpanStyle

  FUNCTION gap(t) RESULT(g)
    ! Text outside the spans, in the style rowst if it is present
    CHARACTER(*), INTENT(IN) :: t
    !! text outside the spans
    CHARACTER(:), ALLOCATABLE :: g
    !! the text, in the style `rowst` if it is present

    IF (PRESENT(rowst) .AND. LEN(t) .GT. 0) THEN
      g = ApplyColorStyle(t, rowst)
    ELSE
      g = t
    END IF
  END FUNCTION gap

  PURE FUNCTION IsDots(a) RESULT(ans)
    ! a is the style of the dots of a cut
    TYPE(DisplayColorStyle_), INTENT(IN) :: a
    !! style of a span
    LOGICAL(LGT) :: ans
    !! true if `a` is the style of the dots of a cut

    ans = a%fg .EQ. DISPCOLOR_ELLIPSIS%fg .AND. &
          a%style .EQ. DISPCOLOR_ELLIPSIS%style
  END FUNCTION IsDots
END FUNCTION BoxLine

!----------------------------------------------------------------------------
!                                                             DisplayBoxList
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Writes the boxes of a unit
!
! Writes the boxes side by side, then deletes them.
!
! See also: [[ClearBoxList]], [[BoxLine]]

SUBROUTINE DisplayBoxList(unit, sep)
  INTEGER(I4B), INTENT(IN) :: unit
  !! unit number of the output
  CHARACTER(*), INTENT(IN) :: sep
  !! string between two boxes

  TYPE(BoxNode_), POINTER :: pfirst, p
  TYPE(BoxList_), POINTER :: blp
  INTEGER(I4B) :: k, nlines, h, w, ns

  blp => GetBoxList(unit)
  pfirst => blp%firstbox
  nlines = 0
  p => pfirst
  DO WHILE (ASSOCIATED(p))
    nlines = MAX(nlines, SIZE(p%box, 2))
    p => p%nextbox
  END DO
  DO k = 1, nlines
    p => pfirst
    ns = 0
    DO WHILE (ASSOCIATED(p))
      h = SIZE(p%box, 2)
      w = SIZE(p%box, 1)
      IF (k .LE. h) THEN
        SELECT CASE (unit)
        CASE (-1)
          CONTINUE
        CASE (-2)
          CALL WriteString(sep(1:ns)//BoxLine(p, k))
        CASE (-3)
          WRITE (*, '(2A)', advance='no') sep(1:ns), &
            BoxLine(p, k)
        CASE DEFAULT
          WRITE (unit, '(2A)', advance='no') sep(1:ns), &
            BoxLine(p, k)
        END SELECT
      ELSE
        SELECT CASE (unit)
        CASE (-1)
          CONTINUE
        CASE (-2)
          CALL WriteString(sep(1:ns)//REPEAT(' ', w))
        CASE (-3)
          WRITE (*, '(2A)', advance='no') sep(1:ns), &
            REPEAT(' ', w)
        CASE DEFAULT
          WRITE (unit, '(2A)', advance='no') sep(1:ns), &
            REPEAT(' ', w)
        END SELECT
      END IF
      p => p%nextbox
      ns = LEN(sep)
    END DO
    CALL DisplayNewLine(unit)
  END DO
  CALL ClearBoxList(unit)
END SUBROUTINE DisplayBoxList

!----------------------------------------------------------------------------
!                                                             DisplayNewLine
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Ends the current line of a unit
!
! The units `-1`, `-2` and `-3` have the meaning given in [[PutLine]].
!
! See also: [[PutLine]]

SUBROUTINE DisplayNewLine(unit)
  INTEGER(I4B), INTENT(IN) :: unit
  !! unit number of the output

  SELECT CASE (unit)
  CASE (-1)
    CONTINUE
  CASE (-2)
    CALL WriteNewLine
  CASE (-3)
    WRITE (*, *)
  CASE DEFAULT
    WRITE (unit, *)
  END SELECT
END SUBROUTINE DisplayNewLine

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE DisplayBoxUtility
