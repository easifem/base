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
! summary: This module has the settings, formats and boxes that are used by
!
! DisplayValue_Method and by the modules for each type, such as
! DisplayInt32_Method and DisplayReal64_Method. The public entities below
! are not exported to the user, because those modules are private.
!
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

!----------------------------------------------------------------------------
!                                                           DisplaySettings_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Settings used by DisplayValue and the utility procedures.

TYPE DisplaySettings_
  CHARACTER(6) :: advance = 'YES'
  CHARACTER(9) :: matsep = '   '
  CHARACTER(3) :: orient = 'COL'
  CHARACTER(9) :: sep = '  '
  CHARACTER(22) :: style = 'LEFT'
  ! 22 characters hold combined styles such as 'xUNDERLINE & NUMBER'
  CHARACTER(4) :: trim = 'AUTO'
  CHARACTER(9) :: zeroas = ''
  INTEGER :: digmax = 6
  INTEGER :: matseplen = 3
  INTEGER :: seplen = 2
  INTEGER :: unit = DEFAULT_UNIT
  INTEGER :: zaslen = 0
  CHARACTER(6) :: color = 'NEVER'
  !! ANSI colors: 'AUTO', 'ALWAYS' or 'NEVER'
  CHARACTER(5) :: layout = 'PLAIN'
  !! 'CARD' or 'PLAIN'; Display writes cards only where colors are on
  CHARACTER(6) :: shape = 'AUTO'
  !! ends of the parts of a card: 'AUTO', 'ROUND' or 'SQUARE'
END TYPE DisplaySettings_

!----------------------------------------------------------------------------
!                                                          ToStringSettings_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Settingss used by function ToString

TYPE ToStringSettings_
  CHARACTER(10) :: ifmt = 'I0'
  CHARACTER(16) :: rfmt = '1PG12.5'
  ! 'SP,1P,G20.11E3' has length 14 and is about max
  CHARACTER(9) :: sep = ', '
  INTEGER :: seplen = 2
  CHARACTER(3) :: trimb = 'YES'
  CHARACTER(4) :: trimz = 'G'
END TYPE ToStringSettings_

!----------------------------------------------------------------------------
!                                                               BoxSettings_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Settings used (privately) by DisplayValue and the utility
!          procedures, in the variable SE.
!
TYPE BoxSettings_
  CHARACTER(22) :: ed
  CHARACTER(9) :: sep, tsty, zas
  CHARACTER(1) :: tch
  INTEGER :: lun, dmx, w, d, lsep, lzas, m1, n1, adv
  LOGICAL :: trm, number, vec, row, gedit
END TYPE BoxSettings_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE(DisplaySettings_) :: DEFSET
!$OMP THREADPRIVATE(DEFSET)
!! Current default settings for DisplayValue
TYPE(DisplaySettings_) :: FACTORY_SETTINGS
!$OMP THREADPRIVATE(FACTORY_SETTINGS)
!! Original (factory) settings for DisplayValue
TYPE(ToStringSettings_), SAVE :: tosset0
!$OMP THREADPRIVATE(tosset0)
!! Current settings for ToString
TYPE(ToStringSettings_) :: tosfac
!$OMP THREADPRIVATE(tosfac)
!! Factory settings for ToString

CHARACTER(*), PARAMETER :: errormsg = 'Illegal format'

!----------------------------------------------------------------------------
!                                                                  BoxSpan_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Box span
!
! Columns c1 to c2 of row `row` of a box are written in style `st`
!
TYPE BoxSpan_
  INTEGER :: row = 0
  INTEGER :: c1 = 0
  INTEGER :: c2 = 0
  TYPE(DisplayColorStyle_) :: st
END TYPE BoxSpan_

!----------------------------------------------------------------------------
!                                                                   BoxNode_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: A box is the character representation of a printed item
!
TYPE BoxNode_
  CHARACTER, POINTER :: box(:, :)
  ! Colored parts of the box, written by DisplayBoxList;
  ! nspan of them are used, the array grows by doubling
  TYPE(BoxSpan_), ALLOCATABLE :: spans(:)
  INTEGER :: nspan = 0
  TYPE(BoxNode_), POINTER :: nextbox => NULL()
END TYPE BoxNode_

!----------------------------------------------------------------------------
!                                                                   BoxList_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: There is one list of boxes associated with each logical unit
!
TYPE BoxList_
  INTEGER :: unit = 1
  TYPE(BoxNode_), POINTER :: firstbox => NULL()
  TYPE(BoxNode_), POINTER :: lastbox => NULL()
  TYPE(BoxList_), POINTER :: nextboxlist => NULL()
END TYPE BoxList_

TYPE(BoxList_), POINTER :: firstboxlist => NULL()

! Style of the whole next box, set by SetNextStyle
TYPE(DisplayColorStyle_) :: nextboxstyle
LOGICAL :: nextboxstyled = .FALSE.

! Rows and columns after which the next box is cut, set by SetNextCut
INTEGER :: cutrow = 0, cutcol = 0
! Row and column labels of the next box, for the style NUMBER
INTEGER, ALLOCATABLE :: cutrlab(:), cutclab(:)
! Number of characters at the end of the next title written as info
INTEGER :: titleinfo = 0

! The next box is written as a card, set by SetNextCard:
! cardhead is its header line, cardfoot its line of chips (may be empty)
LOGICAL :: cardon = .FALSE., cardround = .FALSE.
CHARACTER(:), ALLOCATABLE :: cardhead, cardfoot

! Layout of the matrix in the last box made by PrepareBox:
! m rows from box row layrow1, column j in box columns laycs(j):layce(j).
! layrowins is the box row of dots that a cut inserted, or 0.
INTEGER :: layrow1 = 0, laym = 0, layn = 0, layrowins = 0
INTEGER, ALLOCATABLE :: laycs(:), layce(:)
!$OMP THREADPRIVATE(firstboxlist)
!$OMP THREADPRIVATE(nextboxstyle, nextboxstyled, cutrow, cutcol)
!$OMP THREADPRIVATE(cutrlab, cutclab, titleinfo)
!$OMP THREADPRIVATE(layrow1, laym, layn, layrowins, laycs, layce)
!$OMP THREADPRIVATE(cardon, cardround, cardhead, cardfoot)
! Each thread has its own box lists, so threads do not share them

CONTAINS

!----------------------------------------------------------------------------
!                                                       CheckDisplaySettings
!----------------------------------------------------------------------------

! Checks the display settings in `DEFSET`.
! Each illegal value is reported and replaced by its default.
! The fields `trim`, `color`, `layout` and `shape` are made upper
! case.

SUBROUTINE CheckDisplaySettings()
  CHARACTER(9) :: tsty
  CHARACTER :: tch
  LOGICAL :: number, ok, dmxerr, orierr, styerr, adverr
  LOGICAL :: trmerr, colerr, layerr, shperr
  CHARACTER(6), PARAMETER :: ADVOK(3) = ['NO    ', 'YES   ', 'DOUBLE']
  CHARACTER(4), PARAMETER :: TRMOK(3) = ['YES ', 'NO  ', 'AUTO']
  TYPE(DisplaySettings_) :: ds

  ds = DEFSET
  CALL GetStyles(ds%style, tsty, tch, number, ok)
  styerr = .NOT. ok
  dmxerr = ds%DIGMAX .LT. 1 .OR. ds%DIGMAX .GT. 89
  orierr = ALL(ds%orient .NE. ['ROW', 'COL'])
  adverr = ALL(ds%advance .NE. ADVOK)
  trmerr = ALL(UpperString(ds%trim) .NE. TRMOK)
  colerr = .NOT. IsColorMode(UpperString(ds%color))
  IF (dmxerr) DEFSET%digmax = 6
  IF (orierr) DEFSET%orient = 'COL'
  IF (styerr) DEFSET%style = 'LEFT'
  IF (adverr) DEFSET%advance = 'YES'
  IF (trmerr) DEFSET%trim = 'AUTO'
  IF (.NOT. trmerr) DEFSET%trim = UpperString(ds%trim)
  IF (trmerr) CALL DisplayErrorMsg( &
    'SetDisplaySettings: error, illegal trim: ' &
    //TRIM(ds%trim)//', set to "AUTO"')
  IF (colerr) DEFSET%color = 'NEVER'
  IF (.NOT. colerr) DEFSET%color = UpperString(ds%color)
  IF (colerr) CALL DisplayErrorMsg( &
    'SetDisplaySettings: error, illegal color: ' &
    //TRIM(ds%color)//', set to "NEVER"')
  layerr = UpperString(ds%layout) .NE. 'CARD' .AND. UpperString(ds%layout) &
           .NE. 'PLAIN'
  shperr = .NOT. IsCardShape(UpperString(ds%shape))
  DEFSET%layout = UpperString(ds%layout)
  DEFSET%shape = UpperString(ds%shape)
  IF (layerr) DEFSET%layout = 'PLAIN'
  IF (shperr) DEFSET%shape = 'AUTO'
  IF (layerr) CALL DisplayErrorMsg( &
    'SetDisplaySettings: error, illegal layout: ' &
    //TRIM(ds%layout)//', set to "PLAIN"')
  IF (shperr) CALL DisplayErrorMsg( &
    'SetDisplaySettings: error, illegal shape: ' &
    //TRIM(ds%shape)//', set to "AUTO"')
  !
  IF (dmxerr) CALL &
    DisplayErrorMsg('SetDisplaySettings: error, illegal digmax '// &
                    '(must be 1-89), set to 6')
  IF (orierr) CALL &
    DisplayErrorMsg('SetDisplaySettings: error, illegal orient: '// &
                    TRIM(ds%orient)//', set to "COL"')
  IF (styerr) CALL &
    DisplayErrorMsg('SetDisplaySettings: error, illegal style: '// &
                    TRIM(ds%style)//', set to "LEFT"')
  IF (adverr) CALL &
    DisplayErrorMsg('SetDisplaySettings: error, illegal advance: '// &
                    TRIM(ds%advance)//', set to "YES"')
END SUBROUTINE CheckDisplaySettings

!----------------------------------------------------------------------------
!                                                                 NumberRows
!----------------------------------------------------------------------------

! Returns true if the rows of the box are numbered.
! A vector written as one row gets no row numbers.

FUNCTION NumberRows(SE) RESULT(nbr)
  TYPE(BoxSettings_), INTENT(IN) :: SE
  LOGICAL ::  nbr
  nbr = .FALSE.
  IF (.NOT. SE%number) RETURN
  IF (SE%vec .AND. SE%row) RETURN
  nbr = .TRUE.
END FUNCTION NumberRows

!----------------------------------------------------------------------------
!                                                                 NumberCols
!----------------------------------------------------------------------------

! Returns true if the columns of the box are numbered.
! A vector written as one column gets no column numbers.

FUNCTION NumberCols(SE) RESULT(nbr)
  TYPE(BoxSettings_), INTENT(in) :: SE
  LOGICAL nbr
  nbr = .FALSE.
  IF (.NOT. SE%number) RETURN
  IF (SE%vec .AND. .NOT. SE%row) RETURN
  nbr = .TRUE.
END FUNCTION NumberCols

!----------------------------------------------------------------------------
!                                                                 PrepareBox
!----------------------------------------------------------------------------

! Creates the box of an `m` by `n` matrix with its title.
! It writes the row and column numbers into the box, if the style
! has `NUMBER`.
! It returns the row `lin1` where the matrix starts and the column
! `wleft` before it.
! It records the layout of the matrix for `FinishBox`.

SUBROUTINE PrepareBox(title, SE, m, n, wid, widp, lin1, wleft, boxp)
  CHARACTER(*), INTENT(in) :: title ! The title to use for the matrix
  TYPE(BoxSettings_), INTENT(in) :: SE ! Settings
  INTEGER, INTENT(in) :: m ! Row count of matrix
  INTEGER, INTENT(in) :: n ! Column count of matrix
  INTEGER, INTENT(INOUT) :: wid(:) ! widths of columns in matrix
  INTEGER, INTENT(out) :: widp(:)
  ! widths of columns in box (max(wid, width of col nums))
  INTEGER, INTENT(out) :: lin1
  ! Row number where matrix begins (tsty='left' 0, 'pad' 1, 'underline' 2)
  INTEGER, INTENT(out) :: wleft
  ! Number of spaces on left of matrix (when tsty is left or title long)
  CHARACTER, POINTER :: boxp(:, :) ! The box

  INTEGER wt, wa
  ! Char count of title, idth of matrix in characters (wbox = lm + wa + rm)
  INTEGER wbox, wrow
  ! Width of box in characters, width of row numbers in characters
  INTEGER lm ! Left margin
  INTEGER h, ws
  ! Height of box in characters, length of column separator
  INTEGER m1, n1, i ! lower bounds (for numbering), index
  CHARACTER(RANGE(0) + 2) sn(2), row_nums(m), col_nums(n)
  CHARACTER(10) fmt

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
  ! rm = 0                     wt = wbox                     lm = rm = 0, wleft = wrow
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
        WRITE (col_nums, fmt) (/(i, i=n1, n1 + n - 1)/)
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
      CALL ReplaceFormatWidth(fmt, wrow - ws) ! to create e.g. 'I5' from 'I0'
      IF (HasCutLab(cutrlab, m)) THEN
        WRITE (row_nums, fmt) cutrlab + (m1 - 1)
      ELSE
        WRITE (row_nums, fmt) (/(i, i=m1, m1 + m - 1)/)
      END IF
    END IF
  END IF
  wa = MAX(0, n - 1) * ws + SUM(widp)
  SELECT CASE (UpperString(SE%tsty))
  CASE ('LEFT'); lin1 = 1; wbox = wt + wrow + wa; h = MAX(1, m); lm = wt
  CASE ('PAD'); lin1 = 2; wbox = MAX(wt, wa + wrow); h = m + 1; lm = &
 MAX(0, (wt - wa - wrow) / 2)
  CASE ('UNDERLINE'); lin1 = 3; wbox = MAX(wt, wa + wrow); h = m + 2; &
 lm = MAX(0, (wt - wa - wrow) / 2)
  CASE default; lin1 = 1; wbox = 0; h = 0; lm = 0 ! should not happen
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
  IF (ALLOCATED(laycs)) DEALLOCATE (laycs, layce)
  ALLOCATE (laycs(n), layce(n))
  DO i = 1, n
    laycs(i) = wleft + SUM(widp(1:i - 1)) + (i - 1) * ws + 1
    layce(i) = laycs(i) + widp(i) - 1
  END DO
END SUBROUTINE PrepareBox

!----------------------------------------------------------------------------
!                                                                  CopyToBox
!----------------------------------------------------------------------------

! Copies the strings `s` into one column of the box `boxp`,
! from the row `lin1`.
! `nblj` blanks are skipped on the left of each string.
! `wleft` is moved to the last character column written.

SUBROUTINE CopyToBox(s, lin1, widj, widpj, nblj, boxp, wleft)
  CHARACTER(*), INTENT(in) :: s(:) ! the strings to copy
  INTEGER, INTENT(in) :: lin1, widj
  ! first line in box to copy to, width of column
  INTEGER, INTENT(in) :: nblj, widpj
  ! number of blank characters to trim from left of s, offset to next col
  CHARACTER, INTENT(INOUT) :: boxp(:, :) ! the box to accept the column
  INTEGER, INTENT(INOUT) :: wleft
  ! number of char-columns in box already written to
  INTEGER i, j
  wleft = wleft + widpj - widj
  ! forall(i = 1:widj, j=1:size(s)) boxp(wleft+i, j+lin1-1) = s(j)(i+nblj:i+nblj)
  DO CONCURRENT(i=1:widj, j=1:SIZE(s))
    boxp(wleft + i, j + lin1 - 1) = s(j) (i + nblj:i + nblj)
  END DO
  wleft = wleft + widj
END SUBROUTINE CopyToBox

!----------------------------------------------------------------------------
!                                                               CopySepToBox
!----------------------------------------------------------------------------

! Copies the column separator `sep` into `m` rows of the box
! `boxp`, from the row `lin1`.
! `wleft` is moved past the separator.

SUBROUTINE CopySepToBox(sep, m, lin1, boxp, wleft)
  CHARACTER(*), INTENT(in) :: sep
  INTEGER, INTENT(in) :: m, lin1
  CHARACTER, INTENT(INOUT) :: boxp(:, :)
  INTEGER, INTENT(INOUT) :: wleft
  INTEGER i, j
  ! forall(i = 1:len(sep), j=1:m) boxp(wleft+i, j+lin1-1) = sep(i:i)
  DO CONCURRENT(i=1:LEN(sep), j=1:m)
    boxp(wleft + i, j + lin1 - 1) = sep(i:i)
  END DO
  wleft = wleft + LEN(sep)
END SUBROUTINE CopySepToBox

!----------------------------------------------------------------------------
!                                                     CopyColumnNumbersToBox
!----------------------------------------------------------------------------

! Copies the column numbers `s` into the row `lin1` of the box
! `boxp`, above their columns.
! `lin1` is moved to the next row.

SUBROUTINE CopyColumnNumbersToBox(s, wleft, wid, widp, lsep, boxp, lin1)
  CHARACTER(*), INTENT(in) :: s(:)
  ! strings with left-adjusted column numbers
  INTEGER, INTENT(in) :: wleft ! char positions on left of 1st col
  INTEGER, INTENT(in) :: wid(:) ! widths of columns in matrix
  INTEGER, INTENT(in) :: widp(:)
  ! widths of columns in box (max(wid, width of col nums))
  INTEGER, INTENT(in) :: lsep ! width of column separator
  CHARACTER, INTENT(INOUT) :: boxp(:, :) ! receives the numbers
  INTEGER, INTENT(INOUT) :: lin1 ! line number in box to copy to
  INTEGER ls(SIZE(s)), rmargmax, k, i, lmargin, j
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

! Finishes the box of a matrix: it adds the title, the cut of
! `SetNextCut` and the colors.
! The box is written as a card if `SetNextCard` asked for one.
! Otherwise the boxes of the unit are written if `advance` is on.

SUBROUTINE FinishBox(title, SE, boxp)
  CHARACTER(*), INTENT(in) :: title ! The title to use for the matrix
  TYPE(BoxSettings_), INTENT(in) :: SE ! Settings
  CHARACTER, POINTER :: boxp(:, :) ! The box; a cut replaces it
  !
  INTEGER i, wt, w, wpadright, wpadleft
  ! index, width of title, width of box and spacing on either side of it
  INTEGER lin1 ! line to put left title
  INTEGER colins, dcol
  ! a cut inserts dcol columns after box column colins
  LOGICAL :: usecard  ! write the box as a card
  !
  colins = 0
  dcol = 0
  IF (CUTROW .GT. 0 .OR. CUTCOL .GT. 0) CALL CutBox(SE, boxp, colins, dcol)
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
    ELSE ! tsty == 'UNDERLINE'
      boxp(:, 2) = SE%tch
    END IF
  END IF
  IF (IsColorEnabled(DEFSET%color, SE%lun)) THEN
    IF (nextboxstyled) THEN
      DO i = 1, SIZE(boxp, 2)
        CALL AddSpan(SE%lun, i, 1, w, nextboxstyle)
      END DO
    ELSE IF (WT .GT. 0) THEN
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
  IF (usecard) CALL WriteCard(SE, boxp, colins, dcol)
  CALL ResetNext
  IF (usecard) THEN
    CALL ClearBoxList(SE%lun)
  ELSE IF (SE%ADV .GE. 1) THEN
    CALL DisplayBoxList(SE%lun, DEFSET%matsep(1:DEFSET%matseplen))
  END IF
  IF (SE%ADV .GE. 2) CALL DisplayNewLine(SE%lun)
END SUBROUTINE FinishBox

!----------------------------------------------------------------------------
!                                                           FindRealEditDesc
!----------------------------------------------------------------------------

! Returns the edit descriptor `edesc` of a real matrix whose
! entries have exponents from `expm` to `exp`.
! It is F editing if the exponents fit in `dmx` digits, otherwise
! ES editing.
! `flen` is the field width and `ndec` the number of decimals.
! `posit` is true if no entry is negative.

SUBROUTINE FindRealEditDesc(exp, expm, dmx, edesc, flen, ndec, posit)
  INTEGER, INTENT(in) :: expm, dmx
  INTEGER, INTENT(INOUT) :: exp
  CHARACTER(14), INTENT(out) :: edesc
  INTEGER, INTENT(out) :: flen, ndec
  LOGICAL, INTENT(in) :: posit
  INTEGER :: neg, nxp
  exp = MAX(exp, expm)
  neg = 1
  IF (EXP .LT. DMX .AND. EXP .GE. -1) THEN
    IF (posit .OR. EXP .GT. MAX(0, expm)) neg = 0
    edesc = '(SS,Fxx.yy)'
    ndec = MAX(0, dmx - exp - 1)
    flen = neg + 2 + ndec + MAX(0, exp) ! -X.YYYYY (2 covers X and .)
    WRITE (edesc(6:10), '(SS,I2,".",I2)') flen, ndec
  ELSE
    IF (posit) neg = 0
    IF (ABS(exp) .GT. 999) THEN; nxp = 4
    ELSEIF (ABS(exp) .GT. 99) THEN; nxp = 3
    ELSEIF (ABS(exp) .GT. 9) THEN; nxp = 2
    ELSE; nxp = 1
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

! Reads the width `w` and the decimals `d` of the format `fmt`,
! such as `F8.2` or `I5` (then `d = 0`).
! `fmt1` returns `fmt` as `(SS,F8.2)`.
! An illegal `fmt` gives `w = -1`.
! `gedit` is true for `G` editing.

PURE SUBROUTINE ReadFormat(fmt, fmt1, w, d, gedit)
  CHARACTER(*), INTENT(in) :: fmt ! e.g. fmt = F 8.2
  CHARACTER(*), INTENT(out) :: fmt1 ! returns '(SS,F8.2)'
  CHARACTER ch
  INTEGER, INTENT(out) :: w, d
  LOGICAL, INTENT(out) :: gedit
  INTEGER :: k0, k1, k2, k3, k4
  CALL RemoveFormatBlanks(fmt, fmt1)
  w = -1; d = 0; gedit = .FALSE.
  k1 = VERIFY(fmt1(2:), '0123456789') + 1
  IF (K1 .EQ. 0) RETURN ! only digits
  k2 = VERIFY(fmt1(k1:), 'ABDEFGILNOPSZabdefgilnopsz,') + k1 - 1
  ! , for "1P,G12.3"
  IF (K2 .LE. K1) RETURN ! no letter or only letters
  ch = UpperString(fmt1(k2 - 1:k2 - 1))
  IF (CH .EQ. ',') THEN ! deal with SS,1PG13.5
    k0 = k2
    k1 = VERIFY(fmt1(k0:), '0123456789') + k0 - 1
    IF (K1 .EQ. 0) RETURN
    k2 = VERIFY(fmt1(k1:), 'ABDEFGILNOPSZabdefgilnopsz,') + k1 - 1
    IF (K2 .LE. K1) RETURN
    ch = UpperString(fmt1(k2 - 1:k2 - 1))
  END IF
  gedit = CH .EQ. 'G' .OR. CH .EQ. 'g'
  k3 = VERIFY(fmt1(k2:), '0123456789') + k2 - 1
  IF (K3 .EQ. K2) RETURN ! no digits
  READ (fmt1(k2:k3 - 1), *) w
  IF (K3 .GT. LEN(fmt1)) RETURN
  IF (fmt1(k3:k3) .NE. '.') RETURN ! not . after w
  k4 = VERIFY(fmt1(k3 + 1:), '0123456789') + k3
  IF (K4 .EQ. K3 + 1) RETURN ! no digits
  READ (fmt1(k3 + 1:k4 - 1), *) d
END SUBROUTINE ReadFormat

!----------------------------------------------------------------------------
!                                                         ReplaceFormatWidth
!----------------------------------------------------------------------------

! Replaces the width of the format `fmt` by `wnew`, for example
! `(F0.3)` by `(F5.3)`.
! A width above 999 is set to 999.

PURE SUBROUTINE ReplaceFormatWidth(fmt, wnew)
  CHARACTER(*), INTENT(INOUT) :: fmt
  INTEGER, INTENT(in) :: wnew
  INTEGER :: k0, k1, k2, k3
  CHARACTER(3) rw
  k1 = VERIFY(fmt(2:), '0123456789') + 1
  k2 = VERIFY(fmt(k1:), 'ABDEFGILNOPSZabdefgilnopsz,') + k1 - 1
  IF (K2 .EQ. K1) RETURN ! no letter
  IF (fmt(k2 - 1:k2 - 1) .EQ. ',') THEN ! Handle (SS,1PF10.3)
    k0 = k2
    k1 = VERIFY(fmt(k0:), '0123456789') + 1
    IF (K1 .EQ. 0) RETURN
    k2 = VERIFY(fmt(k1:), 'ABDEFGILNOPSZabdefgilnopsz,') + k1 - 1
    IF (K2 .LE. K1) RETURN
  END IF
  k3 = VERIFY(fmt(k2:), '0123456789') + k2 - 1
  IF (K3 .EQ. K2) RETURN ! no digits
  WRITE (rw, '(SS,I0)') MIN(999, wnew)
  fmt = fmt(1:k2 - 1)//TRIM(rw)//fmt(k3:)
END SUBROUTINE ReplaceFormatWidth

!----------------------------------------------------------------------------
!                                                             GetBoxSettings
!----------------------------------------------------------------------------

! Reads the optional arguments of `DisplayValue` into the settings `SE`.
! Absent arguments take their value from `DEFSET`.
! Illegal values are reported and replaced by a default.

SUBROUTINE GetBoxSettings(SE, title, shapex, fmt, advance, lbound, &
                          seperator, style, trim, unit, orient, zeroas, &
                          digmax)
  TYPE(BoxSettings_), INTENT(out) :: SE
  CHARACTER(*), INTENT(in) :: title
  INTEGER, INTENT(in) :: shapex(:)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt
  INTEGER, INTENT(in), OPTIONAL :: unit, digmax, LBOUND(:)
  CHARACTER(*), INTENT(in), OPTIONAL :: advance, seperator, style, &
                                        zeroas, trim, orient
  LOGICAL ok
  !
  CHARACTER(22) ed
  CHARACTER(9) sep, tsty, zas
  CHARACTER(1) tch
  CHARACTER(6) advchr
  INTEGER lun, dmx, w, d, lsep, lzas, m1, n1, adv
  LOGICAL trm, number, vec, row, is_scalar, gedit
  !
  vec = (SIZE(shapex) .EQ. 1)
  is_scalar = SIZE(shapex) .EQ. 0
  IF (vec .AND. PRESENT(orient)) THEN
    SELECT CASE (UpperString(orient))
    CASE ('ROW'); row = .TRUE.
    CASE ('COL'); row = .FALSE.
    CASE default; 
      CALL DisplayErrorMsg('DisplayValue: error, wrong value of orient: '// &
                           orient(1:LEN_TRIM(orient))//', using "COL"')
      row = .FALSE.
    END SELECT
  ELSEIF (vec) THEN
    row = DEFSET%ORIENT .EQ. 'ROW'
  ELSE
    row = .FALSE.
  END IF
  IF (PRESENT(fmt)) THEN
    CALL ReadFormat(fmt, ed, w, d, gedit)
  ELSE
    ed = '()'
    w = -1; d = 0; gedit = .FALSE.
  END IF
  IF (PRESENT(unit)) THEN
    lun = unit
  ELSE
    lun = DEFSET%unit
  END IF
  IF (.NOT. PRESENT(digmax)) THEN
    dmx = DEFSET%digmax
  ELSEIF (PRESENT(fmt)) THEN
    CALL &
      DisplayErrorMsg('DisplayValue: error, both FMT and DIGMAX present, '// &
                      'ignoring DIGMAX')
    dmx = 1
  ELSEIF (DIGMAX .LT. 1 .OR. DIGMAX .GT. 89) THEN
    CALL DisplayErrorMsg('DisplayValue: error, digmax must be >= 1 and '// &
                         '< 90, using 6')
    dmx = 6
  ELSE
    dmx = digmax
  END IF
  IF (PRESENT(advance)) THEN
    advchr = UpperString(advance)
  ELSE
    advchr = DEFSET%advance
  END IF
  SELECT CASE (TrimString(advchr))
  CASE ('NO'); adv = 0
  CASE ('YES'); adv = 1
  CASE ('DOUBLE'); adv = 2
  CASE default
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
            .AND. .NOT. PRESENT(FMT)
    END IF
  ELSEIF (W .EQ. 0) THEN
    trm = .TRUE.
  ELSE
    trm = DEFSET%TRIM .EQ. 'YES' .OR. DEFSET%TRIM .EQ. 'AUTO' .AND. &
          .NOT. PRESENT(FMT)
  END IF
  IF (PRESENT(seperator)) THEN
    sep = seperator
    ! sep has 9 characters; a longer separator is cut,
    ! as in SetDisplaySettings
    lsep = MIN(9, LEN(seperator))
  ELSE
    sep = DEFSET%sep
    lsep = DEFSET%seplen
  END IF
  IF (PRESENT(style)) THEN
    CALL GetStyles(style, tsty, tch, number, ok)
    IF (.NOT. ok) CALL &
      DisplayErrorMsg('DisplayValue: error, illegal style: '// &
                      style//'. Using default instead')
  ELSE
    CALL GetStyles(DEFSET%style, tsty, tch, number, ok)
  END IF
  IF (TITLE .EQ. '') tsty = 'LEFT'
  IF (is_scalar) number = .FALSE.
  IF (PRESENT(zeroas)) THEN
    zas = zeroas
    ! zas has 9 characters; a longer zeroas is cut, as in SetDisplaySettings
    lzas = MIN(9, LEN(zeroas))
  ELSE
    zas = DEFSET%zeroas
    lzas = DEFSET%zaslen
  END IF
  IF (W .GT. 0) lzas = MIN(w, lzas)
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
    ELSEIF (SIZE(lbound) .GE. 2) THEN
      m1 = LBOUND(1)
      n1 = LBOUND(2)
    END IF
  END IF
  SE = BoxSettings_(ed, sep, tsty, zas, tch, lun, dmx, w, d, lsep, lzas, &
                    m1, n1, adv, trm, number, vec, row, gedit)
CONTAINS
  FUNCTION TrimString(s) RESULT(t)
    CHARACTER(*), INTENT(in) :: s
    CHARACTER(LEN_TRIM(s)) :: t
    INTRINSIC trim
    t = TRIM(s)
  END FUNCTION TrimString
END SUBROUTINE GetBoxSettings

!----------------------------------------------------------------------------
!                                                                  GetStyles
!----------------------------------------------------------------------------

! Splits the style `style` into its parts.
! `tsty` is `LEFT`, `PAD` or `UNDERLINE`, and `tch` the character
! of `xPAD` or `xUNDERLINE`.
! `number` is true if the style has `NUMBER`.
! `ABOVE` gives `PAD` with a blank.
! `ok` is false for an illegal style.

SUBROUTINE GetStyles(style, tsty, tch, number, ok)
  CHARACTER(*), INTENT(in) :: style
  CHARACTER(9), INTENT(out) :: tsty
  CHARACTER(1), INTENT(out) :: tch
  LOGICAL, INTENT(out) :: number, ok
  INTEGER kamp, i, nsty
  CHARACTER(LEN(style)) :: sty(2)
  CHARACTER(9), PARAMETER :: LPUA(4) = (/'LEFT     ', 'PAD      ', &
                                         'UNDERLINE', 'ABOVE    '/)
  CHARACTER(9), PARAMETER :: PU(2) = (/'PAD      ', 'UNDERLINE'/)
  kamp = SCAN(UpperString(style), '&')
  ok = .TRUE.
  IF (KAMP .GT. 0) THEN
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
    ELSEIF (sty(i) .EQ. 'ABOVE') THEN
      tsty = 'PAD'
      tch = ' '
    ELSEIF (ANY(sty(i) .EQ. LPUA)) THEN
      tsty = sty(i)
    ELSEIF (ANY(sty(i) (2:) .EQ. PU)) THEN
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

! Replaces the zeros in `s`, where `maskz` is true, by `zas`.
! `zas` is aligned on the decimal point if it has one, otherwise
! right adjusted.
! It also writes NaN, -Inf and +Inf where `masknan`, `maskminf`
! and `maskinf` are true.
! Loops replace `MERGE` because of bugs in some compilers.

SUBROUTINE ReplaceZeroNaNInf(s, zas, maskz, masknan, maskminf, maskinf)
  CHARACTER(*), INTENT(INOUT) :: s(:)
  LOGICAL, INTENT(in) :: maskz(:), masknan(:), maskinf(:), maskminf(:)
  CHARACTER(*), INTENT(in) :: zas
  OPTIONAL :: masknan, maskminf, maskinf
  CHARACTER(LEN(s)) z, nan, minf, inf
  INTEGER w, wz, n, i, k, zasdot
  w = LEN(s)
  wz = LEN(zas)
  n = SIZE(maskz)
  IF (wz .NE. 0 .AND. WZ .LE. W) THEN ! zas not empty and not too wide
    zasdot = INDEX(zas, '.')
    z = ''
    IF (ZASDOT .GT. 0) THEN
      DO i = 1, n
        IF (maskz(i)) EXIT
      END DO
      IF (I .LE. N) THEN ! some zeros
        k = INDEX(s(i), '.')
        IF (K .EQ. 0 .OR. ZASDOT .GT. K .OR. wz - &
            ZASDOT .GT. W - k) THEN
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
    IF (W .GE. 4) THEN
      nan = REPEAT(' ', w - 4)//' NaN'
      minf = REPEAT(' ', w - 4)//'-Inf'
      inf = REPEAT(' ', w - 4)//'+Inf'
    ELSEIF (W .EQ. 3) THEN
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

! Returns `s` in upper case.

PURE FUNCTION UpperString(s) RESULT(su)
  CHARACTER(*), INTENT(in) :: s
  CHARACTER(LEN(s)) su
  CHARACTER(26), PARAMETER :: ll = 'abcdefghijklmnopqrstuvwxyz', &
                              ul = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
  INTEGER i, k
  su = s
  DO i = 1, LEN(s)
    k = INDEX(ll, s(i:i))
    IF (K .GT. 0) su(i:i) = ul(k:k)
  END DO
END FUNCTION UpperString

!----------------------------------------------------------------------------
!                                                         RemoveFormatBlanks
!----------------------------------------------------------------------------

! Returns `fmt` without blanks, as `(SS,fmt)`, in `fmt1`.
! The caller makes `fmt1` long enough.

PURE SUBROUTINE RemoveFormatBlanks(fmt, fmt1)
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(*), INTENT(out) :: fmt1
  INTEGER i, j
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

! Returns the number of nonblank characters in `s`.

PURE FUNCTION LastNonBlank(s) RESULT(n)
  CHARACTER(*), INTENT(in) :: s
  INTEGER i, n
  n = 0
  DO i = 1, LEN(s)
    IF (s(i:i) .NE. ' ') n = n + 1
  END DO
END FUNCTION LastNonBlank

!----------------------------------------------------------------------------
!                                                            DisplayErrorMsg
!----------------------------------------------------------------------------

! Writes the error message `s` on the default unit.

SUBROUTINE DisplayErrorMsg(s)
  CHARACTER(*), INTENT(in) :: s
  INTEGER wleft
  CHARACTER(1), POINTER :: boxp(:, :)
  wleft = 0
  CALL NewBox(DEFAULT_UNIT, 1, LEN(s), boxp)
  CALL CopyToBox((/s/), lin1=1, widj=LEN(s), widpj=LEN(s), nblj=0, &
                 boxp=boxp, wleft=wleft)
  CALL DisplayBoxList(DEFAULT_UNIT, sep='')
END SUBROUTINE DisplayErrorMsg
! *********************************** END OF GENERAL PROCEDURES *********************************

! ************************************* ToString PROCEDURES *************************************

!----------------------------------------------------------------------------
!                                                      CheckToStringSettings
!----------------------------------------------------------------------------

! Checks the settings of `ToString` in `tosset0`.
! Each illegal value is reported and replaced by its factory
! value.

SUBROUTINE CheckToStringSettings
  TYPE(ToStringSettings_) ts
  INTEGER wi, wr, d
  CHARACTER(MAX(LEN(tosset0%rfmt), LEN(tosset0%ifmt)) + 5) fmt1
  LOGICAL gedit
  ts = tosset0
  IF (ALL(ts%trimb .NE. (/'YES', 'NO '/))) tosset0%trimb = tosfac%trimb
  IF (ALL(ts%trimz .NE. (/'NONE', 'ALL ', 'G   '/))) tosset0%trimz = &
    tosfac%trimz
  CALL ReadFormat(tosset0%rfmt, fmt1, wr, d, gedit)
  CALL ReadFormat(tosset0%ifmt, fmt1, wi, d, gedit)
  IF (WR .LT. 0) tosset0%rfmt = tosfac%rfmt
  IF (WI .LT. 0) tosset0%ifmt = tosfac%ifmt
  IF (ALL(ts%trimb .NE. (/'YES ', 'NO  ', 'AUTO'/))) CALL DisplayErrorMsg( &
    'SetToStringSettings: error, illegal trimb: '// &
    TRIM(ts%trimb)//', set to '//TRIM(tosfac%trimb))
  IF (ALL(ts%trimz .NE. (/'NONE', 'ALL ', 'G   '/))) CALL DisplayErrorMsg( &
    'SetToStringSettings: error, illegal trimz: '// &
    TRIM(ts%trimz)//', set to '//TRIM(tosfac%trimz))
  IF (WR .LT. 0) CALL DisplayErrorMsg( &
    'SetToStringSettings: error, illegal rfmt: '// &
    TRIM(ts%rfmt)//', set to '//TRIM(tosfac%rfmt))
  IF (WI .LT. 0) CALL DisplayErrorMsg( &
    'SetToStringSettings: error, illegal ifmt: '// &
    TRIM(ts%ifmt)//', set to '//TRIM(tosfac%ifmt))
END SUBROUTINE CheckToStringSettings

!----------------------------------------------------------------------------
!                                                             TrimScalarReal
!----------------------------------------------------------------------------

! Trims the trailing zeros, and a decimal point left alone, from
! the fraction of `sa`.
! For example `52.2000E12` becomes `52.2E12`.
! Whether it trims depends on `tosset0`, `gedit` and `w`.

PURE SUBROUTINE TrimScalarReal(sa, gedit, w)
  CHARACTER(*), INTENT(INOUT) :: sa
  LOGICAL, INTENT(in) :: gedit
  INTEGER, INTENT(in) :: w
  INTEGER k, k2, k3
  IF (tosset0%TRIMB .EQ. 'YES' .OR. W .EQ. 0) sa = ADJUSTL(sa)
  IF (tosset0%TRIMZ .EQ. 'ALL' .OR. tosset0%TRIMZ .EQ. 'G' .AND. &
      gedit) THEN
    k = SCAN(sa, '.')
    IF (K .GT. 0) THEN
      k2 = VERIFY(sa(k + 1:), '0123456789') + k
      IF (K2 .EQ. K) k2 = LEN(sa) + 1
      k3 = VERIFY(sa(k:k2 - 1), '0.', back=.TRUE.) + k - 1
      sa(k3 + 1:) = sa(k2:)
    END IF
  END IF
END SUBROUTINE TrimScalarReal

!----------------------------------------------------------------------------
!                                                                   TrimReal
!----------------------------------------------------------------------------

! Trims the trailing zeros from the fraction of each string in
! `sa`, as `TrimScalarReal` does.

PURE SUBROUTINE TrimReal(sa, gedit, w)
  CHARACTER(*), INTENT(INOUT) :: sa(:)
  LOGICAL, INTENT(in) :: gedit
  INTEGER, INTENT(in) :: w
  INTEGER i
  IF (tosset0%TRIMB .EQ. 'YES' .OR. W .EQ. 0) sa = ADJUSTL(sa)
  IF (tosset0%TRIMZ .EQ. 'ALL' .OR. tosset0%TRIMZ .EQ. 'G' .AND. &
      gedit) THEN
    DO i = 1, SIZE(sa) ! trim trailing zeros from fractional part
      CALL TrimScalarReal(sa(i), gedit, w)
    END DO
  END IF
END SUBROUTINE TrimReal

!----------------------------------------------------------------------------
!                                                                JoinStrings
!----------------------------------------------------------------------------

! Joins the trimmed strings `sa` into `st`, separated by the
! separator of `SetToStringSettings`.

PURE SUBROUTINE JoinStrings(sa, st)
  CHARACTER(*), INTENT(in) :: sa(:)
  CHARACTER(*), INTENT(out) :: st
  INTEGER :: i, k, n, sepl
  sepl = tosset0%seplen
  k = 0
  DO i = 1, SIZE(sa)
    IF (K .GT. 0) st(k + 1:k + sepl) = tosset0%sep(1:sepl)
    IF (K .GT. 0) k = k + sepl
    n = LEN_TRIM(sa(i))
    st(k + 1:k + n) = TRIM(sa(i))
    k = k + n
  END DO
END SUBROUTINE JoinStrings

!----------------------------------------------------------------------------
!                                                         JoinComplexStrings
!----------------------------------------------------------------------------

! Joins complex numbers into `st`, separated by the separator of
! `SetToStringSettings`.
! Each number is written as `sar sgn sai` followed by `i`.

PURE SUBROUTINE JoinComplexStrings(sar, sgn, sai, st)
  CHARACTER(*), INTENT(in) :: sar(:), sai(:), sgn(*)
  CHARACTER(*), INTENT(out) :: st
  INTEGER :: i, k, n, sepl
  sepl = tosset0%seplen
  k = 0
  DO i = 1, SIZE(sar)
    IF (K .GT. 0) st(k + 1:k + sepl) = tosset0%sep(1:sepl)
    IF (K .GT. 0) k = k + sepl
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

! ********************************* END OF ToString PROCEDURES *********************************

! *********************************** BOX-PACKAGE **********************************************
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

! Returns the list of boxes of `unit`.
! A new empty list is started if the unit has none.

FUNCTION GetBoxList(unit) RESULT(p)
  INTEGER, INTENT(in) :: unit
  TYPE(BoxList_), POINTER :: p
  p => firstboxlist
  DO WHILE (ASSOCIATED(p))
    IF (p%UNIT .EQ. UNIT) RETURN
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

! Deallocates the boxes of `unit` and removes its list.

SUBROUTINE ClearBoxList(unit)
  INTEGER, INTENT(in) :: unit
  TYPE(BoxNode_), POINTER :: p, q
  TYPE(BoxList_), POINTER :: blp, prev
  NULLIFY (prev)
  blp => firstboxlist
  searchLoop: DO WHILE (ASSOCIATED(blp))
    IF (blp%UNIT .EQ. UNIT) EXIT searchLoop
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

! Creates a blank box of `m` rows and `n` columns at the end of
! the list of `unit`.
! `boxp` points to the new box.

SUBROUTINE NewBox(unit, m, n, boxp)
  CHARACTER, POINTER :: boxp(:, :)
  INTEGER, INTENT(in) :: unit, m, n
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

! Returns the characters of `a` as one string.

FUNCTION IntToString(a) RESULT(s)
  CHARACTER, INTENT(in) :: a(:)
  CHARACTER(SIZE(a)) s
  INTEGER i
  DO i = 1, SIZE(a)
    s(i:i) = a(i)
  END DO
END FUNCTION IntToString

!----------------------------------------------------------------------------
!                                                               SetNextStyle
!----------------------------------------------------------------------------

! Writes the next box that `FinishBox` completes in the style
! `st`, if colors are on for its unit.
! Its title gets no other style.

SUBROUTINE SetNextStyle(st)
  TYPE(DisplayColorStyle_), INTENT(in) :: st
  nextboxstyle = st
  nextboxstyled = .TRUE.
END SUBROUTINE SetNextStyle

!----------------------------------------------------------------------------
!                                                                 SetNextCut
!----------------------------------------------------------------------------

! Cuts the next matrix box after the row `rowcut` and the column
! `colcut`, with a row and a column of dots.
! Zero means no cut.
! `rowlab` and `collab` are the numbers of its rows and columns
! for the style `NUMBER`.
! The last `ninfo` characters of its title are info.

SUBROUTINE SetNextCut(rowcut, colcut, rowlab, collab, ninfo)
  INTEGER, INTENT(in) :: rowcut, colcut
  INTEGER, OPTIONAL, INTENT(in) :: rowlab(:), collab(:), ninfo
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

! Writes the next box as a card, if colors are on for its unit,
! it advances, and no other box waits on its unit.
! `head` is the header line and `foot` the line of chips, with
! their escape codes. An empty `foot` has no line.
! `round` gives round ends to the bands of the rows.

SUBROUTINE SetNextCard(head, foot, round)
  CHARACTER(*), INTENT(in) :: head, foot
  LOGICAL, INTENT(in) :: round
  cardon = .TRUE.
  cardround = round
  cardhead = head
  cardfoot = foot
END SUBROUTINE SetNextCard

!----------------------------------------------------------------------------
!                                                                  CardReady
!----------------------------------------------------------------------------

! Returns true if the box that `FinishBox` completes is written
! as a card.

FUNCTION CardReady(SE) RESULT(ans)
  TYPE(BoxSettings_), INTENT(in) :: SE
  LOGICAL :: ans
  ans = cardon .AND. SE%ADV .GE. 1 .AND. (.NOT. nextboxstyled)
  IF (ans) ans = IsColorEnabled(DEFSET%color, SE%lun)
  IF (ans) ans = OnlyBox(SE%lun)
END FUNCTION CardReady

!----------------------------------------------------------------------------
!                                                                  ResetNext
!----------------------------------------------------------------------------

! Forgets the settings for the next box: style, cut and card.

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

! Returns true if the last box of `unit` is its only box.

FUNCTION OnlyBox(unit) RESULT(ans)
  INTEGER, INTENT(in) :: unit
  LOGICAL :: ans
  TYPE(BoxList_), POINTER :: blp
  blp => GetBoxList(unit)
  ans = ASSOCIATED(blp%firstbox, blp%lastbox)
END FUNCTION OnlyBox

!----------------------------------------------------------------------------
!                                                              IsItemWaiting
!----------------------------------------------------------------------------

! Returns true if a box waits on `unit`: an item was displayed with
! `advance = "NO"`, and no item after it has advanced.
! It does not start a list of boxes, unlike `GetBoxList`.

FUNCTION IsItemWaiting(unit) RESULT(ans)
  INTEGER, INTENT(in) :: unit
  LOGICAL :: ans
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

! Adds the spans of the column numbers of a card, in row 1.
! Above the cut it writes dots.

SUBROUTINE ColNumSpans(SE, boxp, colins, dcol)
  TYPE(BoxSettings_), INTENT(in) :: SE
  CHARACTER, POINTER, INTENT(in) :: boxp(:, :)
  INTEGER, INTENT(in) :: colins, dcol  ! the cut of CutBox
  INTEGER :: w
  w = SIZE(boxp, 1)
  IF (DCOL .GT. 0) THEN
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

! Adds the spans of the row and column numbers of a card, and the
! dots of the cut in the number columns.

SUBROUTINE CardSpans(SE, boxp, colins, dcol)
  TYPE(BoxSettings_), INTENT(in) :: SE
  CHARACTER, POINTER, INTENT(in) :: boxp(:, :)
  INTEGER, INTENT(in) :: colins, dcol  ! the cut of CutBox
  INTEGER :: k, klast, gw, unit
  LOGICAL :: hascol
  unit = SE%lun
  hascol = NumberCols(SE)
  klast = layrow1 + laym - 1 + MIN(1, layrowins)
  IF (hascol) CALL ColNumSpans(SE, boxp, colins, dcol)
  gw = 0
  IF (LAYN .GT. 0) gw = laycs(1) - 1
  IF (LAYROWINS .GT. 0) THEN
    IF (GW .GT. SE%lsep) boxp(gw - SE%lsep, layrowins) = ':'
    IF (DCOL .GT. 0) boxp(colins + SE%lsep + 2, layrowins) = ACHAR(1)
  END IF
  IF (NumberRows(SE) .AND. GW .GT. 0) THEN
    DO k = layrow1, klast
      IF (K .EQ. LAYROWINS) THEN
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

! Writes the last box of `SE%lun` as a card: the header line, a
! box with rounded corners, the entries with every second row on
! a band, and the chips.
! A blank line follows the card.

SUBROUTINE WriteCard(SE, boxp, colins, dcol)
  TYPE(BoxSettings_), INTENT(in) :: SE
  CHARACTER, POINTER, INTENT(in) :: boxp(:, :)
  INTEGER, INTENT(in) :: colins, dcol  ! the cut of CutBox
  TYPE(BoxList_), POINTER :: blp
  TYPE(BoxNode_), POINTER :: p
  INTEGER :: h, w, c, k, klast, unit
  LOGICAL :: hascol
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
    IF (hascol .AND. K .EQ. 1) THEN
      CALL PutLine(unit, CardRow(' '//BoxLine(p, k, &
                                              .TRUE.)//' ', w + 2, &
                                 c))
      CALL PutLine(unit, CardRow(' '//ApplyColorStyle(REPEAT(UTF8_DASH, w), &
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
  IF (SE%ADV .GE. 2) CALL PutLine(unit, '')
CONTAINS
  FUNCTION IsZebra(k) RESULT(ans)
    ! Row k is an entry row with an even number
    INTEGER, INTENT(in) :: k
    LOGICAL :: ans
    INTEGER :: idata
    ans = .FALSE.
    IF (K .LT. LAYROW1 .OR. K .GT. KLAST .OR. K .EQ. LAYROWINS) RETURN
    idata = k - layrow1 + 1
    IF (LAYROWINS .GT. 0 .AND. K .GT. LAYROWINS) idata = idata - 1
    ans = MOD(idata, 2) .EQ. 0
  END FUNCTION IsZebra
END SUBROUTINE WriteCard

!----------------------------------------------------------------------------
!                                                                    CardRow
!----------------------------------------------------------------------------

! Returns a line of a card: the side of the box, two blanks, `s`
! of width `ws` padded to the width `c`, two blanks and the side
! of the box.

FUNCTION CardRow(s, ws, c) RESULT(ans)
  CHARACTER(*), INTENT(in) :: s
  INTEGER, INTENT(in) :: ws, c
  CHARACTER(:), ALLOCATABLE :: ans
  ans = ApplyColorStyle(UTF8_VLINE, CARD_BORDER)//'  '//s// &
        REPEAT(' ', MAX(0, c - ws))//'  '// &
        ApplyColorStyle(UTF8_VLINE, CARD_BORDER)
END FUNCTION CardRow

!----------------------------------------------------------------------------
!                                                                    PutLine
!----------------------------------------------------------------------------

! Writes the line `s` on `unit`.
! The unit -1 discards it, -2 uses `WriteString` and -3 is the
! asterisk unit.

SUBROUTINE PutLine(unit, s)
  INTEGER, INTENT(in) :: unit
  CHARACTER(*), INTENT(in) :: s
  SELECT CASE (unit)
  CASE (-1)
    CONTINUE
  CASE (-2)
    CALL WriteString(s)
    CALL WriteNewLine
  CASE (-3)
    WRITE (*, '(A)') s
  CASE default
    WRITE (unit, '(A)') s
  END SELECT
END SUBROUTINE PutLine

!----------------------------------------------------------------------------
!                                                                  FancyDots
!----------------------------------------------------------------------------

! Returns the dots of a cut in Unicode.
! `...` becomes an ellipsis between blanks, `:` a vertical
! ellipsis and `ACHAR(1)` a diagonal ellipsis.

PURE FUNCTION FancyDots(t) RESULT(s)
  CHARACTER(*), INTENT(in) :: t
  CHARACTER(:), ALLOCATABLE :: s
  INTEGER :: i
  s = ''
  i = 1
  charLoop: DO WHILE (I .LE. LEN(t))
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
    CASE default
      s = s//t(i:i)
    END SELECT
    i = i + 1
  END DO charLoop
END FUNCTION FancyDots

!----------------------------------------------------------------------------
!                                                                  HasCutLab
!----------------------------------------------------------------------------

! Returns true if the labels `lab` are set for `n` rows or
! columns.

PURE FUNCTION HasCutLab(lab, n) RESULT(ans)
  INTEGER, ALLOCATABLE, INTENT(in) :: lab(:)
  INTEGER, INTENT(in) :: n
  LOGICAL :: ans
  ans = .FALSE.
  IF (ALLOCATED(lab)) ans = SIZE(lab) .EQ. N
END FUNCTION HasCutLab

!----------------------------------------------------------------------------
!                                                                 TitleSpans
!----------------------------------------------------------------------------

! Adds the spans of a title of `wt` characters, from the column
! `c1` of `row`.
! Its last `titleinfo` characters get the info style.

SUBROUTINE TitleSpans(unit, row, c1, wt)
  INTEGER, INTENT(in) :: unit, row, c1, wt
  INTEGER :: ni
  ni = MIN(titleinfo, wt)
  CALL AddSpan(unit, row, c1, c1 + wt - ni - 1, DISPCOLOR_TITLE)
  CALL AddSpan(unit, row, c1 + wt - ni, c1 + wt - 1, DISPCOLOR_INFO)
END SUBROUTINE TitleSpans

!----------------------------------------------------------------------------
!                                                                     CutBox
!----------------------------------------------------------------------------

! Inserts the cut of `SetNextCut` into the last box of
! `SE%lun`.
! The column of dots is the separator and `...`, after the column
! `cutcol`.
! The row of dots has `:` at the right end of each column.
! The layout of the matrix is updated.

SUBROUTINE CutBox(SE, boxp, colins, dcol)
  TYPE(BoxSettings_), INTENT(in) :: SE
  CHARACTER, POINTER :: boxp(:, :)
  INTEGER, INTENT(out) :: colins ! dots are inserted after this column
  INTEGER, INTENT(out) :: dcol ! number of inserted box columns
  CHARACTER, POINTER :: nb(:, :)
  TYPE(BoxList_), POINTER :: blp
  INTEGER :: rc, cc, w, h, drow, rowcut, k, knew, i, j
  colins = 0
  dcol = 0
  rc = cutrow
  IF (RC .GE. LAYM) rc = 0
  cc = cutcol
  IF (CC .GE. LAYN) cc = 0
  IF (RC .EQ. 0 .AND. CC .EQ. 0) RETURN
  w = SIZE(boxp, 1)
  h = SIZE(boxp, 2)
  IF (CC .GT. 0) THEN
    colins = layce(cc)
    dcol = SE%lsep + 3
  END IF
  drow = 0
  rowcut = 0
  IF (RC .GT. 0) THEN
    drow = 1
    rowcut = layrow1 + rc - 1
  END IF
  ALLOCATE (nb(w + dcol, h + drow))
  nb = ' '
  rowLoop: DO k = 1, h
    knew = k
    IF (DROW .GT. 0 .AND. K .GT. ROWCUT) knew = k + 1
    IF (DCOL .EQ. 0) THEN
      nb(:, knew) = boxp(:, k)
      CYCLE rowLoop
    END IF
    nb(1:colins, knew) = boxp(1:colins, k)
    nb(colins + dcol + 1:w + dcol, knew) = boxp(colins + 1:w, k)
    IF (K .GE. LAYROW1 .AND. K .LE. LAYROW1 + laym - 1) THEN
      DO i = 1, SE%lsep
        nb(colins + i, knew) = SE%sep(i:i)
      END DO
      nb(colins + SE%lsep + 1:colins + dcol, knew) = '.'
    END IF
  END DO rowLoop
  IF (DCOL .GT. 0) THEN
    laycs(cc + 1:) = laycs(cc + 1:) + dcol
    layce(cc + 1:) = layce(cc + 1:) + dcol
  END IF
  IF (DROW .GT. 0) THEN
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

! Adds the spans of the dots that `CutBox` inserted.

SUBROUTINE ColoredCuts(unit, colins, dcol)
  INTEGER, INTENT(in) :: unit, colins, dcol
  INTEGER :: k
  IF (DCOL .GT. 0) THEN
    dotLoop: DO k = layrow1, layrow1 + laym - 1 + MIN(1, layrowins)
      IF (K .EQ. LAYROWINS) CYCLE dotLoop
      CALL AddSpan(unit, k, colins + 1, colins + dcol, &
                   DISPCOLOR_ELLIPSIS)
    END DO dotLoop
  END IF
  IF (LAYROWINS .GT. 0 .AND. LAYN .GT. 0) THEN
    CALL AddSpan(unit, layrowins, laycs(1), layce(layn), &
                 DISPCOLOR_ELLIPSIS)
  END IF
END SUBROUTINE ColoredCuts

!----------------------------------------------------------------------------
!                                                               ColoredCells
!----------------------------------------------------------------------------

! Adds a span to each negative, zero, NaN or Inf entry of the
! matrix in the box `boxp`.

SUBROUTINE ColoredCells(SE, boxp)
  TYPE(BoxSettings_), INTENT(in) :: SE
  CHARACTER, INTENT(in) :: boxp(:, :)
  INTEGER :: i, j, k, ck
  DO j = 1, layn
    DO i = 1, laym
      k = layrow1 + i - 1
      IF (LAYROWINS .GT. 0 .AND. K .GE. LAYROWINS) k = k + 1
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

! Returns true if the edit descriptor `ed` writes numbers, not
! text or logicals.

PURE FUNCTION IsNumericEd(ed) RESULT(ans)
  CHARACTER(*), INTENT(in) :: ed
  LOGICAL :: ans
  ans = SCAN(ed, 'AaLl') .EQ. 0 .AND. TRIM(ed) .NE. '()'
END FUNCTION IsNumericEd

!----------------------------------------------------------------------------
!                                                                    AddSpan
!----------------------------------------------------------------------------

! Adds a span in the style `st` to the last box of `unit`: the
! columns `c1` to `c2` of `row`.
! The array of spans grows by doubling.

SUBROUTINE AddSpan(unit, row, c1, c2, st)
  INTEGER, INTENT(in) :: unit, row, c1, c2
  TYPE(DisplayColorStyle_), INTENT(in) :: st
  TYPE(BoxList_), POINTER :: blp
  TYPE(BoxNode_), POINTER :: p
  IF (C1 .GT. C2) RETURN
  blp => GetBoxList(unit)
  p => blp%lastbox
  IF (.NOT. ASSOCIATED(p)) RETURN
  IF (.NOT. ALLOCATED(p%spans)) THEN
    ALLOCATE (p%spans(16))
  ELSE IF (p%NSPAN .EQ. SIZE(p%spans)) THEN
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

! Returns the row `k` of the box `p`, with the escape codes of
! its spans.
! The spans of the row are sorted by their first column.
! A span that overlaps an earlier one is shortened.
! With `fancy`, the dots of a cut are Unicode ellipses.
! `rowst` colors the text outside the spans, and fills the blank
! colors of the spans.

FUNCTION BoxLine(p, k, fancy, rowst) RESULT(s)
  TYPE(BoxNode_), INTENT(in) :: p
  INTEGER, INTENT(in) :: k
  LOGICAL, OPTIONAL, INTENT(in) :: fancy
  TYPE(DisplayColorStyle_), OPTIONAL, INTENT(in) :: rowst
  CHARACTER(:), ALLOCATABLE :: s
  CHARACTER(SIZE(p%box, 1)) :: plain
  INTEGER :: i, j, nk, pos, c1, c2, tmp
  INTEGER, ALLOCATABLE :: idx(:)
  LOGICAL :: fy
  TYPE(DisplayColorStyle_) :: st
  plain = IntToString(p%box(:, k))
  fy = .FALSE.
  IF (PRESENT(fancy)) fy = fancy
  IF (p%NSPAN .EQ. 0 .AND. .NOT. PRESENT(rowst)) THEN
    s = plain
    RETURN
  END IF
  ! Spans of row k, sorted by insertion (few per row, mostly in order)
  IF (p%NSPAN .EQ. 0) THEN
    ALLOCATE (idx(0))
  ELSE
    idx = PACK([(i, i=1, p%nspan)], p%spans(1:p%nspan)%ROW .EQ. K)
  END IF
  nk = SIZE(idx)
  DO i = 2, nk
    tmp = idx(i)
    j = i - 1
    sortLoop: DO WHILE (J .GE. 1)
      IF (p%spans(idx(j))%C1 .LE. P%spans(tmp)%c1) EXIT sortLoop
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
    IF (C1 .GT. C2) CYCLE spanLoop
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
    TYPE(DisplayColorStyle_), INTENT(in) :: a
    TYPE(DisplayColorStyle_) :: b
    b = a
    IF (.NOT. PRESENT(rowst)) RETURN
    IF (LEN_TRIM(b%fg) .EQ. 0) b%fg = rowst%fg
    IF (LEN_TRIM(b%bg) .EQ. 0) b%bg = rowst%bg
  END FUNCTION SpanStyle
  FUNCTION gap(t) RESULT(g)
    ! Text outside the spans, in the style rowst if it is present
    CHARACTER(*), INTENT(in) :: t
    CHARACTER(:), ALLOCATABLE :: g
    IF (PRESENT(rowst) .AND. LEN(t) .GT. 0) THEN
      g = ApplyColorStyle(t, rowst)
    ELSE
      g = t
    END IF
  END FUNCTION gap
  PURE FUNCTION IsDots(a) RESULT(ans)
    ! a is the style of the dots of a cut
    TYPE(DisplayColorStyle_), INTENT(in) :: a
    LOGICAL :: ans
    ans = a%FG .EQ. DISPCOLOR_ELLIPSIS%fg .AND. &
          a%STYLE .EQ. DISPCOLOR_ELLIPSIS%style
  END FUNCTION IsDots
END FUNCTION BoxLine

!----------------------------------------------------------------------------
!                                                             DisplayBoxList
!----------------------------------------------------------------------------

! Writes the boxes of `unit` side by side, separated by `sep`,
! then deallocates them.

SUBROUTINE DisplayBoxList(unit, sep)
  INTEGER, INTENT(in) :: unit
  TYPE(BoxNode_), POINTER :: pfirst, p
  TYPE(BoxList_), POINTER :: blp
  INTEGER k, nlines, h, w, ns
  CHARACTER(*), INTENT(in) :: sep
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
      IF (K .LE. H) THEN
        SELECT CASE (unit)
        CASE (-1)
          CONTINUE
        CASE (-2)
          CALL WriteString(sep(1:ns)//BoxLine(p, k))
        CASE (-3)
          WRITE (*, '(2A)', advance='no') sep(1:ns), &
            BoxLine(p, k)
        CASE default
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
        CASE default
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

! Ends the current line on `unit`.

SUBROUTINE DisplayNewLine(unit)
  INTEGER, INTENT(in) :: unit
  SELECT CASE (unit)
  CASE (-1); CONTINUE
  CASE (-2); CALL WriteNewLine
  CASE (-3); WRITE (*, *)
  CASE default; WRITE (unit, *)
  END SELECT
END SUBROUTINE DisplayNewLine

!   subroutine print_boxes
!     ! Print info on all boxes (used for debug purposes)
!     integer :: k
!     type(BoxList_), pointer :: bl
!     type(BoxNode_), pointer :: p
!     bl => firstboxlist
!     write(*,'("BOXES:")')
!     do while (associated(bl))
!       write(*,'("UNIT=",SS,I0,":")') bl%unit
!       p => bl%firstbox
!       k = 1
!       do while(associated(p))
!         write(*,'("  box ",SS,I0,", size=(",I0,",",I0,")")') k, shape(p%box)
!         k = k+1
!         p => p%nextbox
!       enddo
!       bl => bl%nextboxlist
!     enddo
!   end subroutine print_boxes

! ******************************** END OF BOX-PACKAGE *******************************

END MODULE DisplayBoxUtility
