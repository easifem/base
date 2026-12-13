! DISPMODULE, A FORTRAN 95 MODULE FOR PRETTY-PRINTING MATRICES.
! Version number 1.03 16-February-2009. This version published as Algorithm 892 in ACM TOMS.
!
! NOTE: THE MAIN MODULE, DISPMODULE, IS LATER IN THIS FILE.
!
! The usage documentation for DISPMODULE is in a separate document, that exists
! in several formats:
!
!   dispmodule_userman.doc   Word 2003 doc file
!   dispmodule_userman.pdf   PDF file
!   dispmodule_userman.html  HTML file
!   dispmodule_userman.txt   Text file

MODULE DISPMODULE_UTIL
! Dispmodule_util contains utilities that are used by Dispmodule, and the add-on modules
! disp_i1mod, disp_i2mod,..., disp_l1mod and disp_r16mod. Note that the entities that are
! declared public below are not exported to the user. The private statements in dispmodule and
! the add-on modules prevent that from happening.

USE DISPCARDMODULE, ONLY: CARD_BORDER
USE DISPCARDMODULE, ONLY: CARD_COLNUM
USE DISPCARDMODULE, ONLY: CARD_ROWNUM
USE DISPCARDMODULE, ONLY: CARD_RULE
USE DISPCARDMODULE, ONLY: CARD_ZEBRA
USE DISPCARDMODULE, ONLY: CARD_ZEBRA_BG
USE DISPCARDMODULE, ONLY: UTF8_BL
USE DISPCARDMODULE, ONLY: UTF8_BR
USE DISPCARDMODULE, ONLY: UTF8_DASH
USE DISPCARDMODULE, ONLY: UTF8_DDOTS
USE DISPCARDMODULE, ONLY: UTF8_ELLIPSIS
USE DISPCARDMODULE, ONLY: UTF8_HLINE
USE DISPCARDMODULE, ONLY: UTF8_TL
USE DISPCARDMODULE, ONLY: UTF8_TR
USE DISPCARDMODULE, ONLY: UTF8_VDOTS
USE DISPCARDMODULE, ONLY: UTF8_VLINE
USE DISPCARDMODULE, ONLY: card_cap
USE DISPCARDMODULE, ONLY: card_shapeok
USE DISPCARDMODULE, ONLY: dispwidth
USE DISPCOLORMODULE, ONLY: DISPCOLOR_CELL_PLAIN
USE DISPCOLORMODULE, ONLY: DISPCOLOR_ELLIPSIS
USE DISPCOLORMODULE, ONLY: DISPCOLOR_INFO
USE DISPCOLORMODULE, ONLY: DISPCOLOR_RULE
USE DISPCOLORMODULE, ONLY: DISPCOLOR_TITLE
USE DISPCOLORMODULE, ONLY: dispcolor_apply
USE DISPCOLORMODULE, ONLY: dispcolor_cellstyle
USE DISPCOLORMODULE, ONLY: dispcolor_classify
USE DISPCOLORMODULE, ONLY: dispcolor_enabled
USE DISPCOLORMODULE, ONLY: dispcolor_modeok
USE DISPCOLORMODULE, ONLY: dispcolor_style
USE putstrmodule
IMPLICIT NONE

! ***************** PUBLIC ENTITIES (ONLY PUBLIC TO DISPMODULE, NOT TO USER PROGRAMS) *****************
PRIVATE

PUBLIC :: disp_settings, defset, factory_settings, tosset0, tosfac, errormsg, tostring_settings
PUBLIC :: nnblk, upper, readfmt, replace_w, trim_real, get_SE, preparebox, copytobox, boxlist, boxnode
PUBLIC :: copyseptobox, finishbox, tostring_get_complex, disp_errmsg, tostring_get, find_editdesc_real
PUBLIC :: check_settings, tostring_check_settings, replace_zeronaninf, settings, trim_s_real
PUBLIC :: disp_style_next, disp_cut_next, disp_card_next

! *********************************** GENERAL DECLARATIONS ********************************************
TYPE disp_settings
  ! Settings used by subroutine disp and the utility procedures.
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
END TYPE disp_settings

TYPE tostring_settings
  ! Settings used by function tostring.
  CHARACTER(10) :: ifmt = 'I0'
  CHARACTER(16) :: rfmt = '1PG12.5' ! 'SP,1P,G20.11E3' has length 14 and is about max
  CHARACTER(9) :: sep = ', '
  INTEGER :: seplen = 2
  CHARACTER(3) :: trimb = 'YES'
  CHARACTER(4) :: trimz = 'G'
END TYPE tostring_settings

TYPE settings
  ! Settings used (privately) by disp and the utility procedures, in the variable SE.
  CHARACTER(22) ed
  CHARACTER(9) sep, tsty, zas
  CHARACTER(1) tch
  INTEGER lun, dmx, w, d, lsep, lzas, m1, n1, adv
  LOGICAL trm, number, vec, row, gedit
END TYPE settings

TYPE(disp_settings) :: DEFSET
!$OMP THREADPRIVATE(DEFSET)
!! Current default settings for disp
TYPE(disp_settings) :: FACTORY_SETTINGS
!$OMP THREADPRIVATE(FACTORY_SETTINGS)
!! Original (factory) settings for disp
TYPE(tostring_settings), SAVE :: tosset0
!$OMP THREADPRIVATE(tosset0)
!! Current settings for tostring
TYPE(tostring_settings) :: tosfac
!$OMP THREADPRIVATE(tosfac)
!! Factory settings for tostring

CHARACTER(*), PARAMETER :: errormsg = 'Illegal format'

! ********************* BOX-PACKAGE DECLARATIONS (SEE EXPLANATION ABOUT BOX-PACKAGE BELOW) *****************
TYPE boxspan
  ! Columns c1 to c2 of row `row` of a box are written in style `st`
  INTEGER :: row = 0, c1 = 0, c2 = 0
  TYPE(dispcolor_style) :: st
END TYPE boxspan
!
TYPE boxnode
  ! A box is the character representation of a printed item
  CHARACTER, POINTER :: box(:, :)
  ! Colored parts of the box, written by dispboxlist;
  ! nspan of them are used, the array grows by doubling
  TYPE(boxspan), ALLOCATABLE :: spans(:)
  INTEGER :: nspan = 0
  TYPE(boxnode), POINTER :: nextbox => NULL()
END TYPE boxnode
!
TYPE boxlist
  ! There is one list of boxes associated with each logical unit
  INTEGER :: unit = 1
  TYPE(boxnode), POINTER :: firstbox => NULL()
  TYPE(boxnode), POINTER :: lastbox => NULL()
  TYPE(boxlist), POINTER :: nextboxlist => NULL()
END TYPE boxlist
!
TYPE(boxlist), POINTER :: firstboxlist => NULL()

! Style of the whole next box, set by disp_style_next
TYPE(dispcolor_style) :: nextboxstyle
LOGICAL :: nextboxstyled = .FALSE.

! Rows and columns after which the next box is cut, set by disp_cut_next
INTEGER :: cutrow = 0, cutcol = 0
! Row and column labels of the next box, for the style NUMBER
INTEGER, ALLOCATABLE :: cutrlab(:), cutclab(:)
! Number of characters at the end of the next title written as info
INTEGER :: titleinfo = 0

! The next box is written as a card, set by disp_card_next:
! cardhead is its header line, cardfoot its line of chips (may be empty)
LOGICAL :: cardon = .FALSE., cardround = .FALSE.
CHARACTER(:), ALLOCATABLE :: cardhead, cardfoot

! Layout of the matrix in the last box made by preparebox:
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
! ************************ END OF BOX-PACKAGE DECLARATIONS ******************************

CONTAINS

! ***************************** GENERAL PROCEDURES **************************************
SUBROUTINE check_settings()
  ! Sanity check of display settings
  CHARACTER(9) :: tsty
  CHARACTER tch
  LOGICAL number, ok, dmxerr, orierr, styerr, adverr
  LOGICAL :: trmerr, colerr, layerr, shperr
  CHARACTER(6), PARAMETER :: ADVOK(3) = (/'NO    ', 'YES   ', 'DOUBLE'/)
  CHARACTER(4), PARAMETER :: TRMOK(3) = ['YES ', 'NO  ', 'AUTO']
  TYPE(disp_settings) ds
  ds = DEFSET
  CALL getstyles(ds%style, tsty, tch, number, ok)
  styerr = .NOT. ok
  dmxerr = ds%digmax < 1 .OR. ds%digmax > 89
  orierr = ALL(ds%orient /= (/'ROW', 'COL'/))
  adverr = ALL(ds%advance /= ADVOK)
  trmerr = ALL(upper(ds%trim) /= TRMOK)
  colerr = .NOT. dispcolor_modeok(upper(ds%color))
  IF (dmxerr) DEFSET%digmax = 6
  IF (orierr) DEFSET%orient = 'COL'
  IF (styerr) DEFSET%style = 'LEFT'
  IF (adverr) DEFSET%advance = 'YES'
  IF (trmerr) DEFSET%trim = 'AUTO'
  IF (.NOT. trmerr) DEFSET%trim = upper(ds%trim)
  IF (trmerr) CALL disp_errmsg('DISP_SET: error, illegal trim: ' &
                               //TRIM(ds%trim)//', set to "AUTO"')
  IF (colerr) DEFSET%color = 'NEVER'
  IF (.NOT. colerr) DEFSET%color = upper(ds%color)
  IF (colerr) CALL disp_errmsg('DISP_SET: error, illegal color: ' &
                               //TRIM(ds%color)//', set to "NEVER"')
  layerr = upper(ds%layout) /= 'CARD' .AND. upper(ds%layout) /= 'PLAIN'
  shperr = .NOT. card_shapeok(upper(ds%shape))
  DEFSET%layout = upper(ds%layout)
  DEFSET%shape = upper(ds%shape)
  IF (layerr) DEFSET%layout = 'PLAIN'
  IF (shperr) DEFSET%shape = 'AUTO'
  IF (layerr) CALL disp_errmsg('DISP_SET: error, illegal layout: ' &
                               //TRIM(ds%layout)//', set to "PLAIN"')
  IF (shperr) CALL disp_errmsg('DISP_SET: error, illegal shape: ' &
                               //TRIM(ds%shape)//', set to "AUTO"')
  !
    if (dmxerr) call disp_errmsg('DISP_SET: error, illegal digmax (must be 1-89), set to 6')
    if (orierr) call disp_errmsg('DISP_SET: error, illegal orient: ' // trim(ds%orient) // ', set to "COL"')
    if (styerr) call disp_errmsg('DISP_SET: error, illegal style: ' // trim(ds%style) // ', set to "LEFT"')
    if (adverr) call disp_errmsg('DISP_SET: error, illegal advance: ' // trim(ds%advance) // ', set to "YES"')
END SUBROUTINE check_settings

FUNCTION number_rows(SE) RESULT(nbr)
  ! Should rows be numbered?
  TYPE(settings), INTENT(in) :: SE
  LOGICAL nbr
  nbr = .FALSE.
  IF (.NOT. SE%number) RETURN
  IF (SE%vec .AND. SE%row) RETURN
  nbr = .TRUE.
END FUNCTION number_rows

FUNCTION number_cols(SE) RESULT(nbr)
  ! Should columns be numbered?
  TYPE(settings), INTENT(in) :: SE
  LOGICAL nbr
  nbr = .FALSE.
  IF (.NOT. SE%number) RETURN
  IF (SE%vec .AND. .NOT. SE%row) RETURN
  nbr = .TRUE.
END FUNCTION number_cols

SUBROUTINE preparebox(title, SE, m, n, wid, widp, lin1, wleft, boxp)
  ! Determine format to use to write matrix to box and row where matrix begins, copy
  CHARACTER(*), INTENT(in) :: title ! The title to use for the matrix
  TYPE(settings), INTENT(in) :: SE ! Settings
  INTEGER, INTENT(in) :: m ! Row count of matrix
  INTEGER, INTENT(in) :: n ! Column count of matrix
  INTEGER, INTENT(INOUT) :: wid(:) ! widths of columns in matrix
  INTEGER, INTENT(out) :: widp(:) ! widths of columns in box (max(wid, width of col nums))
  INTEGER, INTENT(out) :: lin1 ! Row number where matrix begins (tsty='left' 0, 'pad' 1, 'underline' 2)
  INTEGER, INTENT(out) :: wleft ! Number of spaces on left of matrix (when tsty is left or title long)
  CHARACTER, POINTER :: boxp(:, :) ! The box

  INTEGER wt, wa ! Char count of title, idth of matrix in characters (wbox = lm + wa + rm)
  INTEGER wbox, wrow ! Width of box in characters, width of row numbers in characters
  INTEGER lm ! Left margin
  INTEGER h, ws ! Height of box in characters, length of column separator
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
    IF (number_cols(SE)) THEN
      IF (hascutlab(cutclab, n)) THEN
        WRITE (col_nums, fmt) cutclab + (n1 - 1)
      ELSE
        WRITE (col_nums, fmt) (/(i, i=n1, n1 + n - 1)/)
      END IF
      widp = MAX(wid, LEN_TRIM(col_nums))
    END IF
    IF (number_rows(SE)) THEN
      IF (hascutlab(cutrlab, m)) THEN
        WRITE (sn, fmt) MINVAL(cutrlab) + (m1 - 1), &
          MAXVAL(cutrlab) + (m1 - 1)
      ELSE
        WRITE (sn, fmt) m1, m1 + m - 1
      END IF
      wrow = MAXVAL(LEN_TRIM(sn)) + ws ! determine max width of row numbers
      CALL replace_w(fmt, wrow - ws) ! to create e.g. 'I5' from 'I0'
      IF (hascutlab(cutrlab, m)) THEN
        WRITE (row_nums, fmt) cutrlab + (m1 - 1)
      ELSE
        WRITE (row_nums, fmt) (/(i, i=m1, m1 + m - 1)/)
      END IF
    END IF
  END IF
  wa = MAX(0, n - 1) * ws + SUM(widp)
  SELECT CASE (upper(SE%tsty))
  CASE ('LEFT'); lin1 = 1; wbox = wt + wrow + wa; h = MAX(1, m); lm = wt
  CASE ('PAD'); lin1 = 2; wbox = MAX(wt, wa + wrow); h = m + 1; lm = MAX(0, (wt - wa - wrow) / 2)
  CASE ('UNDERLINE'); lin1 = 3; wbox = MAX(wt, wa + wrow); h = m + 2; lm = MAX(0, (wt - wa - wrow) / 2)
  CASE default; lin1 = 1; wbox = 0; h = 0; lm = 0 ! should not happen
  END SELECT
  wleft = lm
  IF (number_cols(SE)) h = h + 1
  CALL newbox(SE%lun, h, wbox, boxp)
  IF (number_cols(SE)) THEN
CALL copycolumnnumberstobox(col_nums, wleft + wrow, wid, widp, ws, boxp, lin1)
  END IF
  IF (number_rows(SE)) THEN
      call copytobox(row_nums, lin1, wrow - ws, wrow - ws, nblj = 0, boxp = boxp, wleft = wleft)
    CALL copyseptobox(SE%sep(1:SE%lsep), m, lin1, boxp, wleft)
  END IF
  ! Record the layout of the matrix for finishbox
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
END SUBROUTINE preparebox

SUBROUTINE copytobox(s, lin1, widj, widpj, nblj, boxp, wleft)
  ! Copy strings to column in boxp; update wleft to current char column in boxp
  CHARACTER(*), INTENT(in) :: s(:) ! the strings to copy
  INTEGER, INTENT(in) :: lin1, widj ! first line in box to copy to, width of column
  INTEGER, INTENT(in) :: nblj, widpj ! number of blank characters to trim from left of s, offset to next col
  CHARACTER, INTENT(INOUT) :: boxp(:, :) ! the box to accept the column
  INTEGER, INTENT(INOUT) :: wleft ! number of char-columns in box already written to
  INTEGER i, j
  wleft = wleft + widpj - widj
  ! forall(i = 1:widj, j=1:size(s)) boxp(wleft+i, j+lin1-1) = s(j)(i+nblj:i+nblj)
  DO CONCURRENT(i=1:widj, j=1:SIZE(s))
    boxp(wleft + i, j + lin1 - 1) = s(j) (i + nblj:i + nblj)
  END DO
  wleft = wleft + widj
END SUBROUTINE copytobox

SUBROUTINE copyseptobox(sep, m, lin1, boxp, wleft)
  ! Copy column separator to boxp; update wleft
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
END SUBROUTINE copyseptobox

SUBROUTINE copycolumnnumberstobox(s, wleft, wid, widp, lsep, boxp, lin1)
  CHARACTER(*), INTENT(in) :: s(:) ! strings with left-adjusted column numbers
  INTEGER, INTENT(in) :: wleft ! char positions on left of 1st col
  INTEGER, INTENT(in) :: wid(:) ! widths of columns in matrix
  INTEGER, INTENT(in) :: widp(:) ! widths of columns in box (max(wid, width of col nums))
  INTEGER, INTENT(in) :: lsep ! width of column separator
  CHARACTER, INTENT(INOUT) :: boxp(:, :) ! receives the numbers
  INTEGER, INTENT(INOUT) :: lin1 ! line number in box to copy to
  INTEGER ls(SIZE(s)), rmargmax, k, i, lmargin, j
  !
  ls = LEN_TRIM(s)
  rmargmax = (MAX(0, MINVAL(wid) - MAXVAL(ls))) / 2 ! locate according to narrowest column, widest number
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
END SUBROUTINE copycolumnnumberstobox

SUBROUTINE finishbox(title, SE, boxp)
  ! Finish creating a box and display it if advancing is turned on
  CHARACTER(*), INTENT(in) :: title ! The title to use for the matrix
  TYPE(settings), INTENT(in) :: SE ! Settings
  CHARACTER, POINTER :: boxp(:, :) ! The box; a cut replaces it
  !
  INTEGER i, wt, w, wpadright, wpadleft ! index, width of title, width of box and spacing on either side of it
  INTEGER lin1 ! line to put left title
  INTEGER colins, dcol ! a cut inserts dcol columns after box column colins
  LOGICAL :: usecard  ! write the box as a card
  !
  colins = 0
  dcol = 0
  IF (cutrow > 0 .OR. cutcol > 0) CALL cutbox(SE, boxp, colins, dcol)
  wt = LEN(title)
  w = SIZE(boxp, 1)
  IF (upper(SE%tsty) == 'LEFT') THEN
    lin1 = 1
    IF (number_cols(SE)) lin1 = MIN(2, SIZE(boxp, 2))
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
    IF (upper(SE%tsty) == 'PAD') THEN
      boxp(1:wpadleft, 1) = SE%tch
      boxp(w - wpadright + 1:w, 1) = SE%tch
    ELSE ! tsty == 'UNDERLINE'
      boxp(:, 2) = SE%tch
    END IF
  END IF
  IF (dispcolor_enabled(DEFSET%color, SE%lun)) THEN
    IF (nextboxstyled) THEN
      DO i = 1, SIZE(boxp, 2)
        CALL addspan(SE%lun, i, 1, w, nextboxstyle)
      END DO
    ELSE IF (wt > 0) THEN
      IF (upper(SE%tsty) == 'LEFT') THEN
        CALL titlespans(SE%lun, lin1, 1, wt)
      ELSE IF (upper(SE%tsty) == 'PAD') THEN
        CALL addspan(SE%lun, 1, 1, wpadleft, DISPCOLOR_RULE)
        CALL titlespans(SE%lun, 1, wpadleft + 1, wt)
        CALL addspan(SE%lun, 1, w - wpadright + 1, w, DISPCOLOR_RULE)
      ELSE
        CALL titlespans(SE%lun, 1, wpadleft + 1, wt)
        CALL addspan(SE%lun, 2, 1, w, DISPCOLOR_RULE)
      END IF
    END IF
    IF (.NOT. nextboxstyled) THEN
      CALL coloredcuts(SE%lun, colins, dcol)
      IF (isnumericed(SE%ed)) CALL coloredcells(SE, boxp)
    END IF
  END IF
  usecard = cardready(SE)
  IF (usecard) CALL writecard(SE, boxp, colins, dcol)
  CALL resetnext
  IF (usecard) THEN
    CALL clearboxlist(SE%lun)
  ELSE IF (SE%adv >= 1) THEN
    CALL dispboxlist(SE%lun, DEFSET%matsep(1:DEFSET%matseplen))
  END IF
  IF (SE%adv >= 2) CALL dispnewline(SE%lun)
END SUBROUTINE finishbox

SUBROUTINE find_editdesc_real(exp, expm, dmx, edesc, flen, ndec, posit)
  ! Subroutine of find_editdesc_sngl and find_editdesc_dble
  INTEGER, INTENT(in) :: expm, dmx
  INTEGER, INTENT(INOUT) :: exp
  CHARACTER(14), INTENT(out) :: edesc
  INTEGER, INTENT(out) :: flen, ndec
  LOGICAL, INTENT(in) :: posit
  INTEGER :: neg, nxp
  exp = MAX(exp, expm)
  neg = 1
  IF (exp < dmx .AND. exp >= -1) THEN
    IF (posit .OR. exp > MAX(0, expm)) neg = 0
    edesc = '(SS,Fxx.yy)'
    ndec = MAX(0, dmx - exp - 1)
    flen = neg + 2 + ndec + MAX(0, exp) ! -X.YYYYY (2 covers X and .)
    WRITE (edesc(6:10), '(SS,I2,".",I2)') flen, ndec
  ELSE
    IF (posit) neg = 0
    IF (ABS(exp) > 999) THEN; nxp = 4
    ELSEIF (ABS(exp) > 99) THEN; nxp = 3
    ELSEIF (ABS(exp) > 9) THEN; nxp = 2
    ELSE; nxp = 1
    END IF
    flen = neg + 3 + dmx + nxp
    edesc = '(SS,ESxx.yyEz)'
    WRITE (edesc(7:13), '(SS,I2,".",I2,"E",I1)') flen, dmx - 1, nxp
    ndec = dmx - 1
  END IF
END SUBROUTINE find_editdesc_real

PURE SUBROUTINE readfmt(fmt, fmt1, w, d, gedit)
  ! Returns w and d when fmt is (Xw.d) or (Xw) (then d = 0), X = edit descriptor letter
  ! (I, F, etc). X can also be ES, DS, 1PG or 1PF. Returns w = -1 for illegal fmt.
  ! Returns gedit = .true. if fmt is Gw.d. How about SS,1PES4.3?
  CHARACTER(*), INTENT(in) :: fmt ! e.g. fmt = F 8.2
  CHARACTER(*), INTENT(out) :: fmt1 ! returns '(SS,F8.2)'
  CHARACTER ch
  INTEGER, INTENT(out) :: w, d
  LOGICAL, INTENT(out) :: gedit
  INTEGER :: k0, k1, k2, k3, k4
  CALL sszipfmt(fmt, fmt1)
  w = -1; d = 0; gedit = .FALSE.
  k1 = VERIFY(fmt1(2:), '0123456789') + 1
  IF (k1 == 0) RETURN ! only digits
  k2 = VERIFY(fmt1(k1:), 'ABDEFGILNOPSZabdefgilnopsz,') + k1 - 1 ! , for "1P,G12.3"
  IF (k2 <= k1) RETURN ! no letter or only letters
  ch = upper(fmt1(k2 - 1:k2 - 1))
  IF (ch == ',') THEN ! deal with SS,1PG13.5
    k0 = k2
    k1 = VERIFY(fmt1(k0:), '0123456789') + k0 - 1
    IF (k1 == 0) RETURN
    k2 = VERIFY(fmt1(k1:), 'ABDEFGILNOPSZabdefgilnopsz,') + k1 - 1
    IF (k2 <= k1) RETURN
    ch = upper(fmt1(k2 - 1:k2 - 1))
  END IF
  gedit = ch == 'G' .OR. ch == 'g'
  k3 = VERIFY(fmt1(k2:), '0123456789') + k2 - 1
  IF (k3 == k2) RETURN ! no digits
  READ (fmt1(k2:k3 - 1), *) w
  IF (k3 > LEN(fmt1)) RETURN
  IF (fmt1(k3:k3) /= '.') RETURN ! not . after w
  k4 = VERIFY(fmt1(k3 + 1:), '0123456789') + k3
  IF (k4 == k3 + 1) RETURN ! no digits
  READ (fmt1(k3 + 1:k4 - 1), *) d
END SUBROUTINE readfmt

PURE SUBROUTINE replace_w(fmt, wnew)
  ! Change e.g. '(F0.3)' to '(F5.3)'. Works also for '(SS,I0)' to '(SS,I5)'. If wnew > 999, set it to 999
  CHARACTER(*), INTENT(INOUT) :: fmt
  INTEGER, INTENT(in) :: wnew
  INTEGER :: k0, k1, k2, k3
  CHARACTER(3) rw
  k1 = VERIFY(fmt(2:), '0123456789') + 1
  k2 = VERIFY(fmt(k1:), 'ABDEFGILNOPSZabdefgilnopsz,') + k1 - 1
  IF (k2 == k1) RETURN ! no letter
  IF (fmt(k2 - 1:k2 - 1) == ',') THEN ! Handle (SS,1PF10.3)
    k0 = k2
    k1 = VERIFY(fmt(k0:), '0123456789') + 1
    IF (k1 == 0) RETURN
    k2 = VERIFY(fmt(k1:), 'ABDEFGILNOPSZabdefgilnopsz,') + k1 - 1
    IF (k2 <= k1) RETURN
  END IF
  k3 = VERIFY(fmt(k2:), '0123456789') + k2 - 1
  IF (k3 == k2) RETURN ! no digits
  WRITE (rw, '(SS,I0)') MIN(999, wnew)
  fmt = fmt(1:k2 - 1)//TRIM(rw)//fmt(k3:)
END SUBROUTINE replace_w

  subroutine get_SE(SE, title, shapex, fmt, advance, lbound, seperator, style, trim, unit, orient, zeroas, digmax)
  ! Get the settings from the optional parameters fmt...zeroas in to the structure SE.
  ! Replace absent arguments with corresponding values from the structure DEFSET.
  TYPE(settings), INTENT(out) :: SE
  CHARACTER(*), INTENT(in) :: title
  INTEGER, INTENT(in) :: shapex(:)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt
  INTEGER, INTENT(in), OPTIONAL :: unit, digmax, LBOUND(:)
    character(*),   intent(in), optional :: advance, seperator, style, zeroas, trim, orient
  LOGICAL ok
  !
  CHARACTER(22) ed
  CHARACTER(9) sep, tsty, zas
  CHARACTER(1) tch
  CHARACTER(6) advchr
  INTEGER lun, dmx, w, d, lsep, lzas, m1, n1, adv
  LOGICAL trm, number, vec, row, is_scalar, gedit
  !
  vec = (SIZE(shapex) == 1)
  is_scalar = SIZE(shapex) == 0
  IF (vec .AND. PRESENT(orient)) THEN
    SELECT CASE (upper(orient))
    CASE ('ROW'); row = .TRUE.
    CASE ('COL'); row = .FALSE.
    CASE default; 
        call disp_errmsg('DISP: error, wrong value of orient: '//orient(1:len_trim(orient))//', using "COL"')
      row = .FALSE.
    END SELECT
  ELSEIF (vec) THEN
    row = DEFSET%orient == 'ROW'
  ELSE
    row = .FALSE.
  END IF
  IF (PRESENT(fmt)) THEN
    CALL readfmt(fmt, ed, w, d, gedit)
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
 CALL disp_errmsg('DISP: error, both FMT and DIGMAX present, ignoring DIGMAX')
    dmx = 1
  ELSEIF (digmax < 1 .OR. digmax > 89) THEN
    CALL disp_errmsg('DISP: error, digmax must be >= 1 and < 90, using 6')
    dmx = 6
  ELSE
    dmx = digmax
  END IF
  IF (PRESENT(advance)) THEN
    advchr = upper(advance)
  ELSE
    advchr = DEFSET%advance
  END IF
  SELECT CASE (trims(advchr))
  CASE ('NO'); adv = 0
  CASE ('YES'); adv = 1
  CASE ('DOUBLE'); adv = 2
  CASE default
      call disp_errmsg('DISP: error, illegal advance: ' // trims(advance) // ', using "YES"')
    adv = 1
  END SELECT
  IF (PRESENT(trim)) THEN
      if (upper(trim) /= 'YES' .and. upper(trim) /= 'NO' .and. upper(trim) /= 'AUTO') then
 CALL disp_errmsg('DISP: error, illegal trim: '//trims(trim)//', using "YES"')
      trm = .TRUE.
    ELSE
trm = upper(trim) == 'YES' .OR. upper(trim) == 'AUTO' .AND. .NOT. PRESENT(FMT)
    END IF
  ELSEIF (w == 0) THEN
    trm = .TRUE.
  ELSE
trm = DEFSET%trim == 'YES' .OR. DEFSET%trim == 'AUTO' .AND. .NOT. PRESENT(FMT)
  END IF
  IF (PRESENT(seperator)) THEN
    sep = seperator
    ! sep has 9 characters; a longer separator is cut, as in DISP_SET
    lsep = MIN(9, LEN(seperator))
  ELSE
    sep = DEFSET%sep
    lsep = DEFSET%seplen
  END IF
  IF (PRESENT(style)) THEN
    CALL getstyles(style, tsty, tch, number, ok)
      if (.not. ok) call disp_errmsg('DISP: error, illegal style: '//style//'. Using default instead')
  ELSE
    CALL getstyles(DEFSET%style, tsty, tch, number, ok)
  END IF
  IF (title == '') tsty = 'LEFT'
  IF (is_scalar) number = .FALSE.
  IF (PRESENT(zeroas)) THEN
    zas = zeroas
    ! zas has 9 characters; a longer zeroas is cut, as in DISP_SET
    lzas = MIN(9, LEN(zeroas))
  ELSE
    zas = DEFSET%zeroas
    lzas = DEFSET%zaslen
  END IF
  IF (w > 0) lzas = MIN(w, lzas)
  zas = zas(1:lzas)
  m1 = 1
  n1 = 1
  IF (PRESENT(lbound)) THEN
    number = .TRUE.
    IF (SIZE(lbound) == 1) THEN
      IF (vec .AND. row) THEN
        n1 = LBOUND(1)
      ELSE
        m1 = LBOUND(1)
      END IF
    ELSEIF (SIZE(lbound) >= 2) THEN
      m1 = LBOUND(1)
      n1 = LBOUND(2)
    END IF
  END IF
    SE = settings(ed, sep, tsty, zas, tch, lun, dmx, w, d, lsep, lzas, m1, n1, adv, trm, number, vec, row, gedit)
CONTAINS
  FUNCTION trims(s) RESULT(t)
    CHARACTER(*), INTENT(in) :: s
    CHARACTER(LEN_TRIM(s)) :: t
    INTRINSIC trim
    t = TRIM(s)
  END FUNCTION trims
END SUBROUTINE get_SE

SUBROUTINE getstyles(style, tsty, tch, number, ok)
  ! Return tsty = 'LEFT', 'PAD', or 'UNDERLINE', tch = x from xPAD or xUNDERLINE, number = .true. if style includes
  ! NUMBER. If style has ABOVE, return tsty = 'PAD' and tch = ' '. Return tsty = 'LEFT' if error. See NOTE 1 below.
  CHARACTER(*), INTENT(in) :: style
  CHARACTER(9), INTENT(out) :: tsty
  CHARACTER(1), INTENT(out) :: tch
  LOGICAL, INTENT(out) :: number, ok
  INTEGER kamp, i, nsty
  CHARACTER(LEN(style)) :: sty(2)
    character(9), parameter :: LPUA(4) = (/'LEFT     ', 'PAD      ', 'UNDERLINE', 'ABOVE    '/)
  CHARACTER(9), PARAMETER :: PU(2) = (/'PAD      ', 'UNDERLINE'/)
  kamp = SCAN(upper(style), '&')
  ok = .TRUE.
  IF (kamp > 0) THEN
    sty(1) = ADJUSTL(upper(style(1:kamp - 1)))
    sty(2) = ADJUSTL(upper(style(kamp + 1:)))
    nsty = 2
  ELSE
    sty(1) = ADJUSTL(upper(style))
    nsty = 1
  END IF
  number = .FALSE.
  tsty = 'LEFT'
  tch = '-'
  DO i = 1, nsty
    IF (sty(i) == 'NUMBER') THEN
      number = .TRUE.
    ELSEIF (sty(i) == 'ABOVE') THEN
      tsty = 'PAD'
      tch = ' '
    ELSEIF (ANY(sty(i) == LPUA)) THEN
      tsty = sty(i)
    ELSEIF (ANY(sty(i) (2:) == PU)) THEN
      tsty = sty(i) (2:)
      tch = sty(i) (1:1)
    ELSE
      ok = .FALSE.
      RETURN
    END IF
  END DO
  ok = .TRUE.
END SUBROUTINE getstyles

SUBROUTINE replace_zeronaninf(s, zas, maskz, masknan, maskminf, maskinf)
  ! replace zeros in s (where maskz is true) with zas (i.e. zero-as string) also replace nans with 'NaN',
  ! infinities with '+Inf' and minus infinities with '-Inf'. Zeros are aligned with . if zas contains .
  ! otherwise right-adjusted. Nans, and infs are right adjusted.
  ! NOTE: There are compiler bugs in current versions of both the Absoft and the Pathscale compilers
  ! so the merge calls (commented out below) had to be replaced with do loops.
  CHARACTER(*), INTENT(INOUT) :: s(:)
  LOGICAL, INTENT(in) :: maskz(:), masknan(:), maskinf(:), maskminf(:)
  CHARACTER(*), INTENT(in) :: zas
  OPTIONAL :: masknan, maskminf, maskinf
  CHARACTER(LEN(s)) z, nan, minf, inf
  INTEGER w, wz, n, i, k, zasdot
  w = LEN(s)
  wz = LEN(zas)
  n = SIZE(maskz)
  IF (wz /= 0 .AND. wz <= w) THEN ! zas not empty and not too wide
    zasdot = INDEX(zas, '.')
    z = ''
    IF (zasdot > 0) THEN
      DO i = 1, n
        IF (maskz(i)) EXIT
      END DO
      IF (i <= n) THEN ! some zeros
        k = INDEX(s(i), '.')
        IF (k == 0 .OR. zasdot > k .OR. wz - zasdot > w - k) THEN ! cannot align .'s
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
    IF (w >= 4) THEN
      nan = REPEAT(' ', w - 4)//' NaN'
      minf = REPEAT(' ', w - 4)//'-Inf'
      inf = REPEAT(' ', w - 4)//'+Inf'
    ELSEIF (w == 3) THEN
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
END SUBROUTINE replace_zeronaninf

PURE FUNCTION upper(s) RESULT(su) ! Change string to upper case
  CHARACTER(*), INTENT(in) :: s
  CHARACTER(LEN(s)) su
  CHARACTER(26), PARAMETER :: ll = 'abcdefghijklmnopqrstuvwxyz', &
                              ul = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
  INTEGER i, k
  su = s
  DO i = 1, LEN(s)
    k = INDEX(ll, s(i:i))
    IF (k > 0) su(i:i) = ul(k:k)
  END DO
END FUNCTION upper

PURE SUBROUTINE sszipfmt(fmt, fmt1)
  ! Set fmt1 to '(SS,'//removeblanks(fmt)//')'. Caller is responsible that
  ! fmt1 has sufficient length.
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(*), INTENT(out) :: fmt1
  INTEGER i, j
  fmt1 = '(SS,'
  j = 5
  DO i = 1, LEN(fmt)
    IF (fmt(i:i) /= ' ') THEN
      fmt1(j:j) = fmt(i:i)
      j = j + 1
    END IF
  END DO
  fmt1(j:j) = ')'
END SUBROUTINE sszipfmt

PURE FUNCTION nnblk(s) RESULT(n) ! count nonblanks in s
  CHARACTER(*), INTENT(in) :: s
  INTEGER i, n
  n = 0
  DO i = 1, LEN(s)
    IF (s(i:i) /= ' ') n = n + 1
  END DO
END FUNCTION nnblk

SUBROUTINE disp_errmsg(s)
  CHARACTER(*), INTENT(in) :: s
  INTEGER wleft
  CHARACTER(1), POINTER :: boxp(:, :)
  wleft = 0
  CALL newbox(DEFAULT_UNIT, 1, LEN(s), boxp)
    call copytobox((/s/), lin1 = 1, widj = len(s), widpj = len(s), nblj = 0, boxp = boxp, wleft = wleft)
  CALL dispboxlist(DEFAULT_UNIT, sep='')
END SUBROUTINE disp_errmsg
! *********************************** END OF GENERAL PROCEDURES *********************************

! ************************************* TOSTRING PROCEDURES *************************************
SUBROUTINE tostring_check_settings
  ! Sanity check of tostring settings
  TYPE(tostring_settings) ts
  INTEGER wi, wr, d
  CHARACTER(MAX(LEN(tosset0%rfmt), LEN(tosset0%ifmt)) + 5) fmt1
  LOGICAL gedit
  ts = tosset0
  IF (ALL(ts%trimb /= (/'YES', 'NO '/))) tosset0%trimb = tosfac%trimb
 IF (ALL(ts%trimz /= (/'NONE', 'ALL ', 'G   '/))) tosset0%trimz = tosfac%trimz
  CALL readfmt(tosset0%rfmt, fmt1, wr, d, gedit)
  CALL readfmt(tosset0%ifmt, fmt1, wi, d, gedit)
  IF (wr < 0) tosset0%rfmt = tosfac%rfmt
  IF (wi < 0) tosset0%ifmt = tosfac%ifmt
  IF (ALL(ts%trimb /= (/'YES ', 'NO  ', 'AUTO'/))) CALL disp_errmsg( &
         'TOSTRING_SET: error, illegal trimb: '//trim(ts%trimb)//', set to ' // trim(tosfac%trimb))
  IF (ALL(ts%trimz /= (/'NONE', 'ALL ', 'G   '/))) CALL disp_errmsg( &
         'TOSTRING_SET: error, illegal trimz: '//trim(ts%trimz)//', set to '//trim(tosfac%trimz))
  IF (wr < 0) CALL disp_errmsg( &
         'TOSTRING_SET: error, illegal rfmt: '//trim(ts%rfmt)//', set to '//trim(tosfac%rfmt))
  IF (wi < 0) CALL disp_errmsg( &
         'TOSTRING_SET: error, illegal ifmt: '//trim(ts%ifmt)//', set to '//trim(tosfac%ifmt))
END SUBROUTINE tostring_check_settings

PURE SUBROUTINE trim_s_real(sa, gedit, w)
  ! Trim trailing zeros and possibly decimal point from fractional part.
  ! If sa = '52.2000E12' on entry then it is returned as '52.2E12   '.
  ! Whether trimming is actually done depends on tosset0, gedit and w.
  CHARACTER(*), INTENT(INOUT) :: sa
  LOGICAL, INTENT(in) :: gedit
  INTEGER, INTENT(in) :: w
  INTEGER k, k2, k3
  IF (tosset0%trimb == 'YES' .OR. w == 0) sa = ADJUSTL(sa)
  IF (tosset0%trimz == 'ALL' .OR. tosset0%trimz == 'G' .AND. gedit) THEN
    k = SCAN(sa, '.')
    IF (k > 0) THEN
      k2 = VERIFY(sa(k + 1:), '0123456789') + k
      IF (k2 == k) k2 = LEN(sa) + 1
      k3 = VERIFY(sa(k:k2 - 1), '0.', back=.TRUE.) + k - 1
      sa(k3 + 1:) = sa(k2:)
    END IF
  END IF
END SUBROUTINE trim_s_real

PURE SUBROUTINE trim_real(sa, gedit, w)
  ! Trim trailing zeros and possibly decimal point from fractional part.
  ! If sa = '52.2000E12' on entry then it is returned as '52.2E12   '.
  ! Whether trimming is actually done depends on tosset0, gedit and w.
  CHARACTER(*), INTENT(INOUT) :: sa(:)
  LOGICAL, INTENT(in) :: gedit
  INTEGER, INTENT(in) :: w
  INTEGER i
  IF (tosset0%trimb == 'YES' .OR. w == 0) sa = ADJUSTL(sa)
  IF (tosset0%trimz == 'ALL' .OR. tosset0%trimz == 'G' .AND. gedit) THEN
    DO i = 1, SIZE(sa) ! trim trailing zeros from fractional part
      CALL trim_s_real(sa(i), gedit, w)
    END DO
  END IF
END SUBROUTINE trim_real

PURE SUBROUTINE tostring_get(sa, st)
  ! Copy trimmed elements of sa (containing individual elements as strings) to the final
  ! tostring result st, separated by tosset0%sep strings.
  CHARACTER(*), INTENT(in) :: sa(:)
  CHARACTER(*), INTENT(out) :: st
  INTEGER :: i, k, n, sepl
  sepl = tosset0%seplen
  k = 0
  DO i = 1, SIZE(sa)
    IF (k > 0) st(k + 1:k + sepl) = tosset0%sep(1:sepl)
    IF (k > 0) k = k + sepl
    n = LEN_TRIM(sa(i))
    st(k + 1:k + n) = TRIM(sa(i))
    k = k + n
  END DO
END SUBROUTINE tostring_get

PURE SUBROUTINE tostring_get_complex(sar, sgn, sai, st)
  ! Version of tostring_get for complex numbers
  CHARACTER(*), INTENT(in) :: sar(:), sai(:), sgn(*)
  CHARACTER(*), INTENT(out) :: st
  INTEGER :: i, k, n, sepl
  sepl = tosset0%seplen
  k = 0
  DO i = 1, SIZE(sar)
    IF (k > 0) st(k + 1:k + sepl) = tosset0%sep(1:sepl)
    IF (k > 0) k = k + sepl
    n = LEN_TRIM(sar(i))
    st(k + 1:k + n) = TRIM(sar(i))
    st(k + n + 1:k + n + 3) = ' '//sgn(i)//' '
    k = k + n + 3
    n = LEN_TRIM(sai(i))
    st(k + 1:k + n) = TRIM(sai(i))
    st(k + n + 1:k + n + 1) = 'i'
    k = k + n + 1
  END DO
END SUBROUTINE tostring_get_complex

! ********************************* END OF TOSTRING PROCEDURES *********************************

! *********************************** BOX-PACKAGE **********************************************
!
! A "box" is a variable dimension character matrix that can be created dynamically. There are
! linked lists of boxes, one for each logical unit. When disp is called the item to be displayed
! is written to a box. If advance = 'no' is in effect, the writing out of the items is delayed
! until disp is called on the same unit with advance = 'yes' in effect; then all the boxes in
! the relevant list are written to the unit. There are two subroutines that are meant to be
! called from outside the Box-package: NEWBOX and DISPBOXLIST:
!
! CALL NEWBOX(UNIT, M, N, BOXP) creates a box on unit UNIT. BOXP returns a pointer to the
! created box which is of type CHARACTER and DIMENSION (M,N).
!
! CALL DISPBOXLIST(UNIT, SEP) writes all the boxes in the list associated with UNIT to the file
! on UNIT, separated with the string SEP. The following example makes this clear: let SEP = ' : '
! and let the first box contain XXX and the second have two rows, both equal to YYYY. Then the
! text written will be: XXX : YYYY : YYYY
!
! To obtain tab-separated boxes when using ASCII, let SEP = char(9). After writing the boxes,
! the complete list is deallocated. If UNIT = -3 the asterisk unit (usually command window) is
! written to. If UNIT = -2 the routine putstr from the disp_where unit is used for writing. If
! UNIT = -1 all output will be discarded. With the iso_fortran_env module of Fortran 2003, unit
! may also equal OUTPUT_UNIT, unless the compiler sets that to -2.

FUNCTION getboxlist(unit) RESULT(p)
  ! Return boxlist associated with specified unit. If this list does not exist a new list is started.
  INTEGER, INTENT(in) :: unit
  TYPE(boxlist), POINTER :: p
  p => firstboxlist
  DO WHILE (ASSOCIATED(p))
    IF (p%unit == unit) RETURN
    p => p%nextboxlist
  END DO
  ALLOCATE (p)
  p%nextboxlist => firstboxlist ! put at head of list
  p%unit = unit
  firstboxlist => p
END FUNCTION getboxlist

SUBROUTINE clearboxlist(unit)
  ! Deallocate all boxes associated with unit
  INTEGER, INTENT(in) :: unit
  TYPE(boxnode), POINTER :: p, q
  TYPE(boxlist), POINTER :: blp, prev
  NULLIFY (prev)
  blp => firstboxlist
  searchLoop: DO WHILE (ASSOCIATED(blp))
    IF (blp%unit == unit) EXIT searchLoop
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
END SUBROUTINE clearboxlist

SUBROUTINE newbox(unit, m, n, boxp)
  ! Create a new box
  CHARACTER, POINTER :: boxp(:, :)
  INTEGER, INTENT(in) :: unit, m, n
  TYPE(boxnode), POINTER :: p
  TYPE(boxlist), POINTER :: blp
  ALLOCATE (p)
  ALLOCATE (p%box(n, m))
  blp => getboxlist(unit)
  IF (.NOT. ASSOCIATED(blp%firstbox)) THEN
    blp%firstbox => p
  ELSE
    blp%lastbox%nextbox => p
  END IF
  blp%lastbox => p
  boxp => p%box
  boxp = ' '
END SUBROUTINE newbox

FUNCTION tostr(a) RESULT(s)
  ! Copy char array to string
  CHARACTER, INTENT(in) :: a(:)
  CHARACTER(SIZE(a)) s
  INTEGER i
  DO i = 1, SIZE(a)
    s(i:i) = a(i)
  END DO
END FUNCTION tostr

SUBROUTINE disp_style_next(st)
  ! The next box that finishbox completes is written in style st,
  ! if colors are on for its unit. Its title gets no other style.
  TYPE(dispcolor_style), INTENT(in) :: st
  nextboxstyle = st
  nextboxstyled = .TRUE.
END SUBROUTINE disp_style_next

SUBROUTINE disp_cut_next(rowcut, colcut, rowlab, collab, ninfo)
  ! The next matrix box gets a row of dots after its row rowcut and a
  ! column of dots after its column colcut. Zero means no cut.
  ! rowlab and collab are the numbers of its rows and columns in the
  ! style NUMBER. The last ninfo characters of its title are info.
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
END SUBROUTINE disp_cut_next

SUBROUTINE disp_card_next(head, foot, round)
  ! The next box is written as a card, if colors are on for its unit,
  ! it advances, and no other box waits on its unit.
  ! head is the header line and foot the line of chips, with their
  ! escape codes; an empty foot has no line. round gives round ends to
  ! the bands of the rows.
  CHARACTER(*), INTENT(in) :: head, foot
  LOGICAL, INTENT(in) :: round
  cardon = .TRUE.
  cardround = round
  cardhead = head
  cardfoot = foot
END SUBROUTINE disp_card_next

FUNCTION cardready(SE) RESULT(ans)
  ! True if the box that finishbox completes is written as a card
  TYPE(settings), INTENT(in) :: SE
  LOGICAL :: ans
  ans = cardon .AND. SE%adv >= 1 .AND. (.NOT. nextboxstyled)
  IF (ans) ans = dispcolor_enabled(DEFSET%color, SE%lun)
  IF (ans) ans = onlybox(SE%lun)
END FUNCTION cardready

SUBROUTINE resetnext
  ! Forget the settings for the next box: style, cut and card
  nextboxstyled = .FALSE.
  cutrow = 0
  cutcol = 0
  titleinfo = 0
  cardon = .FALSE.
  IF (ALLOCATED(cardhead)) DEALLOCATE (cardhead)
  IF (ALLOCATED(cardfoot)) DEALLOCATE (cardfoot)
  IF (ALLOCATED(cutrlab)) DEALLOCATE (cutrlab)
  IF (ALLOCATED(cutclab)) DEALLOCATE (cutclab)
END SUBROUTINE resetnext

FUNCTION onlybox(unit) RESULT(ans)
  ! True if the last box of unit is its only box
  INTEGER, INTENT(in) :: unit
  LOGICAL :: ans
  TYPE(boxlist), POINTER :: blp
  blp => getboxlist(unit)
  ans = ASSOCIATED(blp%firstbox, blp%lastbox)
END FUNCTION onlybox

SUBROUTINE colnumspans(SE, boxp, colins, dcol)
  ! Add the spans of the column numbers of a card, in row 1,
  ! with dots above the cut
  TYPE(settings), INTENT(in) :: SE
  CHARACTER, POINTER, INTENT(in) :: boxp(:, :)
  INTEGER, INTENT(in) :: colins, dcol  ! the cut of cutbox
  INTEGER :: w
  w = SIZE(boxp, 1)
  IF (dcol > 0) THEN
    boxp(colins + SE%lsep + 1:colins + dcol, 1) = '.'
    CALL addspan(SE%lun, 1, 1, colins, CARD_COLNUM)
    CALL addspan(SE%lun, 1, colins + 1, colins + dcol, DISPCOLOR_ELLIPSIS)
    CALL addspan(SE%lun, 1, colins + dcol + 1, w, CARD_COLNUM)
  ELSE
    CALL addspan(SE%lun, 1, 1, w, CARD_COLNUM)
  END IF
END SUBROUTINE colnumspans

SUBROUTINE cardspans(SE, boxp, colins, dcol)
  ! Add the spans of the row and column numbers of a card, and the
  ! dots of the cut in the number columns
  TYPE(settings), INTENT(in) :: SE
  CHARACTER, POINTER, INTENT(in) :: boxp(:, :)
  INTEGER, INTENT(in) :: colins, dcol  ! the cut of cutbox
  INTEGER :: k, klast, gw, unit
  LOGICAL :: hascol
  unit = SE%lun
  hascol = number_cols(SE)
  klast = layrow1 + laym - 1 + MIN(1, layrowins)
  IF (hascol) CALL colnumspans(SE, boxp, colins, dcol)
  gw = 0
  IF (layn > 0) gw = laycs(1) - 1
  IF (layrowins > 0) THEN
    IF (gw > SE%lsep) boxp(gw - SE%lsep, layrowins) = ':'
    IF (dcol > 0) boxp(colins + SE%lsep + 2, layrowins) = ACHAR(1)
  END IF
  IF (number_rows(SE) .AND. gw > 0) THEN
    DO k = layrow1, klast
      IF (k == layrowins) THEN
        CALL addspan(unit, k, 1, gw, DISPCOLOR_ELLIPSIS)
      ELSE
        CALL addspan(unit, k, 1, gw, CARD_ROWNUM)
      END IF
    END DO
  END IF
END SUBROUTINE cardspans

SUBROUTINE writecard(SE, boxp, colins, dcol)
  ! Write the last box of SE%lun as a card: the header line, a box
  ! with rounded corners, the entries with every second row on a band,
  ! and the chips. A blank line follows the card.
  TYPE(settings), INTENT(in) :: SE
  CHARACTER, POINTER, INTENT(in) :: boxp(:, :)
  INTEGER, INTENT(in) :: colins, dcol  ! the cut of cutbox
  TYPE(boxlist), POINTER :: blp
  TYPE(boxnode), POINTER :: p
  INTEGER :: h, w, c, k, klast, unit
  LOGICAL :: hascol
  unit = SE%lun
  blp => getboxlist(unit)
  p => blp%lastbox
  h = SIZE(boxp, 2)
  w = SIZE(boxp, 1)
  hascol = number_cols(SE)
  klast = layrow1 + laym - 1 + MIN(1, layrowins)
  CALL cardspans(SE, boxp, colins, dcol)
  c = MAX(w + 2, dispwidth(cardfoot))
  CALL putline(unit, cardhead)
  CALL putline(unit, '')
  CALL putline(unit, dispcolor_apply(UTF8_TL//REPEAT(UTF8_HLINE, c + 4) &
                                     //UTF8_TR, CARD_BORDER))
  CALL putline(unit, cardrow('', 0, c))
  DO k = 1, h
    IF (hascol .AND. k == 1) THEN
      CALL putline(unit, cardrow(' '//boxline(p, k, .TRUE.)//' ', w + 2, c))
      CALL putline(unit, cardrow(' '//dispcolor_apply(REPEAT(UTF8_DASH, w), &
                                 CARD_RULE)//' ', w + 2, c))
    ELSE IF (iszebra(k)) THEN
      ! The band fills the width of the card
      CALL putline(unit, cardrow(card_cap('L', CARD_ZEBRA_BG, cardround) &
                   //boxline(p, k, .TRUE., CARD_ZEBRA) &
                   //dispcolor_apply(REPEAT(' ', c - w - 2), CARD_ZEBRA) &
                   //card_cap('R', CARD_ZEBRA_BG, cardround), c, c))
    ELSE
      CALL putline(unit, cardrow(' '//boxline(p, k, .TRUE.)//' ', w + 2, c))
    END IF
  END DO
  IF (LEN(cardfoot) > 0) THEN
    CALL putline(unit, cardrow('', 0, c))
    CALL putline(unit, cardrow(' '//dispcolor_apply(REPEAT(UTF8_DASH, &
                 MAX(0, c - 2)), CARD_RULE)//' ', c, c))
    CALL putline(unit, cardrow(cardfoot, dispwidth(cardfoot), c))
  END IF
  CALL putline(unit, cardrow('', 0, c))
  CALL putline(unit, dispcolor_apply(UTF8_BL//REPEAT(UTF8_HLINE, c + 4) &
                                     //UTF8_BR, CARD_BORDER))
  CALL putline(unit, '')
  IF (SE%adv >= 2) CALL putline(unit, '')
CONTAINS
  FUNCTION iszebra(k) RESULT(ans)
    ! Row k is an entry row with an even number
    INTEGER, INTENT(in) :: k
    LOGICAL :: ans
    INTEGER :: idata
    ans = .FALSE.
    IF (k < layrow1 .OR. k > klast .OR. k == layrowins) RETURN
    idata = k - layrow1 + 1
    IF (layrowins > 0 .AND. k > layrowins) idata = idata - 1
    ans = MOD(idata, 2) == 0
  END FUNCTION iszebra
END SUBROUTINE writecard

FUNCTION cardrow(s, ws, c) RESULT(ans)
  ! A line of a card: the side of the box, two blanks, s of width ws
  ! padded to the width c, two blanks and the side of the box
  CHARACTER(*), INTENT(in) :: s
  INTEGER, INTENT(in) :: ws, c
  CHARACTER(:), ALLOCATABLE :: ans
  ans = dispcolor_apply(UTF8_VLINE, CARD_BORDER)//'  '//s// &
        REPEAT(' ', MAX(0, c - ws))//'  '// &
        dispcolor_apply(UTF8_VLINE, CARD_BORDER)
END FUNCTION cardrow

SUBROUTINE putline(unit, s)
  ! Write the line s on unit
  INTEGER, INTENT(in) :: unit
  CHARACTER(*), INTENT(in) :: s
  SELECT CASE (unit)
  CASE (-1)
    CONTINUE
  CASE (-2)
    CALL putstr(s)
    CALL putnl
  CASE (-3)
    WRITE (*, '(A)') s
  CASE default
    WRITE (unit, '(A)') s
  END SELECT
END SUBROUTINE putline

PURE FUNCTION fancydots(t) RESULT(s)
  ! The dots of a cut in Unicode: "..." is an ellipsis between blanks,
  ! ":" a vertical ellipsis and ACHAR(1) a diagonal ellipsis
  CHARACTER(*), INTENT(in) :: t
  CHARACTER(:), ALLOCATABLE :: s
  INTEGER :: i
  s = ''
  i = 1
  charLoop: DO WHILE (i <= LEN(t))
    IF (i + 2 <= LEN(t)) THEN
      IF (t(i:i + 2) == '...') THEN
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
END FUNCTION fancydots

PURE FUNCTION hascutlab(lab, n) RESULT(ans)
  ! True if the labels lab are set for n rows or columns
  INTEGER, ALLOCATABLE, INTENT(in) :: lab(:)
  INTEGER, INTENT(in) :: n
  LOGICAL :: ans
  ans = .FALSE.
  IF (ALLOCATED(lab)) ans = SIZE(lab) == n
END FUNCTION hascutlab

SUBROUTINE titlespans(unit, row, c1, wt)
  ! Add the spans of a title of wt characters from column c1 of row.
  ! Its last titleinfo characters get the info style.
  INTEGER, INTENT(in) :: unit, row, c1, wt
  INTEGER :: ni
  ni = MIN(titleinfo, wt)
  CALL addspan(unit, row, c1, c1 + wt - ni - 1, DISPCOLOR_TITLE)
  CALL addspan(unit, row, c1 + wt - ni, c1 + wt - 1, DISPCOLOR_INFO)
END SUBROUTINE titlespans

SUBROUTINE cutbox(SE, boxp, colins, dcol)
  ! Insert the cut of disp_cut_next into the last box of SE%lun.
  ! The column of dots is the separator and "...", after column cutcol.
  ! The row of dots has ":" at the right end of each column.
  ! The layout of the matrix is updated.
  TYPE(settings), INTENT(in) :: SE
  CHARACTER, POINTER :: boxp(:, :)
  INTEGER, INTENT(out) :: colins ! dots are inserted after this column
  INTEGER, INTENT(out) :: dcol ! number of inserted box columns
  CHARACTER, POINTER :: nb(:, :)
  TYPE(boxlist), POINTER :: blp
  INTEGER :: rc, cc, w, h, drow, rowcut, k, knew, i, j
  colins = 0
  dcol = 0
  rc = cutrow
  IF (rc >= laym) rc = 0
  cc = cutcol
  IF (cc >= layn) cc = 0
  IF (rc == 0 .AND. cc == 0) RETURN
  w = SIZE(boxp, 1)
  h = SIZE(boxp, 2)
  IF (cc > 0) THEN
    colins = layce(cc)
    dcol = SE%lsep + 3
  END IF
  drow = 0
  rowcut = 0
  IF (rc > 0) THEN
    drow = 1
    rowcut = layrow1 + rc - 1
  END IF
  ALLOCATE (nb(w + dcol, h + drow))
  nb = ' '
  rowLoop: DO k = 1, h
    knew = k
    IF (drow > 0 .AND. k > rowcut) knew = k + 1
    IF (dcol == 0) THEN
      nb(:, knew) = boxp(:, k)
      CYCLE rowLoop
    END IF
    nb(1:colins, knew) = boxp(1:colins, k)
    nb(colins + dcol + 1:w + dcol, knew) = boxp(colins + 1:w, k)
    IF (k >= layrow1 .AND. k <= layrow1 + laym - 1) THEN
      DO i = 1, SE%lsep
        nb(colins + i, knew) = SE%sep(i:i)
      END DO
      nb(colins + SE%lsep + 1:colins + dcol, knew) = '.'
    END IF
  END DO rowLoop
  IF (dcol > 0) THEN
    laycs(cc + 1:) = laycs(cc + 1:) + dcol
    layce(cc + 1:) = layce(cc + 1:) + dcol
  END IF
  IF (drow > 0) THEN
    layrowins = rowcut + 1
    DO j = 1, layn
      nb(layce(j), layrowins) = ':'
    END DO
  END IF
  blp => getboxlist(SE%lun)
  DEALLOCATE (blp%lastbox%box)
  blp%lastbox%box => nb
  boxp => blp%lastbox%box
END SUBROUTINE cutbox

SUBROUTINE coloredcuts(unit, colins, dcol)
  ! Add the spans of the dots that cutbox inserted
  INTEGER, INTENT(in) :: unit, colins, dcol
  INTEGER :: k
  IF (dcol > 0) THEN
    dotLoop: DO k = layrow1, layrow1 + laym - 1 + MIN(1, layrowins)
      IF (k == layrowins) CYCLE dotLoop
      CALL addspan(unit, k, colins + 1, colins + dcol, DISPCOLOR_ELLIPSIS)
    END DO dotLoop
  END IF
  IF (layrowins > 0 .AND. layn > 0) THEN
    CALL addspan(unit, layrowins, laycs(1), layce(layn), &
                 DISPCOLOR_ELLIPSIS)
  END IF
END SUBROUTINE coloredcuts

SUBROUTINE coloredcells(SE, boxp)
  ! Add a span to each negative, zero, NaN or Inf entry of the matrix
  TYPE(settings), INTENT(in) :: SE
  CHARACTER, INTENT(in) :: boxp(:, :)
  INTEGER :: i, j, k, ck
  DO j = 1, layn
    DO i = 1, laym
      k = layrow1 + i - 1
      IF (layrowins > 0 .AND. k >= layrowins) k = k + 1
      ck = dispcolor_classify(tostr(boxp(laycs(j):layce(j), k)), &
                              SE%zas(1:SE%lzas))
      IF (ck /= DISPCOLOR_CELL_PLAIN) THEN
        CALL addspan(SE%lun, k, laycs(j), layce(j), dispcolor_cellstyle(ck))
      END IF
    END DO
  END DO
END SUBROUTINE coloredcells

PURE FUNCTION isnumericed(ed) RESULT(ans)
  ! True if the edit descriptor ed writes numbers, not text or logicals
  CHARACTER(*), INTENT(in) :: ed
  LOGICAL :: ans
  ans = SCAN(ed, 'AaLl') == 0 .AND. TRIM(ed) /= '()'
END FUNCTION isnumericed

SUBROUTINE addspan(unit, row, c1, c2, st)
  ! Add a colored span to the last box created on unit
  INTEGER, INTENT(in) :: unit, row, c1, c2
  TYPE(dispcolor_style), INTENT(in) :: st
  TYPE(boxlist), POINTER :: blp
  TYPE(boxnode), POINTER :: p
  IF (c1 > c2) RETURN
  blp => getboxlist(unit)
  p => blp%lastbox
  IF (.NOT. ASSOCIATED(p)) RETURN
  IF (.NOT. ALLOCATED(p%spans)) THEN
    ALLOCATE (p%spans(16))
  ELSE IF (p%nspan == SIZE(p%spans)) THEN
    BLOCK
      TYPE(boxspan), ALLOCATABLE :: tmp(:)
      ALLOCATE (tmp(2 * SIZE(p%spans)))
      tmp(1:p%nspan) = p%spans(1:p%nspan)
      CALL MOVE_ALLOC(tmp, p%spans)
    END BLOCK
  END IF
  p%nspan = p%nspan + 1
  p%spans(p%nspan) = boxspan(row, c1, c2, st)
END SUBROUTINE addspan

FUNCTION boxline(p, k, fancy, rowst) RESULT(s)
  ! Row k of box p, with the escape codes of its spans.
  ! The spans of the row are sorted by their first column.
  ! A span that overlaps an earlier one is shortened.
  ! With fancy, the dots of a cut are Unicode ellipses.
  ! rowst colors the text outside the spans, and fills the blank colors
  ! of the spans.
  TYPE(boxnode), INTENT(in) :: p
  INTEGER, INTENT(in) :: k
  LOGICAL, OPTIONAL, INTENT(in) :: fancy
  TYPE(dispcolor_style), OPTIONAL, INTENT(in) :: rowst
  CHARACTER(:), ALLOCATABLE :: s
  CHARACTER(SIZE(p%box, 1)) :: plain
  INTEGER :: i, j, nk, pos, c1, c2, tmp
  INTEGER, ALLOCATABLE :: idx(:)
  LOGICAL :: fy
  TYPE(dispcolor_style) :: st
  plain = tostr(p%box(:, k))
  fy = .FALSE.
  IF (PRESENT(fancy)) fy = fancy
  IF (p%nspan == 0 .AND. .NOT. PRESENT(rowst)) THEN
    s = plain
    RETURN
  END IF
  ! Spans of row k, sorted by insertion (few per row, mostly in order)
  IF (p%nspan == 0) THEN
    ALLOCATE (idx(0))
  ELSE
    idx = PACK([(i, i=1, p%nspan)], p%spans(1:p%nspan)%row == k)
  END IF
  nk = SIZE(idx)
  DO i = 2, nk
    tmp = idx(i)
    j = i - 1
    sortLoop: DO WHILE (j >= 1)
      IF (p%spans(idx(j))%c1 <= p%spans(tmp)%c1) EXIT sortLoop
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
    IF (c1 > c2) CYCLE spanLoop
    st = spanstyle(p%spans(idx(i))%st)
    s = s//gap(plain(pos:c1 - 1))
    IF (fy .AND. isdots(p%spans(idx(i))%st)) THEN
      s = s//dispcolor_apply(fancydots(plain(c1:c2)), st)
    ELSE
      s = s//dispcolor_apply(plain(c1:c2), st)
    END IF
    pos = c2 + 1
  END DO spanLoop
  s = s//gap(plain(pos:))
CONTAINS
  FUNCTION spanstyle(a) RESULT(b)
    ! The style a, with its blank colors taken from rowst
    TYPE(dispcolor_style), INTENT(in) :: a
    TYPE(dispcolor_style) :: b
    b = a
    IF (.NOT. PRESENT(rowst)) RETURN
    IF (LEN_TRIM(b%fg) == 0) b%fg = rowst%fg
    IF (LEN_TRIM(b%bg) == 0) b%bg = rowst%bg
  END FUNCTION spanstyle
  FUNCTION gap(t) RESULT(g)
    ! Text outside the spans, in the style rowst if it is present
    CHARACTER(*), INTENT(in) :: t
    CHARACTER(:), ALLOCATABLE :: g
    IF (PRESENT(rowst) .AND. LEN(t) > 0) THEN
      g = dispcolor_apply(t, rowst)
    ELSE
      g = t
    END IF
  END FUNCTION gap
  PURE FUNCTION isdots(a) RESULT(ans)
    ! a is the style of the dots of a cut
    TYPE(dispcolor_style), INTENT(in) :: a
    LOGICAL :: ans
    ans = a%fg == DISPCOLOR_ELLIPSIS%fg .AND. &
          a%style == DISPCOLOR_ELLIPSIS%style
  END FUNCTION isdots
END FUNCTION boxline

SUBROUTINE dispboxlist(unit, sep)
  ! Display the list of boxes associated with unit
  INTEGER, INTENT(in) :: unit
  TYPE(boxnode), POINTER :: pfirst, p
  TYPE(boxlist), POINTER :: blp
  INTEGER k, nlines, h, w, ns
  CHARACTER(*), INTENT(in) :: sep
  blp => getboxlist(unit)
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
      IF (k <= h) THEN
        SELECT CASE (unit)
        CASE (-1)
          CONTINUE
        CASE (-2)
          CALL putstr(sep(1:ns)//boxline(p, k))
        CASE (-3)
          WRITE (*, '(2A)', advance='no') sep(1:ns), boxline(p, k)
        CASE default
          WRITE (unit, '(2A)', advance='no') sep(1:ns), boxline(p, k)
        END SELECT
      ELSE
        SELECT CASE (unit)
        CASE (-1)
          CONTINUE
        CASE (-2)
          CALL putstr(sep(1:ns)//REPEAT(' ', w))
        CASE (-3)
          WRITE (*, '(2A)', advance='no') sep(1:ns), REPEAT(' ', w)
        CASE default
          WRITE (unit, '(2A)', advance='no') sep(1:ns), REPEAT(' ', w)
        END SELECT
      END IF
      p => p%nextbox
      ns = LEN(sep)
    END DO
    CALL dispnewline(unit)
  END DO
  CALL clearboxlist(unit)
END SUBROUTINE dispboxlist

SUBROUTINE dispnewline(unit)
  INTEGER, INTENT(in) :: unit
  SELECT CASE (unit)
  CASE (-1); CONTINUE
  CASE (-2); CALL putnl
  CASE (-3); WRITE (*, *)
  CASE default; WRITE (unit, *)
  END SELECT
END SUBROUTINE dispnewline

!   subroutine print_boxes
!     ! Print info on all boxes (used for debug purposes)
!     integer :: k
!     type(boxlist), pointer :: bl
!     type(boxnode), pointer :: p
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

END MODULE DISPMODULE_UTIL
