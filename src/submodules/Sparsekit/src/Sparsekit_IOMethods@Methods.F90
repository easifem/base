! This program is a part of EASIFEM library
! Copyright (C) 2020-2026  Vikas Sharma, Ph.D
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
! along with this program.  If not, see <https://www.gnu.org/licenses/>
!
! This file is part of the modern Fortran version of SPARSKIT 2, which was
! written by Yousef Saad and others.
! Copyright (C) 2005 the Regents of the University of Minnesota
! SPARSKIT is licensed under the GNU Lesser General Public License,
! version 2.1 or any later version (src/modules/Sparsekit/LICENSE.lgpl2.1).
! Changed in December 2026: rewritten in modern Fortran for EASIFEM.

!> author: Y. Saad
! date: 1989-09
! summary: Read, write and plot sparse matrices
!
! The interfaces in `Sparsekit_IOMethods.F90` document each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_IOMethods`

SUBMODULE(Sparsekit_IOMethods) Methods
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: stdout
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                        CSCReadHarwellBoeing
!----------------------------------------------------------------------------

MODULE PROCEDURE CSCReadHarwellBoeing
INTEGER(I4B) :: i
INTEGER(I4B) :: iend
INTEGER(I4B) :: nlen
INTEGER(I4B) :: lenrhs
INTEGER(I4B) :: n
INTEGER(I4B) :: next
INTEGER(I4B) :: nvec
CHARACTER(len=16) :: ptrfmt
CHARACTER(len=16) :: indfmt
CHARACTER(len=20) :: valfmt
CHARACTER(len=20) :: rhsfmt
CHARACTER(len=3) :: rhstyp
INTEGER(I4B) :: totcrd
INTEGER(I4B) :: ptrcrd
INTEGER(I4B) :: indcrd
INTEGER(I4B) :: valcrd
INTEGER(I4B) :: rhscrd
INTEGER(I4B) :: neltvl
INTEGER(I4B) :: nrwindx

ierr = 0
lenrhs = nrhs
READ (iounit, 10) title, key, totcrd, ptrcrd, indcrd, valcrd, rhscrd, TYPE, &
  nrow, ncol, nnz, neltvl, ptrfmt, indfmt, valfmt, rhsfmt
10 FORMAT(a72, a8/5i14/a3, 11x, 4i14/2a16, 2a20)
IF (rhscrd .GT. 0) READ (iounit, 11) rhstyp, nrhs, nrwindx
11 FORMAT(a3, 11x, i14, i14)
IF (job .LE. 0) RETURN
! check whether matrix is readable
n = ncol
IF (ncol .GT. nmax) ierr = 1
IF (nnz .GT. nzmax) ierr = ierr + 2
IF (ierr .NE. 0) RETURN
! read pointer and row numbers
READ (iounit, ptrfmt) (ia(i), i=1, n + 1)
READ (iounit, indfmt) (ja(i), i=1, nnz)
! read the values of the matrix
IF (job .LE. 1) RETURN
IF (valcrd .LE. 0) THEN
  job = 1
  RETURN
END IF
READ (iounit, valfmt) (a(i), i=1, nnz)
! read the right-hand sides
IF (job .LE. 2) RETURN
IF (rhscrd .LE. 0) THEN
  job = 2
  nrhs = 0
  RETURN
END IF
! read right-hand-sides
IF (rhstyp(1:1) .EQ. 'M') THEN
  ierr = 4
  RETURN
END IF
guesol = rhstyp(2:3)
nvec = 1
IF (guesol(1:1) .EQ. 'G' .OR. guesol(1:1) .EQ. 'g') nvec = nvec + 1
IF (guesol(2:2) .EQ. 'X' .OR. guesol(2:2) .EQ. 'x') nvec = nvec + 1
nlen = nrhs*nrow
IF (nlen*nvec .GT. lenrhs) THEN
  ierr = 5
  RETURN
END IF
! read right-hand-sides
next = 1
iend = nlen
READ (iounit, rhsfmt) (rhs(i), i=next, iend)
! read initial guesses if available
IF (guesol(1:1) .EQ. 'G' .OR. guesol(1:1) .EQ. 'g') THEN
  next = next + nlen
  iend = iend + nlen
  READ (iounit, rhsfmt) (rhs(i), i=next, iend)
END IF
! read exact solutions if available
IF (guesol(2:2) .EQ. 'X' .OR. guesol(2:2) .EQ. 'x') THEN
  next = next + nlen
  iend = iend + nlen
  READ (iounit, rhsfmt) (rhs(i), i=next, iend)
END IF
RETURN
END PROCEDURE CSCReadHarwellBoeing

!----------------------------------------------------------------------------
!                                                       CSCWriteHarwellBoeing
!----------------------------------------------------------------------------

MODULE PROCEDURE CSCWriteHarwellBoeing
INTEGER(I4B) :: i
INTEGER(I4B) :: iend
INTEGER(I4B) :: ihead
INTEGER(I4B) :: ndigit
INTEGER(I4B) :: next
CHARACTER(len=16) :: ptrfmt
CHARACTER(len=16) :: indfmt
CHARACTER(len=20) :: valfmt
CHARACTER(len=3) :: rhstyp
INTEGER(I4B) :: totcrd
INTEGER(I4B) :: ptrcrd
INTEGER(I4B) :: indcrd
INTEGER(I4B) :: valcrd
INTEGER(I4B) :: rhscrd
INTEGER(I4B) :: nnz
INTEGER(I4B) :: nrhs
INTEGER(I4B) :: nlen
INTEGER(I4B) :: nperli
INTEGER(I4B) :: nrwindx
CHARACTER(len=28) :: ix

! compute pointer format
nnz = ia(ncol + 1) - 1
IF (nnz .EQ. 0) THEN
  RETURN
END IF
nlen = INT(alog10(0.1 + REAL(nnz + 1))) + 1
nperli = 80/nlen
ptrcrd = ncol/nperli + 1
IF (nlen .GT. 9) THEN
  ix = '(''('',i2,''I'',i2,'')'' )'
ELSE
  ix = '(''('',i2,''I'',i1,'')'' )'
END IF
WRITE (ptrfmt, ix) nperli, nlen
! compute row index format
nlen = INT(alog10(0.1 + REAL(nrow))) + 1
nperli = min0(80/nlen, nnz)
indcrd = (nnz - 1)/nperli + 1
WRITE (indfmt, '(''('',i2,''I'',i1,'')'')') nperli, nlen
! compute values and rhs format (using the same for both)
valcrd = 0
rhscrd = 0
nrhs = 0
valfmt = ' '
! skip this part without values
skip_to_20_1: BLOCK
  IF (job .LE. 1) THEN
    EXIT skip_to_20_1
  END IF
  IF (ifmt .GE. 100) THEN
    ihead = ifmt/100
    ndigit = ifmt - 100*ihead
    nlen = ihead + ndigit + 2
    nperli = 80/nlen
    IF (nlen .LE. 9) THEN
      ix = '(''('',i2,''F'',i1,''.'',i1,'')'' )'
    ELSE IF (ndigit .LE. 9) THEN
      ix = '(''('',i2,''F'',i2,''.'',i1,'')'' )'
    ELSE
      ix = '(''('',i2,''F'',i2,''.'',i2,'')'' )'
    END IF
    WRITE (valfmt, ix) nperli, nlen, ndigit
  ELSE
    ndigit = ifmt
    nlen = ndigit + 6
    nperli = 80/nlen
    IF (nperli .LE. 9) THEN
      IF (nlen .LE. 9) THEN
        ix = '(''('',i1,''D'',i1,''.'',i1,'')'' )'
      ELSE IF (ndigit .LE. 9) THEN
        ix = '(''('',i1,''D'',i2,''.'',i1,'')'' )'
      ELSE
        ix = '(''('',i1,''D'',i2,''.'',i2,'')'' )'
      END IF
    ELSE
      IF (nlen .LE. 9) THEN
        ix = '(''('',i2,''D'',i1,''.'',i1,'')'' )'
      ELSE IF (ndigit .LE. 9) THEN
        ix = '(''('',i2,''D'',i2,''.'',i1,'')'' )'
      ELSE
        ix = '(''('',i2,''D'',i2,''.'',i2,'')'' )'
      END IF
    END IF
    WRITE (valfmt, ix) nperli, nlen, ndigit
  END IF
  valcrd = (nnz - 1)/nperli + 1
  nrhs = job - 2
  IF (nrhs .GE. 1) THEN
    i = (nrhs*nrow - 1)/nperli + 1
    rhscrd = i
    IF (guesol(1:1) .EQ. 'G' .OR. guesol(1:1) .EQ. 'g') rhscrd = rhscrd + i
    IF (guesol(2:2) .EQ. 'X' .OR. guesol(2:2) .EQ. 'x') rhscrd = rhscrd + i
    rhstyp = 'F'//guesol
  END IF
END BLOCK skip_to_20_1
CONTINUE
totcrd = ptrcrd + indcrd + valcrd + rhscrd
! write 4-line or five line header
WRITE (iounit, 10) title, key, totcrd, ptrcrd, indcrd, valcrd, rhscrd, TYPE, &
  nrow, ncol, nnz, nrhs, ptrfmt, indfmt, valfmt, valfmt
nrwindx = 0
IF (nrhs .GE. 1) WRITE (iounit, 11) rhstyp, nrhs, nrwindx
10 FORMAT(a72, a8/5i14/a3, 11x, 4i14/2a16, 2a20)
11 FORMAT(a3, 11x, i14, i14)
WRITE (iounit, ptrfmt) (ia(i), i=1, ncol + 1)
WRITE (iounit, indfmt) (ja(i), i=1, nnz)
IF (job .LE. 1) RETURN
WRITE (iounit, valfmt) (a(i), i=1, nnz)
IF (job .LE. 2) RETURN
nlen = nrow*nrhs
next = 1
iend = nlen
WRITE (iounit, valfmt) (rhs(i), i=next, iend)
! write initial guesses if available
IF (guesol(1:1) .EQ. 'G' .OR. guesol(1:1) .EQ. 'g') THEN
  next = next + nlen
  iend = iend + nlen
  WRITE (iounit, valfmt) (rhs(i), i=next, iend)
END IF
! write exact solutions if available
IF (guesol(2:2) .EQ. 'X' .OR. guesol(2:2) .EQ. 'x') THEN
  next = next + nlen
  iend = iend + nlen
  WRITE (iounit, valfmt) (rhs(i), i=next, iend)
END IF
RETURN
END PROCEDURE CSCWriteHarwellBoeing

!----------------------------------------------------------------------------
!                                                                  CSRDisplay
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRDisplay
INTEGER(I4B) :: i
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2

DO i = i1, i2
  k1 = ia(i)
  k2 = ia(i + 1) - 1
  CALL Display("row "//ToString(i), unitNo=iout)
  IF (k2 .LT. k1) THEN
    CALL Display("  no elements", unitNo=iout)
    CYCLE
  END IF
  CALL Display("  columns = "//ToString(ja(k1:k2)), unitNo=iout)
  IF (values) CALL Display("  values = "//ToString(a(k1:k2)), unitNo=iout)
END DO
END PROCEDURE CSRDisplay

!----------------------------------------------------------------------------
!                                                              PlotPostScript
!----------------------------------------------------------------------------

MODULE PROCEDURE PlotPostScript
REAL :: haf
INTEGER(I4B) :: isep
INTEGER(I4B) :: kol
INTEGER(I4B) :: m
REAL :: zero
INTEGER(I4B) :: n
INTEGER(I4B) :: nr
INTEGER(I4B) :: nc
INTEGER(I4B) :: maxdim
INTEGER(I4B) :: istart
INTEGER(I4B) :: ilast
INTEGER(I4B) :: ii
INTEGER(I4B) :: k
INTEGER(I4B) :: ltit
REAL :: lrmrgn
REAL :: botmrgn
REAL :: xtit
REAL :: ytit
REAL :: ytitof
REAL :: fnstit
REAL :: siz
REAL :: xl
REAL :: xr
REAL :: yb
REAL :: yt
REAL :: scfct
REAL :: u2dot
REAL :: frlw
REAL :: delt
REAL :: paperx
REAL :: conv
REAL :: xx
REAL :: yy
LOGICAL(LGT) :: square

! change square to .true. if you prefer a square frame around
! a rectangular matrix
DATA haf/0.5/, zero/0.0/, conv/2.54/, square/.FALSE./
siz = plotsize
nr = nrow
nc = ncol
n = nc
IF (mode .EQ. 0) n = nr
maxdim = MAX(nrow, ncol)
m = 1 + maxdim
nc = nc + 1
nr = nr + 1
! units (cm or in) to dot conversion factor and paper size
IF (munt .EQ. 'cm' .OR. munt .EQ. 'CM') THEN
  u2dot = 72.0/conv
  paperx = 21.0
ELSE
  u2dot = 72.0
  paperx = 8.5*conv
  siz = siz*conv
END IF
! left and right margins (drawing is centered)
lrmrgn = (paperx - siz)/2.0
! bottom margin : 2 cm
botmrgn = 2.0
! scaling factor
scfct = siz*u2dot/m
! matrix frame line width
frlw = 0.25
! font size for title (cm)
fnstit = 0.5
ltit = GetTrimmedLength(title)
! position of title : centered horizontally
! at 1.0 cm vertically over the drawing
ytitof = 1.0
xtit = paperx/2.0
ytit = botmrgn + siz*nr/m + ytitof
! almost exact bounding box
xl = lrmrgn*u2dot - scfct*frlw/2
xr = (lrmrgn + siz)*u2dot + scfct*frlw/2
yb = botmrgn*u2dot - scfct*frlw/2
yt = (botmrgn + siz*nr/m)*u2dot + scfct*frlw/2
IF (ltit .GT. 0) THEN
  yt = yt + (ytitof + fnstit*0.70)*u2dot
END IF
! add some room to bounding box
delt = 10.0
xl = xl - delt
xr = xr + delt
yb = yb - delt
yt = yt + delt
! correction for title under the drawing
IF (ptitle .EQ. 0 .AND. ltit .GT. 0) THEN
  ytit = botmrgn + fnstit*0.3
  botmrgn = botmrgn + ytitof + fnstit*0.7
END IF
! begin of output
WRITE (iunt, 10) '%!'
WRITE (iunt, 10) '%%Creator: PlotPostScript routine'
WRITE (iunt, 12) '%%BoundingBox:', xl, yb, xr, yt
WRITE (iunt, 10) '%%EndComments'
WRITE (iunt, 10) '/cm {72 mul 2.54 div} def'
WRITE (iunt, 10) '/mc {72 div 2.54 mul} def'
WRITE (iunt, 10) '/pnum { 72 div 2.54 mul 20 string'
WRITE (iunt, 10) 'cvs print ( ) print} def'
WRITE (iunt, 10) '/Cshow {dup stringwidth pop -2 div 0 rmoveto show} def'
! we leave margins etc. in cm so it is easy to modify them if
! needed by editing the output file
WRITE (iunt, 10) 'gsave'
IF (ltit .GT. 0) THEN
  WRITE (iunt, *) '/Helvetica findfont ', fnstit, ' cm scalefont setfont '
  WRITE (iunt, *) xtit, ' cm ', ytit, ' cm moveto '
  ! a backslash is needed before a parenthesis and before a backslash
  WRITE (iunt, '(A)', advance='NO') '('
  DO k = 1, ltit
    IF (INDEX('()'//CHAR(92), title(k:k)) .GT. 0) &
      WRITE (iunt, '(A)', advance='NO') CHAR(92)
    WRITE (iunt, '(A)', advance='NO') title(k:k)
  END DO
  WRITE (iunt, '(A)') ') Cshow'
END IF
WRITE (iunt, *) lrmrgn, ' cm ', botmrgn, ' cm translate'
WRITE (iunt, *) siz, ' cm ', m, ' div dup scale '
! draw a frame around the matrix
WRITE (iunt, *) frlw, ' setlinewidth'
WRITE (iunt, 10) 'newpath'
WRITE (iunt, 11) 0, 0, ' moveto'
IF (square) THEN
  WRITE (iunt, 11) m, 0, ' lineto'
  WRITE (iunt, 11) m, m, ' lineto'
  WRITE (iunt, 11) 0, m, ' lineto'
ELSE
  WRITE (iunt, 11) nc, 0, ' lineto'
  WRITE (iunt, 11) nc, nr, ' lineto'
  WRITE (iunt, 11) 0, nr, ' lineto'
END IF
WRITE (iunt, 10) 'closepath stroke'
! drawing the separation lines
WRITE (iunt, *) ' 0.2 setlinewidth'
DO kol = 1, nlines
  isep = lines(kol)
  ! horizontal lines
  yy = REAL(nrow - isep) + haf
  xx = REAL(ncol + 1)
  WRITE (iunt, 13) zero, yy, ' moveto '
  WRITE (iunt, 13) xx, yy, ' lineto stroke '
  ! vertical lines
  xx = REAL(isep) + haf
  yy = REAL(nrow + 1)
  WRITE (iunt, 13) xx, zero, ' moveto '
  WRITE (iunt, 13) xx, yy, ' lineto stroke '
END DO
! plotting loop
WRITE (iunt, 10) '1 1 translate'
WRITE (iunt, 10) '0.8 setlinewidth'
WRITE (iunt, 10) '/p {moveto 0 -.40 rmoveto '
WRITE (iunt, 10) '           0  .80 rlineto stroke} def'
DO ii = 1, n
  istart = ia(ii)
  ilast = ia(ii + 1) - 1
  IF (mode .EQ. 1) THEN
    DO k = istart, ilast
      WRITE (iunt, 11) ii - 1, nrow - ja(k), ' p'
    END DO
  ELSE
    DO k = istart, ilast
      WRITE (iunt, 11) ja(k) - 1, nrow - ii, ' p'
    END DO
    ! add diagonal element if MSR mode.
    IF (mode .EQ. 2) WRITE (iunt, 11) ii - 1, nrow - ii, ' p'
  END IF
END DO
WRITE (iunt, 10) 'showpage'
RETURN
10 FORMAT(a)
11 FORMAT(2(i6, 1x), a)
12 FORMAT(a, 4(1x, f9.2))
13 FORMAT(2(f9.2, 1x), a)
END PROCEDURE PlotPostScript

!----------------------------------------------------------------------------
!                                                            GetTrimmedLength
!----------------------------------------------------------------------------

MODULE PROCEDURE GetTrimmedLength
GetTrimmedLength = LEN_TRIM(s)
END PROCEDURE GetTrimmedLength

!----------------------------------------------------------------------------
!                                                                     PlotPic
!----------------------------------------------------------------------------

MODULE PROCEDURE PlotPic
REAL :: hscale
INTEGER(I4B) :: ii
INTEGER(I4B) :: ilast
INTEGER(I4B) :: ips
INTEGER(I4B) :: istart
INTEGER(I4B) :: k
INTEGER(I4B) :: maxdim
INTEGER(I4B) :: n
INTEGER(I4B) :: nnz
REAL :: ptsize
REAL :: tiny
REAL :: vscale
REAL :: xht
REAL :: xnrow
REAL :: xshift
REAL :: xwid
REAL :: yshift
REAL :: x
REAL :: y

n = ncol
IF (mode .EQ. 0) n = nrow
nnz = ia(n + 1) - ia(1)
maxdim = max0(nrow, ncol)
xnrow = REAL(nrow)
ptsize = 0.08
hscale = (7.0 - 2.0*ptsize)/REAL(MAX(maxdim - 1, 1))
vscale = hscale
xwid = ptsize + REAL(ncol - 1)*hscale + ptsize
xht = ptsize + REAL(nrow - 1)*vscale + ptsize
xshift = (7.0 - xwid)/2.0
yshift = (7.0 - xht)/2.0
IF (MOD(job, 10) .EQ. 1) THEN
  WRITE (iounit, 88)
ELSE
  WRITE (iounit, 89)
END IF
88 FORMAT('.PS 5in', /, '.po 1.8i')
89 FORMAT('.PS', /, '.po 0.7i')
WRITE (iounit, 90)
90 FORMAT('box invisible wid 7.0 ht 7.0 with .sw at (0.0,0.0) ')
WRITE (iounit, 91) xwid, xht, xshift, yshift
91 FORMAT('box wid ', f5.2, ' ht ', f5.2, ' with .sw at (', f5.2, ',', f5.2, &
  ')')
! shift points slightly to account for the size of a dot
tiny = 0.03
IF (MOD(job, 10) .EQ. 1) tiny = 0.05
xshift = xshift + ptsize - tiny
yshift = yshift + ptsize + tiny
ips = 8
IF (maxdim .LE. 500) ips = 10
IF (maxdim .LE. 300) ips = 12
IF (maxdim .LE. 100) ips = 16
IF (maxdim .LT. 50) ips = 24
WRITE (iounit, 92) ips
92 FORMAT('.ps ', i2)
! plotting loop
DO ii = 1, n
  istart = ia(ii)
  ilast = ia(ii + 1) - 1
  IF (mode .NE. 0) THEN
    x = REAL(ii - 1)
    DO k = istart, ilast
      y = xnrow - REAL(ja(k))
      WRITE (iounit, 128) xshift + x*hscale, yshift + y*vscale
    END DO
  ELSE
    y = xnrow - REAL(ii)
    DO k = istart, ilast
      x = REAL(ja(k) - 1)
      WRITE (iounit, 128) xshift + x*hscale, yshift + y*vscale
    END DO
  END IF
END DO
128 FORMAT('"." at ', f6.3, ',', f6.3, ' ljust  ')
WRITE (iounit, 129)
129 FORMAT('.PE')
! quit if caption not desired.
IF ((job/10) .NE. 1) RETURN
WRITE (iounit, 127) key, TYPE, title
WRITE (iounit, 130) nrow, ncol, nnz
127 FORMAT('.sp 4'/'.ll 7i'/'.ps 12'/'.po 0.7i'/'.ce 3'/, 'Matrix:  ', a8, &
  ',  Type:  ', a3, /, a72)
130 FORMAT('Dimension: ', i0, ' x ', i0, ',  Nonzero elements: ', i0)
RETURN
END PROCEDURE PlotPic

!----------------------------------------------------------------------------
!                                                                   WriteSMMS
!----------------------------------------------------------------------------

MODULE PROCEDURE WriteSMMS
INTEGER(I4B) :: i
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
LOGICAL(LGT) :: msr
LOGICAL(LGT) :: csc

! determine mode ( msr or csr )
msr = .FALSE.
csc = .FALSE.
IF (MOD(mode, 10) .EQ. 1) csc = .TRUE.
IF ((mode/10) .EQ. 1) msr = .TRUE.
WRITE (iout, *) n
DO i = first, last
  k1 = ia(i)
  k2 = ia(i + 1) - 1
  IF (msr) WRITE (iout, '(2(1x,i10),es25.16e3)') i, i, a(i)
  DO k = k1, k2
    IF (csc) THEN
      WRITE (iout, '(2(1x,i10),es25.16e3)') ja(k), i, a(k)
    ELSE
      WRITE (iout, '(2(1x,i10),es25.16e3)') i, ja(k), a(k)
    END IF
  END DO
END DO
END PROCEDURE WriteSMMS

!----------------------------------------------------------------------------
!                                                                 CSRReadSMMS
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRReadSMMS
INTEGER(I4B) :: row
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k
REAL(DFP) :: x
INTEGER(I4B) :: io_status

REWIND (iout)
nnz = 0
ia(1) = 1
row = 1
READ (iout, *, iostat=io_status) n
IF (io_status .NE. 0) THEN
  ierr = MERGE(1, 2, io_status .GT. 0)
  n = 0
  RETURN
END IF
IF ((n .LE. 0) .OR. (n .GT. nmax)) THEN
  ierr = 3
  n = 0
  RETURN
END IF
DO
  READ (iout, *, iostat=io_status) i, j, x
  IF (io_status .LT. 0) EXIT
  IF (io_status .GT. 0) THEN
    ierr = 1
    n = 0
    RETURN
  END IF
  nnz = nnz + 1
  ! only count the elements that do not fit
  IF (nnz .GT. nzmax) CYCLE
  IF (i .LT. row .OR. i .GT. n) THEN
    ierr = MERGE(5, 6, i .LT. row)
    n = 0
    RETURN
  END IF
  ! set the pointers when needed
  DO k = row + 1, i
    ia(k) = nnz
  END DO
  row = i
  ja(nnz) = j
  a(nnz) = x
END DO
IF (nnz .EQ. 0 .OR. nnz .GT. nzmax) THEN
  ierr = 4
  n = 0
  RETURN
END IF
! the last rows can be empty
ia(row + 1:n + 1) = nnz + 1
ierr = 0
RETURN
END PROCEDURE CSRReadSMMS

!----------------------------------------------------------------------------
!                                                                 CSRReadText
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRReadText
INTEGER(I4B) :: i
INTEGER(I4B) :: io_status

! read the size of the matrix
REWIND (iounit)
READ (iounit, *, iostat=io_status) n
IF (io_status .GT. 0) THEN
  ierr = 1
  n = 0
  RETURN
END IF
IF (io_status .LT. 0) THEN
  ierr = 2
  n = 0
  RETURN
END IF
IF ((n .LE. 0) .OR. (n .GT. nmax)) THEN
  ierr = 3
  n = 0
  n = 0
  RETURN
END IF
! read the pointer array ia(*)
READ (iounit, *, iostat=io_status) (ia(i), i=1, n + 1)
IF (io_status .GT. 0) THEN
  ierr = 1
  n = 0
  RETURN
END IF
IF (io_status .LT. 0) THEN
  ierr = 2
  n = 0
  RETURN
END IF
! number of nonzeros
nnz = ia(n + 1) - 1
IF ((nnz .LE. 0) .OR. (nnz .GT. nzmax)) THEN
  ierr = 4
  n = 0
  RETURN
END IF
! read the column indices array
READ (iounit, *, iostat=io_status) (ja(i), i=1, nnz)
IF (io_status .GT. 0) THEN
  ierr = 1
  n = 0
  RETURN
END IF
IF (io_status .LT. 0) THEN
  ierr = 2
  n = 0
  RETURN
END IF
! read the matrix elements
READ (iounit, *, iostat=io_status) (a(i), i=1, nnz)
IF (io_status .GT. 0) THEN
  ierr = 1
  n = 0
  RETURN
END IF
IF (io_status .LT. 0) THEN
  ierr = 2
  n = 0
  RETURN
END IF
! normal return
ierr = 0
RETURN
! error in reading I/O unit
ierr = 1
n = 0
RETURN
! EOF reached in reading
ierr = 2
n = 0
RETURN
! n non-positive or too large
ierr = 3
n = 0
n = 0
RETURN
! NNZ non-positive or too large
ierr = 4
n = 0
RETURN
END PROCEDURE CSRReadText

!----------------------------------------------------------------------------
!                                                                CSRWriteText
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRWriteText
CHARACTER(len=16) :: ptrfmt
CHARACTER(len=16) :: indfmt
CHARACTER(len=20) :: valfmt
INTEGER(I4B) :: nlen
INTEGER(I4B) :: nperli
INTEGER(I4B) :: nnz
INTEGER(I4B) :: i
INTEGER(I4B) :: ihead
INTEGER(I4B) :: ndigit
CHARACTER(len=28) :: ix
INTEGER(I4B) :: io_status

! compute pointer format
nnz = ia(n + 1)
nlen = INT(alog10(0.1 + REAL(nnz))) + 2
nnz = nnz - 1
nperli = 80/nlen
IF (nlen .GT. 9) THEN
  ix = '(''('',i2,''I'',i2,'')'' )'
ELSE
  ix = '(''('',i2,''I'',i1,'')'' )'
END IF
WRITE (ptrfmt, ix) nperli, nlen
! compute row index format
nlen = INT(alog10(0.1 + REAL(n))) + 2
nperli = MAX(1, min0(80/nlen, nnz))
WRITE (indfmt, '(''('',i2,''I'',i1,'')'' )') nperli, nlen
! compute value format
IF (ifmt .GE. 100) THEN
  ihead = ifmt/100
  ndigit = ifmt - 100*ihead
  nlen = ihead + ndigit + 3
  nperli = 80/nlen
  IF (nlen .LE. 9) THEN
    ix = '(''('',i2,''F'',i1,''.'',i1,'')'' )'
  ELSE IF (ndigit .LE. 9) THEN
    ix = '(''('',i2,''F'',i2,''.'',i1,'')'' )'
  ELSE
    ix = '(''('',i2,''F'',i2,''.'',i2,'')'' )'
  END IF
  WRITE (valfmt, ix) nperli, nlen, ndigit
ELSE
  ndigit = ifmt
  ! this has a space before a negative number
  nlen = ndigit + 8
  nperli = 80/nlen
  IF (nperli .LE. 9) THEN
    IF (nlen .LE. 9) THEN
      ix = '(''('',i1,''D'',i1,''.'',i1,'')'' )'
    ELSE IF (ndigit .LE. 9) THEN
      ix = '(''('',i1,''D'',i2,''.'',i1,'')'' )'
    ELSE
      ix = '(''('',i1,''D'',i2,''.'',i2,'')'' )'
    END IF
  ELSE
    IF (nlen .LE. 9) THEN
      ix = '(''('',i2,''D'',i1,''.'',i1,'')'' )'
    ELSE IF (ndigit .LE. 9) THEN
      ix = '(''('',i2,''D'',i2,''.'',i1,'')'' )'
    ELSE
      ix = '(''('',i2,''D'',i2,''.'',i2,'')'' )'
    END IF
  END IF
  WRITE (valfmt, ix) nperli, nlen, ndigit
END IF
! output the data
ierr = 0
WRITE (iounit, *, iostat=io_status) n
IF (io_status .EQ. 0) WRITE (iounit, ptrfmt, iostat=io_status) &
  (ia(i), i=1, n + 1)
IF (io_status .EQ. 0 .AND. nnz .GT. 0) &
  WRITE (iounit, indfmt, iostat=io_status) (ja(i), i=1, nnz)
IF (io_status .EQ. 0 .AND. nnz .GT. 0) &
  WRITE (iounit, valfmt, iostat=io_status) (a(i), i=1, nnz)
IF (io_status .EQ. 0) RETURN
! write the matrix to the standard output instead
ierr = 1
CALL Display(val=iounit, msg="CSRWriteText: cannot write to unit ", &
             unitNo=stderr)
CALL Display(val=n, msg="n = ", unitNo=stdout)
CALL Display(val=ia(1:n + 1), msg="ia", unitNo=stdout, orient="row", &
             full=.TRUE.)
IF (nnz .GT. 0) THEN
  CALL Display(val=ja(1:nnz), msg="ja", unitNo=stdout, orient="row", &
               full=.TRUE.)
  CALL Display(val=a(1:nnz), msg="a", unitNo=stdout, orient="row", &
               full=.TRUE.)
END IF
END PROCEDURE CSRWriteText

!----------------------------------------------------------------------------
!                                                              CSRWriteBinary
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRWriteBinary
INTEGER(I4B) :: k
INTEGER(I4B) :: nnz
INTEGER(I4B) :: io_status

nnz = ia(n + 1) - ia(1)
WRITE (unit=iout, iostat=io_status) n
IF (io_status .GT. 0) THEN
  ierr = 1
  RETURN
END IF
WRITE (unit=iout, iostat=io_status) (ia(k), k=1, n + 1)
IF (io_status .GT. 0) THEN
  ierr = 1
  RETURN
END IF
IF (nnz .GT. 0) THEN
  WRITE (unit=iout, iostat=io_status) (ja(k), k=1, nnz)
  IF (io_status .GT. 0) THEN
    ierr = 1
    RETURN
  END IF
  WRITE (unit=iout, iostat=io_status) (a(k), k=1, nnz)
  IF (io_status .GT. 0) THEN
    ierr = 1
    RETURN
  END IF
END IF
ierr = 0
RETURN
ierr = 1
RETURN
END PROCEDURE CSRWriteBinary

!----------------------------------------------------------------------------
!                                                               CSRReadBinary
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRReadBinary
INTEGER(I4B) :: k
INTEGER(I4B) :: io_status

REWIND iounit
READ (unit=iounit, iostat=io_status) n
IF (io_status .GT. 0) THEN
  ierr = 1
  n = 0
  RETURN
END IF
IF (io_status .LT. 0) THEN
  ierr = 2
  n = 0
  RETURN
END IF
IF ((n .LE. 0) .OR. (n .GT. nmax)) THEN
  ierr = 3
  n = 0
  RETURN
END IF
READ (unit=iounit, iostat=io_status) (ia(k), k=1, n + 1)
IF (io_status .GT. 0) THEN
  ierr = 1
  n = 0
  RETURN
END IF
IF (io_status .LT. 0) THEN
  ierr = 2
  n = 0
  RETURN
END IF
nnz = ia(n + 1) - 1
IF ((nnz .LE. 0) .OR. (nnz .GT. nzmax)) THEN
  ierr = 4
  n = 0
  RETURN
END IF
READ (unit=iounit, iostat=io_status) (ja(k), k=1, nnz)
IF (io_status .GT. 0) THEN
  ierr = 1
  n = 0
  RETURN
END IF
IF (io_status .LT. 0) THEN
  ierr = 2
  n = 0
  RETURN
END IF
READ (unit=iounit, iostat=io_status) (a(k), k=1, nnz)
IF (io_status .GT. 0) THEN
  ierr = 1
  n = 0
  RETURN
END IF
IF (io_status .LT. 0) THEN
  ierr = 2
  n = 0
  RETURN
END IF
! no errors
ierr = 0
RETURN
ierr = 1
n = 0
RETURN
ierr = 2
n = 0
RETURN
ierr = 3
n = 0
RETURN
ierr = 4
n = 0
RETURN
END PROCEDURE CSRReadBinary

END SUBMODULE Methods
