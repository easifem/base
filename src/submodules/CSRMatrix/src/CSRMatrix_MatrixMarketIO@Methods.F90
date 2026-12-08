! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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
!

SUBMODULE(CSRMatrix_MatrixMarketIO) Methods
USE Display_Method, ONLY: ToString
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: stderr
USE ReallocateUtility, ONLY: Reallocate
USE String_Class, ONLY: String
USE StringUtility, ONLY: ToUpperCase
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE parse_first_dataline(aline, intvar, ierr, errmsg)
  CHARACTER(*), INTENT(IN) :: aline
  INTEGER(I4B), ALLOCATABLE, INTENT(OUT) :: intvar(:)
  INTEGER(I4B), INTENT(OUT) :: ierr
  CHARACTER(*), INTENT(OUT) :: errmsg
  !
  TYPE(string) :: astr
  TYPE(string), ALLOCATABLE :: tokens(:)
  INTEGER(I4B) :: n, ii
  !
  astr = TRIM(aline)
  CALL astr%split(tokens=tokens)
  IF (.NOT. ALLOCATED(tokens)) THEN
    ierr = -10
    errmsg = "Tokenization failed while parsing first data line"
    RETURN
  END IF
  !
  n = SIZE(tokens)
  CALL reallocate(intvar, n)
  !
  DO ii = 1, n
    intvar(ii) = tokens(ii)%to_number(1_I4B)
  END DO
  !
  ierr = 0
  errmsg = ""
  !
  DEALLOCATE (tokens)
  astr = ""
END SUBROUTINE parse_first_dataline

!----------------------------------------------------------------------------
!                                                               ParseHeader
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-19
! summary: Split the first line of a Matrix Market file into five words.
!
! Blanks separate the words. A valid header has exactly five words, for
! example `%%MatrixMarket matrix coordinate real general`. The routine
! copies them into `h1` to `h5`, in order, without changing their case
! or checking their values. MMRead checks them.
!
! If the line does not have five words, `ierr` is the number of words
! (or -10 if the line has no words), `errmsg` is a message and `h1` to
! `h5` are not set.
!
! This routine is private to the submodule; it had a module interface
! before easifem/base#1020.

SUBROUTINE ParseHeader(aline, h1, h2, h3, h4, h5, ierr, errmsg)
  CHARACTER(*), INTENT(IN) :: aline
  !! header line of the file
  CHARACTER(*), INTENT(OUT) :: h1
  !! first word, the banner `%%MatrixMarket`
  CHARACTER(*), INTENT(OUT) :: h2
  !! second word, the object, for example `matrix`
  CHARACTER(*), INTENT(OUT) :: h3
  !! third word, the format: `coordinate` or `array`
  CHARACTER(*), INTENT(OUT) :: h4
  !! fourth word, the field: `real`, `integer`, `complex` or `pattern`
  CHARACTER(*), INTENT(OUT) :: h5
  !! fifth word, the symmetry, for example `general` or `symmetric`
  INTEGER(I4B), INTENT(OUT) :: ierr
  !! error code, 0 on success
  CHARACTER(*), INTENT(OUT) :: errmsg
  !! error message, empty on success

  TYPE(String) :: astr
  TYPE(String), ALLOCATABLE :: tokens(:)
  INTEGER(I4B) :: n

  astr = aline
  CALL astr%split(tokens=tokens)

  IF (.NOT. ALLOCATED(tokens)) THEN
    ierr = -10
    errmsg = "Cannot create tokens from header"
    RETURN
  END IF

  n = SIZE(tokens)

  IF (n .EQ. 5) THEN
    h1 = tokens(1)%chars()
    h2 = tokens(2)%chars()
    h3 = tokens(3)%chars()
    h4 = tokens(4)%chars()
    h5 = tokens(5)%chars()
    ierr = 0
    errmsg = ""
  ELSE
    ierr = n
    errmsg = "The header has "//ToString(n)//" words; it should have 5"
  END IF

  DEALLOCATE (tokens)
END SUBROUTINE ParseHeader

!----------------------------------------------------------------------------
!                                                                 MMRead
!----------------------------------------------------------------------------

MODULE PROCEDURE MMRead
CHARACTER(1024) :: aline, errmsg, iomsg
INTEGER(I4B) :: perr, iostat, ii, jj, kk, jfac, ioff
INTEGER(I4B), ALLOCATABLE :: aint_vec(:)
LOGICAL(LGT) :: isArray
! The header words are as long as the line, so a long word is not cut
! to a valid one before the check (easifem/base#1020)
CHARACTER(1024) :: h1, h2, h3, h4, h5

! Each early return below is a failure; ierr is set to 0 at the end.
IF (PRESENT(ierr)) ierr = -1
isArray = .FALSE.

READ (unitno, "(A)", iostat=iostat, iomsg=iomsg) aline

IF (iostat .NE. 0) THEN
  CALL ErrorMsg( &
    msg="Error while reading the header of the file; msg = "// &
    TRIM(iomsg), &
    file=__FILE__, line=__LINE__, routine="MMRead()", unitno=stderr)
  RETURN
END IF

CALL ParseHeader(aline, h1, h2, h3, h4, h5, perr, errmsg)

IF (perr .NE. 0) THEN
  CALL ErrorMsg( &
    msg="Error while parsing the header; msg = "//TRIM(errmsg), &
    file=__FILE__, line=__LINE__, routine="MMRead()", unitno=stderr)
  RETURN
END IF

CALL ToUpperCase(h1)

IF (h1 .NE. "%%MATRIXMARKET") THEN
  CALL ErrorMsg( &
    msg="The first word of the header is "//TRIM(h1)// &
    "; it should be %%MatrixMarket", &
    file=__FILE__, line=__LINE__, routine="MMRead()", unitno=stderr)
  RETURN
END IF

CALL ToUpperCase(h2)

IF (h2 .NE. "MATRIX") THEN
  CALL ErrorMsg( &
    msg="The second word of the header is "//TRIM(h2)// &
    "; it should be matrix", &
    file=__FILE__, line=__LINE__, routine="MMRead()", unitno=stderr)
  RETURN
END IF

field = TRIM(h4)
CALL ToUpperCase(h4)

IF (h4 .NE. "REAL" .AND. h4 .NE. "INTEGER" &
    .AND. h4 .NE. "COMPLEX" .AND. h4 .NE. "PATTERN") THEN
  CALL ErrorMsg( &
    msg="The fourth word of the header is "//TRIM(h4)// &
    "; it should be real, integer, complex or pattern", &
    file=__FILE__, line=__LINE__, routine="MMRead()", unitno=stderr)
  RETURN
END IF

rep = TRIM(h3)
CALL ToUpperCase(h3)

IF (h3 .NE. "COORDINATE" .AND. h3 .NE. "ARRAY") THEN
  CALL ErrorMsg( &
    msg="The third word of the header is "//TRIM(h3)// &
    "; it should be coordinate or array", &
    file=__FILE__, line=__LINE__, routine="MMRead()", unitno=stderr)
  RETURN
END IF

symm = TRIM(h5)
CALL ToUpperCase(h5)

IF (h5 .NE. "GENERAL" .AND. h5 .NE. "SYMMETRIC" &
    .AND. h5 .NE. "HERMITIAN" .AND. h5 .NE. "SKEW-SYMMETRIC") THEN
  CALL ErrorMsg( &
    msg="The fifth word of the header is "//TRIM(h5)// &
    "; it should be general, symmetric, skew-symmetric or hermitian", &
    file=__FILE__, line=__LINE__, routine="MMRead()", unitno=stderr)
  RETURN
END IF
!
! Read comments
!
! iostat is checked before aline, because aline is undefined after a
! failed read (easifem/base#985)
commentLoop: DO
  READ (unitno, "(A)", iostat=iostat, iomsg=iomsg) aline

  IF (IS_IOSTAT_END(iostat)) THEN
    CALL ErrorMsg( &
      msg="The file ends before the size line (after the comments)", &
      file=__FILE__, routine="MMRead()", &
      line=__LINE__, unitno=stderr)
    RETURN
  END IF

  IF (iostat .NE. 0) THEN
    CALL ErrorMsg(&
      & msg="Error while reading comments in file; msg = "//TRIM(iomsg), &
      & file=__FILE__, routine="MMRead()", &
      & line=__LINE__, unitno=stderr)
    RETURN
  END IF

  IF (aline(1:1) .NE. "%") EXIT commentLoop

END DO commentLoop
!
! Read the main data
!
BACKSPACE (unitno)
READ (unitno, "(A)", iostat=iostat, iomsg=iomsg) aline

IF (iostat .NE. 0) THEN
  CALL ErrorMsg(&
    & msg="Error while reading first line of data (after comments); msg = "&
    & //TRIM(iomsg), &
    & file=__FILE__, routine="MMRead()", &
    & line=__LINE__, unitno=stderr)
  RETURN
END IF

CALL parse_first_dataline(aline, aint_vec, perr, errmsg)

IF (perr .NE. 0) THEN
  CALL ErrorMsg(&
    & msg="Error while reading first line of data (after comments); msg = " &
    & //TRIM(errmsg), &
    & file=__FILE__, routine="MMRead()", &
    & line=__LINE__, unitno=stderr)
  RETURN
END IF

IF (h3 .EQ. "COORDINATE") THEN
  IF (SIZE(aint_vec) .NE. 3) THEN
    CALL ErrorMsg(&
      & msg="For sparse matrix three args should be defined &
      & in first row of data (below comments)", &
      & file=__FILE__, routine="MMRead()", &
      & line=__LINE__, unitno=stderr)
    RETURN
  END IF
  rows = aint_vec(1)
  cols = aint_vec(2)
  nnz = aint_vec(3)
ELSEIF (h3 .EQ. "ARRAY") THEN
  IF (SIZE(aint_vec) .NE. 2) THEN
    CALL ErrorMsg(&
      & msg="For dense matrix two args should be defined &
      & in first row of data (below comments)", &
      & file=__FILE__, routine="MMRead()", &
      & line=__LINE__, unitno=stderr)
    RETURN
  END IF
  rows = aint_vec(1)
  cols = aint_vec(2)
  isArray = .TRUE.

  IF (h4 .EQ. "PATTERN") THEN
    CALL ErrorMsg( &
      msg="The pattern field is not allowed with the array format", &
      file=__FILE__, routine="MMRead()", &
      line=__LINE__, unitno=stderr)
    RETURN
  END IF

  ! Column jj of the stored part starts at row
  ! 1 + jfac * (jj - 1) + ioff:
  ! general: all rows; symmetric and hermitian: lower triangle with
  ! diagonal; skew-symmetric: lower triangle without diagonal.
  SELECT CASE (TRIM(h5))
  CASE ("SYMMETRIC", "HERMITIAN")
    jfac = 1
    ioff = 0
  CASE ("SKEW-SYMMETRIC")
    jfac = 1
    ioff = 1
  CASE DEFAULT
    jfac = 0
    ioff = 0
  END SELECT

  nnz = 0
  DO jj = 1, cols
    nnz = nnz + MAX(0, rows - jfac * (jj - 1) - ioff)
  END DO
END IF

CALL Reallocate(indx, nnz, jndx, nnz)

! In the array format the entries are stored column by column, with
! one value per line and no indices.
IF (isArray) THEN
  kk = 0
  DO jj = 1, cols
    DO ii = 1 + jfac * (jj - 1) + ioff, rows
      kk = kk + 1
      indx(kk) = ii
      jndx(kk) = jj
    END DO
  END DO
END IF

IF (h4 .EQ. "REAL") THEN
  IF (.NOT. PRESENT(rval)) THEN
    CALL ErrorMsg(&
          & msg="rval should be present for real field", &
          & file=__FILE__, routine="MMRead()", &
          & line=__LINE__, unitno=stderr)
    RETURN
  END IF
  CALL Reallocate(rval, nnz)
  !
  DO ii = 1, nnz
    IF (isArray) THEN
      READ (unitno, *, iostat=iostat, iomsg=iomsg) rval(ii)
    ELSE
      READ (unitno, *, iostat=iostat, iomsg=iomsg) indx(ii), jndx(ii), &
        rval(ii)
    END IF
    IF (IS_IOSTAT_END(iostat)) THEN
      EXIT
    ELSE IF (iostat .NE. 0) THEN
      CALL ErrorMsg(&
        & msg="Error while reading "//Tostring(ii)// &
        & "th nonzero entry from the file; msg = "//TRIM(iomsg), &
        & file=__FILE__, routine="MMRead()", &
        & line=__LINE__, unitno=stderr)
      RETURN
    END IF
  END DO
ELSEIF (h4 .EQ. "INTEGER") THEN
  IF (.NOT. PRESENT(ival)) THEN
    CALL ErrorMsg(&
          & msg="ival should be present for integer field", &
          & file=__FILE__, routine="MMRead()", &
          & line=__LINE__, unitno=stderr)
    RETURN
  END IF
  CALL Reallocate(ival, nnz)
  !
  DO ii = 1, nnz
    IF (isArray) THEN
      READ (unitno, *, iostat=iostat, iomsg=iomsg) ival(ii)
    ELSE
      READ (unitno, *, iostat=iostat, iomsg=iomsg) indx(ii), jndx(ii), &
        ival(ii)
    END IF
    IF (IS_IOSTAT_END(iostat)) THEN
      EXIT
    ELSE IF (iostat .NE. 0) THEN
      CALL ErrorMsg(&
        & msg="Error while reading "//Tostring(ii)// &
        & "th nonzero entry from the file; msg = "//TRIM(iomsg), &
        & file=__FILE__, routine="MMRead()", &
        & line=__LINE__, unitno=stderr)
      RETURN
    END IF
  END DO
ELSEIF (h4 .EQ. "COMPLEX") THEN
  CALL ErrorMsg(&
    & msg="Currently complex field is not supported", &
    & file=__FILE__, routine="MMRead()", &
    & line=__LINE__, unitno=stderr)
  RETURN
  !
ELSEIF (h4 .EQ. "PATTERN") THEN
  DO ii = 1, nnz
    READ (unitno, *, iostat=iostat, iomsg=iomsg) indx(ii), jndx(ii)
    IF (IS_IOSTAT_END(iostat)) THEN
      EXIT
    ELSE IF (iostat .NE. 0) THEN
      CALL ErrorMsg(&
        & msg="Error while reading "//Tostring(ii)// &
        & "th nonzero entry from the file; msg = "//TRIM(iomsg), &
        & file=__FILE__, routine="MMRead()", &
        & line=__LINE__, unitno=stderr)
      RETURN
    END IF
  END DO
END IF

IF (ALLOCATED(aint_vec)) DEALLOCATE (aint_vec)

! The loops above stop at the end of the file. Then fewer than nnz
! entries were read.
IF (ii .LE. nnz) THEN
  CALL ErrorMsg( &
    msg="The file ends after "//Tostring(ii - 1)//" entries; "// &
    "the size line gives "//Tostring(nnz)//" entries", &
    file=__FILE__, routine="MMRead()", &
    line=__LINE__, unitno=stderr)
  RETURN
END IF

IF (PRESENT(ierr)) ierr = 0

END PROCEDURE MMRead

END SUBMODULE Methods
