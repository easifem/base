!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: MMRead with a file that ends in the comments
!
! Description:
!   Regression test for easifem/base#985. A file with a header and
!   comment lines, but no size line, gives a nonzero ierr. A file with
!   only the header gives a nonzero ierr too. A file with comments and
!   entries is read with ierr = 0. The error messages go to stderr.

PROGRAM main
USE CSRMatrix_MatrixMarketIO, ONLY: MMRead
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the file ends inside the comments
BLOCK
  INTEGER(I4B) :: ierr, nnz

  CALL ReadLines([CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real general", &
    "% first comment", &
    "%1 1 0"], ierr, nnz)
  CALL OK(ierr .NE. 0, "ends in the comments: ierr")
END BLOCK

! Test 2: the file has only the header
BLOCK
  INTEGER(I4B) :: ierr, nnz

  CALL ReadLines([CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real general"], ierr, nnz)
  CALL OK(ierr .NE. 0, "header only: ierr")
END BLOCK

! Test 3: comments, then the size line and the entries
BLOCK
  INTEGER(I4B) :: ierr, nnz

  CALL ReadLines([CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real general", &
    "% first comment", &
    "% second comment", &
    "2 2 2", &
    "1 1 1.0", &
    "2 2 2.0"], ierr, nnz)
  CALL OK(ierr .EQ. 0 .AND. nnz .EQ. 2, "comments and entries: ierr, nnz")
END BLOCK

CONTAINS

! Write the lines to a scratch file, read it with MMRead (real values
! only) and return ierr and nnz
SUBROUTINE ReadLines(lines, ierr, nnz)
  CHARACTER(*), INTENT(IN) :: lines(:)
  INTEGER(I4B), INTENT(OUT) :: ierr
  INTEGER(I4B), INTENT(OUT) :: nnz

  INTEGER(I4B) :: unitno, rows, cols, ii
  INTEGER(I4B), ALLOCATABLE :: indx(:), jndx(:)
  REAL(DFP), ALLOCATABLE :: rval(:)
  CHARACTER(50) :: rep, field, symm

  nnz = -1
  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", ACTION="READWRITE", &
        FORM="FORMATTED")
  DO ii = 1, SIZE(lines)
    WRITE (unitno, "(A)") TRIM(lines(ii))
  END DO
  REWIND (unitno)

  CALL MMRead(unitno=unitno, rep=rep, field=field, symm=symm, &
              rows=rows, cols=cols, nnz=nnz, indx=indx, jndx=jndx, &
              rval=rval, ierr=ierr)
  CLOSE (unitno)
END SUBROUTINE ReadLines

END PROGRAM main
