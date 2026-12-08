!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: MMRead checks the banner and long header words
!
! Description:
!   A wrong banner and header words that only start with a valid word
!   (`matrixes`, `coordinates`) give a nonzero ierr (error messages are
!   printed). A header in mixed case is read, and rep, field and symm
!   keep the case of the file (easifem/base#1020).

PROGRAM main
USE CSRMatrix_MatrixMarketIO, ONLY: MMRead
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: wrong banner
BLOCK
  INTEGER(I4B) :: ierr
  CHARACTER(50) :: rep, field, symm

  CALL ReadLines([CHARACTER(60) :: &
                  "%%MatrixMarkets matrix coordinate real general", &
                  "1 1 1", &
                  "1 1 1.0"], ierr, rep, field, symm)
  CALL OK(ierr .NE. 0, "wrong banner: ierr")
END BLOCK

! Test 2: the object word starts with matrix but is longer
BLOCK
  INTEGER(I4B) :: ierr
  CHARACTER(50) :: rep, field, symm

  CALL ReadLines([CHARACTER(60) :: &
                  "%%MatrixMarket matrixes coordinate real general", &
                  "1 1 1", &
                  "1 1 1.0"], ierr, rep, field, symm)
  CALL OK(ierr .NE. 0, "matrixes: ierr")
END BLOCK

! Test 3: the format word starts with coordinate but is longer
BLOCK
  INTEGER(I4B) :: ierr
  CHARACTER(50) :: rep, field, symm

  CALL ReadLines([CHARACTER(60) :: &
                  "%%MatrixMarket matrix coordinates real general", &
                  "1 1 1", &
                  "1 1 1.0"], ierr, rep, field, symm)
  CALL OK(ierr .NE. 0, "coordinates: ierr")
END BLOCK

! Test 4: header in mixed case
BLOCK
  INTEGER(I4B) :: ierr
  CHARACTER(50) :: rep, field, symm

  CALL ReadLines([CHARACTER(60) :: &
                  "%%matrixmarket Matrix Coordinate Real General", &
                  "1 1 1", &
                  "1 1 1.0"], ierr, rep, field, symm)
  CALL OK(ierr .EQ. 0, "mixed case: ierr")
  CALL OK(TRIM(rep) .EQ. "Coordinate", "mixed case: rep")
  CALL OK(TRIM(field) .EQ. "Real", "mixed case: field")
  CALL OK(TRIM(symm) .EQ. "General", "mixed case: symm")
END BLOCK

CONTAINS

! Write the lines to a scratch file and read it with MMRead (real
! values only)
SUBROUTINE ReadLines(lines, ierr, rep, field, symm)
  CHARACTER(*), INTENT(IN) :: lines(:)
  INTEGER(I4B), INTENT(OUT) :: ierr
  CHARACTER(50), INTENT(OUT) :: rep, field, symm

  INTEGER(I4B) :: unitno, rows, cols, nnz, ii
  INTEGER(I4B), ALLOCATABLE :: indx(:), jndx(:)
  REAL(DFP), ALLOCATABLE :: rval(:)

  rep = ""
  field = ""
  symm = ""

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
