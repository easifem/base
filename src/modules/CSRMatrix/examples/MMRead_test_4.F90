!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing the error flag ierr of MMRead
!
! Description:
!   A good file gives ierr = 0. An integer file read without ival, a
!   bad header and a file with fewer entries than its size line give a
!   nonzero ierr (error messages are printed).

PROGRAM main
USE CSRMatrix_MatrixMarketIO, ONLY: MMRead
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a good file
BLOCK
  INTEGER(I4B) :: ierr

  ierr = ReadLines([CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real general", &
    "2 2 2", &
    "1 1 1.0", &
    "2 2 2.0"])
  CALL OK(ierr .EQ. 0, "good file: ierr")
END BLOCK

! Test 2: integer field, but only rval is passed
BLOCK
  INTEGER(I4B) :: ierr

  ierr = ReadLines([CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate integer general", &
    "2 2 2", &
    "1 1 1", &
    "2 2 2"])
  CALL OK(ierr .NE. 0, "integer without ival: ierr")
END BLOCK

! Test 3: bad header
BLOCK
  INTEGER(I4B) :: ierr

  ierr = ReadLines([CHARACTER(50) :: &
    "%%MatrixMarket vector coordinate real general", &
    "2 2 1", &
    "1 1 1.0"])
  CALL OK(ierr .NE. 0, "bad header: ierr")
END BLOCK

! Test 4: fewer entries than the size line gives
BLOCK
  INTEGER(I4B) :: ierr

  ierr = ReadLines([CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real general", &
    "3 3 4", &
    "1 1 1.0", &
    "2 2 2.0"])
  CALL OK(ierr .NE. 0, "short file: ierr")
END BLOCK

CONTAINS

! Write the lines to a scratch file, read it with MMRead (real values
! only) and return ierr
FUNCTION ReadLines(lines) RESULT(ierr)
  CHARACTER(*), INTENT(IN) :: lines(:)
  INTEGER(I4B) :: ierr

  INTEGER(I4B) :: unitno, rows, cols, nnz, ii
  INTEGER(I4B), ALLOCATABLE :: indx(:), jndx(:)
  REAL(DFP), ALLOCATABLE :: rval(:)
  CHARACTER(50) :: rep, field, symm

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
END FUNCTION ReadLines

END PROGRAM main
