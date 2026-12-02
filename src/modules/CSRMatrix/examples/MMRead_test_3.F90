!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Testing MMRead for a pattern matrix (indices only)

PROGRAM main
USE CSRMatrix_MatrixMarketIO, ONLY: MMRead
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: unitno, rows, cols, nnz
INTEGER(I4B), ALLOCATABLE :: indx(:), jndx(:)
CHARACTER(50) :: rep, field, symm

! A pattern matrix stores only the row and column of each entry.
! No value array is passed to MMRead.
OPEN (NEWUNIT=unitno, STATUS="SCRATCH", ACTION="READWRITE", &
      FORM="FORMATTED")
WRITE (unitno, "(A)") "%%MatrixMarket matrix coordinate pattern general"
WRITE (unitno, "(A)") "% a comment line"
WRITE (unitno, "(A)") "2 3 3"
WRITE (unitno, "(A)") "1 2"
WRITE (unitno, "(A)") "2 1"
WRITE (unitno, "(A)") "2 3"
REWIND (unitno)

CALL MMRead(unitno=unitno, rep=rep, field=field, symm=symm, rows=rows, &
            cols=cols, nnz=nnz, indx=indx, jndx=jndx)
CLOSE (unitno)

! Test 1: header and size line
BLOCK
  CALL OK(TRIM(field) .EQ. "pattern", "MMRead: field")
  CALL OK(rows .EQ. 2 .AND. cols .EQ. 3 .AND. nnz .EQ. 3, &
          "MMRead: rows, cols and nnz")
END BLOCK

! Test 2: row and column indices of the entries
BLOCK
  CALL OK(ALL(indx .EQ. [1, 2, 2]), "MMRead: indx")
  CALL OK(ALL(jndx .EQ. [2, 1, 3]), "MMRead: jndx")
END BLOCK

DEALLOCATE (indx, jndx)
END PROGRAM main
