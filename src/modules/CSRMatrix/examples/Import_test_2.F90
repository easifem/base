!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Import keeps the column count of the file
!
! Description:
!   Two rectangular Matrix Market files are written, then read with
!   Import. The number of columns of the matrix must be the one in the
!   size line of the file, not the number of rows.
!
!   The matrix of Test 1 has 2 rows and 4 columns:
!
!   | 1 0 0 2 |
!   | 0 3 0 0 |
!
!   The matrix of Test 2 has 3 rows and 2 columns:
!
!   | 1 0 |
!   | 0 2 |
!   | 3 0 |

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: IMPORT
USE CSRMatrix_Method, ONLY: SPARSE_FMT_COO
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: more columns than rows
BLOCK
  TYPE(CSRMatrix_) :: mat
  CHARACTER(*), PARAMETER :: fname = "Import_test_2_a.mtx"

  CALL WriteFile(fname, [CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real general", &
    "2 4 3", &
    "1 1 1.0", &
    "1 4 2.0", &
    "2 2 3.0"])

  CALL IMPORT(obj=mat, fileName=fname, matFormat=SPARSE_FMT_COO)

  CALL OK(mat%csr%nrow .EQ. 2, "2 by 4: nrow")
  CALL OK(mat%csr%ncol .EQ. 4, "2 by 4: ncol")
  CALL OK(mat%csr%nnz .EQ. 3, "2 by 4: nnz")
  CALL OK(ALL(mat%csr%IA .EQ. [1, 3, 4]), "2 by 4: IA")
  CALL OK(ALL(mat%csr%JA .EQ. [1, 4, 2]), "2 by 4: JA")
  CALL OK(MAXVAL(ABS(mat%A - [1.0_DFP, 2.0_DFP, 3.0_DFP])) .LT. tol, &
          "2 by 4: A")

  CALL DEALLOCATE(mat)
  CALL DeleteFile(fname)
END BLOCK

! Test 2: more rows than columns
BLOCK
  TYPE(CSRMatrix_) :: mat
  CHARACTER(*), PARAMETER :: fname = "Import_test_2_b.mtx"

  CALL WriteFile(fname, [CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real general", &
    "3 2 3", &
    "1 1 1.0", &
    "2 2 2.0", &
    "3 1 3.0"])

  CALL IMPORT(obj=mat, fileName=fname, matFormat=SPARSE_FMT_COO)

  CALL OK(mat%csr%nrow .EQ. 3, "3 by 2: nrow")
  CALL OK(mat%csr%ncol .EQ. 2, "3 by 2: ncol")
  CALL OK(mat%csr%nnz .EQ. 3, "3 by 2: nnz")
  CALL OK(ALL(mat%csr%IA .EQ. [1, 2, 3, 4]), "3 by 2: IA")
  CALL OK(ALL(mat%csr%JA .EQ. [1, 2, 1]), "3 by 2: JA")

  CALL DEALLOCATE(mat)
  CALL DeleteFile(fname)
END BLOCK

CONTAINS

! Write the lines to a new file
SUBROUTINE WriteFile(fname, lines)
  CHARACTER(*), INTENT(IN) :: fname
  CHARACTER(*), INTENT(IN) :: lines(:)

  INTEGER(I4B) :: unitNo, ii

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  DO ii = 1, SIZE(lines)
    WRITE (unitNo, "(A)") TRIM(lines(ii))
  END DO
  CLOSE (unitNo)
END SUBROUTINE WriteFile

! Delete a file
SUBROUTINE DeleteFile(fname)
  CHARACTER(*), INTENT(IN) :: fname

  INTEGER(I4B) :: unitNo

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  CLOSE (unitNo, STATUS="DELETE")
END SUBROUTINE DeleteFile

END PROGRAM main
