!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Import stores both triangles of a symmetric file
!
! Description:
!   A symmetric and a skew-symmetric Matrix Market file store one
!   triangle only. Import must add the other triangle, so that the CSR
!   matrix holds the full matrix.
!
!   The matrix of Test 1 is symmetric:
!
!   |  2 -1 |
!   | -1  2 |
!
!   The matrix of Test 2 is skew-symmetric:
!
!   | 0 -1  0 |
!   | 1  0 -2 |
!   | 0  2  0 |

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

! Test 1: symmetric file, lower triangle stored
BLOCK
  TYPE(CSRMatrix_) :: mat
  CHARACTER(*), PARAMETER :: fname = "Import_test_3_a.mtx"

  CALL WriteFile(fname, [CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real symmetric", &
    "2 2 3", &
    "1 1 2.0", &
    "2 1 -1.0", &
    "2 2 2.0"])

  CALL IMPORT(obj=mat, fileName=fname, matFormat=SPARSE_FMT_COO)

  CALL OK(mat%csr%nnz .EQ. 4, "symmetric: nnz")
  CALL OK(ALL(mat%csr%IA .EQ. [1, 3, 5]), "symmetric: IA")
  CALL OK(ALL(mat%csr%JA .EQ. [1, 2, 1, 2]), "symmetric: JA")
  CALL OK(MAXVAL(ABS(mat%A - [2.0_DFP, -1.0_DFP, -1.0_DFP, &
                              2.0_DFP])) .LT. tol, "symmetric: A")
  CALL OK(TRIM(mat%matrixProp) .EQ. "SYM", "symmetric: matrixProp")

  CALL DEALLOCATE(mat)
  CALL DeleteFile(fname)
END BLOCK

! Test 2: skew-symmetric file, mirrored entries change sign
BLOCK
  TYPE(CSRMatrix_) :: mat
  CHARACTER(*), PARAMETER :: fname = "Import_test_3_b.mtx"

  CALL WriteFile(fname, [CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real skew-symmetric", &
    "3 3 2", &
    "2 1 1.0", &
    "3 2 2.0"])

  CALL IMPORT(obj=mat, fileName=fname, matFormat=SPARSE_FMT_COO)

  CALL OK(mat%csr%nnz .EQ. 4, "skew-symmetric: nnz")
  CALL OK(ALL(mat%csr%IA .EQ. [1, 2, 4, 5]), "skew-symmetric: IA")
  CALL OK(ALL(mat%csr%JA .EQ. [2, 1, 3, 2]), "skew-symmetric: JA")
  CALL OK(MAXVAL(ABS(mat%A - [-1.0_DFP, 1.0_DFP, -2.0_DFP, &
                              2.0_DFP])) .LT. tol, "skew-symmetric: A")
  CALL OK(TRIM(mat%matrixProp) .EQ. "SKEWSYM", &
          "skew-symmetric: matrixProp")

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
