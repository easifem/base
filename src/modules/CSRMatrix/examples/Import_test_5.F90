!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Import rejects an unsupported matFormat
!
! Description:
!   Regression test for easifem/base#979. A valid Matrix Market file
!   is read with matFormat = SPARSE_FMT_COO. Then a second valid file
!   is read with matFormat = SPARSE_FMT_CSR and with matFormat = 99.
!   Both calls give an error message and do not change the matrix.
!
!   The matrix read first is
!
!   | 1 0 |
!   | 0 2 |

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: IMPORT
USE CSRMatrix_Method, ONLY: SPARSE_FMT_COO
USE CSRMatrix_Method, ONLY: SPARSE_FMT_CSR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
CHARACTER(*), PARAMETER :: fgood = "Import_test_5_a.mtx"
CHARACTER(*), PARAMETER :: fother = "Import_test_5_b.mtx"
TYPE(CSRMatrix_) :: mat

CALL WriteFile(fgood, [CHARACTER(50) :: &
  "%%MatrixMarket matrix coordinate real general", &
  "2 2 2", &
  "1 1 1.0", &
  "2 2 2.0"])
CALL WriteFile(fother, [CHARACTER(50) :: &
  "%%MatrixMarket matrix coordinate real general", &
  "3 3 1", &
  "1 1 5.0"])

! Test 1: SPARSE_FMT_COO reads the file
CALL IMPORT(obj=mat, fileName=fgood, matFormat=SPARSE_FMT_COO)
CALL OK(mat%csr%nrow .EQ. 2 .AND. mat%csr%nnz .EQ. 2, &
        "SPARSE_FMT_COO: file is read")

! Test 2: SPARSE_FMT_CSR is not supported, obj is not changed
! (an error message is printed)
CALL IMPORT(obj=mat, fileName=fother, matFormat=SPARSE_FMT_CSR)
CALL OK(mat%csr%nrow .EQ. 2 .AND. mat%csr%nnz .EQ. 2, &
        "SPARSE_FMT_CSR: obj not changed")

! Test 3: an unknown matFormat, obj is not changed
! (an error message is printed)
CALL IMPORT(obj=mat, fileName=fother, matFormat=99)
CALL OK(mat%csr%nrow .EQ. 2 .AND. mat%csr%nnz .EQ. 2, &
        "matFormat = 99: obj not changed")
CALL OK(MAXVAL(ABS(mat%A - [1.0_DFP, 2.0_DFP])) .LT. tol, &
        "matFormat = 99: A not changed")

CALL DEALLOCATE(mat)
CALL DeleteFile(fgood)
CALL DeleteFile(fother)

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
