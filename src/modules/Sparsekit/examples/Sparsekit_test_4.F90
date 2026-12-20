!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Procedure pointers to Sparsekit routines
!
! Calls module procedures through procedure pointers and as actual
! arguments.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: CSRGetElement
USE Sparsekit, ONLY: CSRMatVec
USE Sparsekit, ONLY: CSRToCSC
USE Test_Method, ONLY: OK
IMPLICIT NONE
PROCEDURE(CSRMatVec), POINTER :: multiply
PROCEDURE(CSRGetElement), POINTER :: element
REAL(DFP) :: a(4), at(4), x(2), y(2), VALUE
INTEGER(I4B) :: ja(4), ia(3), jat(4), iat(3), address
LOGICAL(LGT) :: sorted

a = [2.0_DFP, -1.0_DFP, 4.0_DFP, 3.0_DFP]
ja = [1, 2, 1, 2]; ia = [1, 3, 5]; x = [1.0_DFP, 2.0_DFP]
! Module procedures may be passed and selected through procedural interfaces.
multiply => CSRMatVec
CALL apply(multiply, x, y, a, ja, ia)
CALL OK(ALL(ABS(y - [0.0_DFP, 10.0_DFP]) .LE. 1.e-12_DFP), &
  'CSRMatVec as an actual argument')
CALL CSRToCSC(2, 1, 1, a, ja, ia, at, jat, iat)
CALL multiply(2, x, y, at, jat, iat)
CALL OK(ALL(ABS(y - [10.0_DFP, 5.0_DFP]) .LE. 1.e-12_DFP), &
  'CSRMatVec through a pointer')
element => CSRGetElement
sorted = .TRUE.
VALUE = element(1, 2, a, ja, ia, address, sorted)
CALL OK(VALUE .EQ. -1.0_DFP .AND. address .EQ. 2, &
  'CSRGetElement through a pointer')

CONTAINS

SUBROUTINE apply(operation, input, output, values, columns, rows)
  PROCEDURE(CSRMatVec) :: operation
  REAL(DFP) :: input(2), output(2), values(4)
  INTEGER(I4B) :: columns(4), rows(3)
  CALL operation(2, input, output, values, columns, rows)
END SUBROUTINE apply

END PROGRAM main
