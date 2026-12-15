!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing edge cases of Diag: empty input, diagonals outside the
!          matrix, and the round trip between vector and matrix

PROGRAM main
USE DiagUtility, ONLY: Diag
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an empty vector gives a 0x0 matrix
BLOCK
  REAL(DFP) :: a(0)
  INTEGER(I4B) :: b(0)

  CALL OK(ALL(SHAPE(Diag(a)) .EQ. [0, 0]), "Diag(DFP) empty vector")
  CALL OK(ALL(SHAPE(Diag(b)) .EQ. [0, 0]), "Diag(I4B) empty vector")
END BLOCK

! Test 2: negative and zero entries are kept
BLOCK
  INTEGER(I4B) :: b(3)
  REAL(DFP) :: mat(3, 3)

  b = [-4, 0, 9]
  mat = Diag(b)

  CALL OK(mat(1, 1) .EQ. -4.0_DFP, "Diag(I4B) negative entry")
  CALL OK(mat(2, 2) .EQ. 0.0_DFP, "Diag(I4B) zero entry")
  CALL OK(mat(3, 3) .EQ. 9.0_DFP, "Diag(I4B) positive entry")
  CALL OK(COUNT(mat .NE. 0.0_DFP) .EQ. 2, "Diag(I4B) rest is zero")
END BLOCK

! Test 3: a diagonal outside a square matrix has no entries
BLOCK
  REAL(DFP) :: mat(3, 3)

  mat = 1.0_DFP

  CALL OK(SIZE(Diag(mat, 3)) .EQ. 0, "Diag(mat, n) is empty")
  CALL OK(SIZE(Diag(mat, -3)) .EQ. 0, "Diag(mat, -n) is empty")
  CALL OK(SIZE(Diag(mat, 5)) .EQ. 0, "Diag(mat, diagNo > n) is empty")
  CALL OK(SIZE(Diag(mat, -5)) .EQ. 0, "Diag(mat, diagNo < -n) is empty")
END BLOCK

! Test 4: a 1x1 matrix has only the main diagonal
BLOCK
  REAL(DFP) :: mat(1, 1)
  REAL(DFP), ALLOCATABLE :: d(:)

  mat = 6.5_DFP
  d = Diag(mat, 0)

  CALL OK(SIZE(d) .EQ. 1, "Diag of 1x1 matrix, size")
  CALL OK(d(1) .EQ. 6.5_DFP, "Diag of 1x1 matrix, value")
END BLOCK

! Test 5: the diagonal of Diag(a) is a, the other diagonals are zero
BLOCK
  REAL(DFP) :: a(4)
  REAL(DFP), ALLOCATABLE :: d(:)
  INTEGER(I4B) :: k
  LOGICAL :: isok

  a = [1.5_DFP, -2.25_DFP, 3.0_DFP, 0.5_DFP]
  d = Diag(Diag(a), 0)
  CALL OK(ALL(d .EQ. a), "Diag(Diag(a), 0) is a")

  isok = .TRUE.
  DO k = 1, 3
    IF (ANY(Diag(Diag(a), k) .NE. 0.0_DFP)) isok = .FALSE.
    IF (ANY(Diag(Diag(a), -k) .NE. 0.0_DFP)) isok = .FALSE.
  END DO
  CALL OK(isok, "Diag(Diag(a), k) is zero for k /= 0")
END BLOCK

END PROGRAM main
