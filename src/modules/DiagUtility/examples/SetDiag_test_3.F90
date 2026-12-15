!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing SetDiag with INTEGER(I4B) vectors, vectors that are
!          longer than the diagonal, and diagonals outside the matrix

PROGRAM main
USE DiagUtility, ONLY: Diag
USE DiagUtility, ONLY: SetDiag
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: integer vector, main diagonal, super-diagonal, sub-diagonal
BLOCK
  REAL(DFP) :: mat(3, 3), expected(3, 3)
  INTEGER(I4B) :: d(3), da(2), db(1)

  d = [1, 2, 3]
  da = [4, 5]
  db = [-6]

  mat = 0.0_DFP
  CALL SetDiag(mat=mat, d=d, diagNo=0)
  CALL SetDiag(mat=mat, d=da, diagNo=1)
  CALL SetDiag(mat=mat, d=db, diagNo=-2)

  ! rows of the matrix, transposed because RESHAPE fills by column
  expected = TRANSPOSE(RESHAPE([ &
                               1, 4, 0, &
                               0, 2, 5, &
                               -6, 0, 3], [3, 3]))

  CALL OK(ALL(mat .EQ. expected), "SetDiag(I4B) values")
END BLOCK

! Test 2: integer vector of size 1 fills the whole diagonal
BLOCK
  REAL(DFP) :: mat(4, 4)
  INTEGER(I4B) :: d(1)

  d = [8]
  mat = 0.0_DFP
  CALL SetDiag(mat=mat, d=d, diagNo=-1)

  CALL OK(ALL(Diag(mat, -1) .EQ. 8.0_DFP), "SetDiag(I4B) constant")
  CALL OK(COUNT(mat .NE. 0.0_DFP) .EQ. 3, &
          "SetDiag(I4B) constant, rest is zero")
END BLOCK

! Test 3: only the first entries of a longer vector are used
BLOCK
  REAL(DFP) :: mat(3, 3)
  REAL(DFP) :: d(5)

  d = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]

  mat = 0.0_DFP
  CALL SetDiag(mat=mat, d=d, diagNo=0)
  CALL OK(ALL(Diag(mat, 0) .EQ. d(1:3)), "SetDiag longer d, diagNo = 0")
  CALL OK(COUNT(mat .NE. 0.0_DFP) .EQ. 3, &
          "SetDiag longer d, diagNo = 0, rest is zero")

  mat = 0.0_DFP
  CALL SetDiag(mat=mat, d=d, diagNo=2)
  CALL OK(mat(1, 3) .EQ. 1.0_DFP, "SetDiag longer d, diagNo = 2")
  CALL OK(COUNT(mat .NE. 0.0_DFP) .EQ. 1, &
          "SetDiag longer d, diagNo = 2, rest is zero")
END BLOCK

! Test 4: a diagonal outside the matrix does not change the matrix
BLOCK
  REAL(DFP) :: mat(3, 3)
  REAL(DFP) :: d(2)

  d = [1.0_DFP, 2.0_DFP]
  mat = 9.0_DFP

  CALL SetDiag(mat=mat, d=d, diagNo=3)
  CALL OK(ALL(mat .EQ. 9.0_DFP), "SetDiag diagNo = n")

  CALL SetDiag(mat=mat, d=d, diagNo=-3)
  CALL OK(ALL(mat .EQ. 9.0_DFP), "SetDiag diagNo = -n")

  CALL SetDiag(mat=mat, d=d(1:1), diagNo=7)
  CALL OK(ALL(mat .EQ. 9.0_DFP), "SetDiag diagNo > n, constant")
END BLOCK

! Test 5: Diag returns what SetDiag stored
BLOCK
  REAL(DFP) :: mat(4, 4)
  REAL(DFP), ALLOCATABLE :: d(:)
  INTEGER(I4B) :: k, ii
  LOGICAL :: isok

  isok = .TRUE.
  DO k = -3, 3
    d = REAL([(100 + ii, ii=1, 4 - ABS(k))], DFP)
    mat = 0.0_DFP
    CALL SetDiag(mat=mat, d=d, diagNo=k)
    IF (ANY(Diag(mat, k) .NE. d)) isok = .FALSE.
  END DO

  CALL OK(isok, "Diag(mat, k) returns the diagonal set by SetDiag")
END BLOCK

END PROGRAM main
