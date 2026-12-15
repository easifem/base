!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing TriDiag with INTEGER(I4B) vectors, a 1x1 matrix, and
!          diagonals outside the matrix

PROGRAM main
USE DiagUtility, ONLY: Diag
USE DiagUtility, ONLY: SetTriDiag
USE DiagUtility, ONLY: TriDiag
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: integer vectors, default diagNo
BLOCK
  REAL(DFP) :: mat(4, 4), expected(4, 4)
  INTEGER(I4B) :: d(4), da(3), db(3)

  d = [1, 2, 3, 4]
  da = [5, 6, 7]
  db = [-5, -6, -7]

  mat = TriDiag(d=d, da=da, db=db)

  ! rows of the matrix, transposed because RESHAPE fills by column
  expected = TRANSPOSE(RESHAPE([ &
                               1, 5, 0, 0, &
                               -5, 2, 6, 0, &
                               0, -6, 3, 7, &
                               0, 0, -7, 4], [4, 4]))

  CALL OK(ALL(mat .EQ. expected), "TriDiag(I4B) values")
END BLOCK

! Test 2: integer vectors, diagNo is the last diagonal
BLOCK
  REAL(DFP) :: mat(3, 3), expected(3, 3)
  INTEGER(I4B) :: d(3), da(1), db(1)

  d = [1, 2, 3]
  da = [7]
  db = [8]

  mat = TriDiag(d=d, da=da, db=db, diagNo=2)

  expected = TRANSPOSE(RESHAPE([ &
                               1, 0, 7, &
                               0, 2, 0, &
                               8, 0, 3], [3, 3]))

  CALL OK(ALL(mat .EQ. expected), "TriDiag(I4B) last diagonal")
END BLOCK

! Test 3: a 1x1 matrix has only the main diagonal
BLOCK
  REAL(DFP) :: mat(1, 1)
  REAL(DFP) :: d(1), da(0), db(0)

  d = [4.5_DFP]
  mat = TriDiag(d=d, da=da, db=db)
  CALL OK(mat(1, 1) .EQ. 4.5_DFP, "TriDiag 1x1")
END BLOCK

! Test 4: diagonals outside the matrix are ignored
BLOCK
  REAL(DFP) :: mat(3, 3)
  REAL(DFP) :: d(3), da(2), db(2)

  d = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  da = [4.0_DFP, 5.0_DFP]
  db = [6.0_DFP, 7.0_DFP]

  mat = TriDiag(d=d, da=da, db=db, diagNo=3)
  CALL OK(ALL(mat .EQ. Diag(d)), "TriDiag diagNo = n gives Diag(d)")

  mat = TriDiag(d=d, da=da, db=db, diagNo=5)
  CALL OK(ALL(mat .EQ. Diag(d)), "TriDiag diagNo > n gives Diag(d)")
END BLOCK

! Test 5: TriDiag is the same as SetTriDiag on a zero matrix
BLOCK
  REAL(DFP) :: mat1(5, 5), mat2(5, 5)
  REAL(DFP) :: d(5), da(4), db(4)
  INTEGER(I4B) :: ii

  d = REAL([(ii, ii=1, 5)], DFP)
  da = REAL([(10 + ii, ii=1, 4)], DFP)
  db = REAL([(20 + ii, ii=1, 4)], DFP)

  mat1 = TriDiag(d=d, da=da, db=db)

  mat2 = 0.0_DFP
  CALL SetTriDiag(mat=mat2, d=d, da=da, db=db)

  CALL OK(ALL(mat1 .EQ. mat2), "TriDiag equals SetTriDiag")
END BLOCK

END PROGRAM main
