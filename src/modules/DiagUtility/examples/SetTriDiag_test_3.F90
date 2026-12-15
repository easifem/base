!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing SetTriDiag with INTEGER(I4B) vectors, longer vectors
!          and a 1x1 matrix

PROGRAM main
USE DiagUtility, ONLY: SetDiag
USE DiagUtility, ONLY: SetTriDiag
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: integer vectors
BLOCK
  REAL(DFP) :: mat(4, 4), expected(4, 4)
  INTEGER(I4B) :: d(4), da(3), db(3)

  d = [1, 2, 3, 4]
  da = [5, 6, 7]
  db = [-5, -6, -7]

  mat = 9.0_DFP
  CALL SetTriDiag(mat=mat, d=d, da=da, db=db)

  ! rows of the matrix, transposed because RESHAPE fills by column
  expected = TRANSPOSE(RESHAPE([ &
                               1, 5, 9, 9, &
                               -5, 2, 6, 9, &
                               9, -6, 3, 7, &
                               9, 9, -7, 4], [4, 4]))

  CALL OK(ALL(mat .EQ. expected), "SetTriDiag(I4B) values")
END BLOCK

! Test 2: integer vectors of size 1 fill the diagonals
BLOCK
  REAL(DFP) :: mat(3, 3), expected(3, 3)
  INTEGER(I4B) :: d(1), da(1), db(1)

  d = [2]
  da = [-1]
  db = [3]

  mat = 0.0_DFP
  CALL SetTriDiag(mat=mat, d=d, da=da, db=db)

  expected = TRANSPOSE(RESHAPE([ &
                               2, -1, 0, &
                               3, 2, -1, &
                               0, 3, 2], [3, 3]))

  CALL OK(ALL(mat .EQ. expected), "SetTriDiag(I4B) constant")
END BLOCK

! Test 3: only the first entries of longer vectors are used
BLOCK
  REAL(DFP) :: mat(3, 3), expected(3, 3)
  REAL(DFP) :: d(4), da(4), db(4)

  d = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  da = [5.0_DFP, 6.0_DFP, 7.0_DFP, 8.0_DFP]
  db = [-5.0_DFP, -6.0_DFP, -7.0_DFP, -8.0_DFP]

  mat = 0.0_DFP
  CALL SetTriDiag(mat=mat, d=d, da=da, db=db)

  expected = TRANSPOSE(RESHAPE([ &
                               1, 5, 0, &
                               -5, 2, 6, &
                               0, -6, 3], [3, 3]))

  CALL OK(ALL(mat .EQ. expected), "SetTriDiag longer vectors")
END BLOCK

! Test 4: a 1x1 matrix has only the main diagonal
BLOCK
  REAL(DFP) :: mat(1, 1)
  REAL(DFP) :: d(1), da(0), db(0)

  d = [4.5_DFP]
  mat = 0.0_DFP
  CALL SetTriDiag(mat=mat, d=d, da=da, db=db)
  CALL OK(mat(1, 1) .EQ. 4.5_DFP, "SetTriDiag 1x1, empty da and db")

  mat = 0.0_DFP
  CALL SetTriDiag(mat=mat, d=d, da=[1.0_DFP], db=[2.0_DFP])
  CALL OK(mat(1, 1) .EQ. 4.5_DFP, "SetTriDiag 1x1, constant da and db")
END BLOCK

! Test 5: one SetTriDiag call is the same as three SetDiag calls
BLOCK
  REAL(DFP) :: mat1(5, 5), mat2(5, 5)
  REAL(DFP) :: d(5), da(4), db(4)
  INTEGER(I4B) :: ii

  d = REAL([(ii, ii=1, 5)], DFP)
  da = REAL([(10 + ii, ii=1, 4)], DFP)
  db = REAL([(20 + ii, ii=1, 4)], DFP)

  mat1 = 1.0_DFP
  CALL SetTriDiag(mat=mat1, d=d, da=da, db=db)

  mat2 = 1.0_DFP
  CALL SetDiag(mat=mat2, d=d, diagNo=0)
  CALL SetDiag(mat=mat2, d=da, diagNo=1)
  CALL SetDiag(mat=mat2, d=db, diagNo=-1)

  CALL OK(ALL(mat1 .EQ. mat2), "SetTriDiag equals three SetDiag calls")
END BLOCK

END PROGRAM main
