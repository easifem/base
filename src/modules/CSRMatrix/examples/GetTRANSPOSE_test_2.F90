!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetTRANSPOSE on a rectangular matrix, DOF data and idiag
!
! Description:
!   A 2 by 3 matrix is transposed in place. The shape, IA and values
!   must be those of the 3 by 2 transpose. The row and column DOF
!   data must be swapped. For a square matrix with stored diagonal
!   positions, idiag must point to the diagonal entries after the
!   transpose.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetDiagonal
USE CSRMatrix_Method, ONLY: GetTRANSPOSE
USE CSRMatrix_Method, ONLY: Initiate
USE DOF_Method, ONLY: DOFInitiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_NODES
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP), ALLOCATABLE :: Bd(:, :)

! Test 1: 2 by 3 matrix, shape, IA and values
BLOCK
  REAL(DFP), PARAMETER :: Ad(2, 3) = RESHAPE([ &
                          1.0_DFP, 0.0_DFP, 2.0_DFP, &
                          0.0_DFP, 3.0_DFP, 4.0_DFP], &
                          [2, 3], ORDER=[2, 1])
  !! matrix given row by row
  LOGICAL :: isok

  CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
                IA=[1, 3, 5], JA=[1, 3, 2, 3], ncol=3)
  CALL GetTRANSPOSE(mat)
  CALL OK(mat%csr%nrow .EQ. 3 .AND. mat%csr%ncol .EQ. 2, &
          "GetTRANSPOSE: nrow and ncol swapped")
  isok = SIZE(mat%csr%IA) .EQ. 4
  CALL OK(isok, "GetTRANSPOSE: SIZE(IA)")
  IF (isok) isok = ALL(mat%csr%IA .EQ. [1, 2, 3, 5])
  CALL OK(isok, "GetTRANSPOSE: IA")
  Bd = mat
  isok = ALL(SHAPE(Bd) .EQ. [3, 2])
  CALL OK(isok, "GetTRANSPOSE: shape")
  IF (isok) isok = MAXVAL(ABS(Bd - TRANSPOSE(Ad))) .LT. tol
  CALL OK(isok, "GetTRANSPOSE: values")
END BLOCK

! Test 2: idof and jdof are swapped
BLOCK
  TYPE(DOF_) :: idof, jdof

  CALL DOFInitiate(obj=idof, tNodes=[1, 1], names=['U', 'P'], &
                   spacecompo=[1, 1], timecompo=[1, 1], &
                   storagefmt=FMT_NODES)
  CALL DOFInitiate(obj=jdof, tNodes=[3], names=['K'], &
                   spacecompo=[1], timecompo=[1], &
                   storagefmt=FMT_NODES)
  CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
                IA=[1, 3, 5], JA=[1, 3, 2, 3], ncol=3)
  mat%csr%idof = idof
  mat%csr%jdof = jdof
  CALL GetTRANSPOSE(mat)
  CALL OK(SameMap(mat%csr%idof, jdof), "GetTRANSPOSE: idof is old jdof")
  CALL OK(SameMap(mat%csr%jdof, idof), "GetTRANSPOSE: jdof is old idof")
END BLOCK

! Test 3: idiag points to the diagonal after the transpose
BLOCK
  REAL(DFP), ALLOCATABLE :: diag(:)

  ! [1 2 0; 0 3 0; 4 0 5]
  CALL Initiate(obj=mat, &
                A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP], &
                IA=[1, 3, 4, 6], JA=[1, 2, 2, 1, 3])
  CALL GetDiagonal(obj=mat, diag=diag)
  CALL GetTRANSPOSE(mat)
  CALL OK(ALL(mat%csr%idiag .EQ. [1, 4, 5]), "GetTRANSPOSE: idiag")
  CALL GetDiagonal(obj=mat, diag=diag)
  CALL OK(MAXVAL(ABS(diag - [1.0_DFP, 3.0_DFP, 5.0_DFP])) .LT. tol, &
          "GetTRANSPOSE: diagonal")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! True if two DOF objects have the same map
FUNCTION SameMap(a, b) RESULT(ans)
  TYPE(DOF_), INTENT(IN) :: a, b
  LOGICAL :: ans

  ans = ALL(SHAPE(a%map) .EQ. SHAPE(b%map))
  IF (ans) ans = ALL(a%map .EQ. b%map)
END FUNCTION SameMap

END PROGRAM main
