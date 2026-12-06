! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(RealVector_Blas1Methods) Methods

#ifdef DEBUG_VER
USE ErrorHandling, ONLY: ErrorMsg
#endif

USE F95_BLAS, ONLY: BLAS_AXPY => AXPY, &
                    BLAS_COPY => COPY, &
                    BLAS_DOT => DOT, &
                    BLAS_NRM2 => NRM2, &
                    BLAS_SCAL => SCAL, &
                    BLAS_SWAP => SWAP, &
                    BLAS_ASUM => ASUM

#ifdef DEBUG_VER
USE GlobalData, ONLY: stderr
#endif

USE InputUtility, ONLY: Input
USE ReallocateUtility, ONLY: Reallocate
USE RealVector_ConstructorMethods, ONLY: SetTotalDimension
USE RealVector_ConstructorMethods, ONLY: Size
USE RealVector_ShallowCopyMethods, ONLY: ShallowCopy

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                     ASUM
!----------------------------------------------------------------------------

MODULE PROCEDURE ASUMscalar
ans = BLAS_ASUM(obj%Val)
END PROCEDURE ASUMscalar

!----------------------------------------------------------------------------
!                                                                     ASUM
!----------------------------------------------------------------------------

MODULE PROCEDURE ASUMvector
INTEGER(I4B) :: i
ans = 0.0_DFP
DO i = 1, SIZE(obj)
  ans = ans + BLAS_ASUM(obj(i)%Val)
END DO
END PROCEDURE ASUMvector

!----------------------------------------------------------------------------
!                                                                      AXPY
!----------------------------------------------------------------------------

MODULE PROCEDURE scalarAXPYscalar
CALL BLAS_AXPY(X=X%Val, Y=Y%Val, A=A)
END PROCEDURE scalarAXPYscalar

!----------------------------------------------------------------------------
!                                                                      AXPY
!----------------------------------------------------------------------------

MODULE PROCEDURE scalarAXPYintrinsic
CALL BLAS_AXPY(X=X, Y=Y%Val, A=A)
END PROCEDURE scalarAXPYintrinsic

!----------------------------------------------------------------------------
!                                                                      AXPY
!----------------------------------------------------------------------------

MODULE PROCEDURE vectorAXPYvector
INTEGER(I4B) :: i
DO i = 1, SIZE(X)
  CALL BLAS_AXPY(Y=Y(i)%Val, A=A(i), X=X(i)%Val)
END DO
END PROCEDURE vectorAXPYvector

!----------------------------------------------------------------------------
!                                                                      COPY
!----------------------------------------------------------------------------

MODULE PROCEDURE scalarCOPYscalar
CALL SHALLOWCOPY(Y=Y%Val, X=X%Val)
CALL SetTotalDimension(Y, X%tDimension)
CALL BLAS_COPY(Y=Y%Val, X=X%Val)
END PROCEDURE scalarCOPYscalar

!----------------------------------------------------------------------------
!                                                                      COPY
!----------------------------------------------------------------------------

MODULE PROCEDURE scalarCOPYintrinsic_1a
CALL SHALLOWCOPY(Y=Y%Val, X=X)
CALL SetTotalDimension(Y, 1_I4B)
Y%Val = X
END PROCEDURE scalarCOPYintrinsic_1a

!----------------------------------------------------------------------------
!                                                                      COPY
!----------------------------------------------------------------------------

MODULE PROCEDURE scalarCOPYintrinsic_1b
CALL SHALLOWCOPY(Y=Y%Val, X=X)
CALL SetTotalDimension(Y, 1_I4B)
! assignment, not BLAS_COPY: X is REAL64 and Y%Val is REAL(DFP)
Y%Val = X
END PROCEDURE scalarCOPYintrinsic_1b

!----------------------------------------------------------------------------
!                                                                      COPY
!----------------------------------------------------------------------------

MODULE PROCEDURE intrinsicCOPYscalar_1a
CALL SHALLOWCOPY(Y=Y, X=X%Val)
Y = X%Val
! CALL COPY(Y=Y, X=X%Val)
END PROCEDURE intrinsicCOPYscalar_1a

!----------------------------------------------------------------------------
!                                                                      COPY
!----------------------------------------------------------------------------

MODULE PROCEDURE intrinsicCOPYscalar_1b
CALL SHALLOWCOPY(Y=Y, X=X%Val)
! assignment, not BLAS_COPY: Y is REAL64 and X%Val is REAL(DFP)
Y = X%Val
END PROCEDURE intrinsicCOPYscalar_1b

!----------------------------------------------------------------------------
!                                                                      COPY
!----------------------------------------------------------------------------

MODULE PROCEDURE vectorCOPYvector
INTEGER(I4B) :: i
CALL SHALLOWCOPY(Y=Y, X=X)
DO i = 1, SIZE(X)
  CALL BLAS_COPY(Y=Y(i)%Val, X=X(i)%Val)
  CALL SetTotalDimension(Y(i), X(i)%tDimension)
END DO
END PROCEDURE vectorCOPYvector

!----------------------------------------------------------------------------
!                                                                      COPY
!----------------------------------------------------------------------------

!Y=X(:)%Val
MODULE PROCEDURE scalarCOPYvector
INTEGER(I4B) :: i, r1, r2
CALL SHALLOWCOPY(Y=Y, X=X)
CALL SetTotalDimension(Y, 1_I4B)
r1 = 0; r2 = 0
DO i = 1, SIZE(X)
  r1 = r2 + 1
  r2 = r2 + SIZE(X(i)%Val)
  Y%Val(r1:r2) = X(i)%Val
END DO
END PROCEDURE scalarCOPYvector

!----------------------------------------------------------------------------
!                                                                   Compact
!----------------------------------------------------------------------------

MODULE PROCEDURE Compact_real_1
INTEGER(I4B) :: m
REAL(DFP), ALLOCATABLE :: Temp_Val(:)
m = SIZE(Val)
IF (m .GT. row) THEN
  CALL Reallocate(Temp_Val, m)
  CALL BLAS_COPY(Y=Temp_Val, X=Val)
  CALL Reallocate(Val, row)
  CALL BLAS_COPY(Y=Val, X=Temp_Val(1:row))
  DEALLOCATE (Temp_Val)
END IF
END PROCEDURE Compact_real_1

!----------------------------------------------------------------------------
!                                                                   Compact
!----------------------------------------------------------------------------

MODULE PROCEDURE Compact_Int_1
INTEGER(I4B) :: m
INTEGER(I4B), ALLOCATABLE :: Temp_Val(:)
m = SIZE(Val)
IF (m .GT. row) THEN
  Temp_Val = Val
  CALL Reallocate(Val, row)
  Val = Temp_Val(1:row)
  DEALLOCATE (Temp_Val)
END IF
END PROCEDURE Compact_Int_1

!----------------------------------------------------------------------------
!                                                                       DOT
!----------------------------------------------------------------------------

PURE FUNCTION inner_dot(obj1, obj2) RESULT(ans)
  REAL(DFP), INTENT(IN) :: obj1(:)
  REAL(DFP), INTENT(IN) :: obj2(:)
  REAL(DFP) :: ans
  ans = BLAS_DOT(obj1, obj2)
END FUNCTION inner_dot

!----------------------------------------------------------------------------
!                                                                      DOT
!----------------------------------------------------------------------------

MODULE PROCEDURE scalarDOTscalar
ans = inner_dot(obj1%Val, obj2%Val)
END PROCEDURE scalarDOTscalar

!----------------------------------------------------------------------------
!                                                                      DOT
!----------------------------------------------------------------------------

MODULE PROCEDURE scalarDOTintrinsic
ans = inner_dot(obj%val, val)
END PROCEDURE scalarDOTintrinsic

!----------------------------------------------------------------------------
!                                                                      DOT
!----------------------------------------------------------------------------

MODULE PROCEDURE vectorDOTvector
INTEGER(I4B) :: i
ans = 0.0
DO i = 1, SIZE(obj1)
  ans = ans + DOT_PRODUCT(obj1(i), obj2(i))
END DO
END PROCEDURE vectorDOTvector

!----------------------------------------------------------------------------
!                                                                      DOT
!----------------------------------------------------------------------------

MODULE PROCEDURE vectorDOTscalar
INTEGER(I4B) :: i
ans = 0.0
DO i = 1, SIZE(obj1)
  ans = ans + DOT_PRODUCT(obj1(i)%Val, obj2%Val)
END DO
END PROCEDURE vectorDOTscalar

!----------------------------------------------------------------------------
!                                                                      DOT
!----------------------------------------------------------------------------

MODULE PROCEDURE scalarDOTvector
INTEGER(I4B) :: i
ans = 0.0
DO i = 1, SIZE(obj2)
  ans = ans + DOT_PRODUCT(obj1%Val, obj2(i)%Val)
END DO
END PROCEDURE scalarDOTvector

!----------------------------------------------------------------------------
!                                                                      NRM2
!----------------------------------------------------------------------------

PURE FUNCTION inner_nrm2(X) RESULT(ans)
  REAL(DFP), INTENT(IN) :: X(:)
  REAL(DFP) :: ans
  ans = BLAS_NRM2(X) ! blas
END FUNCTION inner_nrm2

!----------------------------------------------------------------------------
!                                                                     NORM2
!----------------------------------------------------------------------------

MODULE PROCEDURE NRM2scalar
ans = inner_nrm2(obj%Val)
END PROCEDURE NRM2scalar

!----------------------------------------------------------------------------
!                                                                     NORM2
!----------------------------------------------------------------------------

MODULE PROCEDURE NRM2vector
ans = SQRT(DOT_PRODUCT(obj, obj))
END PROCEDURE NRM2vector

!----------------------------------------------------------------------------
!                                                                     NORM2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Norm1
ans = ASUM(obj)
END PROCEDURE obj_Norm1

!----------------------------------------------------------------------------
!                                                                     NORM2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Normi
ans = MAXVAL(ABS(obj%val))
END PROCEDURE obj_Normi

!----------------------------------------------------------------------------
!                                                                      SWAP
!----------------------------------------------------------------------------

MODULE PROCEDURE scalarSWAPscalar
CALL BLAS_SWAP(X=X%Val, Y=Y%Val)
END PROCEDURE scalarSWAPscalar

!----------------------------------------------------------------------------
!                                                                      SWAP
!----------------------------------------------------------------------------

MODULE PROCEDURE vectorSWAPvector
INTEGER(I4B) :: i
DO i = 1, SIZE(X)
  CALL BLAS_SWAP(X=X(i)%Val, Y=Y(i)%Val)
END DO
END PROCEDURE vectorSWAPvector

!----------------------------------------------------------------------------
!                                                                      SWAP
!----------------------------------------------------------------------------

MODULE PROCEDURE scalarSWAPintrinsic
CALL BLAS_SWAP(X=X%Val, Y=Y)
END PROCEDURE scalarSWAPintrinsic

!----------------------------------------------------------------------------
!                                                                       SCAL
!----------------------------------------------------------------------------

MODULE PROCEDURE SCALscalar
CALL BLAS_SCAL(A=A, X=X%Val)
END PROCEDURE SCALscalar

!----------------------------------------------------------------------------
!                                                                       SCAL
!----------------------------------------------------------------------------

MODULE PROCEDURE SCALvector
INTEGER(I4B) :: i
DO i = 1, SIZE(X)
  CALL BLAS_SCAL(A=A, X=X(i)%Val)
END DO
END PROCEDURE SCALvector

!----------------------------------------------------------------------------
!                                                                      PMUL
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_PMUL1
INTEGER(I4B) :: tsize

tsize = Size(obj1)

#ifdef DEBUG_VER
CALL CheckSameSize(n1=tsize, n2=Size(obj2), routine="obj_PMUL1()")
#endif

CALL SizeResult(obj=obj, n=tsize)
IF (tsize .EQ. 0) RETURN

obj%val(:) = obj1%val(:) * obj2%val(:)

END PROCEDURE obj_PMUL1

!----------------------------------------------------------------------------
!                                                                      PDIV
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_PDIV1
INTEGER(I4B) :: tsize
LOGICAL(LGT) :: check0

check0 = Input(default=.FALSE., option=check_divide_by_zero)
tsize = Size(obj1)

#ifdef DEBUG_VER
CALL CheckSameSize(n1=tsize, n2=Size(obj2), routine="obj_PDIV1()")
#endif

CALL SizeResult(obj=obj, n=tsize)
IF (tsize .EQ. 0) RETURN

IF (check0) THEN
  WHERE (obj2%val(:) .NE. 0.0_DFP) obj%val(:) = obj1%val(:) / obj2%val(:)
ELSE
  obj%val(:) = obj1%val(:) / obj2%val(:)
END IF

END PROCEDURE obj_PDIV1

!----------------------------------------------------------------------------
!                                                                Reciprocal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Reciprocal1
INTEGER(I4B) :: tsize
LOGICAL(LGT) :: check0

check0 = Input(default=.FALSE., option=check_divide_by_zero)
tsize = Size(obj2)

CALL SizeResult(obj=obj1, n=tsize)
IF (tsize .EQ. 0) RETURN

IF (check0) THEN
  WHERE (obj2%val(:) .NE. 0.0_DFP) obj1%val(:) = 1.0_DFP / obj2%val(:)
ELSE
  obj1%val(:) = 1.0_DFP / obj2%val(:)
END IF

END PROCEDURE obj_Reciprocal1

!----------------------------------------------------------------------------
!                                                                SizeResult
!----------------------------------------------------------------------------

! Make obj%val an array of size n with lower bound 1.
! If obj%val already has this shape, its values are kept.
! Otherwise it is allocated again and set to zero.

SUBROUTINE SizeResult(obj, n)
  CLASS(RealVector_), INTENT(INOUT) :: obj
  !! result vector
  INTEGER(I4B), INTENT(IN) :: n
  !! required size

  LOGICAL(LGT) :: isok

  isok = ALLOCATED(obj%val)
  IF (isok) isok = (SIZE(obj%val) .EQ. n) .AND. (LBOUND(obj%val, 1) .EQ. 1)
  IF (isok) RETURN

  IF (ALLOCATED(obj%val)) DEALLOCATE (obj%val)
  ALLOCATE (obj%val(n))
  obj%val = 0.0_DFP
END SUBROUTINE SizeResult

!----------------------------------------------------------------------------
!                                                             CheckSameSize
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
! Stop with an error when the two inputs have different sizes.

SUBROUTINE CheckSameSize(n1, n2, routine)
  INTEGER(I4B), INTENT(IN) :: n1
  !! size of the first input
  INTEGER(I4B), INTENT(IN) :: n2
  !! size of the second input
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine

  IF (n1 .EQ. n2) RETURN
  CALL ErrorMsg(msg="obj1 and obj2 have different sizes", &
                file=__FILE__, line=__LINE__, routine=routine, &
                unitno=stderr)
  STOP
END SUBROUTINE CheckSameSize
#endif

END SUBMODULE Methods
