! This program is a part of EASIFEM library
! Copyright (C) 2020-2026 Vikas Sharma, Ph.D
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
! along with this program.  If not, see <https://www.gnu.org/licenses/>

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Complex to complex transforms, and the scale factor

SUBMODULE(FFT_Method) ComplexMethods
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE ErrorHandling, ONLY: ErrorMsg
#ifdef USE_FFTW
USE FFTW3, ONLY: FFTW_BACKWARD
USE FFTW3, ONLY: FFTW_ESTIMATE
USE FFTW3, ONLY: FFTW_FORWARD
USE FFTW3, ONLY: fftw_destroy_plan
USE FFTW3, ONLY: fftw_execute_dft
USE FFTW3, ONLY: fftw_plan_dft
#endif
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_ASSOCIATED
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_DOUBLE
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_DOUBLE_COMPLEX
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_PTR
USE GlobalData, ONLY: stderr
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                       FFT
!----------------------------------------------------------------------------

MODULE PROCEDURE FFT1
CALL ComplexTransform(dims=SHAPE(x, KIND=I4B), x=x, ans=ans, &
                      isInverse=.FALSE., scale=scale)
END PROCEDURE FFT1

!----------------------------------------------------------------------------
!                                                                       FFT
!----------------------------------------------------------------------------

MODULE PROCEDURE FFT2
CALL ComplexTransform(dims=SHAPE(x, KIND=I4B), x=x, ans=ans, &
                      isInverse=.FALSE., scale=scale)
END PROCEDURE FFT2

!----------------------------------------------------------------------------
!                                                                       FFT
!----------------------------------------------------------------------------

MODULE PROCEDURE FFT3
CALL ComplexTransform(dims=SHAPE(x, KIND=I4B), x=x, ans=ans, &
                      isInverse=.FALSE., scale=scale)
END PROCEDURE FFT3

!----------------------------------------------------------------------------
!                                                                      FFT_
!----------------------------------------------------------------------------

MODULE PROCEDURE FFT_1
tsize = SIZE(x)
CALL CheckShape(SIZE(ans) .GE. tsize, "FFT_1()")
CALL ComplexTransform(dims=[tsize], x=x, ans=ans(1:tsize), &
                      isInverse=.FALSE., scale=scale)
END PROCEDURE FFT_1

!----------------------------------------------------------------------------
!                                                                      FFT_
!----------------------------------------------------------------------------

MODULE PROCEDURE FFT_2
nrow = SIZE(x, 1)
ncol = SIZE(x, 2)
CALL CheckShape(ALL(SHAPE(ans) .GE. [nrow, ncol]), "FFT_2()")
CALL ComplexTransform(dims=[nrow, ncol], x=x, ans=ans(1:nrow, 1:ncol), &
                      isInverse=.FALSE., scale=scale)
END PROCEDURE FFT_2

!----------------------------------------------------------------------------
!                                                                      FFT_
!----------------------------------------------------------------------------

MODULE PROCEDURE FFT_3
dim1 = SIZE(x, 1)
dim2 = SIZE(x, 2)
dim3 = SIZE(x, 3)
CALL CheckShape(ALL(SHAPE(ans) .GE. [dim1, dim2, dim3]), "FFT_3()")
CALL ComplexTransform(dims=[dim1, dim2, dim3], x=x, &
                      ans=ans(1:dim1, 1:dim2, 1:dim3), &
                      isInverse=.FALSE., scale=scale)
END PROCEDURE FFT_3

!----------------------------------------------------------------------------
!                                                                      IFFT
!----------------------------------------------------------------------------

MODULE PROCEDURE IFFT1
CALL ComplexTransform(dims=SHAPE(x, KIND=I4B), x=x, ans=ans, &
                      isInverse=.TRUE., scale=scale)
END PROCEDURE IFFT1

!----------------------------------------------------------------------------
!                                                                      IFFT
!----------------------------------------------------------------------------

MODULE PROCEDURE IFFT2
CALL ComplexTransform(dims=SHAPE(x, KIND=I4B), x=x, ans=ans, &
                      isInverse=.TRUE., scale=scale)
END PROCEDURE IFFT2

!----------------------------------------------------------------------------
!                                                                      IFFT
!----------------------------------------------------------------------------

MODULE PROCEDURE IFFT3
CALL ComplexTransform(dims=SHAPE(x, KIND=I4B), x=x, ans=ans, &
                      isInverse=.TRUE., scale=scale)
END PROCEDURE IFFT3

!----------------------------------------------------------------------------
!                                                                     IFFT_
!----------------------------------------------------------------------------

MODULE PROCEDURE IFFT_1
tsize = SIZE(x)
CALL CheckShape(SIZE(ans) .GE. tsize, "IFFT_1()")
CALL ComplexTransform(dims=[tsize], x=x, ans=ans(1:tsize), &
                      isInverse=.TRUE., scale=scale)
END PROCEDURE IFFT_1

!----------------------------------------------------------------------------
!                                                                     IFFT_
!----------------------------------------------------------------------------

MODULE PROCEDURE IFFT_2
nrow = SIZE(x, 1)
ncol = SIZE(x, 2)
CALL CheckShape(ALL(SHAPE(ans) .GE. [nrow, ncol]), "IFFT_2()")
CALL ComplexTransform(dims=[nrow, ncol], x=x, ans=ans(1:nrow, 1:ncol), &
                      isInverse=.TRUE., scale=scale)
END PROCEDURE IFFT_2

!----------------------------------------------------------------------------
!                                                                     IFFT_
!----------------------------------------------------------------------------

MODULE PROCEDURE IFFT_3
dim1 = SIZE(x, 1)
dim2 = SIZE(x, 2)
dim3 = SIZE(x, 3)
CALL CheckShape(ALL(SHAPE(ans) .GE. [dim1, dim2, dim3]), "IFFT_3()")
CALL ComplexTransform(dims=[dim1, dim2, dim3], x=x, &
                      ans=ans(1:dim1, 1:dim2, 1:dim3), &
                      isInverse=.TRUE., scale=scale)
END PROCEDURE IFFT_3

!----------------------------------------------------------------------------
!                                                             GetScaleFactor
!----------------------------------------------------------------------------

MODULE PROCEDURE GetScaleFactor
INTEGER(I4B) :: opt

opt = fftOpt%backward
IF (PRESENT(scale)) opt = scale

#ifdef DEBUG_VER
IF (opt .NE. fftOpt%backward .AND. opt .NE. fftOpt%ortho .AND. &
    opt .NE. fftOpt%forward) THEN
  CALL ErrorMsg(msg="scale must be a value of TypeFFTOpt", &
                routine="GetScaleFactor()", file=__FILE__, &
                line=__LINE__, unitno=stderr)
  ERROR STOP
END IF
#endif

ans = 1.0_DFP
IF (n .LE. 0) RETURN

IF (opt .EQ. fftOpt%ortho) THEN
  ans = 1.0_DFP / SQRT(REAL(n, DFP))
ELSE IF (opt .EQ. fftOpt%forward) THEN
  IF (.NOT. isInverse) ans = 1.0_DFP / REAL(n, DFP)
ELSE
  IF (isInverse) ans = 1.0_DFP / REAL(n, DFP)
END IF
END PROCEDURE GetScaleFactor

!----------------------------------------------------------------------------
!                                                           ComplexTransform
!----------------------------------------------------------------------------

! Computes a complex transform of rank SIZE(dims) with FFTW.
! The data are stored in Fortran order, so the dimensions are reversed
! for FFTW. The input is copied to a work array of double precision,
! so `x` is never changed.

SUBROUTINE ComplexTransform(dims, x, ans, isInverse, scale)
  INTEGER(I4B), INTENT(IN) :: dims(:)
  !! shape of the data, SIZE(dims) is the rank (1 to 3)
  COMPLEX(DFPC), INTENT(IN) :: x(PRODUCT(dims))
  !! data, PRODUCT(dims) entries
  COMPLEX(DFPC), INTENT(INOUT) :: ans(PRODUCT(dims))
  !! result, PRODUCT(dims) entries
  LOGICAL(LGT), INTENT(IN) :: isInverse
  !! true for the inverse transform
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
  !! scaling, a value of `TypeFFTOpt`

#ifdef USE_FFTW
  COMPLEX(C_DOUBLE_COMPLEX), ALLOCATABLE :: win(:), wout(:)
  INTEGER(C_INT) :: nrev(3), sgn
  INTEGER(I4B) :: ntot, rank
  REAL(C_DOUBLE) :: factor
  TYPE(C_PTR) :: plan

  rank = SIZE(dims)
  ntot = PRODUCT(dims)
  IF (ntot .LE. 0) RETURN

  ALLOCATE (win(ntot), wout(ntot))
  nrev(1:rank) = INT(dims(rank:1:-1), C_INT)
  sgn = FFTW_FORWARD
  IF (isInverse) sgn = FFTW_BACKWARD

  ! The planner is not thread safe. FFTW_ESTIMATE does not touch the
  ! arrays, but the data are copied after planning to be safe.
  !$OMP CRITICAL (easifem_fftw_planner)
  plan = fftw_plan_dft(INT(rank, C_INT), nrev, win, wout, sgn, &
                       FFTW_ESTIMATE)
  !$OMP END CRITICAL (easifem_fftw_planner)

  IF (.NOT. C_ASSOCIATED(plan)) THEN
    CALL ErrorMsg(msg="FFTW could not create a plan", &
                  routine="ComplexTransform()", file=__FILE__, &
                  line=__LINE__, unitno=stderr)
    ERROR STOP
  END IF

  win = x(1:ntot)
  CALL fftw_execute_dft(plan, win, wout)

  !$OMP CRITICAL (easifem_fftw_planner)
  CALL fftw_destroy_plan(plan)
  !$OMP END CRITICAL (easifem_fftw_planner)

  factor = REAL(GetScaleFactor(ntot, isInverse, scale), C_DOUBLE)
  ans(1:ntot) = CMPLX(wout * factor, KIND=DFPC)
  DEALLOCATE (win, wout)

#else
  CALL ErrorMsg(msg="easifemBase is built without FFTW (USE_FFTW)", &
                routine="ComplexTransform()", file=__FILE__, &
                line=__LINE__, unitno=stderr)
  ERROR STOP
#endif
END SUBROUTINE ComplexTransform

!----------------------------------------------------------------------------
!                                                                 CheckShape
!----------------------------------------------------------------------------

! Stops in a debug build if `ans` is too small for the result.

SUBROUTINE CheckShape(isok, routine)
  LOGICAL(LGT), INTENT(IN) :: isok
  !! true if `ans` is large enough
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the caller

#ifdef DEBUG_VER
  IF (.NOT. isok) THEN
    CALL ErrorMsg(msg="ans is smaller than the result", &
                  routine=routine, file=__FILE__, line=__LINE__, &
                  unitno=stderr)
    ERROR STOP
  END IF
#endif
END SUBROUTINE CheckShape

END SUBMODULE ComplexMethods
