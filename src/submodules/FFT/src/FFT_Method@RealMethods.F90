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
! summary: Real to half spectrum transforms, and back

SUBMODULE(FFT_Method) RealMethods
USE ErrorHandling, ONLY: ErrorMsg
#ifdef USE_FFTW
USE FFTW3, ONLY: FFTW_ESTIMATE
USE FFTW3, ONLY: fftw_destroy_plan
USE FFTW3, ONLY: fftw_execute_dft_c2r
USE FFTW3, ONLY: fftw_execute_dft_r2c
USE FFTW3, ONLY: fftw_plan_dft_c2r
USE FFTW3, ONLY: fftw_plan_dft_r2c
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
!                                                                      RFFT
!----------------------------------------------------------------------------

MODULE PROCEDURE RFFT1
CALL RealForward(dims=SHAPE(x, KIND=I4B), x=x, ans=ans, scale=scale)
END PROCEDURE RFFT1

!----------------------------------------------------------------------------
!                                                                      RFFT
!----------------------------------------------------------------------------

MODULE PROCEDURE RFFT2
CALL RealForward(dims=SHAPE(x, KIND=I4B), x=x, ans=ans, scale=scale)
END PROCEDURE RFFT2

!----------------------------------------------------------------------------
!                                                                      RFFT
!----------------------------------------------------------------------------

MODULE PROCEDURE RFFT3
CALL RealForward(dims=SHAPE(x, KIND=I4B), x=x, ans=ans, scale=scale)
END PROCEDURE RFFT3

!----------------------------------------------------------------------------
!                                                                     RFFT_
!----------------------------------------------------------------------------

MODULE PROCEDURE RFFT_1
tsize = SIZE(x) / 2 + 1
CALL CheckFits(SIZE(ans) .GE. tsize, "RFFT_1()")
CALL RealForward(dims=[SIZE(x)], x=x, ans=ans(1:tsize), scale=scale)
END PROCEDURE RFFT_1

!----------------------------------------------------------------------------
!                                                                     RFFT_
!----------------------------------------------------------------------------

MODULE PROCEDURE RFFT_2
nrow = SIZE(x, 1) / 2 + 1
ncol = SIZE(x, 2)
CALL CheckFits(ALL(SHAPE(ans) .GE. [nrow, ncol]), "RFFT_2()")
CALL RealForward(dims=SHAPE(x, KIND=I4B), x=x, ans=ans(1:nrow, 1:ncol), &
                 scale=scale)
END PROCEDURE RFFT_2

!----------------------------------------------------------------------------
!                                                                     RFFT_
!----------------------------------------------------------------------------

MODULE PROCEDURE RFFT_3
dim1 = SIZE(x, 1) / 2 + 1
dim2 = SIZE(x, 2)
dim3 = SIZE(x, 3)
CALL CheckFits(ALL(SHAPE(ans) .GE. [dim1, dim2, dim3]), "RFFT_3()")
CALL RealForward(dims=SHAPE(x, KIND=I4B), x=x, &
                 ans=ans(1:dim1, 1:dim2, 1:dim3), scale=scale)
END PROCEDURE RFFT_3

!----------------------------------------------------------------------------
!                                                                     IRFFT
!----------------------------------------------------------------------------

MODULE PROCEDURE IRFFT1
CALL CheckHalfShape([n], SHAPE(x, KIND=I4B), "IRFFT1()")
CALL RealBackward(dims=[n], x=x, ans=ans, scale=scale)
END PROCEDURE IRFFT1

!----------------------------------------------------------------------------
!                                                                     IRFFT
!----------------------------------------------------------------------------

MODULE PROCEDURE IRFFT2
CALL CheckHalfShape(SHAPE(ans, KIND=I4B), SHAPE(x, KIND=I4B), "IRFFT2()")
CALL RealBackward(dims=SHAPE(ans, KIND=I4B), x=x, ans=ans, scale=scale)
END PROCEDURE IRFFT2

!----------------------------------------------------------------------------
!                                                                     IRFFT
!----------------------------------------------------------------------------

MODULE PROCEDURE IRFFT3
CALL CheckHalfShape(SHAPE(ans, KIND=I4B), SHAPE(x, KIND=I4B), "IRFFT3()")
CALL RealBackward(dims=SHAPE(ans, KIND=I4B), x=x, ans=ans, scale=scale)
END PROCEDURE IRFFT3

!----------------------------------------------------------------------------
!                                                                    IRFFT_
!----------------------------------------------------------------------------

MODULE PROCEDURE IRFFT_1
tsize = n
CALL CheckHalfShape([n], SHAPE(x, KIND=I4B), "IRFFT_1()")
CALL CheckFits(SIZE(ans) .GE. tsize, "IRFFT_1()")
CALL RealBackward(dims=[n], x=x, ans=ans(1:tsize), scale=scale)
END PROCEDURE IRFFT_1

!----------------------------------------------------------------------------
!                                                                    IRFFT_
!----------------------------------------------------------------------------

MODULE PROCEDURE IRFFT_2
nrow = n
ncol = SIZE(x, 2)
CALL CheckHalfShape([nrow, ncol], SHAPE(x, KIND=I4B), "IRFFT_2()")
CALL CheckFits(ALL(SHAPE(ans) .GE. [nrow, ncol]), "IRFFT_2()")
CALL RealBackward(dims=[nrow, ncol], x=x, ans=ans(1:nrow, 1:ncol), &
                  scale=scale)
END PROCEDURE IRFFT_2

!----------------------------------------------------------------------------
!                                                                    IRFFT_
!----------------------------------------------------------------------------

MODULE PROCEDURE IRFFT_3
dim1 = n
dim2 = SIZE(x, 2)
dim3 = SIZE(x, 3)
CALL CheckHalfShape([dim1, dim2, dim3], SHAPE(x, KIND=I4B), "IRFFT_3()")
CALL CheckFits(ALL(SHAPE(ans) .GE. [dim1, dim2, dim3]), "IRFFT_3()")
CALL RealBackward(dims=[dim1, dim2, dim3], x=x, &
                  ans=ans(1:dim1, 1:dim2, 1:dim3), scale=scale)
END PROCEDURE IRFFT_3

!----------------------------------------------------------------------------
!                                                                RealForward
!----------------------------------------------------------------------------

! Computes the half spectrum of real data of rank SIZE(dims) with FFTW.
! FFTW halves its last dimension, which is the first Fortran dimension.

SUBROUTINE RealForward(dims, x, ans, scale)
  INTEGER(I4B), INTENT(IN) :: dims(:)
  !! shape of the real data, SIZE(dims) is the rank (1 to 3)
  REAL(DFP), INTENT(IN) :: x(PRODUCT(dims))
  !! real data, PRODUCT(dims) entries
  COMPLEX(DFPC), INTENT(INOUT) :: ans((dims(1) / 2 + 1) * &
                                     PRODUCT(dims(2:)))
  !! half spectrum, (dims(1)/2 + 1) * PRODUCT(dims(2:)) entries
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
  !! scaling, a value of `TypeFFTOpt`

#ifdef USE_FFTW
  REAL(C_DOUBLE), ALLOCATABLE :: win(:)
  COMPLEX(C_DOUBLE_COMPLEX), ALLOCATABLE :: wout(:)
  INTEGER(C_INT) :: nrev(3)
  INTEGER(I4B) :: ntot, nhalf, rank
  REAL(C_DOUBLE) :: factor
  TYPE(C_PTR) :: plan

  rank = SIZE(dims)
  ntot = PRODUCT(dims)
  IF (ntot .LE. 0) RETURN
  nhalf = (dims(1) / 2 + 1) * (ntot / dims(1))

  ALLOCATE (win(ntot), wout(nhalf))
  nrev(1:rank) = INT(dims(rank:1:-1), C_INT)

  !$OMP CRITICAL (easifem_fftw_planner)
  plan = fftw_plan_dft_r2c(INT(rank, C_INT), nrev, win, wout, &
                           FFTW_ESTIMATE)
  !$OMP END CRITICAL (easifem_fftw_planner)

  CALL CheckPlan(plan, "RealForward()")

  win = x(1:ntot)
  CALL fftw_execute_dft_r2c(plan, win, wout)

  !$OMP CRITICAL (easifem_fftw_planner)
  CALL fftw_destroy_plan(plan)
  !$OMP END CRITICAL (easifem_fftw_planner)

  factor = REAL(GetScaleFactor(ntot, .FALSE., scale), C_DOUBLE)
  ans(1:nhalf) = CMPLX(wout * factor, KIND=DFPC)
  DEALLOCATE (win, wout)

#else
  CALL NoFFTW("RealForward()")
#endif
END SUBROUTINE RealForward

!----------------------------------------------------------------------------
!                                                               RealBackward
!----------------------------------------------------------------------------

! Computes real data of rank SIZE(dims) from its half spectrum.
! FFTW overwrites the input of this transform, so `x` is copied first.

SUBROUTINE RealBackward(dims, x, ans, scale)
  INTEGER(I4B), INTENT(IN) :: dims(:)
  !! shape of the real result, SIZE(dims) is the rank (1 to 3)
  COMPLEX(DFPC), INTENT(IN) :: x((dims(1) / 2 + 1) * &
                                 PRODUCT(dims(2:)))
  !! half spectrum, (dims(1)/2 + 1) * PRODUCT(dims(2:)) entries
  REAL(DFP), INTENT(INOUT) :: ans(PRODUCT(dims))
  !! real result, PRODUCT(dims) entries
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
  !! scaling, a value of `TypeFFTOpt`

#ifdef USE_FFTW
  COMPLEX(C_DOUBLE_COMPLEX), ALLOCATABLE :: win(:)
  REAL(C_DOUBLE), ALLOCATABLE :: wout(:)
  INTEGER(C_INT) :: nrev(3)
  INTEGER(I4B) :: ntot, nhalf, rank
  REAL(C_DOUBLE) :: factor
  TYPE(C_PTR) :: plan

  rank = SIZE(dims)
  ntot = PRODUCT(dims)
  IF (ntot .LE. 0) RETURN
  nhalf = (dims(1) / 2 + 1) * (ntot / dims(1))

  ALLOCATE (win(nhalf), wout(ntot))
  nrev(1:rank) = INT(dims(rank:1:-1), C_INT)

  !$OMP CRITICAL (easifem_fftw_planner)
  plan = fftw_plan_dft_c2r(INT(rank, C_INT), nrev, win, wout, &
                           FFTW_ESTIMATE)
  !$OMP END CRITICAL (easifem_fftw_planner)

  CALL CheckPlan(plan, "RealBackward()")

  win = x(1:nhalf)
  CALL fftw_execute_dft_c2r(plan, win, wout)

  !$OMP CRITICAL (easifem_fftw_planner)
  CALL fftw_destroy_plan(plan)
  !$OMP END CRITICAL (easifem_fftw_planner)

  factor = REAL(GetScaleFactor(ntot, .TRUE., scale), C_DOUBLE)
  ans(1:ntot) = REAL(wout * factor, KIND=DFP)
  DEALLOCATE (win, wout)

#else
  CALL NoFFTW("RealBackward()")
#endif
END SUBROUTINE RealBackward

!----------------------------------------------------------------------------
!                                                                  CheckPlan
!----------------------------------------------------------------------------

! Stops if FFTW could not create a plan.

SUBROUTINE CheckPlan(plan, routine)
  TYPE(C_PTR), INTENT(IN) :: plan
  !! plan returned by FFTW
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the caller

  IF (.NOT. C_ASSOCIATED(plan)) THEN
    CALL ErrorMsg(msg="FFTW could not create a plan", routine=routine, &
                  file=__FILE__, line=__LINE__, unitno=stderr)
    ERROR STOP
  END IF
END SUBROUTINE CheckPlan

!----------------------------------------------------------------------------
!                                                                     NoFFTW
!----------------------------------------------------------------------------

! Stops because easifemBase is built without FFTW.

SUBROUTINE NoFFTW(routine)
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the caller

  CALL ErrorMsg(msg="easifemBase is built without FFTW (USE_FFTW)", &
                routine=routine, file=__FILE__, line=__LINE__, &
                unitno=stderr)
  ERROR STOP
END SUBROUTINE NoFFTW

!----------------------------------------------------------------------------
!                                                             CheckHalfShape
!----------------------------------------------------------------------------

! Stops in a debug build if a half spectrum has the wrong shape.
! `realShape` is the shape of the real data, `halfShape` the shape of
! its half spectrum.

SUBROUTINE CheckHalfShape(realShape, halfShape, routine)
  INTEGER(I4B), INTENT(IN) :: realShape(:)
  !! shape of the real data
  INTEGER(I4B), INTENT(IN) :: halfShape(:)
  !! shape of the half spectrum
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the caller

#ifdef DEBUG_VER
  LOGICAL(LGT) :: isok

  isok = SIZE(realShape) .EQ. SIZE(halfShape)
  IF (isok) isok = halfShape(1) .EQ. realShape(1) / 2 + 1
  IF (isok) isok = ALL(halfShape(2:) .EQ. realShape(2:))

  IF (.NOT. isok) THEN
    CALL ErrorMsg(msg="the half spectrum must have n/2 + 1 rows, "// &
                  "where n is the number of rows of the real data", &
                  routine=routine, file=__FILE__, line=__LINE__, &
                  unitno=stderr)
    ERROR STOP
  END IF
#endif
END SUBROUTINE CheckHalfShape

!----------------------------------------------------------------------------
!                                                                  CheckFits
!----------------------------------------------------------------------------

! Stops in a debug build if `ans` is too small for the result.

SUBROUTINE CheckFits(isok, routine)
  LOGICAL(LGT), INTENT(IN) :: isok
  !! true if `ans` is large enough
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the caller

#ifdef DEBUG_VER
  IF (.NOT. isok) THEN
    CALL ErrorMsg(msg="ans is smaller than the result", routine=routine, &
                  file=__FILE__, line=__LINE__, unitno=stderr)
    ERROR STOP
  END IF
#endif
END SUBROUTINE CheckFits

END SUBMODULE RealMethods
