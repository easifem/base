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
! summary: Discrete cosine and sine transforms

SUBMODULE(FFT_Method) R2RMethods
USE ErrorHandling, ONLY: ErrorMsg
#ifdef USE_FFTW
USE FFTW3, ONLY: C_FFTW_R2R_KIND
USE FFTW3, ONLY: FFTW_ESTIMATE
USE FFTW3, ONLY: FFTW_REDFT00
USE FFTW3, ONLY: FFTW_REDFT01
USE FFTW3, ONLY: FFTW_REDFT10
USE FFTW3, ONLY: FFTW_REDFT11
USE FFTW3, ONLY: FFTW_RODFT00
USE FFTW3, ONLY: FFTW_RODFT01
USE FFTW3, ONLY: FFTW_RODFT10
USE FFTW3, ONLY: FFTW_RODFT11
USE FFTW3, ONLY: fftw_destroy_plan
USE FFTW3, ONLY: fftw_execute_r2r
USE FFTW3, ONLY: fftw_plan_r2r_1d
#endif
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_ASSOCIATED
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_DOUBLE
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_PTR
USE GlobalData, ONLY: stderr
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                       DCT
!----------------------------------------------------------------------------

MODULE PROCEDURE DCT1
CALL R2RTransform(n=SIZE(x), x=x, ans=ans, transType=dctType, &
                  isCosine=.TRUE., isInverse=.FALSE., routine="DCT1()")
END PROCEDURE DCT1

!----------------------------------------------------------------------------
!                                                                      DCT_
!----------------------------------------------------------------------------

MODULE PROCEDURE DCT_1
tsize = SIZE(x)
CALL CheckSize(SIZE(ans) .GE. tsize, "DCT_1()")
CALL R2RTransform(n=tsize, x=x, ans=ans(1:tsize), transType=dctType, &
                  isCosine=.TRUE., isInverse=.FALSE., routine="DCT_1()")
END PROCEDURE DCT_1

!----------------------------------------------------------------------------
!                                                                      IDCT
!----------------------------------------------------------------------------

MODULE PROCEDURE IDCT1
CALL R2RTransform(n=SIZE(x), x=x, ans=ans, transType=dctType, &
                  isCosine=.TRUE., isInverse=.TRUE., routine="IDCT1()")
END PROCEDURE IDCT1

!----------------------------------------------------------------------------
!                                                                     IDCT_
!----------------------------------------------------------------------------

MODULE PROCEDURE IDCT_1
tsize = SIZE(x)
CALL CheckSize(SIZE(ans) .GE. tsize, "IDCT_1()")
CALL R2RTransform(n=tsize, x=x, ans=ans(1:tsize), transType=dctType, &
                  isCosine=.TRUE., isInverse=.TRUE., routine="IDCT_1()")
END PROCEDURE IDCT_1

!----------------------------------------------------------------------------
!                                                                       DST
!----------------------------------------------------------------------------

MODULE PROCEDURE DST1
CALL R2RTransform(n=SIZE(x), x=x, ans=ans, transType=dstType, &
                  isCosine=.FALSE., isInverse=.FALSE., routine="DST1()")
END PROCEDURE DST1

!----------------------------------------------------------------------------
!                                                                      DST_
!----------------------------------------------------------------------------

MODULE PROCEDURE DST_1
tsize = SIZE(x)
CALL CheckSize(SIZE(ans) .GE. tsize, "DST_1()")
CALL R2RTransform(n=tsize, x=x, ans=ans(1:tsize), transType=dstType, &
                  isCosine=.FALSE., isInverse=.FALSE., routine="DST_1()")
END PROCEDURE DST_1

!----------------------------------------------------------------------------
!                                                                      IDST
!----------------------------------------------------------------------------

MODULE PROCEDURE IDST1
CALL R2RTransform(n=SIZE(x), x=x, ans=ans, transType=dstType, &
                  isCosine=.FALSE., isInverse=.TRUE., routine="IDST1()")
END PROCEDURE IDST1

!----------------------------------------------------------------------------
!                                                                     IDST_
!----------------------------------------------------------------------------

MODULE PROCEDURE IDST_1
tsize = SIZE(x)
CALL CheckSize(SIZE(ans) .GE. tsize, "IDST_1()")
CALL R2RTransform(n=tsize, x=x, ans=ans(1:tsize), transType=dstType, &
                  isCosine=.FALSE., isInverse=.TRUE., routine="IDST_1()")
END PROCEDURE IDST_1

!----------------------------------------------------------------------------
!                                                               R2RTransform
!----------------------------------------------------------------------------

! Computes a cosine or sine transform of type 1 to 4 with FFTW.
! The inverse of type 2 is type 3 and the other way round. Types 1 and
! 4 are their own inverses. An inverse is scaled by 1/N, where N is
! the length of the equivalent complex transform.

SUBROUTINE R2RTransform(n, x, ans, transType, isCosine, isInverse, routine)
  INTEGER(I4B), INTENT(IN) :: n
  !! number of entries
  REAL(DFP), INTENT(IN) :: x(n)
  !! data
  REAL(DFP), INTENT(INOUT) :: ans(n)
  !! result
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: transType
  !! type 1 to 4; default 2
  LOGICAL(LGT), INTENT(IN) :: isCosine
  !! true for a cosine transform, false for a sine transform
  LOGICAL(LGT), INTENT(IN) :: isInverse
  !! true for the inverse transform
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the caller, for error messages

#ifdef USE_FFTW
  REAL(C_DOUBLE), ALLOCATABLE :: win(:), wout(:)
  INTEGER(C_FFTW_R2R_KIND) :: fftwKind
  INTEGER(I4B) :: ttype, nlogical
  REAL(C_DOUBLE) :: factor, oneValue
  TYPE(C_PTR) :: plan

  IF (n .LE. 0) RETURN

  ttype = 2
  IF (PRESENT(transType)) ttype = transType

#ifdef DEBUG_VER
  IF (ttype .LT. 1 .OR. ttype .GT. 4) THEN
    CALL ErrorMsg(msg="the type of the transform must be 1 to 4", &
                  routine=routine, file=__FILE__, line=__LINE__, &
                  unitno=stderr)
    ERROR STOP
  END IF

  IF (isCosine .AND. ttype .EQ. 1 .AND. n .LT. 2) THEN
    CALL ErrorMsg(msg="the cosine transform of type 1 needs n >= 2", &
                  routine=routine, file=__FILE__, line=__LINE__, &
                  unitno=stderr)
    ERROR STOP
  END IF
#endif

  ! the inverse of type 2 is type 3, and the other way round
  IF (isInverse) THEN
    IF (ttype .EQ. 2) THEN
      ttype = 3
    ELSE IF (ttype .EQ. 3) THEN
      ttype = 2
    END IF
  END IF

  ! oneValue is the transform of the vector [1], used when n is 1
  nlogical = 2 * n
  IF (isCosine) THEN
    SELECT CASE (ttype)
    CASE (1)
      fftwKind = INT(FFTW_REDFT00, C_FFTW_R2R_KIND)
      nlogical = 2 * (n - 1)
      oneValue = 1.0_C_DOUBLE
    CASE (3)
      fftwKind = INT(FFTW_REDFT01, C_FFTW_R2R_KIND)
      oneValue = 1.0_C_DOUBLE
    CASE (4)
      fftwKind = INT(FFTW_REDFT11, C_FFTW_R2R_KIND)
      oneValue = SQRT(2.0_C_DOUBLE)
    CASE DEFAULT
      fftwKind = INT(FFTW_REDFT10, C_FFTW_R2R_KIND)
      oneValue = 2.0_C_DOUBLE
    END SELECT
  ELSE
    SELECT CASE (ttype)
    CASE (1)
      fftwKind = INT(FFTW_RODFT00, C_FFTW_R2R_KIND)
      nlogical = 2 * (n + 1)
      oneValue = 2.0_C_DOUBLE
    CASE (3)
      fftwKind = INT(FFTW_RODFT01, C_FFTW_R2R_KIND)
      oneValue = 1.0_C_DOUBLE
    CASE (4)
      fftwKind = INT(FFTW_RODFT11, C_FFTW_R2R_KIND)
      oneValue = SQRT(2.0_C_DOUBLE)
    CASE DEFAULT
      fftwKind = INT(FFTW_RODFT10, C_FFTW_R2R_KIND)
      oneValue = 2.0_C_DOUBLE
    END SELECT
  END IF

  factor = 1.0_C_DOUBLE
  IF (isInverse .AND. nlogical .GT. 0) THEN
    factor = 1.0_C_DOUBLE / REAL(nlogical, C_DOUBLE)
  END IF

  ! Some FFTW interfaces, such as the one of Intel MKL, reject n = 1.
  ! The transform of one entry is a multiple of that entry.
  IF (n .EQ. 1) THEN
    ans(1) = REAL(x(1) * oneValue * factor, KIND=DFP)
    RETURN
  END IF

  ALLOCATE (win(n), wout(n))

  !$OMP CRITICAL (easifem_fftw_planner)
  plan = fftw_plan_r2r_1d(INT(n, C_INT), win, wout, fftwKind, &
                          FFTW_ESTIMATE)
  !$OMP END CRITICAL (easifem_fftw_planner)

  IF (.NOT. C_ASSOCIATED(plan)) THEN
    CALL ErrorMsg(msg="FFTW could not create a plan", routine=routine, &
                  file=__FILE__, line=__LINE__, unitno=stderr)
    ERROR STOP
  END IF

  win = x
  CALL fftw_execute_r2r(plan, win, wout)

  !$OMP CRITICAL (easifem_fftw_planner)
  CALL fftw_destroy_plan(plan)
  !$OMP END CRITICAL (easifem_fftw_planner)

  ans = REAL(wout * factor, KIND=DFP)
  DEALLOCATE (win, wout)

#else
  CALL ErrorMsg(msg="easifemBase is built without FFTW (USE_FFTW)", &
                routine=routine, file=__FILE__, line=__LINE__, &
                unitno=stderr)
  ERROR STOP
#endif
END SUBROUTINE R2RTransform

!----------------------------------------------------------------------------
!                                                                  CheckSize
!----------------------------------------------------------------------------

! Stops in a debug build if `ans` is too small for the result.

SUBROUTINE CheckSize(isok, routine)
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
END SUBROUTINE CheckSize

END SUBMODULE R2RMethods
