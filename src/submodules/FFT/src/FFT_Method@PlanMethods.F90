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
! summary: Reusable plans of type FFTPlan_

SUBMODULE(FFT_Method) PlanMethods
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE Display_Method, ONLY: Display0 => Display
USE Display_Method, ONLY: ToString
USE ErrorHandling, ONLY: ErrorMsg
#ifdef USE_FFTW
USE FFTW3, ONLY: FFTW_BACKWARD
USE FFTW3, ONLY: FFTW_ESTIMATE
USE FFTW3, ONLY: FFTW_FORWARD
USE FFTW3, ONLY: FFTW_MEASURE
USE FFTW3, ONLY: FFTW_PATIENT
USE FFTW3, ONLY: fftw_destroy_plan
USE FFTW3, ONLY: fftw_execute_dft
USE FFTW3, ONLY: fftw_execute_dft_c2r
USE FFTW3, ONLY: fftw_execute_dft_r2c
USE FFTW3, ONLY: fftw_plan_dft
USE FFTW3, ONLY: fftw_plan_dft_c2r
USE FFTW3, ONLY: fftw_plan_dft_r2c
#endif
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_ASSOCIATED
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_DOUBLE
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_PTR
USE GlobalData, ONLY: stderr
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef USE_FFTW
INTEGER(I4B) :: rank, ntot, nhalf
INTEGER(C_INT) :: nrev(3), flags

CALL obj_Deallocate(obj)

rank = SIZE(dims)

#ifdef DEBUG_VER
IF (rank .LT. 1 .OR. rank .GT. 3) THEN
  CALL StopWith("the size of dims must be 1, 2 or 3", "obj_Initiate()")
END IF
IF (ANY(dims .LT. 1)) THEN
  CALL StopWith("each entry of dims must be positive", "obj_Initiate()")
END IF
IF (transform .NE. fftOpt%fft .AND. transform .NE. fftOpt%ifft .AND. &
    transform .NE. fftOpt%rfft .AND. transform .NE. fftOpt%irfft) THEN
  CALL StopWith("transform must be TypeFFTOpt%fft, %ifft, %rfft "// &
                "or %irfft", "obj_Initiate()")
END IF
#endif

obj%rank = rank
obj%dims = 0
obj%dims(1:rank) = dims
obj%transform = transform
obj%scale = fftOpt%backward
IF (PRESENT(scale)) obj%scale = scale
obj%planner = fftOpt%estimate
IF (PRESENT(planner)) obj%planner = planner

#ifdef DEBUG_VER
IF (obj%planner .NE. fftOpt%estimate .AND. &
    obj%planner .NE. fftOpt%measure .AND. &
    obj%planner .NE. fftOpt%patient) THEN
  CALL StopWith("planner must be TypeFFTOpt%estimate, %measure "// &
                "or %patient", "obj_Initiate()")
END IF
#endif

IF (obj%planner .EQ. fftOpt%measure) THEN
  flags = FFTW_MEASURE
ELSE IF (obj%planner .EQ. fftOpt%patient) THEN
  flags = FFTW_PATIENT
ELSE
  flags = FFTW_ESTIMATE
END IF

ntot = PRODUCT(dims)
nhalf = (dims(1) / 2 + 1) * (ntot / dims(1))
nrev(1:rank) = INT(dims(rank:1:-1), C_INT)

! The planner is not thread safe. With measure or patient it also
! overwrites the work arrays, which belong to the plan.
!$OMP CRITICAL (easifem_fftw_planner)
IF (transform .EQ. fftOpt%rfft) THEN
  ALLOCATE (obj%rin(ntot), obj%cout(nhalf))
  obj%plan = fftw_plan_dft_r2c(INT(rank, C_INT), nrev, obj%rin, &
                               obj%cout, flags)
ELSE IF (transform .EQ. fftOpt%irfft) THEN
  ALLOCATE (obj%cin(nhalf), obj%rout(ntot))
  obj%plan = fftw_plan_dft_c2r(INT(rank, C_INT), nrev, obj%cin, &
                               obj%rout, flags)
ELSE IF (transform .EQ. fftOpt%ifft) THEN
  ALLOCATE (obj%cin(ntot), obj%cout(ntot))
  obj%plan = fftw_plan_dft(INT(rank, C_INT), nrev, obj%cin, obj%cout, &
                           FFTW_BACKWARD, flags)
ELSE
  ALLOCATE (obj%cin(ntot), obj%cout(ntot))
  obj%plan = fftw_plan_dft(INT(rank, C_INT), nrev, obj%cin, obj%cout, &
                           FFTW_FORWARD, flags)
END IF
!$OMP END CRITICAL (easifem_fftw_planner)

IF (.NOT. C_ASSOCIATED(obj%plan)) THEN
  CALL StopWith("FFTW could not create a plan", "obj_Initiate()")
END IF

#else
CALL StopWith("easifemBase is built without FFTW (USE_FFTW)", &
              "obj_Initiate()")
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute_1
INTEGER(I4B) :: n(3)

n = OutDims(obj)
tsize = n(1)

#ifdef DEBUG_VER
CALL CheckFits(SIZE(ans) .GE. tsize, "obj_Execute_1()")
#endif

CALL ExecuteC2C(obj, SHAPE(x, KIND=I4B), [tsize], x, ans(1:tsize))
END PROCEDURE obj_Execute_1

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute_2
INTEGER(I4B) :: n(3)

n = OutDims(obj)
nrow = n(1)
ncol = n(2)

#ifdef DEBUG_VER
CALL CheckFits(SIZE(ans, 1) .GE. nrow .AND. &
               SIZE(ans, 2) .GE. ncol, &
               "obj_Execute_2()")
#endif

CALL ExecuteC2C(obj, SHAPE(x, KIND=I4B), [nrow, ncol], x, ans(1:nrow, 1:ncol))
END PROCEDURE obj_Execute_2

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute_3
INTEGER(I4B) :: n(3)

n = OutDims(obj)
dim1 = n(1)
dim2 = n(2)
dim3 = n(3)

#ifdef DEBUG_VER
CALL CheckFits(SIZE(ans, 1) .GE. dim1 .AND. &
               SIZE(ans, 2) .GE. dim2 .AND. &
               SIZE(ans, 3) .GE. dim3, &
               "obj_Execute_3()")
#endif

CALL ExecuteC2C(obj, SHAPE(x, KIND=I4B), [dim1, dim2, dim3], x, &
                ans(1:dim1, 1:dim2, 1:dim3))
END PROCEDURE obj_Execute_3

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute_4
INTEGER(I4B) :: n(3)

n = OutDims(obj)
tsize = n(1)

#ifdef DEBUG_VER
CALL CheckFits(SIZE(ans) .GE. tsize, "obj_Execute_4()")
#endif

CALL ExecuteR2C(obj, SHAPE(x, KIND=I4B), [tsize], x, ans(1:tsize))
END PROCEDURE obj_Execute_4

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute_5
INTEGER(I4B) :: n(3)

n = OutDims(obj)
nrow = n(1)
ncol = n(2)

#ifdef DEBUG_VER
CALL CheckFits(SIZE(ans, 1) .GE. nrow .AND. &
               SIZE(ans, 2) .GE. ncol, &
               "obj_Execute_5()")
#endif

CALL ExecuteR2C(obj, SHAPE(x, KIND=I4B), [nrow, ncol], x, ans(1:nrow, 1:ncol))
END PROCEDURE obj_Execute_5

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute_6
INTEGER(I4B) :: n(3)

n = OutDims(obj)
dim1 = n(1)
dim2 = n(2)
dim3 = n(3)

#ifdef DEBUG_VER
CALL CheckFits(SIZE(ans, 1) .GE. dim1 .AND. &
               SIZE(ans, 2) .GE. dim2 .AND. &
               SIZE(ans, 3) .GE. dim3, &
               "obj_Execute_6()")
#endif

CALL ExecuteR2C(obj, SHAPE(x, KIND=I4B), [dim1, dim2, dim3], x, &
                ans(1:dim1, 1:dim2, 1:dim3))
END PROCEDURE obj_Execute_6

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute_7
INTEGER(I4B) :: n(3)

n = OutDims(obj)
tsize = n(1)

#ifdef DEBUG_VER
CALL CheckFits(SIZE(ans) .GE. tsize, "obj_Execute_7()")
#endif

CALL ExecuteC2R(obj, SHAPE(x, KIND=I4B), [tsize], x, ans(1:tsize))
END PROCEDURE obj_Execute_7

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute_8
INTEGER(I4B) :: n(3)

n = OutDims(obj)
nrow = n(1)
ncol = n(2)

#ifdef DEBUG_VER
CALL CheckFits(SIZE(ans, 1) .GE. nrow .AND. &
               SIZE(ans, 2) .GE. ncol, &
               "obj_Execute_8()")
#endif

CALL ExecuteC2R(obj, SHAPE(x, KIND=I4B), [nrow, ncol], x, ans(1:nrow, 1:ncol))
END PROCEDURE obj_Execute_8

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute_9
INTEGER(I4B) :: n(3)

n = OutDims(obj)
dim1 = n(1)
dim2 = n(2)
dim3 = n(3)

#ifdef DEBUG_VER
CALL CheckFits(SIZE(ans, 1) .GE. dim1 .AND. &
               SIZE(ans, 2) .GE. dim2 .AND. &
               SIZE(ans, 3) .GE. dim3, &
               "obj_Execute_9()")
#endif

CALL ExecuteC2R(obj, SHAPE(x, KIND=I4B), [dim1, dim2, dim3], x, &
                ans(1:dim1, 1:dim2, 1:dim3))
END PROCEDURE obj_Execute_9

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute1
INTEGER(I4B) :: tsize

CALL Reallocate(ans, OutDims(obj))
CALL obj_Execute_1(obj, x, ans, tsize)
END PROCEDURE obj_Execute1

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute2
INTEGER(I4B) :: nrow, ncol

CALL Reallocate(ans, OutDims(obj))
CALL obj_Execute_2(obj, x, ans, nrow, ncol)
END PROCEDURE obj_Execute2

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute3
INTEGER(I4B) :: dim1, dim2, dim3

CALL Reallocate(ans, OutDims(obj))
CALL obj_Execute_3(obj, x, ans, dim1, dim2, dim3)
END PROCEDURE obj_Execute3

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute4
INTEGER(I4B) :: tsize

CALL Reallocate(ans, OutDims(obj))
CALL obj_Execute_4(obj, x, ans, tsize)
END PROCEDURE obj_Execute4

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute5
INTEGER(I4B) :: nrow, ncol

CALL Reallocate(ans, OutDims(obj))
CALL obj_Execute_5(obj, x, ans, nrow, ncol)
END PROCEDURE obj_Execute5

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute6
INTEGER(I4B) :: dim1, dim2, dim3

CALL Reallocate(ans, OutDims(obj))
CALL obj_Execute_6(obj, x, ans, dim1, dim2, dim3)
END PROCEDURE obj_Execute6

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute7
INTEGER(I4B) :: tsize

CALL Reallocate(ans, OutDims(obj))
CALL obj_Execute_7(obj, x, ans, tsize)
END PROCEDURE obj_Execute7

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute8
INTEGER(I4B) :: nrow, ncol

CALL Reallocate(ans, OutDims(obj))
CALL obj_Execute_8(obj, x, ans, nrow, ncol)
END PROCEDURE obj_Execute8

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Execute9
INTEGER(I4B) :: dim1, dim2, dim3

CALL Reallocate(ans, OutDims(obj))
CALL obj_Execute_9(obj, x, ans, dim1, dim2, dim3)
END PROCEDURE obj_Execute9

!----------------------------------------------------------------------------
!                                                                DEALLOCATE
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef USE_FFTW
IF (C_ASSOCIATED(obj%plan)) THEN
  !$OMP CRITICAL (easifem_fftw_planner)
  CALL fftw_destroy_plan(obj%plan)
  !$OMP END CRITICAL (easifem_fftw_planner)
END IF
#endif

obj%plan = C_NULL_PTR
obj%rank = 0
obj%dims = 0
obj%transform = 0
obj%scale = fftOpt%backward
obj%planner = fftOpt%estimate
IF (ALLOCATED(obj%cin)) DEALLOCATE (obj%cin)
IF (ALLOCATED(obj%cout)) DEALLOCATE (obj%cout)
IF (ALLOCATED(obj%rin)) DEALLOCATE (obj%rin)
IF (ALLOCATED(obj%rout)) DEALLOCATE (obj%rout)
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                               IsInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInitiated
ans = C_ASSOCIATED(obj%plan)
END PROCEDURE obj_IsInitiated

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
INTEGER(I4B) :: i
CHARACTER(:), ALLOCATABLE :: dimStr

CALL Display0(msg, unitno=unitno)
CALL Display0(obj_IsInitiated(obj), "initiated: ", unitno=unitno)
IF (.NOT. obj_IsInitiated(obj)) RETURN

dimStr = ToString(obj%dims(1))
DO i = 2, obj%rank
  dimStr = dimStr//" x "//ToString(obj%dims(i))
END DO

CALL Display0(CodeName(obj%transform), "transform: ", unitno=unitno)
CALL Display0(obj%rank, "rank: ", unitno=unitno)
CALL Display0(dimStr, "shape: ", unitno=unitno)
CALL Display0(CodeName(obj%scale, isScale=.TRUE.), "scale: ", &
              unitno=unitno)
CALL Display0(CodeName(obj%planner), "planner: ", unitno=unitno)
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                                ExecuteC2C
!----------------------------------------------------------------------------

! Runs a plan of fft or ifft. `xShape` and `ansShape` are the shapes of
! the arrays of the caller. The work arrays are filled with `(:)`, so
! they are never reallocated: FFTW keeps their addresses in the plan.

SUBROUTINE ExecuteC2C(obj, xShape, ansShape, x, ans)
  TYPE(FFTPlan_), INTENT(INOUT) :: obj
  !! plan of `fft` or `ifft`
  INTEGER(I4B), INTENT(IN) :: xShape(:)
  !! shape of `x`
  INTEGER(I4B), INTENT(IN) :: ansShape(:)
  !! shape of `ans`
  COMPLEX(DFPC), INTENT(IN) :: x(PRODUCT(xShape))
  !! data
  COMPLEX(DFPC), INTENT(INOUT) :: ans(PRODUCT(ansShape))
  !! result

#ifdef USE_FFTW
  REAL(C_DOUBLE) :: factor
  LOGICAL(LGT) :: isInverse

#ifdef DEBUG_VER
  CALL CheckUse(obj, xShape, ansShape, "ExecuteC2C()")
#endif

  isInverse = obj%transform .EQ. fftOpt%ifft
  obj%cin(:) = x
  CALL fftw_execute_dft(obj%plan, obj%cin, obj%cout)
  factor = REAL(GetScaleFactor(SIZE(x), isInverse, obj%scale), C_DOUBLE)
  ans = CMPLX(obj%cout * factor, KIND=DFPC)
#else
  CALL StopWith("easifemBase is built without FFTW (USE_FFTW)", &
                "ExecuteC2C()")
#endif
END SUBROUTINE ExecuteC2C

!----------------------------------------------------------------------------
!                                                                ExecuteR2C
!----------------------------------------------------------------------------

! Runs a plan of rfft.

SUBROUTINE ExecuteR2C(obj, xShape, ansShape, x, ans)
  TYPE(FFTPlan_), INTENT(INOUT) :: obj
  !! plan of `rfft`
  INTEGER(I4B), INTENT(IN) :: xShape(:)
  !! shape of `x`
  INTEGER(I4B), INTENT(IN) :: ansShape(:)
  !! shape of `ans`
  REAL(DFP), INTENT(IN) :: x(PRODUCT(xShape))
  !! real data
  COMPLEX(DFPC), INTENT(INOUT) :: ans(PRODUCT(ansShape))
  !! half spectrum

#ifdef USE_FFTW
  REAL(C_DOUBLE) :: factor

#ifdef DEBUG_VER
  CALL CheckUse(obj, xShape, ansShape, "ExecuteR2C()")
#endif

  obj%rin(:) = x
  CALL fftw_execute_dft_r2c(obj%plan, obj%rin, obj%cout)
  factor = REAL(GetScaleFactor(SIZE(x), .FALSE., obj%scale), C_DOUBLE)
  ans = CMPLX(obj%cout * factor, KIND=DFPC)
#else
  CALL StopWith("easifemBase is built without FFTW (USE_FFTW)", &
                "ExecuteR2C()")
#endif
END SUBROUTINE ExecuteR2C

!----------------------------------------------------------------------------
!                                                                ExecuteC2R
!----------------------------------------------------------------------------

! Runs a plan of irfft. FFTW overwrites the input of this transform,
! but the input is the work array of the plan.

SUBROUTINE ExecuteC2R(obj, xShape, ansShape, x, ans)
  TYPE(FFTPlan_), INTENT(INOUT) :: obj
  !! plan of `irfft`
  INTEGER(I4B), INTENT(IN) :: xShape(:)
  !! shape of `x`
  INTEGER(I4B), INTENT(IN) :: ansShape(:)
  !! shape of `ans`
  COMPLEX(DFPC), INTENT(IN) :: x(PRODUCT(xShape))
  !! half spectrum
  REAL(DFP), INTENT(INOUT) :: ans(PRODUCT(ansShape))
  !! real result

#ifdef USE_FFTW
  REAL(C_DOUBLE) :: factor

#ifdef DEBUG_VER
  CALL CheckUse(obj, xShape, ansShape, "ExecuteC2R()")
#endif

  obj%cin(:) = x
  CALL fftw_execute_dft_c2r(obj%plan, obj%cin, obj%rout)
  factor = REAL(GetScaleFactor(SIZE(ans), .TRUE., obj%scale), C_DOUBLE)
  ans = REAL(obj%rout * factor, KIND=DFP)
#else
  CALL StopWith("easifemBase is built without FFTW (USE_FFTW)", &
                "ExecuteC2R()")
#endif
END SUBROUTINE ExecuteC2R

!----------------------------------------------------------------------------
!                                                                  CheckUse
!----------------------------------------------------------------------------

! Stops if the plan is empty, or if the arrays do not fit the plan.
! Only debug builds call it.

SUBROUTINE CheckUse(obj, xShape, ansShape, routine)
  TYPE(FFTPlan_), INTENT(IN) :: obj
  !! plan to run
  INTEGER(I4B), INTENT(IN) :: xShape(:)
  !! shape of the input of the caller
  INTEGER(I4B), INTENT(IN) :: ansShape(:)
  !! shape of the output of the caller
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the caller

  INTEGER(I4B) :: halfDims(3)
  LOGICAL(LGT) :: isok

  IF (.NOT. C_ASSOCIATED(obj%plan)) THEN
    CALL StopWith("the plan is not initiated", routine)
  END IF

  isok = SIZE(xShape) .EQ. obj%rank .AND. SIZE(ansShape) .EQ. obj%rank
  IF (.NOT. isok) THEN
    CALL StopWith("the rank of the arrays differs from the plan", routine)
  END IF

  halfDims = obj%dims
  halfDims(1) = obj%dims(1) / 2 + 1

  SELECT CASE (routine)
  CASE ("ExecuteR2C()")
    isok = obj%transform .EQ. fftOpt%rfft
    IF (isok) isok = ALL(xShape .EQ. obj%dims(1:obj%rank)) .AND. &
                     ALL(ansShape .EQ. halfDims(1:obj%rank))
  CASE ("ExecuteC2R()")
    isok = obj%transform .EQ. fftOpt%irfft
    IF (isok) isok = ALL(xShape .EQ. halfDims(1:obj%rank)) .AND. &
                     ALL(ansShape .EQ. obj%dims(1:obj%rank))
  CASE DEFAULT
    isok = obj%transform .EQ. fftOpt%fft .OR. &
           obj%transform .EQ. fftOpt%ifft
    IF (isok) isok = ALL(xShape .EQ. obj%dims(1:obj%rank)) .AND. &
                     ALL(ansShape .EQ. obj%dims(1:obj%rank))
  END SELECT

  IF (.NOT. isok) THEN
    CALL StopWith("the transform or the shapes of the arrays do not "// &
                  "fit the plan", routine)
  END IF
END SUBROUTINE CheckUse

!----------------------------------------------------------------------------
!                                                                   OutDims
!----------------------------------------------------------------------------

! Returns the extents of the result of the plan. They equal `dims`,
! but the first is `dims(1)/2 + 1` for a plan of rfft. An empty plan
! gives zeros. The entries after the rank are 0, so `Execute` passes the
! result to `Reallocate` as a shape vector for every rank.

PURE FUNCTION OutDims(obj) RESULT(ans)
  TYPE(FFTPlan_), INTENT(IN) :: obj
  !! plan
  INTEGER(I4B) :: ans(3)

  ans = obj%dims
  IF (obj%transform .EQ. fftOpt%rfft) ans(1) = obj%dims(1) / 2 + 1
END FUNCTION OutDims

!----------------------------------------------------------------------------
!                                                                 CheckFits
!----------------------------------------------------------------------------

! Stops if `ans` is smaller than the result. Only debug builds call it.

SUBROUTINE CheckFits(isok, routine)
  LOGICAL(LGT), INTENT(IN) :: isok
  !! true if `ans` can hold the result
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the caller

  IF (.NOT. isok) CALL StopWith("ans is smaller than the result", routine)
END SUBROUTINE CheckFits

!----------------------------------------------------------------------------
!                                                                  CodeName
!----------------------------------------------------------------------------

! Returns the name of a code of TypeFFTOpt, for Display.

FUNCTION CodeName(code, isScale) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: code
  !! a code of `TypeFFTOpt`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isScale
  !! true if `code` is a scaling; the codes of scalings overlap others
  CHARACTER(:), ALLOCATABLE :: ans

  LOGICAL(LGT) :: scaleCode

  scaleCode = .FALSE.
  IF (PRESENT(isScale)) scaleCode = isScale

  IF (scaleCode) THEN
    SELECT CASE (code)
    CASE (fftOpt%backward)
      ans = "backward"
    CASE (fftOpt%ortho)
      ans = "ortho"
    CASE (fftOpt%forward)
      ans = "forward"
    CASE DEFAULT
      ans = "unknown"
    END SELECT
    RETURN
  END IF

  SELECT CASE (code)
  CASE (fftOpt%fft)
    ans = "fft"
  CASE (fftOpt%ifft)
    ans = "ifft"
  CASE (fftOpt%rfft)
    ans = "rfft"
  CASE (fftOpt%irfft)
    ans = "irfft"
  CASE (fftOpt%estimate)
    ans = "estimate"
  CASE (fftOpt%measure)
    ans = "measure"
  CASE (fftOpt%patient)
    ans = "patient"
  CASE DEFAULT
    ans = "unknown"
  END SELECT
END FUNCTION CodeName

!----------------------------------------------------------------------------
!                                                                  StopWith
!----------------------------------------------------------------------------

! Prints an error message and stops.

SUBROUTINE StopWith(msg, routine)
  CHARACTER(*), INTENT(IN) :: msg
  !! error message
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the caller

  CALL ErrorMsg(msg=msg, routine=routine, file=__FILE__, line=__LINE__, &
                unitno=stderr)
  ERROR STOP
END SUBROUTINE StopWith

END SUBMODULE PlanMethods
