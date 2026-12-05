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

!> [[ErrorHandling]] module contains error handling routines.

MODULE ErrorHandling
USE GlobalData, ONLY: I4B, OPT_ALLOC, OPT_DEALLOC, OPT_OPEN,  &
  & OPT_READ, OPT_WRITE, OPT_CLOSE
USE Display_Method, ONLY: Display, DashLine
IMPLICIT NONE
PRIVATE

PUBLIC :: Errormsg, Warningmsg, fileError, AllocationErr

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Errormsg
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Prints an error message with its source location
!
! Prints the file name, the line number and the routine name.
! Then it prints `msg` between two dashed lines.
! The first two lines read `ERROR :: In file :: <file>` and
! `at line number :: <line>`.
!
! It only prints. It does not stop the program.
!
! Examples
!
! - [test 1](|base|ErrorHandling/examples/Errormsg_test_1.F90)
! - [test 2](|base|ErrorHandling/examples/Errormsg_test_2.F90)
!
! See also: [[Warningmsg]], [[fileError]], [[AllocationErr]]

SUBROUTINE Errormsg(msg, file, routine, line, unitno)
  CHARACTER(*), INTENT(IN) :: msg
  !! Error message
  CHARACTER(*), INTENT(IN) :: file
  !! Name of the source file where the error occurred
  CHARACTER(*), INTENT(IN) :: routine
  !! Name of the routine where the error occurred
  INTEGER(I4B), INTENT(IN) :: line
  !! Line number where the error occurred
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! Unit number to write to, default is `stdout`
  !!
  CALL PrintReport(label="ERROR", msg=msg, file=file, routine=routine, &
                   line=line, unitno=unitno)
END SUBROUTINE Errormsg

!----------------------------------------------------------------------------
!                                                                Warningmsg
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Prints a warning message with its source location
!
! Prints the file name, the line number and the routine name.
! Then it prints `msg` between two dashed lines.
! The first two lines read `WARNING :: In file :: <file>` and
! `at line number :: <line>`.
!
! Examples
!
! - [test 1](|base|ErrorHandling/examples/Warningmsg_test_1.F90)
! - [test 2](|base|ErrorHandling/examples/Warningmsg_test_2.F90)
!
! See also: [[Errormsg]]

SUBROUTINE Warningmsg(msg, file, routine, line, unitno)
  CHARACTER(*), INTENT(IN) :: msg
  !! Warning message
  CHARACTER(*), INTENT(IN) :: file
  !! Name of the source file that raises the warning
  CHARACTER(*), INTENT(IN) :: routine
  !! Name of the routine that raises the warning
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! Unit number to write to, default is `stdout`
  INTEGER(I4B), INTENT(IN) :: line
  !! Line number that raises the warning
  !!
  CALL PrintReport(label="WARNING", msg=msg, file=file, routine=routine, &
                   line=line, unitno=unitno)
END SUBROUTINE Warningmsg

!----------------------------------------------------------------------------
!                                                               PrintReport
!----------------------------------------------------------------------------

!> Prints the report of [[Errormsg]] and [[Warningmsg]].
!
! The first line is `<label> :: In file :: <file>`. The next lines give
! the line number and the routine. Then `msg` comes between two dashed
! lines.

SUBROUTINE PrintReport(label, msg, file, routine, line, unitno)
  CHARACTER(*), INTENT(IN) :: label
  !! Kind of report, `ERROR` or `WARNING`
  CHARACTER(*), INTENT(IN) :: msg
  !! Message to print
  CHARACTER(*), INTENT(IN) :: file
  !! Name of the source file
  CHARACTER(*), INTENT(IN) :: routine
  !! Name of the routine
  INTEGER(I4B), INTENT(IN) :: line
  !! Line number
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! Unit number to write to, default is `stdout`
  CHARACTER(32) :: lineStr

  WRITE (lineStr, "(I0)") line
  CALL Display(label//" :: In file :: "//TRIM(file), unitno=unitno)
  CALL Display("at line number :: "//TRIM(lineStr), unitno=unitno)
  CALL Display("in routine named :: "//TRIM(routine)// &
               " with following message :: ", unitno=unitno)
  CALL Dashline(unitno=unitno)
  CALL Display(msg, unitno=unitno)
  CALL Dashline(unitno=unitno)
END SUBROUTINE PrintReport

!----------------------------------------------------------------------------
!                                                                 fileError
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Prints an error after a failed file operation
!
! Call it right after an `OPEN`, `READ`, `WRITE` or `CLOSE` statement
! that used `iostat=istat`.
!
! If `istat` is zero, it returns and prints nothing.
! Otherwise it prints an error message through [[Errormsg]].
! The message names the operation selected by `flg` and the file.
! Then it gives the value of `istat`, for example `(istat = 2)`.
! If `iomsg` is present and not blank, the message ends with it.
!
! If `flg` is not one of the four values, the message reports an
! invalid flag. It still names the file.
!
! Examples
!
! - [test 1](|base|ErrorHandling/examples/fileError_test_1.F90)
! - [test 2](|base|ErrorHandling/examples/fileError_test_2.F90)
! - [test 3](|base|ErrorHandling/examples/fileError_test_3.F90)
!
! See also: [[Errormsg]]

SUBROUTINE fileError(istat, filename, flg, file, routine, line, unitno, &
                     iomsg)
  INTEGER(I4B), INTENT(IN) :: istat
    !! Value of `iostat` returned by the file statement. Zero means success.
  CHARACTER(*), INTENT(IN) :: filename
    !! Name of the file that the statement used
  INTEGER(I4B), INTENT(IN) :: flg
    !! Operation that failed: `OPT_OPEN`, `OPT_READ`, `OPT_WRITE` or
    !! `OPT_CLOSE`
  CHARACTER(*), INTENT(IN) :: file, routine
    !! Name of the source file and of the routine that call `fileError`
  INTEGER(I4B), INTENT(IN) :: line
    !! Line number of the call
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! Unit number to write to, default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: iomsg
    !! Value of `iomsg` returned by the file statement
  !!
  ! Define internal variables
  CHARACTER(:), ALLOCATABLE :: Amsg
  !!
  ! Return if no error
  IF (istat == 0) THEN
    RETURN
  END IF
  !!
  Amsg = ""
  !!
  SELECT CASE (flg)
  CASE (OPT_OPEN)
    Amsg = 'Opening file: '//TRIM(filename)
  CASE (OPT_READ)
    Amsg = 'Reading from: '//TRIM(filename)
  CASE (OPT_WRITE)
    Amsg = 'Writing to file: '//TRIM(filename)
  CASE (OPT_CLOSE)
    Amsg = 'Closing file: '//TRIM(filename)
  CASE DEFAULT
    Amsg = 'Error:Invalid error flag [1-4], file: '//TRIM(filename)
  END SELECT
  !!
  Amsg = Amsg//StatusText(istat, iomsg)
  CALL Errormsg(msg=Amsg, unitno=unitno, file=file, line=line, &
    & routine=routine)
  !!
END SUBROUTINE fileError

!----------------------------------------------------------------------------
!                                                              AllocationErr
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Prints an error after a failed allocation or deallocation
!
! Call it right after an `ALLOCATE` or `DEALLOCATE` statement that used
! `stat=istat`.
!
! If `istat` is zero, it returns and prints nothing.
! Otherwise it prints an error message through [[Errormsg]].
! The message starts with "Allocating Memory" or "Deallocating Memory",
! chosen by `alloc`, followed by `amsg`.
! Then it gives the value of `istat`, for example `(istat = 2)`.
! If `errmsg` is present and not blank, the message ends with it.
!
! If `alloc` is neither `OPT_ALLOC` nor `OPT_DEALLOC`, the message
! says that the flag is unknown. It still contains `amsg`.
!
! Examples
!
! - [test 1](|base|ErrorHandling/examples/AllocationErr_test_1.F90)
! - [test 2](|base|ErrorHandling/examples/AllocationErr_test_2.F90)
! - [test 3](|base|ErrorHandling/examples/AllocationErr_test_3.F90)
! - [test 4](|base|ErrorHandling/examples/AllocationErr_test_4.F90)
!
! See also: [[Errormsg]]

SUBROUTINE AllocationErr(istat, amsg, alloc, file, routine, line, unitno, &
                         errmsg)
  INTEGER(I4B), INTENT(IN) :: istat
  !! Value of `stat` returned by `ALLOCATE` or `DEALLOCATE`.
  !! Zero means success.
  CHARACTER(*), INTENT(IN) :: amsg
  !! Text that names the array or the object
  INTEGER(I4B), INTENT(IN) :: alloc
  !! `OPT_ALLOC` after an `ALLOCATE`, `OPT_DEALLOC` after a `DEALLOCATE`
  CHARACTER(*), INTENT(IN) :: file, routine
  !! Name of the source file and of the routine that call `AllocationErr`
  INTEGER(I4B), INTENT(IN) :: line
  !! Line number of the call
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! Unit number to write to, default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: errmsg
  !! Value of `errmsg` returned by `ALLOCATE` or `DEALLOCATE`
  ! Define internal variables
  CHARACTER(:), ALLOCATABLE :: tmp
  !!
  IF (istat == 0) RETURN
  !!
  tmp = ""
  SELECT CASE (alloc)
  CASE (OPT_ALLOC)
    tmp = 'Allocating Memory: '//TRIM(amsg)
  CASE (OPT_DEALLOC)
    tmp = 'Deallocating Memory: '//TRIM(amsg)
  CASE DEFAULT
    tmp = 'Unknown alloc flag (not OPT_ALLOC or OPT_DEALLOC): '// &
          TRIM(amsg)
  END SELECT
  !!
  tmp = tmp//StatusText(istat, errmsg)
  CALL Errormsg(msg=tmp, unitno=unitno, file=file, line=line, &
    & routine=routine)
  !!
END SUBROUTINE AllocationErr

!----------------------------------------------------------------------------
!                                                                StatusText
!----------------------------------------------------------------------------

!> Returns ` (istat = <istat>)`, followed by `: <msg>` when `msg` is
! present and not blank.

FUNCTION StatusText(istat, msg) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: istat
  !! Status code returned by the failed statement
  CHARACTER(*), OPTIONAL, INTENT(IN) :: msg
  !! Message returned by the failed statement
  CHARACTER(:), ALLOCATABLE :: ans
  !! Text to append to the error message
  CHARACTER(32) :: istatStr

  WRITE (istatStr, "(I0)") istat
  ans = " (istat = "//TRIM(istatStr)//")"
  IF (PRESENT(msg)) THEN
    IF (LEN_TRIM(msg) .GT. 0) ans = ans//": "//TRIM(msg)
  END IF
END FUNCTION StatusText

END MODULE ErrorHandling
