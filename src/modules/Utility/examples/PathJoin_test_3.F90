!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: PathJoin removes the trailing blanks of each String

PROGRAM main
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE StringUtility, ONLY: PathJoin
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(String) :: paths(3)
CHARACTER(:), ALLOCATABLE :: ans
CHARACTER(LEN=4) :: part

! Test 1: a padded part gives no blanks in the path
part = "a"
paths(1) = part
paths(2) = "b"
paths(3) = part
ans = PathJoin(paths)
CALL OK(ans .EQ. "a/b/a", "padded parts")
CALL OK(LEN(ans) .EQ. 5_I4B, "no trailing blanks")

! Test 2: a blank part is skipped
part = ""
paths(2) = part
CALL OK(PathJoin(paths) .EQ. "a/a", "blank part")

! Test 3: the same result as PathJoin(path1, path2)
part = "a"
paths(2) = "b"
CALL OK(PathJoin(paths(1:2)) .EQ. PathJoin(part, "b"), &
        "same as the two argument form")

END PROGRAM main
