!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Memchr for found and missing characters

PROGRAM main
USE CInterface, ONLY: C_Memchr
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: buf(5)
TYPE(C_PTR) :: ans

buf = ["a", "b", "c", "b", "d"]

! Test 1: pointer to the first match
ans = C_Memchr(C_LOC(buf), INT(ICHAR("b"), C_INT), 5_C_SIZE_T)
CALL OK(C_ASSOCIATED(ans, C_LOC(buf(2))), "C_Memchr: first b")

! Test 2: a missing character gives a null pointer
ans = C_Memchr(C_LOC(buf), INT(ICHAR("z"), C_INT), 5_C_SIZE_T)
CALL OK(.NOT. C_ASSOCIATED(ans), "C_Memchr: z is not found")

! Test 3: only n bytes are searched
ans = C_Memchr(C_LOC(buf), INT(ICHAR("d"), C_INT), 4_C_SIZE_T)
CALL OK(.NOT. C_ASSOCIATED(ans), "C_Memchr: d is after n bytes")

END PROGRAM main
