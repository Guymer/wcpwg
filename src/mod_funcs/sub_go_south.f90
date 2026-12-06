PURE SUBROUTINE sub_go_south(ixOld, iyOld, ixNew, iyNew)
    USE, INTRINSIC :: ISO_FORTRAN_ENV

    IMPLICIT NONE

    ! Declare inputs ...
    INTEGER(kind = INT64), INTENT(IN)                                           :: ixOld
    INTEGER(kind = INT64), INTENT(IN)                                           :: iyOld
    INTEGER(kind = INT64), INTENT(OUT)                                          :: ixNew
    INTEGER(kind = INT64), INTENT(OUT)                                          :: iyNew

    ! Move ...
    ixNew = ixOld
    iyNew = iyOld + 1_INT64
END SUBROUTINE sub_go_south
