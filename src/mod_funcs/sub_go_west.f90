PURE SUBROUTINE sub_go_west(ixOld, iyOld, ixNew, iyNew)
    USE, INTRINSIC :: ISO_FORTRAN_ENV

    IMPLICIT NONE

    ! Declare inputs ...
    INTEGER(kind = INT64), INTENT(IN)                                           :: ixOld
    INTEGER(kind = INT64), INTENT(IN)                                           :: iyOld
    INTEGER(kind = INT64), INTENT(OUT)                                          :: ixNew
    INTEGER(kind = INT64), INTENT(OUT)                                          :: iyNew

    ! Move ...
    ixNew = ixOld - 1_INT64
    iyNew = iyOld
END SUBROUTINE sub_go_west
