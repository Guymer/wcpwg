PURE SUBROUTINE sub_going_south(nx, ny, ixOld, iyOld, elev, z, ixNew, iyNew)
    USE, INTRINSIC :: ISO_FORTRAN_ENV

    IMPLICIT NONE

    ! Declare inputs ...
    INTEGER(kind = INT64), INTENT(IN)                                           :: nx
    INTEGER(kind = INT64), INTENT(IN)                                           :: ny
    INTEGER(kind = INT64), INTENT(IN)                                           :: ixOld
    INTEGER(kind = INT64), INTENT(IN)                                           :: iyOld
    REAL(kind = REAL32), DIMENSION(0:nx + 1, 0:ny + 1), INTENT(IN)              :: elev
    REAL(kind = REAL32), INTENT(IN)                                             :: z
    INTEGER(kind = INT64), INTENT(OUT)                                          :: ixNew
    INTEGER(kind = INT64), INTENT(OUT)                                          :: iyNew

    ! Check if we can go East ...
    IF(elev(ixOld - 1_INT64, iyOld) >= z .AND. elev(ixOld, iyOld) >= z)THEN
        CALL sub_go_east(ixOld, iyOld, ixNew, iyNew)
        RETURN
    END IF

    ! Check if we can go South ...
    IF(elev(ixOld - 1_INT64, iyOld) >= z)THEN
        CALL sub_go_south(ixOld, iyOld, ixNew, iyNew)
        RETURN
    END IF

    ! Assume that we can go West ...
    CALL sub_go_west(ixOld, iyOld, ixNew, iyNew)
END SUBROUTINE sub_going_south
