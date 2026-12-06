MODULE mod_funcs
    IMPLICIT NONE

    PRIVATE

    PUBLIC incrementMask,                                                       &
        sub_go_east,                                                            &
        sub_go_north,                                                           &
        sub_go_south,                                                           &
        sub_go_west,                                                            &
        sub_going_east,                                                         &
        sub_going_north,                                                        &
        sub_going_south,                                                        &
        sub_going_west

    CONTAINS

    ! Include subroutines ...
    INCLUDE "mod_funcs/sub_go_east.f90"
    INCLUDE "mod_funcs/sub_go_north.f90"
    INCLUDE "mod_funcs/sub_go_south.f90"
    INCLUDE "mod_funcs/sub_go_west.f90"
    INCLUDE "mod_funcs/sub_going_east.f90"
    INCLUDE "mod_funcs/sub_going_north.f90"
    INCLUDE "mod_funcs/sub_going_south.f90"
    INCLUDE "mod_funcs/sub_going_west.f90"

    PURE SUBROUTINE incrementMask(nx, ny, elev, mask, ixlo, ixhi, iylo, iyhi)
        ! Import standard modules ...
        USE, INTRINSIC :: ISO_FORTRAN_ENV

        IMPLICIT NONE

        ! Declare inputs/outputs ...
        INTEGER(kind = INT64), INTENT(IN)                                       :: nx
        INTEGER(kind = INT64), INTENT(IN)                                       :: ny
        INTEGER(kind = INT16), DIMENSION(nx, ny), INTENT(INOUT)                 :: elev
        LOGICAL(kind = INT8), DIMENSION(nx, ny), INTENT(INOUT)                  :: mask
        INTEGER(kind = INT64), INTENT(IN)                                       :: ixlo
        INTEGER(kind = INT64), INTENT(IN)                                       :: ixhi
        INTEGER(kind = INT64), INTENT(IN)                                       :: iylo
        INTEGER(kind = INT64), INTENT(IN)                                       :: iyhi

        ! Declare variables ...
        INTEGER(kind = INT64)                                                   :: ix
        INTEGER(kind = INT64)                                                   :: ix1
        INTEGER(kind = INT64)                                                   :: ix2
        INTEGER(kind = INT64)                                                   :: iy
        INTEGER(kind = INT64)                                                   :: iy1
        INTEGER(kind = INT64)                                                   :: iy2

        ! Loop over x-axis ...
        DO ix = ixlo, ixhi
            ! Find the limits of the border around this pixel ...
            ix1 = MAX(ix - 1_INT64, ixlo)
            ix2 = MIN(ix + 1_INT64, ixhi)

            ! Loop over y-axis ...
            DO iy = iylo, iyhi
                ! Find the limits of the border around this pixel ...
                iy1 = MAX(iy - 1_INT64, iylo)
                iy2 = MIN(iy + 1_INT64, iyhi)

                ! Check that this pixel has not already been allowed ...
                IF(.NOT. mask(ix, iy))THEN
                    ! Check that this pixel is <= 2,500m ASL ...
                    IF(elev(ix, iy) <= 2500_INT16)THEN
                        ! Check that this pixel is accessible ...
                        IF(ANY(mask(ix1:ix2, iy1:iy2)))THEN
                            ! Allow pregnant women to go here ...
                            mask(ix, iy) = .TRUE._INT8
                        END IF
                    END IF
                END IF
            END DO
        END DO
    END SUBROUTINE incrementMask
END MODULE mod_funcs
