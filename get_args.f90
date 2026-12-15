MODULE get_args

  USE ISO_FORTRAN_ENV
  USE command_line !> This module is written by H Ratcliffe

  IMPLICIT NONE

  CONTAINS

  !> @brief Reads intial values for position and velocity, and checks their validity
  !> @param x0 Initial value for position in x-direction
  !> @param y0 Initial value for position in y-direction
  !> @param v_x0 Initial value for velocity in x-direction
  !> @param v_y0 Initial value for velocity in y-direction
  SUBROUTINE get_initial_pos(x0, y0, v_x0, v_y0) !> This function is based upon B Jordan work for Assignment 3
    REAL(KIND=REAL64), INTENT(OUT) :: x0, y0, v_x0, v_y0
    LOGICAL :: success, exists

    CALL parse_args

    success = get_arg("x0", x0, exists = exists)
    IF(success) THEN
      PRINT "(A, I0, A)", "Got arg x0 of ", x0, " as a REAL"
      IF((x0 < -1) .OR. (x0 > 1)) THEN
        STOP "Invalid x0, require x0 in [-1,1]"
      END IF
    ELSE
      PRINT*, "Failed to get x0 as a REAL"
      IF(exists) THEN
        STOP "Value could not be parsed"
      ELSE
        STOP "Value was not found in input"
      END IF
    END IF

    success = get_arg("y0", y0, exists = exists)
    IF(success) THEN
      PRINT "(A, I0, A)", "Got arg y0 of ", y0, " as a REAL"
      IF((y0 < -1) .OR. (y0 > 1)) THEN
        STOP "Invalid y0, require y0 in [-1,1]"
      END IF
    ELSE
      PRINT*, "Failed to get y0 as a REAL"
      IF(exists) THEN
        STOP "Value could not be parsed"
      ELSE
        STOP "Value was not found in input"
      END IF
    END IF

    success = get_arg("v_x0", v_x0, exists = exists)
    IF(success) THEN
      PRINT "(A, I0, A)", "Got arg v_x0 of ", v_x0, " as a REAL"
    ELSE
      PRINT*, "Failed to get v_x0 as a REAL"
      IF(exists) THEN
        STOP "Value could not be parsed"
      ELSE
        STOP "Value was not found in input"
      END IF
    END IF

    success = get_arg("v_y0", v_y0, exists = exists)
    IF(success) THEN
      PRINT "(A, I0, A)", "Got arg v_y0 of ", v_y0, " as a REAL"
    ELSE
      PRINT*, "Failed to get v_y0 as a REAL"
      IF(exists) THEN
        STOP "Value could not be parsed"
      ELSE
        STOP "Value was not found in input"
      END IF
    END IF
  END SUBROUTINE get_initial_pos
END MODULE get_args