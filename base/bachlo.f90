!=============================================!
!   Draw normally distributed random values   !
!=============================================!
! BASE $Id$
! Checked home of BACHLO (MOD08a). Its RANGEN dummy has the explicit interface
! UNIFORM_DRAW: one default REAL, set to the next uniform draw of the caller's
! stream. RANN_MOD's RANN, ESRANN_MOD's ESRANN and SVRANN_MOD's SVRANN are the
! only procedures passed to it; each keeps its own seed and draw sequence.
! base/bachlo.f90 keeps the legacy external function.
module BACHLO_MOD
  implicit none
  private
  public :: BACHLO, UNIFORM_DRAW

  abstract interface
    subroutine UNIFORM_DRAW(SEL)
      implicit none
      real, intent(out) :: SEL
    end subroutine UNIFORM_DRAW
  end interface

contains

  function  BACHLO( XBAR, STDEV, RANGEN )
    implicit none

    !  THIS FUNCTION RETURNS A RANDOM NUMBER DRAWN FROM THE
    !  NORMAL DISTRIBUTION DESCRIBED BY (XBAR,STDEV).  THIS FUNCTION
    !  UTILIZES THE COMPOSITE REJECTION TECHNIQUE DEVELOPED BY
    !  BATCHELOR AND DESCRIBED IN:

    !      TOCHER, K.D.  1963. THE ART OF SIMULATION. D. VAN NOSTRAND
    !                    COMPANY, INC. PRINCETON, NJ. 184 P. (PP 24/27).

    !  DEFINITION OF VARIABLES.

    !    BACHLO -- GENERATED NORMAL RANDOM VARIABLE.
    !    RANGEN -- SUBROUTINE THAT GENERATES UNIFORM RANDOM NUMBERS;
    !              ACTUAL NAME IS PASSED FROM CALLING ROUTINE.
    !      XBAR -- MEAN OF THE NORMAL DISTRIBUTION FROM WHICH BACHLO
    !              IS DRAWN.
    !     STDEV -- STANDARD DEVIATION OF THE NORMAL DISTRIBUTION FROM
    !              WHICH BACHLO IS DRAWN.

    !  DEFINITION OF INTERNAL VARIABLES.

    !         X -- COMPUTED ORDINAL OF THE STANDARDIZED NORMAL
    !              DISTRIBUTION FUNCTION.
    !         U -- UNIFORM RANDOM NUMBER DRAWN TO REPRESENT THE INTEGRAL
    !              OF THE STANDARDIZED NORMAL PDF EVALUATED FROM -X TO
    !              X.  IF U IS LESS THAN 2/3, X IS APPROXIMATED FROM A
    !              UNIFORM DISTRIBUTION.  OTHERWISE, X IS APPROXIMATED
    !              FROM A NEGATIVE EXPONENTIAL DISTRIBUTION.
    !         Z -- VALUE COMPUTED ASSUMING X IS EXPONENTIALLY
    !              DISTRIBUTED.
    !         Y -- EXPONENTIALLY DISTRIBUTED RANDOM VARIATE.  IF Y IS
    !              LESS THAN OR EQUAL TO Z, X IS REJECTED AND REDRAWN.
    !        R1 -- UNIFORM RANDOM NUMBER DRAWN TO GENERATE Y.
    !        R2 -- UNIFORM RANDOM NUMBER DRAWN TO ASSIGN A SIGN TO X.

    ! Variables
    real, intent(in) :: STDEV,XBAR
    real    :: BACHLO,U,R1,R2,Z,X,Y
    procedure(UNIFORM_DRAW) :: RANGEN

    10 continue

    !  IF THE STD DEV IS ZERO, RETURN THE MEAN.

    if (STDEV.le.0.) then
       BACHLO = XBAR
       return
    end if

    !  DRAW THREE UNIFORM RANDOM NUMBERS;  U, R1, AND R2.

    call RANGEN(U)
    call RANGEN(R1)
    call RANGEN(R2)

    !  DETERMINE METHOD OF APPROXIMATION.

    if (U.le.(2./3.)) go to 20

    !  CALCULATE X AND Z ASSUMING A NEGATIVE EXPONENTIAL DISTRIBUTION.

    Z = 3.0*U-2.0
    if (Z.lt. 0.001) goto 10
    X = 1.0-0.5*ALOG(Z)
    Z = 0.5*(X-2.0)**2
    go to 30

    !  CALCULATE X AND Z ASSUMING A UNIFORM DISTRIBUTION.

    20 X = 1.5*U
    Z = 0.5*X*X

    !  DRAW REJECTION PARAMETER FROM AN EXPONENTIAL DISTRIBUTION AND
    !  DETERMINE IF REJECTION IS NECESSARY.

    30 Y = -ALOG(R1)
    if (Y.le.Z) go to 10

    !      SELECT THE SIGN OF X

    if (R2 .ge. 0.5) X = -X

    !  SCALE STANDARDIZED NORMAL RANDOM VARIATE FOR INPUT MEAN AND
    !  STANDARD DEVIATION AND RETURN IT AS BACHLO.

    BACHLO = X * STDEV + XBAR
    return
  end function BACHLO

end module BACHLO_MOD
