!====================================!
!   Compute Behre taper parameters   !
!====================================!
! BASE $Id$
! Checked home of BEHPRM (MOD13c). Internal callers import it from this module,
! so the compiler checks its arguments; base/behprm.f90 keeps the legacy
! external procedure.
module BEHPRM_MOD
  implicit none
  private
  public :: BEHPRM

contains

  subroutine BEHPRM (VMAX,D,H,BARK,LCONE)
    use COEFFS_MOD, only: AHAT, BHAT
    implicit none

    !  SUBROUTINE TO COMPUTE THE TREE SPECIFIC PARAMETERS FOR THE
    !  BEHRE HYPERBOLA   (I.E. AHAT, BHAT, LCONE)

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: LCONE
    real    :: BARK,H,D,VMAX

    LCONE = .false.

    !  BHAT IS INITIALIZED WITH VALUE OF CYLINDRICAL FORM FACTOR.

    BHAT = VMAX / (.00545415*D*D*BARK*BARK*H)
    if (BHAT.gt.0.95) BHAT = 0.95

    !     AHAT = AN ESTIMATE OF THE BEHRE TAPER CURVE PARAMETER 'A'

    AHAT = .44277 - .99167/BHAT - 1.43237*ALOG(BHAT) &
         & + 1.68581*SQRT(BHAT) - .13611*BHAT*BHAT
    if (ABS(AHAT) .lt. 0.05) then
       LCONE = .true.
       if (AHAT.lt. 0.) then
          AHAT = -0.05
       else
          AHAT = 0.05
       end if
    end if
    BHAT = 1.-AHAT
    if (BHAT .lt. 0.0001) BHAT = 0.0001
    return
  end subroutine BEHPRM

end module BEHPRM_MOD
