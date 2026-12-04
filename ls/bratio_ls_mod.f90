!=========================!
!   Compute bark ratios   !
!=========================!
! LS $Id$
! LS implementation of BRATIO (MOD12 + SP10), renamed BRATIO_LS. The LS
! BINDIMPL routine binds it to the dispatcher in dispatch/bratio_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module BRATIO_LS_MOD
  implicit none
  private
  public :: BRATIO_LS

contains

  function BRATIO_LS(IS,D,H) result(BRATIO)
    use COEFFS_MOD, only: BKRAT
    implicit none

    ! FUNCTION TO COMPUTE BARK RATIOS. THIS ROUTINE IS VARIANT SPECIFIC
    ! AND EACH VARIANT USES ONE OR MORE OF THE ARGUMENTS PASSED TO IT.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: IS
    real    :: H,D,BRATIO
    real    :: RDANUW

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = H
    RDANUW = D

    if (IS .eq.0) then
       BRATIO = 0.93
    else
       BRATIO = BKRAT(IS)
    end if
    return
  end function BRATIO_LS

end module BRATIO_LS_MOD
