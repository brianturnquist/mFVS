!=========================!
!   Compute bark ratios   !
!=========================!
! KT $Id$
! CS, KT, NE implementation of BRATIO (MOD12 + SP10), renamed BRATIO_KT. Each
! of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/bratio_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module BRATIO_KT_MOD
  implicit none
  private
  public :: BRATIO_KT

contains

  function BRATIO_KT(IS,D,H) result(BRATIO)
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

    BRATIO = BKRAT(IS)
    return
  end function BRATIO_KT

end module BRATIO_KT_MOD
