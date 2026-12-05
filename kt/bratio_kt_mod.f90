!=========================!
!   Compute bark ratios   !
!=========================!
! KT $Id$
! CS, KT, NE implementation of BRATIO (MOD12 + SP10), renamed BRATIO_KT. Each
! of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/bratio_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module BRATIO_KT_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_KT
  implicit none
  private
  public :: BRATIO_KT, BRATIO_KT_DONOR

  ! KT owns these coefficients. BLKDAT copies them to the legacy run array
  ! for default runs and restart I/O. The donor equation reads them directly.
  real, parameter, public :: KT_BARK_RATIO(MAXSP_KT) = [0.964,0.851,0.867,0.915,0.934,0.950,0.969,0.956, &
       &0.937,0.890,0.934]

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

  function BRATIO_KT_DONOR(IS,D,H) result(BRATIO)
    integer :: IS
    real :: D,H,BRATIO,RDANUW

    ! The KT ratio varies only by native species, so D and H are unused.
    RDANUW = D
    RDANUW = H
    BRATIO = KT_BARK_RATIO(IS)
  end function BRATIO_KT_DONOR

end module BRATIO_KT_MOD
