!========================!
!   canada/on : balmod   !
!========================!
! CANADA-ON $Id$
! ON implementation of BALMOD (MOD12 + SP10), renamed BALMOD_ON. The ON
! BINDIMPL routine binds it to the dispatcher in dispatch/balmod_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module BALMOD_ON_MOD
  implicit none
  private
  public :: BALMOD_ON

contains

  subroutine BALMOD_ON(ISPC,D,BA,RMSQD,GM,DEBUG)
    implicit none

    !  THIS SUBROUTINE COMPUTES THE VALUE OF A GROWTH MODIFIER BASED
    !  ON BAL. ORIGINALLY THIS WAS JUST PART OF THE LARGE TREE DIAMETER
    !  GROWTH SEQUENCE. HOWEVER, THERE NEEDS TO BE A SIMILAR ACCOUNTING
    !  OF STAND POSITION IN THE LARGE TREE AND SMALL TREE HEIGHT GROWTH
    !  ESTIMATION SEQUENCE. THIS ROUTINE IS CALLED BY DGF, HTGF, AND
    !  RGNTHW.

    !  ON VERSION: this is currently not required

    ! Variables
    logical :: DEBUG
    integer :: ISPC
    real    :: D,BA,RMSQD,GM

    GM = 1.0
    return
  end subroutine BALMOD_ON

end module BALMOD_ON_MOD
