!============================!
!   Find fuel model column   !
!============================!
! FIRE-BASE $Id$
! Checked home of FINDMOD (SP11 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; fire/base/findmod.f90 keeps
! the legacy external procedure.
module FINDMOD_MOD
  private
  public :: FINDMOD

contains

  integer function FINDMOD(JMOD,IPTR,ICLSS)

    integer :: JMOD,K,IPTR
    dimension IPTR(ICLSS)

    do K = 1,ICLSS
       if (JMOD .eq. IPTR(K)) then
          goto 11
       end if
    end do
    K = 8
    11 continue
    FINDMOD = K

    return
  end function FINDMOD

end module FINDMOD_MOD
