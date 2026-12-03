!=======================================!
!   Open model input and output files   !
!=======================================!
! BASE $Id$
! External compatibility wrappers for FILOPN_MOD's FILOPN, FILClose and
! openIfClosed (MOD13a). They keep the legacy external symbols and argument
! types for API clients and any caller not yet using the module.

subroutine FILOPN()
  use FILOPN_MOD, only: FILOPN_CHECKED => FILOPN
  implicit none
  call FILOPN_CHECKED()
  return
end subroutine FILOPN

subroutine FILCLOSE()
  use FILOPN_MOD, only: FILCLOSE_CHECKED => FILCLOSE
  implicit none
  call FILCLOSE_CHECKED()
  return
end subroutine FILCLOSE

subroutine OPENIFCLOSED(IFILEREF,SUFX,LOK)
  use FILOPN_MOD, only: OPENIFCLOSED_CHECKED => OPENIFCLOSED
  implicit none
  integer :: IFILEREF
  character(len=*) :: SUFX
  logical :: LOK
  call OPENIFCLOSED_CHECKED(IFILEREF,SUFX,LOK)
  return
end subroutine OPENIFCLOSED
