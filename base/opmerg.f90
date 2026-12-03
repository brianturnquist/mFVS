!==========================!
!   Merge activity lists   !
!==========================!
! BASE $Id$
! External compatibility wrappers for OPMERG_MOD's OPMERG (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPMERG(NMYA,MYACTS,NTODO)
  use OPMERG_MOD, only: OPMERG_CHECKED => OPMERG
  implicit none
  integer :: NMYA
  integer :: MYACTS(NMYA)
  integer :: NTODO
  call OPMERG_CHECKED(NMYA,MYACTS,NTODO)
  return
end subroutine OPMERG
