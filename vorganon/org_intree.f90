!===========================!
!   vorganon : org_intree   !
!===========================!
! VORGANON $Id$
! External compatibility wrapper for ORG_INTREE_MOD's ORG_INTREE (SP08 +
! MOD14). It keeps the legacy external symbol and argument types for any caller
! not using the module.
subroutine ORG_INTREE(ORGINP,LKECHO)
  use ORG_INTREE_MOD, only: ORG_INTREE_CHECKED => ORG_INTREE
  implicit none
  integer :: ORGINP
  logical :: LKECHO
  call ORG_INTREE_CHECKED(ORGINP,LKECHO)
  return
end subroutine ORG_INTREE
