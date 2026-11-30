!====================!
!   vbase : evtstv   !
!====================!
! VBASE $Id$
! External compatibility wrappers for EVTSTV_MOD's EVTSTV, EVSET4, EVUST4 and
! EVGET4 (MOD11b). They keep the legacy external symbols and argument types
! for API clients and any caller not yet using the module.
subroutine EVTSTV(IUSERV)
  use EVTSTV_MOD, only: EVTSTV_CHECKED => EVTSTV
  implicit none
  integer :: IUSERV
  call EVTSTV_CHECKED(IUSERV)
  return
end subroutine EVTSTV

subroutine EVSET4(ISET,VALUE)
  use EVTSTV_MOD, only: EVSET4_CHECKED => EVSET4
  implicit none
  integer :: ISET
  real    :: VALUE
  call EVSET4_CHECKED(ISET,VALUE)
  return
end subroutine EVSET4

subroutine EVUST4(ISET)
  use EVTSTV_MOD, only: EVUST4_CHECKED => EVUST4
  implicit none
  integer :: ISET
  call EVUST4_CHECKED(ISET)
  return
end subroutine EVUST4

subroutine EVGET4(IVAL,VSET,LSET)
  use EVTSTV_MOD, only: EVGET4_CHECKED => EVGET4
  implicit none
  integer :: IVAL
  real    :: VSET
  logical :: LSET
  call EVGET4_CHECKED(IVAL,VSET,LSET)
  return
end subroutine EVGET4
