!===========================!
!   dispatch : essprt_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for ESSPRT_MOD's ESASID, NSPREC, ASSPTN,
! SPRTHT (SP09 + MOD14). They keep the legacy external symbol and argument
! types for callers outside the model and for callers not using the module.
! They are kept apart from the module so that no file uses a module it defines.
subroutine ESASID(VAR,INDXAS)
  use ESSPRT_MOD, only: ESASID_CHECKED => ESASID
  implicit none
  character(len=2) :: VAR
  integer :: INDXAS
  call ESASID_CHECKED(VAR,INDXAS)
  return
end subroutine ESASID

subroutine NSPREC(VAR,ISPC,NMSPRC,DSTMP)
  use ESSPRT_MOD, only: NSPREC_CHECKED => NSPREC
  implicit none
  character(len=2) :: VAR
  integer :: ISPC
  integer :: NMSPRC
  real :: DSTMP
  call NSPREC_CHECKED(VAR,ISPC,NMSPRC,DSTMP)
  return
end subroutine NSPREC

subroutine ASSPTN(ISHAG,ASBAR,ASTPAR,PREM,TREES)
  use ESSPRT_MOD, only: ASSPTN_CHECKED => ASSPTN
  implicit none
  integer :: ISHAG
  real :: ASBAR
  real :: ASTPAR
  real :: PREM
  real :: TREES
  call ASSPTN_CHECKED(ISHAG,ASBAR,ASTPAR,PREM,TREES)
  return
end subroutine ASSPTN

subroutine SPRTHT(VAR,ISPC,SI,IAG,HTSPRT)
  use ESSPRT_MOD, only: SPRTHT_CHECKED => SPRTHT
  implicit none
  character(len=2) :: VAR
  integer :: ISPC
  real :: SI
  integer :: IAG
  real :: HTSPRT
  call SPRTHT_CHECKED(VAR,ISPC,SI,IAG,HTSPRT)
  return
end subroutine SPRTHT
