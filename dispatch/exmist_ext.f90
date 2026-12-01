!===========================!
!   dispatch : exmist_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for EXMIST_MOD's MISACT, MISCNT, MISCPF,
! MISDAM, MISDGF, MISGET, MISHGF, MISIN, MISIN0, MISINF, MISINT, MISKEY,
! MISMRT, MISPRT, MISPUT, MISPUTZ, MISRAN, MISTOE, MSCHGET, MSCHPUT, MSPPGT,
! MSPPPT (SP08 + MOD14). They keep the legacy external symbol and argument
! types for callers outside the model and for callers not using the module.
! They are kept apart from the module so that no file uses a module it defines.
subroutine MISACT(LACTV)
  use EXMIST_MOD, only: MISACT_CHECKED => MISACT
  implicit none
  logical :: LACTV
  call MISACT_CHECKED(LACTV)
  return
end subroutine MISACT

subroutine MISCNT(MSPCNT)
  use EXMIST_MOD, only: MISCNT_CHECKED => MISCNT
  implicit none
  include 'PRGPRM.f90'
  integer :: MSPCNT(MAXSP)
  call MISCNT_CHECKED(MSPCNT)
  return
end subroutine MISCNT

subroutine MISCPF(PRFCUT)
  use EXMIST_MOD, only: MISCPF_CHECKED => MISCPF
  implicit none
  include 'PRGPRM.f90'
  real :: PRFCUT(MAXSP,6)
  call MISCPF_CHECKED(PRFCUT)
  return
end subroutine MISCPF

subroutine MISDAM(ITREE,ICODES)
  use EXMIST_MOD, only: MISDAM_CHECKED => MISDAM
  implicit none
  integer :: ITREE
  integer :: ICODES(6)
  call MISDAM_CHECKED(ITREE,ICODES)
  return
end subroutine MISDAM

function MISDGF(ITREE,ISPC)
  use EXMIST_MOD, only: MISDGF_CHECKED => MISDGF
  implicit none
  integer :: ITREE
  integer :: ISPC
  real :: MISDGF
  MISDGF = MISDGF_CHECKED(ITREE,ISPC)
  return
end function MISDGF

subroutine MISGET(ITREE,IDMR)
  use EXMIST_MOD, only: MISGET_CHECKED => MISGET
  implicit none
  integer :: ITREE
  integer :: IDMR
  call MISGET_CHECKED(ITREE,IDMR)
  return
end subroutine MISGET

function MISHGF(ITREE,ISPC)
  use EXMIST_MOD, only: MISHGF_CHECKED => MISHGF
  implicit none
  integer :: ITREE
  integer :: ISPC
  real :: MISHGF
  MISHGF = MISHGF_CHECKED(ITREE,ISPC)
  return
end function MISHGF

subroutine MISIN(PASKEY,ARRAY,LNOTBK,LKECHO)
  use EXMIST_MOD, only: MISIN_CHECKED => MISIN
  implicit none
  character(len=8) :: PASKEY
  real :: ARRAY(12)
  logical :: LNOTBK(12)
  logical :: LKECHO
  call MISIN_CHECKED(PASKEY,ARRAY,LNOTBK,LKECHO)
  return
end subroutine MISIN

subroutine MISIN0()
  use EXMIST_MOD, only: MISIN0_CHECKED => MISIN0
  implicit none
  call MISIN0_CHECKED()
  return
end subroutine MISIN0

subroutine MISINF()
  use EXMIST_MOD, only: MISINF_CHECKED => MISINF
  implicit none
  call MISINF_CHECKED()
  return
end subroutine MISINF

subroutine MISINT()
  use EXMIST_MOD, only: MISINT_CHECKED => MISINT
  implicit none
  call MISINT_CHECKED()
  return
end subroutine MISINT

subroutine MISKEY(KEY,PASKEY)
  use EXMIST_MOD, only: MISKEY_CHECKED => MISKEY
  implicit none
  integer :: KEY
  character(len=8) :: PASKEY
  call MISKEY_CHECKED(KEY,PASKEY)
  return
end subroutine MISKEY

subroutine MISMRT(MFLAG)
  use EXMIST_MOD, only: MISMRT_CHECKED => MISMRT
  implicit none
  logical :: MFLAG
  call MISMRT_CHECKED(MFLAG)
  return
end subroutine MISMRT

subroutine MISPRT()
  use EXMIST_MOD, only: MISPRT_CHECKED => MISPRT
  implicit none
  call MISPRT_CHECKED()
  return
end subroutine MISPRT

subroutine MISPUT(ITREE,IDMR)
  use EXMIST_MOD, only: MISPUT_CHECKED => MISPUT
  implicit none
  integer :: ITREE
  integer :: IDMR
  call MISPUT_CHECKED(ITREE,IDMR)
  return
end subroutine MISPUT

subroutine MISPUTZ(ITREE,IDMR)
  use EXMIST_MOD, only: MISPUTZ_CHECKED => MISPUTZ
  implicit none
  integer :: ITREE
  integer :: IDMR
  call MISPUTZ_CHECKED(ITREE,IDMR)
  return
end subroutine MISPUTZ

subroutine MISRAN(IARRAY,ISIZE)
  use EXMIST_MOD, only: MISRAN_CHECKED => MISRAN
  implicit none
  include 'PRGPRM.f90'
  integer :: IARRAY(MAXTRE)
  integer :: ISIZE
  call MISRAN_CHECKED(IARRAY,ISIZE)
  return
end subroutine MISRAN

subroutine MISTOE()
  use EXMIST_MOD, only: MISTOE_CHECKED => MISTOE
  implicit none
  call MISTOE_CHECKED()
  return
end subroutine MISTOE

subroutine MSCHGET(CBUFF,IPNT,LNCBUF)
  use EXMIST_MOD, only: MSCHGET_CHECKED => MSCHGET
  implicit none
  character(len=1) :: CBUFF(LNCBUF)
  integer :: IPNT
  integer :: LNCBUF
  call MSCHGET_CHECKED(CBUFF,IPNT,LNCBUF)
  return
end subroutine MSCHGET

subroutine MSCHPUT(CBUFF,IPNT,LNCBUF)
  use EXMIST_MOD, only: MSCHPUT_CHECKED => MSCHPUT
  implicit none
  character(len=1) :: CBUFF(LNCBUF)
  integer :: IPNT
  integer :: LNCBUF
  call MSCHPUT_CHECKED(CBUFF,IPNT,LNCBUF)
  return
end subroutine MSCHPUT

subroutine MSPPGT(WK3,IPNT,ILIMIT)
  use EXMIST_MOD, only: MSPPGT_CHECKED => MSPPGT
  implicit none
  include 'PRGPRM.f90'
  real :: WK3(MAXTRE)
  integer :: IPNT
  integer :: ILIMIT
  call MSPPGT_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine MSPPGT

subroutine MSPPPT(WK3,IPNT,ILIMIT)
  use EXMIST_MOD, only: MSPPPT_CHECKED => MSPPPT
  implicit none
  include 'PRGPRM.f90'
  real :: WK3(MAXTRE)
  integer :: IPNT
  integer :: ILIMIT
  call MSPPPT_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine MSPPPT
