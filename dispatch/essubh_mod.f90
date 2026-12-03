!=======================!
!   dispatch : essubh   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESSUBH (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant table binds at selection.
! Implementations: ESSUBH_AK (AK); ESSUBH_BM (BM); ESSUBH_CA (CA, OC);
! ESSUBH_CI (CI); ESSUBH_CR (CR); ESSUBH_CS (CS); ESSUBH_EC (EC); ESSUBH_EM
! (EM); ESSUBH_IE (IE); ESSUBH_KT (KT); ESSUBH_LS (LS); ESSUBH_NC (NC);
! ESSUBH_NE (NE); ESSUBH_SN (SN); ESSUBH_SO (SO); ESSUBH_STRP (BC, ON);
! ESSUBH_TT (TT); ESSUBH_UT (UT); ESSUBH_WC (OP, PN, WC); ESSUBH_WS (WS).
! ESSUBH has implementations with different argument lists, so its name is a
! generic interface with one specific per argument list and no legacy external
! symbol; each variant binds only the specific its implementation has.
module ESSUBH_MOD
  implicit none
  private

  public :: ESSUBH, ESSUBH_ARGS7_BIND, ESSUBH_ARGS9_BIND, ESSUBH_ARGS11_BIND

  public :: ESSUBH_ARGS7_IFACE
  public :: ESSUBH_ARGS9_IFACE
  public :: ESSUBH_ARGS11_IFACE

  abstract interface
    subroutine ESSUBH_ARGS7_IFACE(I,HHT,DELAY,GENTIM,TRAGE,JOSTND,DEBUG)
      implicit none
      integer :: I
      real :: HHT
      real :: DELAY
      real :: GENTIM
      real :: TRAGE
      integer :: JOSTND
      logical :: DEBUG
    end subroutine ESSUBH_ARGS7_IFACE
    subroutine ESSUBH_ARGS9_IFACE(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE)
      implicit none
      integer :: I
      real :: HHT
      real :: EMSQR
      real :: DILATE
      real :: DELAY
      real :: ELEV
      integer :: IHTSER
      real :: GENTIM
      real :: TRAGE
    end subroutine ESSUBH_ARGS9_IFACE
    subroutine ESSUBH_ARGS11_IFACE(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,SI,LOSTND)
      implicit none
      integer :: I
      real :: HHT
      real :: EMSQR
      real :: DILATE
      real :: DELAY
      real :: ELEV
      integer :: IHTSER
      real :: GENTIM
      real :: TRAGE
      real :: SI
      integer :: LOSTND
    end subroutine ESSUBH_ARGS11_IFACE
  end interface

  procedure(ESSUBH_ARGS7_IFACE), pointer :: ESSUBH_ARGS7_IMPL => null()
  procedure(ESSUBH_ARGS9_IFACE), pointer :: ESSUBH_ARGS9_IMPL => null()
  procedure(ESSUBH_ARGS11_IFACE), pointer :: ESSUBH_ARGS11_IMPL => null()

  interface ESSUBH
    module procedure ESSUBH_ARGS7
    module procedure ESSUBH_ARGS9
    module procedure ESSUBH_ARGS11
  end interface

contains

  subroutine ESSUBH_ARGS7_BIND(IMPL)
    procedure(ESSUBH_ARGS7_IFACE) :: IMPL
    ESSUBH_ARGS7_IMPL => IMPL
  end subroutine ESSUBH_ARGS7_BIND

  subroutine ESSUBH_ARGS7(I,HHT,DELAY,GENTIM,TRAGE,JOSTND,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: I
    real :: HHT
    real :: DELAY
    real :: GENTIM
    real :: TRAGE
    integer :: JOSTND
    logical :: DEBUG
    if (.not.associated(ESSUBH_ARGS7_IMPL)) call DISPATCH_UNBOUND('ESSUBH')
    call ESSUBH_ARGS7_IMPL(I,HHT,DELAY,GENTIM,TRAGE,JOSTND,DEBUG)
  end subroutine ESSUBH_ARGS7

  subroutine ESSUBH_ARGS9_BIND(IMPL)
    procedure(ESSUBH_ARGS9_IFACE) :: IMPL
    ESSUBH_ARGS9_IMPL => IMPL
  end subroutine ESSUBH_ARGS9_BIND

  subroutine ESSUBH_ARGS9(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: I
    real :: HHT
    real :: EMSQR
    real :: DILATE
    real :: DELAY
    real :: ELEV
    integer :: IHTSER
    real :: GENTIM
    real :: TRAGE
    if (.not.associated(ESSUBH_ARGS9_IMPL)) call DISPATCH_UNBOUND('ESSUBH')
    call ESSUBH_ARGS9_IMPL(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE)
  end subroutine ESSUBH_ARGS9

  subroutine ESSUBH_ARGS11_BIND(IMPL)
    procedure(ESSUBH_ARGS11_IFACE) :: IMPL
    ESSUBH_ARGS11_IMPL => IMPL
  end subroutine ESSUBH_ARGS11_BIND

  subroutine ESSUBH_ARGS11(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,SI,LOSTND)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: I
    real :: HHT
    real :: EMSQR
    real :: DILATE
    real :: DELAY
    real :: ELEV
    integer :: IHTSER
    real :: GENTIM
    real :: TRAGE
    real :: SI
    integer :: LOSTND
    if (.not.associated(ESSUBH_ARGS11_IMPL)) call DISPATCH_UNBOUND('ESSUBH')
    call ESSUBH_ARGS11_IMPL(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,SI,LOSTND)
  end subroutine ESSUBH_ARGS11

end module ESSUBH_MOD
