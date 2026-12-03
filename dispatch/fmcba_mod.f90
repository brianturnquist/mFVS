!======================!
!   dispatch : fmcba   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for FMCBA, SNGCOE, PNFGS, PNWET (SP11 + MOD14).
! Callers import the names from this module, so the compiler checks their
! arguments. Each call goes to the implementation that the variant table binds at selection. Implementations: FMCBA_AK (AK); FMCBA_BASE (BC, IE,
! KT); FMCBA_BM (BM); FMCBA_CA (CA, OC); FMCBA_CI (CI); FMCBA_CR (CR); FMCBA_CS
! (CS); FMCBA_EC (EC); FMCBA_EM (EM); FMCBA_LS (LS, ON); FMCBA_NC (NC);
! FMCBA_NE (NE); FMCBA_PN (OP, PN); FMCBA_SN (SN); FMCBA_SO (SO); FMCBA_TT
! (TT); FMCBA_UT (UT); FMCBA_WC (WC); FMCBA_WS (WS). dispatch/fmcba_ext.f90
! keeps the legacy external symbols (FMCBA, SNGCOE, PNFGS, PNWET) for callers
! outside the model.
module FMCBA_MOD
  implicit none
  private

  public :: FMCBA, FMCBA_BIND, SNGCOE, SNGCOE_BIND, PNFGS, PNFGS_BIND, PNWET
  public :: PNWET_BIND

  public :: FMCBA_IFACE
  public :: SNGCOE_IFACE
  public :: PNFGS_IFACE
  public :: PNWET_IFACE

  abstract interface
    subroutine FMCBA_IFACE(IYR,ISWTCH)
      implicit none
      integer :: IYR
      integer :: ISWTCH
    end subroutine FMCBA_IFACE
    subroutine SNGCOE_IFACE()
      implicit none
    end subroutine SNGCOE_IFACE
    subroutine PNFGS_IFACE(IFGS)
      implicit none
      integer :: IFGS
    end subroutine PNFGS_IFACE
    subroutine PNWET_IFACE(IWET)
      implicit none
      integer :: IWET
    end subroutine PNWET_IFACE
  end interface

  procedure(FMCBA_IFACE), pointer :: FMCBA_IMPL => null()
  procedure(SNGCOE_IFACE), pointer :: SNGCOE_IMPL => null()
  procedure(PNFGS_IFACE), pointer :: PNFGS_IMPL => null()
  procedure(PNWET_IFACE), pointer :: PNWET_IMPL => null()

contains

  subroutine FMCBA_BIND(IMPL)
    procedure(FMCBA_IFACE) :: IMPL
    FMCBA_IMPL => IMPL
  end subroutine FMCBA_BIND

  subroutine FMCBA(IYR,ISWTCH)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IYR
    integer :: ISWTCH
    if (.not.associated(FMCBA_IMPL)) call DISPATCH_UNBOUND('FMCBA')
    call FMCBA_IMPL(IYR,ISWTCH)
  end subroutine FMCBA

  subroutine SNGCOE_BIND(IMPL)
    procedure(SNGCOE_IFACE) :: IMPL
    SNGCOE_IMPL => IMPL
  end subroutine SNGCOE_BIND

  subroutine SNGCOE()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(SNGCOE_IMPL)) call DISPATCH_UNBOUND('SNGCOE')
    call SNGCOE_IMPL()
  end subroutine SNGCOE

  subroutine PNFGS_BIND(IMPL)
    procedure(PNFGS_IFACE) :: IMPL
    PNFGS_IMPL => IMPL
  end subroutine PNFGS_BIND

  subroutine PNFGS(IFGS)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IFGS
    if (.not.associated(PNFGS_IMPL)) call DISPATCH_UNBOUND('PNFGS')
    call PNFGS_IMPL(IFGS)
  end subroutine PNFGS

  subroutine PNWET_BIND(IMPL)
    procedure(PNWET_IFACE) :: IMPL
    PNWET_IMPL => IMPL
  end subroutine PNWET_BIND

  subroutine PNWET(IWET)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IWET
    if (.not.associated(PNWET_IMPL)) call DISPATCH_UNBOUND('PNWET')
    call PNWET_IMPL(IWET)
  end subroutine PNWET

end module FMCBA_MOD
