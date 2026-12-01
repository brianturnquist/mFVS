!=======================!
!   dispatch : fmpofl   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FMPOFL, FMPOFL_FMPTRH, FMPOFL_NPROB (SP11 +
! MOD14). Callers import the names from this module, so the compiler checks
! their arguments. Each call goes to the implementation that the variant's
! BINDIMPL routine bound when the program or library was loaded (base/blkinit.c
! runs BLKINIT, which calls it). Implementations: FMPOFL_METRIC (BC, ON);
! FMPOFL_VBASE (AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN,
! SN, SO, TT, UT, WC, WS). dispatch/fmpofl_ext.f90 keeps the legacy external
! symbols (FMPOFL, FMPOFL_FMPTRH, FMPOFL_NPROB) for callers outside the model.
module FMPOFL_MOD
  implicit none
  private

  public :: FMPOFL, FMPOFL_BIND, FMPOFL_FMPTRH, FMPOFL_FMPTRH_BIND
  public :: FMPOFL_NPROB, FMPOFL_NPROB_BIND

  abstract interface
    subroutine FMPOFL_IFACE(IYR,FMD,LNMOUT)
      implicit none
      integer :: IYR
      integer :: FMD
      logical :: LNMOUT
    end subroutine FMPOFL_IFACE
    subroutine FMPOFL_FMPTRH_IFACE(IYR,MXI,PRB,FLM1,FLM2,PTR1,PTR2)
      implicit none
      integer :: IYR
      integer :: MXI
      real :: PRB(MXI)
      real :: FLM1
      real :: FLM2
      real :: PTR1
      real :: PTR2
    end subroutine FMPOFL_FMPTRH_IFACE
    subroutine FMPOFL_NPROB_IFACE(Z,P,Q,PDF)
      implicit none
      double precision :: Z
      double precision :: P
      double precision :: Q
      double precision :: PDF
    end subroutine FMPOFL_NPROB_IFACE
  end interface

  procedure(FMPOFL_IFACE), pointer :: FMPOFL_IMPL => null()
  procedure(FMPOFL_FMPTRH_IFACE), pointer :: FMPOFL_FMPTRH_IMPL => null()
  procedure(FMPOFL_NPROB_IFACE), pointer :: FMPOFL_NPROB_IMPL => null()

contains

  subroutine FMPOFL_BIND(IMPL)
    procedure(FMPOFL_IFACE) :: IMPL
    FMPOFL_IMPL => IMPL
  end subroutine FMPOFL_BIND

  subroutine FMPOFL(IYR,FMD,LNMOUT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IYR
    integer :: FMD
    logical :: LNMOUT
    if (.not.associated(FMPOFL_IMPL)) call DISPATCH_UNBOUND('FMPOFL')
    call FMPOFL_IMPL(IYR,FMD,LNMOUT)
  end subroutine FMPOFL

  subroutine FMPOFL_FMPTRH_BIND(IMPL)
    procedure(FMPOFL_FMPTRH_IFACE) :: IMPL
    FMPOFL_FMPTRH_IMPL => IMPL
  end subroutine FMPOFL_FMPTRH_BIND

  subroutine FMPOFL_FMPTRH(IYR,MXI,PRB,FLM1,FLM2,PTR1,PTR2)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IYR
    integer :: MXI
    real :: PRB(MXI)
    real :: FLM1
    real :: FLM2
    real :: PTR1
    real :: PTR2
    if (.not.associated(FMPOFL_FMPTRH_IMPL)) call DISPATCH_UNBOUND('FMPOFL_FMPTRH')
    call FMPOFL_FMPTRH_IMPL(IYR,MXI,PRB,FLM1,FLM2,PTR1,PTR2)
  end subroutine FMPOFL_FMPTRH

  subroutine FMPOFL_NPROB_BIND(IMPL)
    procedure(FMPOFL_NPROB_IFACE) :: IMPL
    FMPOFL_NPROB_IMPL => IMPL
  end subroutine FMPOFL_NPROB_BIND

  subroutine FMPOFL_NPROB(Z,P,Q,PDF)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    double precision :: Z
    double precision :: P
    double precision :: Q
    double precision :: PDF
    if (.not.associated(FMPOFL_NPROB_IMPL)) call DISPATCH_UNBOUND('FMPOFL_NPROB')
    call FMPOFL_NPROB_IMPL(Z,P,Q,PDF)
  end subroutine FMPOFL_NPROB

end module FMPOFL_MOD
