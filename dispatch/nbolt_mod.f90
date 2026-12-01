!======================!
!   dispatch : nbolt   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for NBOLT (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: NBOLT_CS (CS); NBOLT_LS (LS); NBOLT_NE (NE); NBOLT_ON (ON);
! NBOLT_SN (SN). dispatch/nbolt_ext.f90 keeps the legacy external symbols
! (NBOLT) for callers outside the model.
module NBOLT_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: NBOLT, NBOLT_BIND

  abstract interface
    subroutine NBOLT_IFACE(ISPC,H,D,DBHMIN,BFMIND,SINDX,TOPDOB,BFTDOB,JOSTND,DEBUG,IHT1,IHT2)
      import :: MAXSP
      implicit none
      integer :: ISPC
      real :: H
      real :: D
      real :: DBHMIN(MAXSP)
      real :: BFMIND(MAXSP)
      real :: SINDX
      real :: TOPDOB
      real :: BFTDOB
      integer :: JOSTND
      logical :: DEBUG
      integer :: IHT1
      integer :: IHT2
    end subroutine NBOLT_IFACE
  end interface

  procedure(NBOLT_IFACE), pointer :: NBOLT_IMPL => null()

contains

  subroutine NBOLT_BIND(IMPL)
    procedure(NBOLT_IFACE) :: IMPL
    NBOLT_IMPL => IMPL
  end subroutine NBOLT_BIND

  subroutine NBOLT(ISPC,H,D,DBHMIN,BFMIND,SINDX,TOPDOB,BFTDOB,JOSTND,DEBUG,IHT1,IHT2)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: H
    real :: D
    real :: DBHMIN(MAXSP)
    real :: BFMIND(MAXSP)
    real :: SINDX
    real :: TOPDOB
    real :: BFTDOB
    integer :: JOSTND
    logical :: DEBUG
    integer :: IHT1
    integer :: IHT2
    if (.not.associated(NBOLT_IMPL)) call DISPATCH_UNBOUND('NBOLT')
    call NBOLT_IMPL(ISPC,H,D,DBHMIN,BFMIND,SINDX,TOPDOB,BFTDOB,JOSTND,DEBUG,IHT1,IHT2)
  end subroutine NBOLT

end module NBOLT_MOD
