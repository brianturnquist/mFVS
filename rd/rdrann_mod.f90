!=================!
!   rd : rdrann   !
!=================!
! RD $Id$
  ! Variables
! Checked home of RDRANN (SP08 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; rd/rdrann.f90 keeps the
! legacy external procedure.
module RDRANN_MOD
  implicit none
  private
  public :: RDRANN
  public :: S0, SS, SEED0, SEED1

  ! This stream is independent of the base model's RANN. RDINIT sets the
  ! stand defaults, RDRANI applies the selected seed, and RDPPPT/RDPPGT
  ! transfer each double as two real words in the legacy restart order.
  double precision :: S0,S1
  real    :: SS,SEED0(2),SEED1(2)
  equivalence (SEED0,S0), (SEED1,S1)

contains

  real function RDRANN(J)
    implicit none

    !  THIS FUNCTION RETURNS A UNIFORM RANDOM NUMBER TO THE
    !  ROOT DISEASE MODEL CALLING ROUTINE.

    !  CALLED BY :
    !     RDCENT  [ROOT DISEASE]
    !     RDCLOC  [ROOT DISEASE]
    !     RDINSD  [ROOT DISEASE]
    !     RDSPRD  [ROOT DISEASE]
    !     RDSPL1  [ROOT DISEASE]
    !     RDSPL2  [ROOT DISEASE]

    !  CALLS     :
    !     NONE

    !  PARAMETERS :
    !     J      -

    !  Revision History :
    !   11/06/89 - Last revision date.
    !   09/02/14 Lance R. David (FMSC)
    !     Added implicit none and declared variables.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'RDPARM.f90'

    integer :: J
    integer :: IDANUW

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    IDANUW = J

    S1 = DMOD(16807D0*S0,2147483647D0)
    RDRANN = real(S1 / 2147483648D0)
    S0 = S1

    return
  end function RDRANN

end module RDRANN_MOD
