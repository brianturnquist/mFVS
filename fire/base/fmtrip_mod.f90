!========================!
!   fire/base : fmtrip   !
!========================!
! FIRE-BASE $Id$
! Checked home of FMTRIP (SP11 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; fire/base/fmtrip.f90 keeps
! the legacy external procedure.
module FMTRIP_MOD
  implicit none
  private
  public :: FMTRIP

contains

  subroutine FMTRIP (ITFN,I,WEIGHT)
    use FMCOM_MOD, only: CROWNW, FMICR, FMPROB, GROW, LFMON, OLDCRL, OLDHT, OLDCRW
    implicit none

    !  THIS FIRE/SNAGE MODEL SUBROUTINE IS USED
    !  TO TRIPLE THE FIRE/SNAG ATTRIBUTES

    !  CALLED BY :
    !     TRIPLE  [PROGNOSIS]

    !  CALLS     :
    !     FMATV

    !  PARAMETERS :
    !     ITFN   -
    !     I      -
    !     WEIGHT -

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'
    include 'ARRAYS.f90'

    ! Variables
    integer :: I,ITFN,JJ
    real    :: WEIGHT

    !     NO TRIPLING IS REQUIRED IF THE FIRE/SNAG MODEL IS ABSENT

    if (.not. LFMON) return

    FMPROB(ITFN) = FMPROB(I) * WEIGHT
    FMICR(ITFN) = FMICR(I)

    OLDHT(ITFN) = OLDHT(I)
    OLDCRL(ITFN) = OLDCRL(I)
    GROW(ITFN) = GROW(I)

    do JJ = 0, 5
       OLDCRW(ITFN, JJ) = OLDCRW(I, JJ)
       CROWNW(ITFN, JJ) = CROWNW(I, JJ)
    end do

    return
  end subroutine FMTRIP

end module FMTRIP_MOD
