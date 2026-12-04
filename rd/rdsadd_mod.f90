!=================!
!   rd : rdsadd   !
!=================!
! RD $Id$
! Checked home of RDSADD (SP08 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; rd/rdsadd.f90 keeps the
! legacy external procedure.
module RDSADD_MOD
  implicit none
  private
  public :: RDSADD

contains

  subroutine RDSADD(I,TP)
    use RDSSIZ_MOD, only: RDSSIZ
    use RDSTP_MOD, only: RDSTP
    use RDCOM_MOD, only: IRTSPC, ISPS, STCUT
    use RDARRY_MOD, only: PROBIT, ROOTL
    use ARRAYS_MOD, only: DBH, ISP
    implicit none

    !  ADD TO THE STUMP LIST.

    !  CALLED BY :
    !     RDSTR   [ROOT DISEASE]

    !  CALLS     :
    !     RDSSIZ  (SUBROUTINE)  [ROOT DISEASE]
    !     RDSTP   (SUBROUTINE)  [ROOT DISEASE]
    !     RDDBUG  (SUBROUTINE)  [ROOT DISEASE]

    !  PARAMETERS :
    !     I      - (I ) Tree record number.
    !     TP     - (I ) Proportion of trees in current tree record not
    !                   cut by (Prognosis) subroutine CUTS.

    !  COMMON BLOCK VARIABLES :

    !  LOCAL VARIABLES :
    !     DEN
    !     JJ

    !  Revision History :
    !   04/07/93 - Last revision date.
    !   09/02/14 Lance R. David (FMSC)
    !     Added implicit none and declared variables.

    !.... PARAMETER INCLUDE FILES

    ! Common blocks
    include 'PRGPRM.f90'
    include 'RDPARM.f90'

    !.... COMMON INCLUDE FILES

    include 'CONTRL.f90'

    !.... Local variables

    ! Variables
    integer :: I,ISL,JJ
    real    :: TP,DEN

    DEN = PROBIT(I) * (1.0 - TP)
    JJ = ISP(I)

    call RDSSIZ (JJ,DBH(I),STCUT,ISL,ISPS,IRTSPC)
    call RDSTP  (ISL,JJ,DEN,DBH(I),ROOTL(I))

    return
  end subroutine RDSADD

end module RDSADD_MOD
