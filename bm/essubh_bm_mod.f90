!=================================================!
!   Compute subsequent and planted tree heights   !
!=================================================!
! BM $Id$
! BM implementation of ESSUBH (SP09 + MOD14), renamed ESSUBH_BM. The BM
! BINDIMPL routine binds it to the dispatcher in dispatch/essubh_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module ESSUBH_BM_MOD
  implicit none
  private
  public :: ESSUBH_BM

contains

  subroutine ESSUBH_BM (I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,&
       &TRAGE)
    use SMHTGF_MOD, only: SMHTGF
    use DBCHK_MOD, only: DBCHK
    use ESCOMN_MOD, only: TIME
    use CONTRL_MOD, only: ICYC, JOSTND
    implicit none

    !     CALLED FROM ***ESTAB
    !     CALLS ***SMHTGF

    !     ASSIGNS HEIGHTS TO SUBSEQUENT AND PLANTED TREE RECORDS
    !     CREATED BY THE ESTABLISHMENT MODEL.
    !     COMING INTO ESSUBH, TRAGE IS THE AGE OF THE TREE AS SPECIFIED ON
    !     THE PLANT OR NATURAL KEYWORD.  LEAVING ESSUBH, TRAGE IS THE NUMBER
    !     BETWEEN PLANTING (OR NATURAL REGENERATION) AND THE END OF THE
    !     CYCLE.  AGE IS TREE AGE UP TO THE TIME REGENT WILL BEGIN GROWING
    !     THE TREE.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG

    integer :: I,IDANUW,IHTSER,ITIME,N

    real    :: AGE,DELAY,DILATE,ELEV,EMSQR,GENTIM,H,HHT,RDANUW,TRAGE

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = DILATE
    RDANUW = ELEV
    RDANUW = EMSQR
    IDANUW = IHTSER

    call DBCHK (DEBUG,'ESSUBH',6,ICYC)
    if (DEBUG)&
         &write(JOSTND,*)' ENTERING ESSUBH - ICYC, TRAGE= ',ICYC,TRAGE

    N = INT(DELAY+0.5)
    if (N.lt.-3) N = -3
    DELAY = real(N)
    ITIME = INT(TIME+0.5)
    if (N.gt.ITIME) DELAY = TIME
    AGE = TIME-DELAY-GENTIM+TRAGE
    if (AGE.lt.1.0) AGE = 1.0
    TRAGE = TIME-DELAY

    !  CALL SMHTGF TO CALCULATE SEEDLING HEIGHT AT AGE "AGE".

    call SMHTGF (I,HHT,H,0,AGE,ICYC,JOSTND,DEBUG)

    if (DEBUG) then
       write(JOSTND,*)' LEAVE ESSUBH -ICYC,I,AGE,TRAGE,TIME,DELAY,HHT= ',&
            &ICYC,I,AGE,TRAGE,TIME,DELAY,HHT
    end if

    return
  end subroutine ESSUBH_BM

end module ESSUBH_BM_MOD
