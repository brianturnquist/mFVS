!=================================================!
!   Compute subsequent and planted tree heights   !
!=================================================!
! WC $Id$
! OP, PN, WC implementation of ESSUBH (SP09 + MOD14), renamed ESSUBH_WC. Each
! of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/essubh_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module ESSUBH_WC_MOD
  implicit none
  private
  public :: ESSUBH_WC

contains

  subroutine ESSUBH_WC (I,HHT,EMSQR,DILATE,DELAY,ELEVDUM,IHTSER,GENTIM,&
       &TRAGE)
    use SMHGDG_MOD, only: SMHGDG
    use DBCHK_MOD, only: DBCHK
    use ESCOMN_MOD, only: TIME
    use PLOT_MOD, only: ELEV, FINT
    use CONTRL_MOD, only: ICYC, JOSTND
    implicit none

    !     ASSIGNS HEIGHTS TO SUBSEQUENT AND PLANTED TREE RECORDS
    !     CREATED BY THE ESTABLISHMENT MODEL.
    !     COMING INTO ESSUBH, TRAGE IS THE AGE OF THE TREE AS SPECIFIED ON
    !     THE PLANT OR NATURAL KEYWORD.  LEAVING ESSUBH, TRAGE IS THE NUMBER
    !     BETWEEN PLANTING (OR NATURAL REGENERATION) AND THE END OF THE
    !     CYCLE.  AGE IS TREE AGE UP TO THE TIME REGENT WILL BEGIN GROWING
    !     THE TREE.

    !     CALLED FROM **ESTAB
    !     CALLS **SMHGDG

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG
    integer :: I,IHTSER,N,ITIME,ID
    real    :: AGE,EMSQR,DILATE,DELAY,ELEVDUM,GENTIM,HHT,TRAGE
    real    :: DGS,HG,DD
    real    :: RDANUW

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = ELEVDUM

    !  CHECK FOR DEBUG

    call DBCHK (DEBUG,'ESSUBH',6,ICYC)
    if (DEBUG)&
         &write(JOSTND,*)'ENTERING ESSUBH - ICYC,TRAGE= ',ICYC,TRAGE
    if (DEBUG)write(JOSTND,*)' I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,',&
         &'GENTIM,TRAGE= ',I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE

    N = INT(DELAY + 0.5)
    if (N.lt.-3) N = -3
    DELAY = real(N)
    ITIME = INT(TIME + 0.5)
    if (N.gt.ITIME) DELAY = TIME
    AGE = TIME-DELAY-GENTIM+TRAGE
    if (AGE.lt.1.0) AGE = 1.0
    TRAGE = TIME-DELAY

    !  CALL SMHGDG TO CALCULATE SEEDLING HEIGHT 5 YEARS AFTER PLANTING
    !  OR END OF CYCLE, WHICHEVER COMES FIRST
    !  ASSUME INITIAL CONDITIONS (MODE=0) AT TIME OF PLANTING

    !  CALL SMHGDG TO GET 5 YEAR GROWTH, AT SPECIES LEVEL, ID=0
    !  ASSUME INITIAL SEEDLING HEIGHT = 1.0 FT
    !  REDWOOD DOES NOT USE PREDICTION FROM SMHGDG ROUTINE. REDWOOD
    !  GETS A VALUE OF 2.0 ASSIGNED TO HHT AS IS DONE IN CA VARIANT.

    ID = 0
    HHT = 1.0
    DD = .1

    !  DETERMINE HHT CALCULATION BASED ON SPECIES
    if (I .eq.17) then
       HHT = 2.0
       if (DEBUG)write(JOSTND,*)'LEAVING ESSUBH RW DEBUG', ' ISPC=',I,&
            &' HHT=',HHT
    else
       call SMHGDG(ID,I,HHT,DD,HG,DGS,ICYC,JOSTND,DEBUG,0)
       HHT = HHT+HG

       !  SCALE FOR DELAY (NUMBER OF YEARS BETWEEN START OF CYCLE AND PLANTING)
       !  (0 TO FINT-1) IF DELAY IS MORE THAN 5 YEARS THEN GROWTH IS SCALED
       !  IN REGENT

       if (FINT.lt.5)HHT = HHT*FINT/5.

       if (DEBUG) then
          write(JOSTND,*)' LEAVING ESSUBH -ICYC,I,AGE,TRAGE,',&
               &'TIME,DELAY,HHT= ',ICYC,I,AGE,TRAGE,TIME,DELAY,HHT
       end if
    end if

    return
  end subroutine ESSUBH_WC

end module ESSUBH_WC_MOD
