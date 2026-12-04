!===============!
!   ie : rcon   !
!===============!
! IE $Id$
! AK, BC, BM, CA, CI, CR, CS, EC, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO,
! TT, UT, WC, WS implementation of RCON (MOD12 + SP10), renamed RCON_IE. Each
! of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/rcon_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module RCON_IE_MOD
  implicit none
  private
  public :: RCON_IE

contains

  subroutine RCON_IE
    use VARCFG_MOD, only: CFG_MAXSP
    use CROWN_MOD, only: CRCONS
    use MORTS_MOD, only: MORCON
    use HTGF_MOD, only: HTCONS
    use DBCHK_MOD, only: DBCHK
    use DGF_MOD, only: DGCONS
    use REGENT_MOD, only: REGCON
    use COEFFS_MOD, only: H2COF, HDGCOF, ATTEN, CRCON, DGCON, HTCON, RHCON
    implicit none

    !  MOST OF THE MODELS IN THE PROGNOSIS PROGRAM CONTAIN TERMS
    !  FOR VARIABLES SUCH AS HABITAT TYPE, SLOPE, ASPECT, ELEVATION,
    !  AND GEOGRAPHIC LOCATION (FOREST) THAT ARE CONSTANT FOR THE
    !  DURATION OF ANY STAND PROJECTION.  THIS SUBROUTINE IS CALLED
    !  BY **CRATET** BEFORE MODEL CALIBRATION TO EVALUATE THE ABOVE
    !  EFFECTS FOR THE SPECIFIED CONDITIONS.  THESE EFFECTS ARE THEN
    !  LOADED INTO VECTORS THAT ARE SUBSCRIPTED BY SPECIES.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'CONTRL.f90'
    include 'PLOT.f90'

    ! Variables
    logical :: DEBUG

    !  CHECK FOR DEBUG.

    call DBCHK (DEBUG,'RCON',4,ICYC)

    !  CALL SPECIAL ENTRIES WITHIN GROWTH MODELS TO LOAD SITE
    !  DEPENDENT COEFFICIENTS.

    call DGCONS
    call HTCONS
    call REGCON
    call MORCON
    call CRCONS

    !  PRINT DEBUG INFO IF REQUESTED.

    if (.not.DEBUG) return
    write(JOSTND,9001)
    write(JOSTND,9002) 'DGCON',DGCON(1:CFG_MAXSP)
    write(JOSTND,9002) 'ATTEN',ATTEN(1:CFG_MAXSP)
    write(JOSTND,9002) 'HTCON',HTCON(1:CFG_MAXSP)
    write(JOSTND,9002) 'RHCON',RHCON(1:CFG_MAXSP)
    write(JOSTND,9002) 'CRCON',CRCON(1:CFG_MAXSP)
    9001 format(/,' DEBUG TABLE SHOWING VALUES OF MODEL CONSTANTS',&
         &' BY SPECIES')
    9002 format(1X,A,4X,((T11,11F10.4)))
    write(JOSTND,9003) H2COF,HDGCOF
    9003 format(/' H2COF=',F10.4,',  HDGCOF=',F10.4)
    return
  end subroutine RCON_IE

end module RCON_IE_MOD
