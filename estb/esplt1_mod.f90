!===================!
!   estb : esplt1   !
!===================!
! ESTB $Id$
! Checked home of ESPLT1 (SP09 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; estb/esplt1.f90 keeps the
! legacy external procedure.
module ESPLT1_MOD
  implicit none
  private
  public :: ESPLT1

contains

  subroutine ESPLT1 (ITREI,IMC1,NPNVRS,IPVARS)
    use CMDLINE_MOD, only: fvsGetRtnCode
    use VARCFG_MOD, only: CFG_MAXPLT
    use ERRGRO_MOD, only: ERRGRO
    use ESHAP_MOD, only: IPINFO, NPTIDS, IPHAB, IPHYS, IPPREP, IPTIDS, PASP, PSLO
    use ESHAP2_MOD, only: NSID => ESB1_INT, NSTK => SUMPRB_INT
    implicit none

    !     CALLED BY INTREE TO PASS PLOT SPECIFIC VARIABLES TO THE
    !     ESTABLISHMENT MODEL.

    !     ITREI = PLOT IDENTIFICATION.
    !     IMC1  = MANAGEMENT CODE, 8=NONSTOCKABLE.
    !     NPNVRS= THE NUMBER OF PLOT SITE VARIABLES PASSED.
    !     IPVARS= A VECTOR OF PLOT SPECIFIC SITE ATTRIBUTES.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: IMC1,ITREI,NPNVRS,IPVARS(NPNVRS),I
    integer :: IRTNCD

    !     WARNING: ESB1 AND SUMPRB ARE BOTH MEMBERS OF /ESHAP2/ ... THEY
    !              ARE BEING USED TO PASS DATA FROM ESPLT1 TO ESPLT2.


    !     IF PLOT DATA ALREADY READ USING PLOTINFO OPTION, THEN:
    !     BRANCH TO CHECK THE STOCKABILITY STATUS OF THIS PLOT.

    if (IPINFO.eq.1) goto 20

    !     ELSE: SAVE THE PLOT STOCKABILITY.

    NPTIDS = NPTIDS+1

    !     IF TOO MANY POINTS, ERROR.

    if (NPTIDS.gt.CFG_MAXPLT) call ERRGRO(.false.,13)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return

    !     SAVE THE PLOT IDENTIFICATION.

    IPTIDS(NPTIDS) = ITREI

    !     IF THIS IS A NON-STOCKABLE PLOT, THEN INDICATE BY SETTING THE SITE
    !     PREP CODE EQUAL -1.

    IPPREP(NPTIDS) = 0
    if (IMC1.ne.8) goto 10
    IPPREP(NPTIDS) = -1
    return
    10 continue

    !     IF PLOT VARIABLES ARE NOT BEING PASSED, THEN: RETURN.

    if (NPNVRS.le.1) return
    IPINFO = 2
    PSLO(NPTIDS) = FLOAT(IPVARS(1))
    PASP(NPTIDS) = FLOAT(IPVARS(2))
    IPHAB(NPTIDS) = IPVARS(3)
    IPHYS(NPTIDS) = IPVARS(4)
    IPPREP(NPTIDS) = IPVARS(5)
    return
    20 continue

    !     THE SITE DATA HAS BEEN READ USING PLOTINFO.  CHECK THE
    !     STOCKABILITY OF THIS PLOT.

    if (IMC1.ne.8) return

    !     PLOT IS NONSTOCKABLE, FIND THE PLOT ID CODE AND CHANGE THE
    !     SITE PREP CODE TO -1 INDICATING THAT THE POINT IS NONSTOCKABLE.

    do I = 1,NPTIDS
       if (IPTIDS(I).ne.ITREI) goto 30
       IPPREP(I) = -1
       return
       30 continue
    end do

    !     IF YOU CAN'T FIND THE PLOT ID, THEN: SAVE IT IN A LIST OF
    !     NONSTOCKABLE IDS.

    NSTK = NSTK+1
    NSID(NSTK) = ITREI
    return
  end subroutine ESPLT1

end module ESPLT1_MOD
