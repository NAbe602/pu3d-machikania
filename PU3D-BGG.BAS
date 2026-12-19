REM 3D WIREFRAME ANAGLYPH - MANUAL FLIGHT, 56 BUILDINGS
REM Outer ring added around the original 28: varied heights,
REM footprints, jittered positions, stepped towers, annexes.
REM Red/green glasses: red on the left, green on the right.
REM START: adjust mode (flight paused), START again cycles
REM SEP -> RED -> GREEN -> exit. LEFT/RIGHT changes the value.
REM Based on PU3D-OVC.BAS (camera path and buildings unchanged)
REM Method: back-face culling + painter's algorithm
REM   Visible faces are sorted far-to-near, filled with black,
REM   then outlined. This hides edges behind other buildings.
REM Set FILLON=0 for back-face culling only (faster, see-through).

SYSTEM 51,15
SYSTEM 50,315000000

REM Single-letter A-Z variables (F,I,B,V,K,J,P,X#,Y#,Z#,D#,T#)
REM are built in and must not be listed in USEVAR.
USEVAR FILLON,NB,NF,FPSCNT,FPSDC,FPSVAL,FPSDT
USEVAR MVX#,MVY#,MVZ#,COLX#,COLY#,COLZ#,COLL,CB,DT,LASTDC,NOWDC,KM
USEVAR eyeX#,eyeY#,eyeZ#,eyeYaw#,eyePitch#
USEVAR CYAW#,SYAW#,CPITCH#,SPITCH#
USEVAR FC,K2,FI,IDX,VIS,LCOL
USEVAR VISB,VIST,VISF,VISBK,VISL,VISR
USEVAR HW#,HD#,TX#,TY#,TZ#,TZ2#,SUM#
USEVAR NP,NQ,CUR,PRV,DC#,DP#
USEVAR YMIN,YMAX,SYL,XMIN,XMAX,XI,GRIDON,GAX,GAZ,GBX,GBZ,GOX#,GOZ#,SEP#,EYEOFS#,ANACOL
USEVAR ADJ,MODE,REDV,GRNV,PREVK,DIRV,CHG,ST,THICK

USEVAR BX,BY,BZ,BW,BH,BD,BC
USEVAR VX#,VY#,VZ#,FB,FF,FD#
USEVAR FV,SGNX,SGNY,SGNZ
USEVAR PA#,PB#,PC#,PD#
USEVAR PX#,PY#,PZ#,QX#,QY#,QZ#,SX,SY,OX#,OY#,OZ#

DIM BX(80),BY(80),BZ(80),BW(80),BH(80),BD(80),BC(80)
DIM VX#(640),VY#(640),VZ#(640)
DIM FB(240),FF(240),FD#(240)
DIM FV(24),SGNX(8),SGNY(8),SGNZ(8)
DIM PA#(5),PB#(5),PC#(5),PD#(5)
DIM PX#(16),PY#(16),PZ#(16),QX#(16),QY#(16),QZ#(16)
DIM SX(16),SY(16)
DIM OX#(4),OY#(4),OZ#(4)

REM --- read building data: cx,cy,cz,width,height,depth,color ---
NB=78
RESTORE BDATA
FOR I=1 TO NB
  BX(I)=READ(): BY(I)=READ(): BZ(I)=READ()
  BW(I)=READ(): BH(I)=READ(): BD(I)=READ(): BC(I)=READ()
NEXT

REM --- face vertex table (6 faces x 4 vertices) ---
RESTORE FDATA
FOR I=1 TO 24
  FV(I)=READ()
NEXT

REM --- vertex sign table ---
RESTORE SDATA
FOR I=1 TO 8
  SGNX(I)=READ()
NEXT
FOR I=1 TO 8
  SGNY(I)=READ()
NEXT
FOR I=1 TO 8
  SGNZ(I)=READ()
NEXT

REM --- clip planes: PA#*x+PB#*y+PC#*z+PD# >= 0 is inside ---
REM near / left / right / top / bottom of the 320x240 screen
RESTORE PDATA
FOR I=1 TO 5
  PA#(I)=FLOAT#(READ()): PB#(I)=FLOAT#(READ())
  PC#(I)=FLOAT#(READ()): PD#(I)=FLOAT#(READ())
NEXT

FILLON=1
REM GRIDON=1 draws a ground grid (20-unit spacing)
GRIDON=1
REM Anaglyph settings tuned on TV video-in (2026-12-19)
SEP#=1.2: REDV=100: GRNV=80
ADJ=0: MODE=0: PREVK=0
REM THICK=1 draws outlines twice, offset by (1,1) pixel
THICK=1
eyeX#=-30.0
eyeY#=30.0
eyeZ#=-30.0
eyeYaw#=-45.0
eyePitch#=-27.0

USEGRAPHIC 2,2
GPALETTE 0,0,0,0
GPALETTE 2,REDV,0,0
GPALETTE 4,0,GRNV,0
REM Dim grey text, readable through both filters
GPALETTE 6,100,100,100
GPALETTE 7,120,120,120
PALETTE 6,100,100,100
PALETTE 7,120,120,120
F=1
FPSCNT=0: FPSVAL=0: FPSDC=DRAWCOUNT(): LASTDC=DRAWCOUNT()

DO
  GCLS

  REM --- frame time (1/60 sec units) so speed is FPS-independent ---
  NOWDC=DRAWCOUNT()
  DT=(NOWDC-LASTDC) AND 65535
  LASTDC=NOWDC
  IF DT=0 THEN DT=1
  IF DT>6 THEN DT=6

  REM --- controls ---
  REM Normal: arrows move/turn, FIRE up, FIRE+START down,
  REM FIRE+UP/DOWN look up/down, START tap enters adjust mode.
  REM Adjust: flight paused, START cycles SEP/RED/GREEN/exit,
  REM LEFT/RIGHT changes the selected value.
  K=KEYS()
  CHG=0
  IF K AND 16 THEN CHG=1
  IF PREVK AND 16 THEN CHG=0
  IF K AND 32 THEN CHG=0
  IF CHG THEN
    IF ADJ=0 THEN
      ADJ=1: MODE=0
    ELSE
      MODE=MODE+1
      IF MODE>2 THEN ADJ=0
    ENDIF
  ENDIF
  PREVK=K
  MVX#=0.0: MVY#=0.0: MVZ#=0.0
  IF ADJ THEN
    DIRV=0
    IF K AND 4 THEN DIRV=-1
    IF K AND 8 THEN DIRV=1
    IF DIRV!=0 THEN
      IF MODE=0 THEN SEP#=SEP#+FLOAT#(DIRV)*0.02
      IF MODE=1 THEN REDV=REDV+DIRV*2
      IF MODE=2 THEN GRNV=GRNV+DIRV*2
      IF SEP#<0.0 THEN SEP#=0.0
      IF SEP#>4.0 THEN SEP#=4.0
      IF REDV<40 THEN REDV=40
      IF REDV>255 THEN REDV=255
      IF GRNV<20 THEN GRNV=20
      IF GRNV>255 THEN GRNV=255
      GPALETTE 2,REDV,0,0
      GPALETTE 4,0,GRNV,0
    ENDIF
  ELSE
    IF K AND 4 THEN eyeYaw#=eyeYaw#+0.75*FLOAT#(DT)
    IF K AND 8 THEN eyeYaw#=eyeYaw#-0.75*FLOAT#(DT)
    IF eyeYaw#>180.0 THEN eyeYaw#=eyeYaw#-360.0
    IF eyeYaw#<-180.0 THEN eyeYaw#=eyeYaw#+360.0
    SYAW#=SIN#(eyeYaw#*3.14159265/180.0)
    CYAW#=COS#(eyeYaw#*3.14159265/180.0)
    KM=K AND 33
    IF KM=33 THEN
      eyePitch#=eyePitch#+0.75*FLOAT#(DT)
    ELSE
      KM=K AND 34
      IF KM=34 THEN
        eyePitch#=eyePitch#-0.75*FLOAT#(DT)
      ELSE
        IF K AND 1 THEN MVX#=MVX#-SYAW#*0.35*FLOAT#(DT): MVZ#=MVZ#+CYAW#*0.35*FLOAT#(DT)
        IF K AND 2 THEN MVX#=MVX#+SYAW#*0.35*FLOAT#(DT): MVZ#=MVZ#-CYAW#*0.35*FLOAT#(DT)
        KM=K AND 48
        IF KM=48 THEN
          MVY#=MVY#-0.25*FLOAT#(DT)
        ELSE
          IF K AND 32 THEN MVY#=MVY#+0.25*FLOAT#(DT)
        ENDIF
      ENDIF
    ENDIF
  ENDIF

  REM --- move axis by axis; a blocked axis is cancelled (wall sliding) ---
  COLX#=eyeX#+MVX#: COLY#=eyeY#: COLZ#=eyeZ#
  GOSUB CheckColl
  IF COLL=0 THEN eyeX#=COLX#
  COLX#=eyeX#: COLY#=eyeY#: COLZ#=eyeZ#+MVZ#
  GOSUB CheckColl
  IF COLL=0 THEN eyeZ#=COLZ#
  COLX#=eyeX#: COLY#=eyeY#+MVY#: COLZ#=eyeZ#
  GOSUB CheckColl
  IF COLL=0 THEN eyeY#=COLY#

  REM --- stay above ground and near the city ---
  IF eyeY#<2.0 THEN eyeY#=2.0
  IF eyeY#>350.0 THEN eyeY#=350.0
  IF eyeX#<-200.0 THEN eyeX#=-200.0
  IF eyeX#>340.0 THEN eyeX#=340.0
  IF eyeZ#<-200.0 THEN eyeZ#=-200.0
  IF eyeZ#>340.0 THEN eyeZ#=340.0

  REM --- pitch limit: -80 (down) to +60 (up) ---
  IF eyePitch#<-80.0 THEN eyePitch#=-80.0
  IF eyePitch#>60.0 THEN eyePitch#=60.0

  GOSUB RenderScene

  CURSOR 8,0
  COLOR 6
  PRINT "*** MACHIKANIA TYPE-PU ***"
  CURSOR 0,1
  COLOR 7
  PRINT "ARROWS:MOVE/TURN FIRE:UP FIRE+START:DN"
  CURSOR 0,2
  PRINT "FIRE+UP/DN:LOOK START:ADJUST SEP/R/G"
  CURSOR 0,3
  COLOR 6
  IF ADJ THEN
    ST=INT(SEP#*10.0+0.5)
    PRINT "ADJUST MODE=";MODE;" SEP=";ST/10;".";ST-ST/10*10;" R=";REDV;" G=";GRNV;"   "
  ELSE
    PRINT "                                        "
  ENDIF
  CURSOR 0,23
  COLOR 7
  PRINT "YAW=";INT(eyeYaw#);" PITCH=";INT(eyePitch#);" "
  PRINT eyeX#,eyeY#,eyeZ#
  CURSOR 0,22
  COLOR 7
  PRINT "FPS=";FPSVAL;" "

  USEGRAPHIC 3,F
  F=3-F
  WAIT 1
  I=INKEY()
  FPSCNT=FPSCNT+1
  FPSDT=(DRAWCOUNT()-FPSDC) AND 65535
  IF FPSDT>=60 THEN FPSVAL=FPSCNT*60/FPSDT: FPSCNT=0: FPSDC=DRAWCOUNT()
LOOP UNTIL I
END

REM ============================================================
REM Transform all vertices, collect visible faces sorted
REM far-to-near (insertion sort), then draw them in that order.
REM ============================================================
LABEL RenderScene
  CYAW#=COS#(eyeYaw#*3.14159265/180.0)
  SYAW#=SIN#(eyeYaw#*3.14159265/180.0)
  CPITCH#=COS#(eyePitch#*3.14159265/180.0)
  SPITCH#=SIN#(eyePitch#*3.14159265/180.0)
  IF GRIDON THEN GOSUB DrawGround
  NF=0
  FOR B=1 TO NB
    HW#=FLOAT#(BW(B))/2.0
    HD#=FLOAT#(BD(B))/2.0
    FOR V=1 TO 8
      X#=FLOAT#(BX(B))+FLOAT#(SGNX(V))*HW#-eyeX#
      Y#=FLOAT#(BY(B))+FLOAT#(SGNY(V)*BH(B))-eyeY#
      Z#=FLOAT#(BZ(B))+FLOAT#(SGNZ(V))*HD#-eyeZ#
      TX#=X#*CYAW#+Z#*SYAW#
      TZ#=-X#*SYAW#+Z#*CYAW#
      TY#=Y#*CPITCH#-TZ#*SPITCH#
      TZ2#=Y#*SPITCH#+TZ#*CPITCH#
      IDX=(B-1)*8+V
      VX#(IDX)=TX#: VY#(IDX)=TY#: VZ#(IDX)=TZ2#
    NEXT
    REM A face of an axis-aligned box is visible exactly when
    REM the eye is on the outer side of its plane.
    VISB=0: IF eyeY#<FLOAT#(BY(B)) THEN VISB=1
    VIST=0: IF eyeY#>FLOAT#(BY(B)+BH(B)) THEN VIST=1
    VISF=0: IF eyeZ#<FLOAT#(BZ(B))-HD# THEN VISF=1
    VISBK=0: IF eyeZ#>FLOAT#(BZ(B))+HD# THEN VISBK=1
    VISL=0: IF eyeX#<FLOAT#(BX(B))-HW# THEN VISL=1
    VISR=0: IF eyeX#>FLOAT#(BX(B))+HW# THEN VISR=1
    FOR FC=1 TO 6
      VIS=0
      IF FC=1 THEN VIS=VISB
      IF FC=2 THEN VIS=VIST
      IF FC=3 THEN VIS=VISF
      IF FC=4 THEN VIS=VISBK
      IF FC=5 THEN VIS=VISL
      IF FC=6 THEN VIS=VISR
      IF VIS THEN
        SUM#=0.0
        FOR K=1 TO 4
          IDX=(B-1)*8+FV((FC-1)*4+K)
          SUM#=SUM#+VZ#(IDX)
        NEXT
        D#=SUM#/4.0
        NF=NF+1
        J=NF
        DO
          IF J<=1 THEN BREAK
          IF FD#(J-1)>=D# THEN BREAK
          FB(J)=FB(J-1): FF(J)=FF(J-1): FD#(J)=FD#(J-1)
          J=J-1
        LOOP
        FB(J)=B: FF(J)=FC: FD#(J)=D#
      ENDIF
    NEXT
  NEXT

  FOR FI=1 TO NF
    B=FB(FI): FC=FF(FI): LCOL=2
    NP=4
    FOR K=1 TO 4
      IDX=(B-1)*8+FV((FC-1)*4+K)
      PX#(K)=VX#(IDX): PY#(K)=VY#(IDX): PZ#(K)=VZ#(IDX)
      OX#(K)=VX#(IDX): OY#(K)=VY#(IDX): OZ#(K)=VZ#(IDX)
    NEXT
    GOSUB ClipPoly
    IF NP>=3 THEN GOSUB DrawPoly
  NEXT
RETURN


REM ============================================================
REM Ground grid on y=0, drawn first so buildings paint over it.
REM Lines every 20 units from -60 to 120 in x and z.
REM ============================================================
LABEL DrawGround
  FOR GAX=-60 TO 120 STEP 20
    GAZ=-60: GBX=GAX: GBZ=120
    GOSUB DrawSeg
  NEXT
  FOR GAZ=-60 TO 120 STEP 20
    GAX=-60: GBX=120: GBZ=GAZ
    GOSUB DrawSeg
  NEXT
RETURN

LABEL DrawSeg
  X#=FLOAT#(GAX)-eyeX#: Y#=-eyeY#: Z#=FLOAT#(GAZ)-eyeZ#
  TX#=X#*CYAW#+Z#*SYAW#
  TZ#=-X#*SYAW#+Z#*CYAW#
  TY#=Y#*CPITCH#-TZ#*SPITCH#
  TZ2#=Y#*SPITCH#+TZ#*CPITCH#
  GOX#=TX#: GOZ#=TZ2#
  PX#(1)=TX#: PY#(1)=TY#: PZ#(1)=TZ2#
  X#=FLOAT#(GBX)-eyeX#: Y#=-eyeY#: Z#=FLOAT#(GBZ)-eyeZ#
  TX#=X#*CYAW#+Z#*SYAW#
  TZ#=-X#*SYAW#+Z#*CYAW#
  TY#=Y#*CPITCH#-TZ#*SPITCH#
  TZ2#=Y#*SPITCH#+TZ#*CPITCH#
  OX#(1)=GOX#: OY#(1)=PY#(1): OZ#(1)=GOZ#
  OX#(2)=TX#: OY#(2)=TY#: OZ#(2)=TZ2#
    ANACOL=2: EYEOFS#=-SEP#/2.0: GOSUB DrawSegEye
    ANACOL=4: EYEOFS#=SEP#/2.0: GOSUB DrawSegEye
RETURN

LABEL DrawSegEye
  NP=2
  PX#(1)=OX#(1)-EYEOFS#: PY#(1)=OY#(1): PZ#(1)=OZ#(1)
  PX#(2)=OX#(2)-EYEOFS#: PY#(2)=OY#(2): PZ#(2)=OZ#(2)
  GOSUB ClipPoly
  IF NP>=2 THEN
    FOR K=1 TO NP
      SX(K)=INT(160.0+300.0*PX#(K)/PZ#(K))
      SY(K)=INT(120.0-300.0*PY#(K)/PZ#(K))
      IF SX(K)<0 THEN SX(K)=0
      IF SX(K)>319 THEN SX(K)=319
      IF SY(K)<0 THEN SY(K)=0
      IF SY(K)>239 THEN SY(K)=239
    NEXT
    FOR K=1 TO NP
      K2=K+1
      IF K2>NP THEN K2=1
      LINE SX(K),SY(K),SX(K2),SY(K2),ANACOL
    NEXT
  ENDIF
RETURN

REM ============================================================
REM Sutherland-Hodgman clipping of polygon PX#/PY#/PZ# (NP pts)
REM against the near plane and the four screen-edge planes,
REM in camera space. Result back in PX#/PY#/PZ#, NP updated.
REM ============================================================
LABEL ClipPoly
  FOR P=1 TO 5
    IF NP>0 THEN
      NQ=0
      FOR K=1 TO NP
        CUR=K
        PRV=K-1
        IF PRV=0 THEN PRV=NP
        DC#=PA#(P)*PX#(CUR)+PB#(P)*PY#(CUR)+PC#(P)*PZ#(CUR)+PD#(P)
        DP#=PA#(P)*PX#(PRV)+PB#(P)*PY#(PRV)+PC#(P)*PZ#(PRV)+PD#(P)
        IF DC#>=0.0 THEN
          IF DP#<0.0 THEN
            T#=DP#/(DP#-DC#)
            GOSUB AddCross
          ENDIF
          NQ=NQ+1
          QX#(NQ)=PX#(CUR): QY#(NQ)=PY#(CUR): QZ#(NQ)=PZ#(CUR)
        ELSE
          IF DP#>=0.0 THEN
            T#=DP#/(DP#-DC#)
            GOSUB AddCross
          ENDIF
        ENDIF
      NEXT
      NP=NQ
      FOR K=1 TO NP
        PX#(K)=QX#(K): PY#(K)=QY#(K): PZ#(K)=QZ#(K)
      NEXT
    ENDIF
  NEXT
RETURN

LABEL AddCross
  NQ=NQ+1
  QX#(NQ)=PX#(PRV)+T#*(PX#(CUR)-PX#(PRV))
  QY#(NQ)=PY#(PRV)+T#*(PY#(CUR)-PY#(PRV))
  QZ#(NQ)=PZ#(PRV)+T#*(PZ#(CUR)-PZ#(PRV))
RETURN

REM ============================================================
REM Project polygon, fill it black scanline by scanline,
REM then draw its outline in LCOL.
REM ============================================================
LABEL DrawPoly
  FOR K=1 TO NP
    SX(K)=INT(160.0+300.0*PX#(K)/PZ#(K))
    SY(K)=INT(120.0-300.0*PY#(K)/PZ#(K))
    IF SX(K)<0 THEN SX(K)=0
    IF SX(K)>319 THEN SX(K)=319
    IF SY(K)<0 THEN SY(K)=0
    IF SY(K)>239 THEN SY(K)=239
  NEXT
  IF FILLON THEN
    YMIN=SY(1): YMAX=SY(1)
    FOR K=2 TO NP
      IF SY(K)<YMIN THEN YMIN=SY(K)
      IF SY(K)>YMAX THEN YMAX=SY(K)
    NEXT
    FOR SYL=YMIN TO YMAX
      XMIN=999: XMAX=-999
      FOR K=1 TO NP
        K2=K+1
        IF K2>NP THEN K2=1
        IF SY(K)<=SYL AND SY(K2)>SYL OR SY(K2)<=SYL AND SY(K)>SYL THEN
          XI=SX(K)+(SYL-SY(K))*(SX(K2)-SX(K))/(SY(K2)-SY(K))
          IF XI<XMIN THEN XMIN=XI
          IF XI>XMAX THEN XMAX=XI
        ENDIF
      NEXT
      IF XMAX>=XMIN THEN LINE XMIN,SYL,XMAX,SYL,0
    NEXT
  ENDIF
  ANACOL=2: EYEOFS#=-SEP#/2.0: GOSUB DrawEyeOutline
  ANACOL=4: EYEOFS#=SEP#/2.0: GOSUB DrawEyeOutline
RETURN

REM Outline of the face quad for one eye. In camera space the
REM eye offset is simply a shift in x.
LABEL DrawEyeOutline
  NP=4
  FOR K=1 TO 4
    PX#(K)=OX#(K)-EYEOFS#: PY#(K)=OY#(K): PZ#(K)=OZ#(K)
  NEXT
  GOSUB ClipPoly
  IF NP>=3 THEN
    FOR K=1 TO NP
      SX(K)=INT(160.0+300.0*PX#(K)/PZ#(K))
      SY(K)=INT(120.0-300.0*PY#(K)/PZ#(K))
      IF SX(K)<0 THEN SX(K)=0
      IF SX(K)>319 THEN SX(K)=319
      IF SY(K)<0 THEN SY(K)=0
      IF SY(K)>239 THEN SY(K)=239
    NEXT
    FOR K=1 TO NP
      K2=K+1
      IF K2>NP THEN K2=1
      LINE SX(K),SY(K),SX(K2),SY(K2),ANACOL
      REM Second pass offset by (1,1): thicker lines survive
      REM NTSC chroma phase alternation on diagonal edges.
      IF THICK THEN LINE SX(K)+1,SY(K)+1,SX(K2)+1,SY(K2)+1,ANACOL
    NEXT
  ENDIF
RETURN

REM ============================================================
REM Collision test: COLL=1 if point COLX#/COLY#/COLZ# is inside
REM any building box expanded by a 1.5 margin.
REM ============================================================
LABEL CheckColl
  COLL=0
  FOR CB=1 TO NB
    IF COLX#>FLOAT#(BX(CB))-FLOAT#(BW(CB))/2.0-1.5 AND COLX#<FLOAT#(BX(CB))+FLOAT#(BW(CB))/2.0+1.5 THEN
      IF COLY#>FLOAT#(BY(CB))-1.5 AND COLY#<FLOAT#(BY(CB)+BH(CB))+1.5 THEN
        IF COLZ#>FLOAT#(BZ(CB))-FLOAT#(BD(CB))/2.0-1.5 AND COLZ#<FLOAT#(BZ(CB))+FLOAT#(BD(CB))/2.0+1.5 THEN COLL=1
      ENDIF
    ENDIF
  NEXT
RETURN

REM ============================================================
LABEL BDATA
DATA 0,0,0,10,25,10,7
DATA 0,0,20,10,30,10,2
DATA 0,0,40,10,15,10,2
DATA 0,0,60,10,40,10,2
DATA 0,40,60,5,2,5,7
DATA 20,0,0,10,20,10,2
DATA 20,0,20,5,15,5,2
DATA 20,0,40,10,10,10,6
DATA 20,10,40,8,10,8,2
DATA 20,20,40,6,10,6,3
DATA 20,30,40,4,10,4,4
DATA 20,40,40,2,10,2,6
DATA 20,50,40,1,5,1,7
DATA 20,0,60,10,15,10,2
DATA 40,0,0,10,15,10,2
DATA 40,0,20,10,25,10,2
DATA 40,0,40,10,10,10,5
DATA 40,10,40,8,10,8,4
DATA 40,20,40,6,10,6,3
DATA 40,30,40,4,10,4,2
DATA 40,40,40,2,10,2,6
DATA 40,50,40,1,5,1,7
DATA 40,0,60,10,10,10,2
DATA 60,0,0,10,10,10,2
DATA 60,0,20,10,35,10,2
DATA 60,0,40,10,15,10,2
DATA 60,15,40,5,30,5,4
DATA 60,0,60,10,20,10,6

REM outer ring buildings (varied, stepped, annexes)
DATA -40,0,-43,8,23,10,7
DATA -40,23,-43,4,11,6,7
DATA -40,0,-20,10,10,12,7
DATA -40,10,-20,6,13,8,7
DATA -43,0,-3,8,23,12,7
DATA -43,23,-3,4,16,8,7
DATA -37,0,20,8,35,10,7
DATA -37,35,20,4,11,6,7
DATA -40,0,40,10,40,10,7
DATA -31,0,31,6,13,6,7
DATA -40,0,63,12,15,10,7
DATA -40,0,80,8,13,8,7
DATA -40,13,80,4,15,4,7
DATA -40,0,100,10,21,8,7
DATA -20,0,-37,10,14,10,7
DATA -20,14,-37,6,7,6,7
DATA -17,0,100,10,39,10,7
DATA -3,0,-37,10,11,12,7
DATA -3,11,-37,6,12,8,7
DATA 3,0,97,10,31,10,7
DATA 3,31,97,6,9,6,7
DATA 17,0,-37,8,10,10,7
DATA 23,0,103,10,12,8,7
DATA 23,12,103,6,14,4,7
DATA 40,0,-37,10,12,10,7
DATA 40,12,-37,6,14,6,7
DATA 40,0,100,10,23,8,7
DATA 40,23,100,6,6,4,7
DATA 63,0,-40,12,38,10,7
DATA 72,0,-49,6,17,6,7
DATA 60,0,100,12,19,12,7
DATA 77,0,-40,8,30,8,7
DATA 77,30,-40,4,14,4,7
DATA 83,0,100,10,20,8,7
DATA 74,0,91,6,14,6,7
DATA 103,0,-37,10,20,8,7
DATA 103,20,-37,6,8,4,7
DATA 103,0,-20,8,30,10,7
DATA 103,30,-20,4,12,6,7
DATA 97,0,3,10,29,12,7
DATA 88,0,12,6,10,6,7
DATA 97,0,20,8,22,12,7
DATA 103,0,43,10,23,10,7
DATA 103,23,43,6,10,6,7
DATA 100,0,60,10,11,12,7
DATA 100,11,60,6,16,8,7
DATA 103,0,80,10,22,8,7
DATA 103,22,80,6,10,4,7
DATA 100,0,100,8,13,12,7
DATA 100,13,100,4,13,8,7

REM faces: bottom, top, front(-z), back(+z), left(-x), right(+x)
LABEL FDATA
DATA 1,2,3,4, 5,6,7,8, 1,2,6,5, 3,4,8,7, 1,4,8,5, 2,3,7,6

REM vertex signs: x, y(0=base,1=top), z
LABEL SDATA
DATA -1,1,1,-1,-1,1,1,-1
DATA 0,0,0,0,1,1,1,1
DATA -1,-1,1,1,-1,-1,1,1

REM clip planes (a,b,c,d): near,left,right,top,bottom
LABEL PDATA
DATA 0,0,1,-1
DATA 15,0,8,0
DATA -100,0,53,0
DATA 0,-5,2,0
DATA 0,300,119,0
