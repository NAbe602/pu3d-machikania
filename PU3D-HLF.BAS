REM 3D WIREFRAME WITH HIDDEN LINE REMOVAL
REM Based on PU3D-OVC.BAS (camera path and buildings unchanged)
REM Method: back-face culling + painter's algorithm
REM   Visible faces are sorted far-to-near, filled with black,
REM   then outlined. This hides edges behind other buildings.
REM Set FILLON=0 for back-face culling only (faster, see-through).

SYSTEM 51,15
SYSTEM 50,315000000

REM Single-letter A-Z variables (F,I,B,V,K,J,P,X#,Y#,Z#,D#,T#)
REM are built in and must not be listed in USEVAR.
USEVAR movingPhase,FILLON,NB,NF,FPSCNT,FPSDC,FPSVAL,FPSDT
USEVAR eyeX#,eyeY#,eyeZ#,eyeYaw#,eyePitch#
USEVAR CYAW#,SYAW#,CPITCH#,SPITCH#
USEVAR FC,K2,FI,IDX,VIS,LCOL
USEVAR VISB,VIST,VISF,VISBK,VISL,VISR
USEVAR HW#,HD#,TX#,TY#,TZ#,TZ2#,SUM#
USEVAR NP,NQ,CUR,PRV,DC#,DP#
USEVAR YMIN,YMAX,SYL,XMIN,XMAX,XI

USEVAR BX,BY,BZ,BW,BH,BD,BC
USEVAR VX#,VY#,VZ#,FB,FF,FD#
USEVAR FV,SGNX,SGNY,SGNZ
USEVAR PA#,PB#,PC#,PD#
USEVAR PX#,PY#,PZ#,QX#,QY#,QZ#,SX,SY

DIM BX(28),BY(28),BZ(28),BW(28),BH(28),BD(28),BC(28)
DIM VX#(224),VY#(224),VZ#(224)
DIM FB(96),FF(96),FD#(96)
DIM FV(24),SGNX(8),SGNY(8),SGNZ(8)
DIM PA#(5),PB#(5),PC#(5),PD#(5)
DIM PX#(16),PY#(16),PZ#(16),QX#(16),QY#(16),QZ#(16)
DIM SX(16),SY(16)

REM --- read building data: cx,cy,cz,width,height,depth,color ---
NB=28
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
movingPhase=0
eyeX#=-75.0
eyeY#=4.0
eyeZ#=-200.0
eyeYaw#=0.0
eyePitch#=0.0

USEGRAPHIC 2,2
GPALETTE 0,0,0,0
F=1
FPSCNT=0: FPSVAL=0: FPSDC=DRAWCOUNT()

DO
  GCLS

  IF movingPhase=0 THEN
    eyeYaw#=0.0
    eyePitch#=0.0
    eyeX#=eyeX#+0.5
    IF eyeX#>=10.0 THEN movingPhase=10
  ELSEIF movingPhase=10 THEN
    eyeYaw#=0.0
    eyeZ#=eyeZ#+0.75
    IF eyeZ#>=10.0 THEN movingPhase=20
  ELSEIF movingPhase=20 THEN
    eyeY#=eyeY#+0.5
    IF eyeY#>=50.0 THEN movingPhase=30
  ELSEIF movingPhase=30 THEN
    eyePitch#=eyePitch#-1.25
    IF eyePitch#<=-70.0 THEN movingPhase=40
  ELSEIF movingPhase=40 THEN
    eyeZ#=eyeZ#+1.0
    IF eyeZ#>=50.0 THEN movingPhase=60
  ELSEIF movingPhase=60 THEN
    eyeYaw#=eyeYaw#-3.0
    IF eyeYaw#<=-180.0 THEN movingPhase=70
  ELSEIF movingPhase=70 THEN
    eyeX#=eyeX#+0.075
    eyeY#=eyeY#+0.15
    eyeZ#=eyeZ#+0.05
    IF eyeX#>=50.0 THEN movingPhase=80
  ELSEIF movingPhase=80 THEN
    eyeYaw#=eyeYaw#-1.75
    IF eyeYaw#<=-225.0 THEN movingPhase=85
  ELSEIF movingPhase=85 THEN
    eyeY#=eyeY#-0.5
    IF eyeY#<=70.0 THEN movingPhase=90
  ELSEIF movingPhase=90 THEN
    eyeZ#=eyeZ#-1.0
    IF eyeZ#<=-10.0 THEN movingPhase=100
  ELSEIF movingPhase=100 THEN
    eyeYaw#=eyeYaw#-1.25
    IF eyeYaw#<=-315.0 THEN movingPhase=110
  ELSEIF movingPhase=110 THEN
    eyeX#=eyeX#-1.0
    eyeZ#=eyeZ#-0.25
    IF eyeX#<=10.0 THEN eyeX#=10.0: eyeZ#=-20.0: movingPhase=120
  ELSEIF movingPhase=120 THEN
    eyeYaw#=eyeYaw#-0.75
    IF eyeYaw#<=-360.0 THEN movingPhase=130
  ELSEIF movingPhase=130 THEN
    eyePitch#=eyePitch#+0.5
    IF eyePitch#>=0.0 THEN eyePitch#=0.0: movingPhase=140
  ELSEIF movingPhase=140 THEN
    eyeY#=eyeY#-0.3
    eyeZ#=eyeZ#-0.5
    IF eyeY#<=4.0 THEN eyeY#=4.0: movingPhase=10
  ENDIF

  GOSUB RenderScene

  CURSOR 8,0
  COLOR 6
  PRINT "*** MACHIKANIA TYPE-PU ***"
  CURSOR 0,23
  COLOR 4
  PRINT "PHASE=";movingPhase;" "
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
    B=FB(FI): FC=FF(FI): LCOL=BC(B)
    NP=4
    FOR K=1 TO 4
      IDX=(B-1)*8+FV((FC-1)*4+K)
      PX#(K)=VX#(IDX): PY#(K)=VY#(IDX): PZ#(K)=VZ#(IDX)
    NEXT
    GOSUB ClipPoly
    IF NP>=3 THEN GOSUB DrawPoly
  NEXT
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
  FOR K=1 TO NP
    K2=K+1
    IF K2>NP THEN K2=1
    LINE SX(K),SY(K),SX(K2),SY(K2),LCOL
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
