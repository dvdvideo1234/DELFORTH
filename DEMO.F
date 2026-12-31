( TEST OF MINI.inc: INCLUDE DEMO.F     A LINE WITHOUT "BAD" IS RIGHT )
: ?? ( N EXPECTED -- ) - IF ." BAD " ELSE ." . " THEN ;
: SQ DUP U* ;                          12 SQ 144 ??   -5 NEG 5 ??   $FF 255 ??
: T1 IF 1 ELSE 2 THEN ;                7 T1 1 ??      0 T1 2 ??
: SUM 0 SWAP FOR I + NEXT ;            10 SUM 45 ??   0 SUM 0 ??
: FACT DUP IF DUP 1- FACT U* ELSE DROP 1 THEN ;       7 FACT 5040 ??
: CNT 0 SWAP BEGIN DUP WHILE 1- SWAP 1+ SWAP REPEAT DROP ;   9 CNT 9 ??
: UP 0 BEGIN 1+ DUP 5 - 0= UNTIL ;     UP 5 ??
: A1 1+ : A2 1+ ;                      1 A1 3 ??      1 A2 2 ??
VARIABLE V   123 V !   5 V +!          V @ 128 ??
1000 CONSTANT KK                       KK 1000 ??
: ,UNLESS ['] 0= , ,IF ;
: UL UNLESS 5 ELSE 6 THEN ;            0 UL 5 ??      1 UL 6 ??
9 ' SQ EXECUTE 81 ??                   DEPTH 0 ??     CR
