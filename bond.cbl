       IDENTIFICATION DIVISION.
       PROGRAM-ID.    BOND-PRICER.
       AUTHOR.        FIXED-INCOME-MAINFRAME-BRIDGE.
      *>
      *>  Bond pricer in COBOL.
      *>
      *>  Given a bond's face value, coupon rate, yield-to-maturity,
      *>  maturity (in years), and coupon frequency, this program
      *>  computes the present value, Macaulay duration, and modified
      *>  duration. Two ways to use it: punch in one bond at the
      *>  prompt, or feed it a CSV of many bonds and let it write a
      *>  CSV back out.
      *>
      *>  Why COBOL: every monetary number lives in PACKED-DECIMAL,
      *>  so we get exact base-10 arithmetic with no float drift.
      *>  A penny is a penny no matter how big the portfolio is.
      *>
      *>  The math:
      *>      PV  = sum over t=1..n of  C / (1+r)^t   +   M / (1+r)^n
      *>      Mac = sum over t=1..n of  t * PV(CFt)   /   PV
      *>      Mod = Mac / (1+r)
      *>
      *>  Build:   cobc -x -O2 bond.cbl -o bond
      *>  Run:     ./bond     (or bond.exe on Windows)
      *>

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT INPUT-FILE
               ASSIGN TO "bonds.csv"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-INPUT-STATUS.
           SELECT OUTPUT-FILE
               ASSIGN TO "bonds_priced.csv"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-OUTPUT-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  INPUT-FILE.
       01  INPUT-RECORD            PIC X(250).

       FD  OUTPUT-FILE.
       01  OUTPUT-RECORD           PIC X(300).

       WORKING-STORAGE SECTION.

       01  WS-INPUT-STATUS         PIC XX        VALUE "00".
       01  WS-OUTPUT-STATUS        PIC XX        VALUE "00".
       01  WS-EOF-FLAG             PIC X         VALUE 'N'.
           88 INPUT-EOF                          VALUE 'Y'.
       01  WS-MODE-CHOICE          PIC X         VALUE SPACE.
       01  WS-HEADER-SKIPPED       PIC X         VALUE 'N'.
       01  WS-BATCH-OK             PIC X         VALUE 'Y'.
           88 BATCH-CAN-RUN                      VALUE 'Y'.
       01  WS-LINES-READ           PIC 9(7)      VALUE 0.
       01  WS-PROCESSED-COUNT      PIC 9(7)      VALUE 0.
       01  WS-ERROR-COUNT          PIC 9(7)      VALUE 0.
       01  WS-PORTFOLIO-PV         PIC 9(15)V99  USAGE PACKED-DECIMAL
                                                  VALUE 0.

      *> The bond's inputs. Everything money-shaped is packed-decimal
      *> so we never round-trip through binary floats.
       01  BOND-DATA.
           05 BOND-ID              PIC X(16)     VALUE SPACES.
           05 FACE-VALUE           PIC 9(13)V99
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 ANNUAL-COUPON-RATE   PIC V9(9)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 ANNUAL-YIELD         PIC V9(9)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 YEARS-TO-MAT         PIC 99V99
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 FREQUENCY            PIC 9         VALUE 2.

      *> Working numbers used inside the pricing loop. Wide pictures
      *> here so we keep precision over many compounding periods -
      *> the discount factor especially shrinks fast and we don't
      *> want it underflowing the trailing digits.
       01  CALC-VARS.
           05 PERIODIC-COUPON      PIC 9(13)V9(5)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 PERIODIC-RATE        PIC V9(12)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 NUM-PERIODS          PIC 9(4)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 ONE-PLUS-RATE        PIC 9V9(12)
                                   USAGE PACKED-DECIMAL VALUE 1.
           05 DISCOUNT-FACTOR      PIC 9V9(15)
                                   USAGE PACKED-DECIMAL VALUE 1.
           05 PV-COUPON            PIC 9(13)V9(5)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 PV-FACE              PIC 9(13)V9(5)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 PRESENT-VALUE        PIC 9(13)V9(5)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 PRESENT-VALUE-RND    PIC 9(13)V99
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 WEIGHTED-PV          PIC 9(13)V9(5)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 WEIGHTED-SUM         PIC 9(13)V9(5)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 MACAULAY-PERIODS     PIC 9(4)V9(9)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 MACAULAY-DURATION    PIC 9(4)V9(9)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 MODIFIED-DURATION    PIC 9(4)V9(9)
                                   USAGE PACKED-DECIMAL VALUE 0.
           05 COUNTER              PIC 9(4)
                                   USAGE PACKED-DECIMAL VALUE 0.

      *> Two flavours of formatted output: ED-*-VALUE for humans
      *> (with thousand separators), ED-*-CSV for the output file
      *> (no commas, since the comma is our field separator).
       01  EDIT-VARS.
           05 ED-FACE-VALUE        PIC ZZZ,ZZZ,ZZZ,ZZ9.99.
           05 ED-PRESENT-VALUE     PIC ZZZ,ZZZ,ZZZ,ZZ9.99.
           05 ED-PORTFOLIO-PV      PIC ZZZ,ZZZ,ZZZ,ZZ9.99.
           05 ED-FACE-CSV          PIC ZZZZZZZZZZZZ9.99.
           05 ED-PV-CSV            PIC ZZZZZZZZZZZZ9.99.
           05 ED-COUPON-PCT        PIC ZZ9.999999.
           05 ED-YIELD-PCT         PIC ZZ9.999999.
           05 ED-DURATION          PIC ZZ9.999999.
           05 ED-MOD-DURATION      PIC ZZ9.999999.
           05 ED-PERIODS           PIC ZZZ9.
           05 ED-COUNT             PIC ZZZ,ZZ9.

       01  WS-INPUT-BUFFER         PIC X(40)     VALUE SPACES.
       01  WS-CSV.
           05 CSV-BOND-ID          PIC X(16)     VALUE SPACES.
           05 CSV-FACE-STR         PIC X(20)     VALUE SPACES.
           05 CSV-COUPON-STR       PIC X(20)     VALUE SPACES.
           05 CSV-YIELD-STR        PIC X(20)     VALUE SPACES.
           05 CSV-YEARS-STR        PIC X(20)     VALUE SPACES.
           05 CSV-FREQ-STR         PIC X(4)      VALUE SPACES.

       01  ERROR-FLAGS.
           05 OVERFLOW-FLAG        PIC X         VALUE 'N'.
              88 HAS-OVERFLOW                    VALUE 'Y'.
           05 BAD-INPUT-FLAG       PIC X         VALUE 'N'.
              88 BAD-INPUT                       VALUE 'Y'.
           05 STATUS-MSG           PIC X(8)      VALUE "OK      ".

      *> The output CSV header. Split across three FILLERs because a
      *> single string literal won't fit inside Area B (col 12-72)
      *> without continuation tricks.
       01  WS-OUT-LINE             PIC X(300)    VALUE SPACES.
       01  WS-HEADER-LINE.
           05 FILLER  PIC X(49)  VALUE
              "BOND_ID,FACE_VALUE,COUPON_PCT,YTM_PCT,YEARS,FREQ,".
           05 FILLER  PIC X(32)  VALUE
              "PRESENT_VALUE,MACAULAY_DURATION,".
           05 FILLER  PIC X(24)  VALUE
              "MODIFIED_DURATION,STATUS".

       PROCEDURE DIVISION.

      *> Entry point. Everything below is a plain paragraph (no
      *> SECTION wrappers) so each PERFORM only runs the one
      *> paragraph it names - no surprise fall-through into the
      *> next paragraph in source order.
       MAIN-CONTROL.
           DISPLAY
             "============================================="
           DISPLAY
             " FIXED-INCOME MAINFRAME BRIDGE  -  BOND PRICER"
           DISPLAY
             " Packed-decimal precision DCF / Duration calc"
           DISPLAY
             "============================================="
           DISPLAY " "
           DISPLAY "MODE? (S)ingle bond  /  (B)atch from bonds.csv: "
                   WITH NO ADVANCING
           ACCEPT WS-MODE-CHOICE

           IF WS-MODE-CHOICE = 'B' OR WS-MODE-CHOICE = 'b'
               PERFORM BATCH-DRIVER
           ELSE
               PERFORM SINGLE-DRIVER
           END-IF

           DISPLAY " "
           DISPLAY "BOND-PRICER: DONE."
           STOP RUN.

      *> Interactive single-bond mode. Prompts the user for each
      *> input, parses it with NUMVAL (handles leading spaces and
      *> the decimal point), then hands off to the shared pricer.
       SINGLE-DRIVER.
           DISPLAY " "
           DISPLAY "--- SINGLE BOND VALUATION ---"

           MOVE "INTERACTIVE     "         TO BOND-ID

           DISPLAY "Face Value (e.g. 1000.00): "  WITH NO ADVANCING
           ACCEPT WS-INPUT-BUFFER
           COMPUTE FACE-VALUE =
                   FUNCTION NUMVAL(WS-INPUT-BUFFER)

           DISPLAY "Annual Coupon Rate as decimal "
                   "(e.g. 0.05 for 5%): "
                   WITH NO ADVANCING
           ACCEPT WS-INPUT-BUFFER
           COMPUTE ANNUAL-COUPON-RATE =
                   FUNCTION NUMVAL(WS-INPUT-BUFFER)

           DISPLAY "Annual Yield to Maturity as decimal "
                   "(e.g. 0.04): "
                   WITH NO ADVANCING
           ACCEPT WS-INPUT-BUFFER
           COMPUTE ANNUAL-YIELD =
                   FUNCTION NUMVAL(WS-INPUT-BUFFER)

           DISPLAY "Years to Maturity (e.g. 10): "
                   WITH NO ADVANCING
           ACCEPT WS-INPUT-BUFFER
           COMPUTE YEARS-TO-MAT =
                   FUNCTION NUMVAL(WS-INPUT-BUFFER)

           DISPLAY "Coupon Frequency per year (1, 2, or 4): "
                   WITH NO ADVANCING
           ACCEPT WS-INPUT-BUFFER
           COMPUTE FREQUENCY =
                   FUNCTION NUMVAL(WS-INPUT-BUFFER)

      *>     Frequency of zero would blow up the divisions below;
      *>     semi-annual is the most common default for US bonds.
           IF FREQUENCY = 0
               DISPLAY ">> Frequency cannot be 0.  Defaulting to 2."
               MOVE 2 TO FREQUENCY
           END-IF

           PERFORM PRICE-ONE-BOND
           PERFORM DISPLAY-RESULTS.

      *> Batch mode. Reads bonds.csv line by line, prices each one,
      *> writes the result to bonds_priced.csv, and prints a summary
      *> at the end. WS-BATCH-OK gates the work so we bail cleanly
      *> if either file fails to open instead of marching on.
       BATCH-DRIVER.
           DISPLAY " "
           DISPLAY "--- BATCH MODE ---"

           MOVE 'Y' TO WS-BATCH-OK

           OPEN INPUT INPUT-FILE
           IF WS-INPUT-STATUS NOT = "00"
               DISPLAY "ERROR: Cannot open bonds.csv  status="
                       WS-INPUT-STATUS
               MOVE 'N' TO WS-BATCH-OK
           END-IF

           IF BATCH-CAN-RUN
               OPEN OUTPUT OUTPUT-FILE
               IF WS-OUTPUT-STATUS NOT = "00"
                   DISPLAY "ERROR: Cannot create bonds_priced.csv"
                   CLOSE INPUT-FILE
                   MOVE 'N' TO WS-BATCH-OK
               END-IF
           END-IF

           IF BATCH-CAN-RUN
               MOVE WS-HEADER-LINE TO OUTPUT-RECORD
               WRITE OUTPUT-RECORD

               PERFORM READ-LOOP UNTIL INPUT-EOF

               CLOSE INPUT-FILE
               CLOSE OUTPUT-FILE

               PERFORM BATCH-SUMMARY
           END-IF.

       READ-LOOP.
           READ INPUT-FILE
               AT END
                   SET INPUT-EOF TO TRUE
           END-READ

           IF NOT INPUT-EOF
               PERFORM PROCESS-ONE-LINE
           END-IF.

       PROCESS-ONE-LINE.
           ADD 1 TO WS-LINES-READ

      *>     If the very first line looks like a header, skip it.
      *>     Anything starting with BOND_ID (any case) counts.
           IF WS-HEADER-SKIPPED = 'N'
               MOVE 'Y' TO WS-HEADER-SKIPPED
               IF INPUT-RECORD(1:7) = "BOND_ID"
                  OR INPUT-RECORD(1:7) = "bond_id"
                   EXIT PARAGRAPH
               END-IF
           END-IF

           IF INPUT-RECORD = SPACES
               EXIT PARAGRAPH
           END-IF

           PERFORM PARSE-CSV-RECORD
           IF BAD-INPUT
               ADD 1 TO WS-ERROR-COUNT
               PERFORM WRITE-ERROR-ROW
           ELSE
               PERFORM PRICE-ONE-BOND
               ADD 1 TO WS-PROCESSED-COUNT
               ADD PRESENT-VALUE-RND TO WS-PORTFOLIO-PV
               PERFORM WRITE-RESULT-ROW
           END-IF.

      *> The pricing engine. Walks each compounding period once,
      *> accumulating both the discounted cash flow (for PV) and
      *> the time-weighted version (for Macaulay duration), so we
      *> only need a single pass.
      *>
      *> Instead of recomputing (1+r)^t every iteration, we keep a
      *> running DISCOUNT-FACTOR and divide it by ONE-PLUS-RATE each
      *> step. Same answer, far fewer rounding hops.
       PRICE-ONE-BOND.
           MOVE 'N'  TO OVERFLOW-FLAG
           MOVE "OK      " TO STATUS-MSG

           IF FREQUENCY = 0
               MOVE 2 TO FREQUENCY
           END-IF

      *>     Per-period coupon: annual coupon dollars, split evenly
      *>     across the year's coupon dates.
           COMPUTE PERIODIC-COUPON ROUNDED =
               (FACE-VALUE * ANNUAL-COUPON-RATE) / FREQUENCY
               ON SIZE ERROR
                   MOVE 'Y' TO OVERFLOW-FLAG
                   MOVE "OVERFLOW" TO STATUS-MSG
           END-COMPUTE

      *>     Per-period discount rate: annual yield, same split.
           COMPUTE PERIODIC-RATE ROUNDED =
               ANNUAL-YIELD / FREQUENCY
               ON SIZE ERROR
                   MOVE 'Y' TO OVERFLOW-FLAG
                   MOVE "OVERFLOW" TO STATUS-MSG
           END-COMPUTE

           COMPUTE NUM-PERIODS ROUNDED =
               YEARS-TO-MAT * FREQUENCY
               ON SIZE ERROR
                   MOVE 'Y' TO OVERFLOW-FLAG
                   MOVE "OVERFLOW" TO STATUS-MSG
           END-COMPUTE

           MOVE 1 TO DISCOUNT-FACTOR
           MOVE 0 TO PRESENT-VALUE
           MOVE 0 TO WEIGHTED-SUM
           COMPUTE ONE-PLUS-RATE = 1 + PERIODIC-RATE

      *>     Zero-yield isn't a special case mathematically: with
      *>     r = 0 we get ONE-PLUS-RATE = 1, and dividing by 1 each
      *>     step leaves DISCOUNT-FACTOR at 1, so the formula
      *>     collapses to PV = n*C + M, which is exactly right.

           IF NOT HAS-OVERFLOW
               PERFORM VARYING COUNTER FROM 1 BY 1
                       UNTIL COUNTER > NUM-PERIODS
                   COMPUTE DISCOUNT-FACTOR ROUNDED =
                       DISCOUNT-FACTOR / ONE-PLUS-RATE
                       ON SIZE ERROR
                           MOVE 'Y' TO OVERFLOW-FLAG
                           MOVE "OVERFLOW" TO STATUS-MSG
                   END-COMPUTE

                   COMPUTE PV-COUPON ROUNDED =
                       PERIODIC-COUPON * DISCOUNT-FACTOR
                       ON SIZE ERROR
                           MOVE 'Y' TO OVERFLOW-FLAG
                           MOVE "OVERFLOW" TO STATUS-MSG
                   END-COMPUTE

                   ADD PV-COUPON TO PRESENT-VALUE
                       ON SIZE ERROR
                           MOVE 'Y' TO OVERFLOW-FLAG
                           MOVE "OVERFLOW" TO STATUS-MSG
                   END-ADD

      *>             Macaulay weights this cash flow by its period.
                   COMPUTE WEIGHTED-PV =
                       COUNTER * PV-COUPON
                   ADD WEIGHTED-PV TO WEIGHTED-SUM
               END-PERFORM

      *>         Face value is paid back at maturity; discount it
      *>         with the final factor we ended the loop on.
               COMPUTE PV-FACE ROUNDED =
                   FACE-VALUE * DISCOUNT-FACTOR
                   ON SIZE ERROR
                       MOVE 'Y' TO OVERFLOW-FLAG
                       MOVE "OVERFLOW" TO STATUS-MSG
               END-COMPUTE

               ADD PV-FACE TO PRESENT-VALUE
               COMPUTE WEIGHTED-PV = NUM-PERIODS * PV-FACE
               ADD WEIGHTED-PV TO WEIGHTED-SUM
           END-IF

      *>     Duration only makes sense if the bond actually has
      *>     value. Guard the divide so we don't crash on the
      *>     pathological zero-PV case.
           IF PRESENT-VALUE > 0
               COMPUTE MACAULAY-PERIODS ROUNDED =
                   WEIGHTED-SUM / PRESENT-VALUE
               COMPUTE MACAULAY-DURATION ROUNDED =
                   MACAULAY-PERIODS / FREQUENCY
               COMPUTE MODIFIED-DURATION ROUNDED =
                   MACAULAY-DURATION / ONE-PLUS-RATE
           ELSE
               MOVE 0 TO MACAULAY-DURATION
               MOVE 0 TO MODIFIED-DURATION
               IF NOT HAS-OVERFLOW
                   MOVE "ZERO-PV " TO STATUS-MSG
               END-IF
           END-IF

           COMPUTE PRESENT-VALUE-RND ROUNDED = PRESENT-VALUE.

      *> Pretty-print the single-bond result. Comma-grouped numbers
      *> here because nobody wants to read 1000000.00 unaided.
       DISPLAY-RESULTS.
           MOVE FACE-VALUE         TO ED-FACE-VALUE
           MOVE PRESENT-VALUE-RND  TO ED-PRESENT-VALUE
           COMPUTE ED-COUPON-PCT   = ANNUAL-COUPON-RATE * 100
           COMPUTE ED-YIELD-PCT    = ANNUAL-YIELD       * 100
           MOVE MACAULAY-DURATION  TO ED-DURATION
           MOVE MODIFIED-DURATION  TO ED-MOD-DURATION
           MOVE NUM-PERIODS        TO ED-PERIODS

           DISPLAY " "
           DISPLAY "------ VALUATION REPORT ------"
           DISPLAY "Bond ID            : " BOND-ID
           DISPLAY "Face Value         : $" ED-FACE-VALUE
           DISPLAY "Coupon (annual %)  :  " ED-COUPON-PCT
           DISPLAY "Yield  (annual %)  :  " ED-YIELD-PCT
           DISPLAY "Periods (n)        :  " ED-PERIODS
           DISPLAY "------------------------------"
           DISPLAY "PRESENT VALUE      : $" ED-PRESENT-VALUE
           DISPLAY "Macaulay Duration  :  " ED-DURATION " yrs"
           DISPLAY "Modified Duration  :  " ED-MOD-DURATION " yrs"
           DISPLAY "Status             :  " STATUS-MSG
           DISPLAY "------------------------------".

      *> Pull a single CSV line apart with UNSTRING, then convert
      *> each numeric field with NUMVAL. Anything that looks empty
      *> or impossible (no bond ID, zero face value, zero years)
      *> gets flagged as bad input and written to the error row.
       PARSE-CSV-RECORD.
           MOVE 'N' TO BAD-INPUT-FLAG
           MOVE SPACES TO CSV-BOND-ID
           MOVE SPACES TO CSV-FACE-STR
           MOVE SPACES TO CSV-COUPON-STR
           MOVE SPACES TO CSV-YIELD-STR
           MOVE SPACES TO CSV-YEARS-STR
           MOVE SPACES TO CSV-FREQ-STR

           UNSTRING INPUT-RECORD DELIMITED BY ","
               INTO CSV-BOND-ID
                    CSV-FACE-STR
                    CSV-COUPON-STR
                    CSV-YIELD-STR
                    CSV-YEARS-STR
                    CSV-FREQ-STR
               ON OVERFLOW
                   CONTINUE
           END-UNSTRING

           IF CSV-BOND-ID = SPACES
               MOVE 'Y' TO BAD-INPUT-FLAG
               EXIT PARAGRAPH
           END-IF

           MOVE CSV-BOND-ID TO BOND-ID

           COMPUTE FACE-VALUE =
                   FUNCTION NUMVAL(CSV-FACE-STR)
           COMPUTE ANNUAL-COUPON-RATE =
                   FUNCTION NUMVAL(CSV-COUPON-STR)
           COMPUTE ANNUAL-YIELD =
                   FUNCTION NUMVAL(CSV-YIELD-STR)
           COMPUTE YEARS-TO-MAT =
                   FUNCTION NUMVAL(CSV-YEARS-STR)

      *>     Frequency is optional in the input - default to
      *>     semi-annual if it's missing or zero.
           IF CSV-FREQ-STR = SPACES
               MOVE 2 TO FREQUENCY
           ELSE
               COMPUTE FREQUENCY =
                       FUNCTION NUMVAL(CSV-FREQ-STR)
               IF FREQUENCY = 0
                   MOVE 2 TO FREQUENCY
               END-IF
           END-IF

           IF FACE-VALUE = 0 OR YEARS-TO-MAT = 0
               MOVE 'Y' TO BAD-INPUT-FLAG
           END-IF.

      *> Build one CSV output row by stitching the trimmed fields
      *> together with commas. The output schema is:
      *>     BOND_ID, FACE_VALUE, COUPON_PCT, YTM_PCT, YEARS, FREQ,
      *>     PRESENT_VALUE, MACAULAY_DURATION, MODIFIED_DURATION,
      *>     STATUS
      *> Coupon and yield are written as percentages (multiplied
      *> by 100), which is what most analytics code expects.
       WRITE-RESULT-ROW.
           MOVE SPACES               TO WS-OUT-LINE
           MOVE FACE-VALUE           TO ED-FACE-CSV
           MOVE PRESENT-VALUE-RND    TO ED-PV-CSV
           COMPUTE ED-COUPON-PCT     = ANNUAL-COUPON-RATE * 100
           COMPUTE ED-YIELD-PCT      = ANNUAL-YIELD       * 100
           MOVE MACAULAY-DURATION    TO ED-DURATION
           MOVE MODIFIED-DURATION    TO ED-MOD-DURATION

           STRING
               FUNCTION TRIM(BOND-ID)         DELIMITED BY SIZE
               ","                            DELIMITED BY SIZE
               FUNCTION TRIM(ED-FACE-CSV)     DELIMITED BY SIZE
               ","                            DELIMITED BY SIZE
               FUNCTION TRIM(ED-COUPON-PCT)   DELIMITED BY SIZE
               ","                            DELIMITED BY SIZE
               FUNCTION TRIM(ED-YIELD-PCT)    DELIMITED BY SIZE
               ","                            DELIMITED BY SIZE
               FUNCTION TRIM(CSV-YEARS-STR)   DELIMITED BY SIZE
               ","                            DELIMITED BY SIZE
               FUNCTION TRIM(CSV-FREQ-STR)    DELIMITED BY SIZE
               ","                            DELIMITED BY SIZE
               FUNCTION TRIM(ED-PV-CSV)       DELIMITED BY SIZE
               ","                            DELIMITED BY SIZE
               FUNCTION TRIM(ED-DURATION)     DELIMITED BY SIZE
               ","                            DELIMITED BY SIZE
               FUNCTION TRIM(ED-MOD-DURATION) DELIMITED BY SIZE
               ","                            DELIMITED BY SIZE
               FUNCTION TRIM(STATUS-MSG)      DELIMITED BY SIZE
               INTO WS-OUT-LINE
           END-STRING

           MOVE WS-OUT-LINE TO OUTPUT-RECORD
           WRITE OUTPUT-RECORD.

      *> When a row's input is unusable, still write a placeholder
      *> with the bond ID and BAD-INPUT status. That keeps the
      *> output row count aligned with the input and gives the
      *> downstream analytics a record of what got skipped.
       WRITE-ERROR-ROW.
           MOVE SPACES TO WS-OUT-LINE
           STRING
               FUNCTION TRIM(BOND-ID)         DELIMITED BY SIZE
               ",,,,,,,,, BAD-INPUT"          DELIMITED BY SIZE
               INTO WS-OUT-LINE
           END-STRING
           MOVE WS-OUT-LINE TO OUTPUT-RECORD
           WRITE OUTPUT-RECORD.

      *> End-of-batch report to the console: how many rows we read,
      *> priced, skipped, and the total portfolio PV.
       BATCH-SUMMARY.
           MOVE WS-PROCESSED-COUNT  TO ED-COUNT
           MOVE WS-PORTFOLIO-PV     TO ED-PORTFOLIO-PV

           DISPLAY " "
           DISPLAY "------ BATCH SUMMARY ------"
           DISPLAY "Lines read         :  " WS-LINES-READ
           DISPLAY "Bonds priced       :  " ED-COUNT
           DISPLAY "Errors / skipped   :  " WS-ERROR-COUNT
           DISPLAY "Portfolio PV (USD) : $" ED-PORTFOLIO-PV
           DISPLAY "Output             :  bonds_priced.csv"
           DISPLAY "---------------------------".

       END PROGRAM BOND-PRICER.
