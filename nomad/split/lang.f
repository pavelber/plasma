
*******************************************************
      INTEGER FUNCTION LANG(A)
      
      CHARACTER*1 A
      
      SELECT CASE (A)
        CASE ('s','S')
          LANG = 0
        CASE ('p','P')
          LANG = 1
        CASE ('d','D')
          LANG = 2
        CASE ('f','F')
          LANG = 3
        CASE ('g','G')
          LANG = 4
        CASE ('h','H')
          LANG = 5
        CASE ('i','I')
          LANG = 6
        CASE ('k','K')
          LANG = 7
        CASE ('l','L')
          LANG = 8
        CASE ('m','M')
          LANG = 9
        CASE ('n','N')
          LANG = 10
        CASE ('o','O')
          LANG = 11
        CASE ('q','Q')
          LANG = 12
        CASE ('r','R')
          LANG = 13
        CASE ('t','T')
          LANG = 14
        CASE ('u','U')
          LANG = 15
        CASE ('v','V')
          LANG = 16
        CASE ('w','W')
          LANG = 17
        CASE ('x','X')
          LANG = 18
        CASE ('y','Y')
          LANG = 19
        CASE ('z','Z')
          LANG = 20
      END SELECT
      
      RETURN
      END
