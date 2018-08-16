SELECT i FROM a WHERE i IN (SELECT j
FROM b WHERE j = 1 OR j IN (SELECT k
FROM c)) AND x = 2

SELECT  i
FROM    a
WHERE   i IN
        (SELECT j
        FROM    b
        WHERE   j = 1 OR j IN
                (SELECT k
                FROM    c)) AND x = 2

SELECT  i
FROM    a
WHERE   i IN
        (SELECT j
        FROM    b
        WHERE   j = 1 OR j IN
                (SELECT k
                FROM    c)) AND x = 2

SELECT  i
FROM    a
WHERE   i IN
        (SELECT j
        FROM    b
        WHERE   j = 1 OR j IN
                (SELECT k
                FROM    c)) AND x = 2

SELECT  i
FROM    a
WHERE
                        i
                IN
                        (SELECT j
                        FROM    b
                        WHERE
                                                j
                                        =
                                                1
                                OR
                                                j
                                        IN
                                                (SELECT k
                                                FROM    c))
        AND
                        x
                =
                        2

SELECT
        i
FROM
        a
WHERE
        i IN
        (SELECT
                j
        FROM
                b
        WHERE
                j = 1 OR j IN
                (SELECT
                        k
                FROM
                        c)) AND x = 2

SELECT
        i
FROM
        a
WHERE
                        i
                IN
                        (SELECT
                                j
                        FROM
                                b
                        WHERE
                                                j
                                        =
                                                1
                                OR
                                                j
                                        IN
                                                (SELECT
                                                        k
                                                FROM
                                                        c))
        AND
                        x
                =
                        2

SELECT
    i
FROM
    a
WHERE
            i
        IN
            (SELECT
                j
            FROM
                b
            WHERE
                        j
                    =
                        1
                OR
                        j
                    IN
                        (SELECT
                            k
                        FROM
                            c))
    AND
            x
        =
            2

SELECT  i
FROM    a
WHERE   i IN
        (SELECT j
        FROM    b
        WHERE   j =
                1
                OR
                j
                IN
                (SELECT
                        k
                FROM
                        c))
        AND x = 2

SELECT
        i
FROM
        a
WHERE
        i IN
        (SELECT
                j
        FROM
                b
        WHERE
                j = 1 OR j IN
                (SELECT
                        k
                FROM
                        c)) AND x = 2

SELECT
        i
FROM
        a
WHERE
                        i
                IN
                        (SELECT
                                j
                        FROM
                                b
                        WHERE
                                                j
                                        =
                                                1
                                OR
                                                j
                                        IN
                                                (SELECT
                                                        k
                                                FROM
                                                        c))
        AND
                        x
                =
                        2

                SELECT i FROM a WHERE i IN (SELECT j FROM b WHERE j = 1 OR j
                IN (SELECT k FROM c)) AND x = 2

                SELECT  i
                FROM    a
                WHERE   i IN
                        (SELECT j
                        FROM    b
                        WHERE   j = 1 OR j IN
                                (SELECT k
                                FROM    c)) AND x = 2

                SELECT
                        i
                FROM
                        a
                WHERE
                                        i
                                IN
                                        (SELECT
                                                j
                                        FROM
                                                b
                                        WHERE
                                                                j
                                                        =
                                                                1
                                                OR
                                                                j
                                                        IN
                                                                (SELECT
                                                                        k
                                                                FROM
                                                                        c))
                        AND
                                        x
                                =
                                        2