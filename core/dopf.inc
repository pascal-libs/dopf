{$mode objfpc}{$H+}

// TdQueryBroker.GetLastInsertId reports the DB-generated primary key of the
// last executed INSERT. The SQLdb broker classifies by ConnectorType:
//   *sqlite*    -> select last_insert_rowid()
//   *mysql*     -> select LAST_INSERT_ID()
//   *mariadb*   -> select LAST_INSERT_ID()
//   *postgres*  -> select lastval()  (0 when the insert used no sequence)
//   other types -> 0 (key not reported, the entity value is left untouched)
// A base TdQueryBroker always returns 0: custom brokers without a key
// concept keep working.
