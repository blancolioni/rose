procedure PEM_Tests
  (Bundle  : String;
   Vectors : String);
--  Rose.X509.PEM (#1861): the certificates of the PEM file Bundle must be
--  the bytes of the der lines of Vectors, x509.txt, in order; and PEM
--  text made by hand, good and bad, must give the right Status.
