/* The time zone that Ada.Calendar asks for, __gnat_localtime_tzoff, is
   Rose.Zone_Source (rose-zone_source.adb): the zone of the program's
   Time.Zone_Service role, or UTC without one (#2157). */

/* The value that Ada.Calendar.Time_Zones.Local_Time_Offset checks for, to
   tell that the offset couldn't be found (adaint.c). It never is here. */

const int __gnat_invalid_tzoff = 259200;

/* The binder sets this when the program asks for leap seconds, which Rose
   doesn't count (ADR 0020). */

int __gl_leap_seconds_support = 0;
