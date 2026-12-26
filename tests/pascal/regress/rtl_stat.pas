// BaseUnix: fpStat, fpFStat and fpLStat, C's structures; High(QWord) and Int64(pointer) on 32 bits too
uses BaseUnix, SysUtils;
var s, l: TStat; f: Int32; t: TTimeVal; p: Pointer;
begin
  writeln(fpStat('/etc/passwd', s), ' ', s.st_size > 0, ' ', fpS_ISREG(s.st_mode));
  f := fpOpen('/etc/passwd', O_RDONLY);
  writeln(fpFStat(f, l), ' ', l.st_size = s.st_size, ' ', l.st_ino = s.st_ino, ' ', l.st_dev = s.st_dev);
  fpClose(f);
  writeln(fpStat('/dev/null', s), ' ', s.st_rdev, ' ', fpS_ISCHR(s.st_mode));
  writeln(fpLStat('/proc/self', s), ' ', fpS_ISLNK(s.st_mode));
  writeln(fpStat('/nope', s), ' ', fpGetErrno);
  writeln(fpGetTimeOfDay(@t, nil), ' ', t.tv_sec > 1700000000);
  writeln(High(QWord));
  p := @f; writeln(Pointer(Int64(p)) = p);
end.
