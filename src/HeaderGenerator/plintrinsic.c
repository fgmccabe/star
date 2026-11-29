#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <getopt.h>
#include "signature.h"
#include "ooio.h"
#include "formioP.h"
#include "template.h"
#include "formexts.h"
#include "plsig.h"

/* Generate a Prolog module that describes the intrinsic escapes */

char *templateFn = "intrinsics.pl.plate";
char date[MAXLINE] = "";

int getOptions(int argc, char **argv) {
  int opt;

  while ((opt = getopt(argc, argv, "t:d:")) >= 0) {
    switch (opt) {
      case 't':
        templateFn = optarg;
        break;
      case 'd':
        uniCpy(date, NumberOf(date), optarg);
        break;
      default: ;
    }
  }
  return optind;
}

static void genIntrinsic(ioPo out, char *name, char *tipe, char *op, char *cmt);

int main(int argc, char **argv) {
  initLogfile("-");
  installMsgProc('P', genQuotedStr);
  int narg = getOptions(argc, argv);

  if (narg < 0) {
    fprintf(stdout, "bad args");
    exit(1);
  } else {
    if (uniStrLen(date) == 0) {
      time_t rawtime;
      time(&rawtime);
      struct tm *timeinfo = localtime(&rawtime);

      strftime(date, NumberOf(date), "%c", timeinfo);
    }
    ioPo plate = openInFile(templateFn, utf8Encoding);

    if (plate == Null) {
      outMsg(logFile, "cannot find template file %s\n", templateFn);
      exit(1);
    }

    ioPo out;

    if (narg < argc)
      out = openOutFile(argv[narg], utf8Encoding);
    else
      out = Stdout();

    // Template variables
    hashPo vars = newHash(8, (hashFun) uniHash, (compFun) uniCmp, NULL);
    hashPut(vars, "Date", date);

    // Set up the assembler proper
    strBufferPo mnemBuff = newStringBuffer();

#undef intrinsic
#define intrinsic(NM, Tp, Op, Alloc, cmt) genIntrinsic(O_IO(mnemBuff),#NM,Tp,Op,cmt);

#include "intrinsics.h"

    integer insLen;
    char *allCode = getTextFromBuffer(mnemBuff, &insLen);
    hashPut(vars, "Intrinsics", allCode);

    processTemplate(out, plate, vars, NULL, NULL);

    closeIo(out);
    exit(0);
  }
}

static char *capitalize(char *str);

// A throwing escape/intrinsic signature is constrained(FunOrProcType,raises(E))
// (see the `throws`/`throwsProc` macros in escapes.h/intrinsics.h) - i.e.
// constrainedSig as the very first character of the whole signature.
static logical sigThrows(const char *tipe) {
  return (logical) (tipe[0] == constrainedSig);
}

void genIntrinsic(ioPo out, char *name, char *tipe, char *op, char *cmt) {
  outMsg(out, "isIntrinsic(\"%P\",", name);
  dumpPrologSig(tipe, out);
  if (sigThrows(tipe))
    outMsg(out, ",i%s,throwing).  %% %s\n", capitalize(op), cmt);
  else
    outMsg(out, ",i%s,noThrow).  %% %s\n", capitalize(op), cmt);
}

static char *capitalize(char *str) {
  static char buffer[128];
  strcpy(buffer, str);
  if (buffer[0] >= 'a' && buffer[0] <= 'z') {
    buffer[0] = (char) ('A' + (buffer[0] - 'a'));
  }
  return buffer;
}
