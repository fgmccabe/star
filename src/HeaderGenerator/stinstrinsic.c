#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <getopt.h>
#include "signature.h"
#include "ooio.h"
#include "formioP.h"
#include "template.h"
#include "formexts.h"
#include "starsig.h"

/* Generate a Star module, that knows about the intrinsics */

char* prefix = "star.comp.intrinsics";
char* templateFn = "intrinsics.star.plate";
char date[MAXLINE] = "";

int getOptions(int argc, char** argv) {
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

static void genStarIntrinsic(ioPo out, char* name, char* tipe, char* op, char* cmt);

int main(int argc, char** argv) {
  initLogfile("-");
  installMsgProc('P', genQuotedStr);
  int narg = getOptions(argc, argv);

  if (narg < 0) {
    fprintf(stdout, "bad args");
    exit(1);
  }
  else {
    if (uniStrLen(date) == 0) {
      time_t rawtime;
      time(&rawtime);
      struct tm* timeinfo = localtime(&rawtime);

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
    hashPo vars = newHash(8, (hashFun)uniHash, (compFun)uniCmp, NULL);
    hashPut(vars, "Date", date);

    // Set up the assembler proper
    strBufferPo mnemBuff = newStringBuffer();

#undef intrinsic
#define intrinsic(NM, Tp, Op, Alloc, cmt) genStarIntrinsic(O_IO(mnemBuff),#NM,Tp,Op,cmt);

#include "intrinsics.h"

    integer insLen;
    char* allCode = getTextFromBuffer(mnemBuff, &insLen);
    hashPut(vars, "Intrinsics", allCode);

    processTemplate(out, plate, vars, NULL, NULL);

    closeIo(out);
    exit(0);
  }
}

static char* capitalize(char* str);
static void genSicArgs(ioPo out, char* tipe);

// A throwing escape/intrinsic signature is constrained(FunOrProcType,raises(E))
// (see the `throws`/`throwsProc` macros in escapes.h/intrinsics.h) - i.e.
// constrainedSig as the very first character of the whole signature.
static logical sigThrows(char* tipe) {
  return (logical) (tipe[0] == constrainedSig);
}

static void genStarIntrinsic(ioPo out, char* name, char* tipe, char* op, char* cmt) {
  outMsg(out, "    | \"%s\" => .some((", name);
  dumpStarSig(tipe, out);
  outMsg(out, ",([Rs, ");
  genSicArgs(out, tipe);
  if (sigThrows(tipe))
    outMsg(out, "],Lb) => .i%s(Lb, Rs, ", capitalize(op));
  else
    outMsg(out, "],Lb) => .i%s(Rs, ", capitalize(op));
  genSicArgs(out, tipe);
  outMsg(out, ")))  -- %s\n", cmt);
}

static integer skipPreamble(char* sig, integer* pos, integer len) {
  switch (sig[*pos]) {
  case allSig:
    (*pos)++;
    skipSig(sig, pos, len);
    return skipPreamble(sig, pos, len);
  case constrainedSig:
    (*pos)++;
    return skipPreamble(sig, pos, len);
  case funSig:
  case prcSig: {
    (*pos)++;
    if (sig[*pos] == tplSig) {
      (*pos)++;
      return *pos;
    }
  }
  default:
    outMsg(logFile, "cannot parse intrinsic signature %s\n", sig);
    exit(1);
  }
}

void genSicArgs(ioPo out, char* tipe) {
  char* sep = "";
  int vNo = 0;
  integer length = uniStrLen(tipe);
  integer pos = 0;

  skipPreamble(tipe, &pos, length);

  assert(tipe[pos-1]==tplSig);

  while (tipe[pos] != ')') {
    outMsg(out, "%sV%d", sep, vNo++);
    sep = ", ";
    skipSig(tipe, &pos, length);
  }
}

static char* capitalize(char* str) {
  static char buffer[128];
  strcpy(buffer, str);
  if (buffer[0] >= 'a' && buffer[0] <= 'z') {
    buffer[0] = (char)('A' + (buffer[0] - 'a'));
  }
  return buffer;
}
