// The largest 'self' index that an import-as-member function can have is
// ImportAsMemberStatus::MaxSelfIndex (125). A swift_name whose 'self' comes
// later is ignored (with a warning) and the function is imported under its
// original C name.

typedef struct IAMSelfIndex {
  int value;
} IAMSelfIndex;

#define IAM_INTS_5 int, int, int, int, int
#define IAM_INTS_25 IAM_INTS_5, IAM_INTS_5, IAM_INTS_5, IAM_INTS_5, IAM_INTS_5
#define IAM_INTS_125                                                           \
  IAM_INTS_25, IAM_INTS_25, IAM_INTS_25, IAM_INTS_25, IAM_INTS_25

#define IAM_LABELS_5 "_:_:_:_:_:"
#define IAM_LABELS_25                                                          \
  IAM_LABELS_5 IAM_LABELS_5 IAM_LABELS_5 IAM_LABELS_5 IAM_LABELS_5
#define IAM_LABELS_125                                                         \
  IAM_LABELS_25 IAM_LABELS_25 IAM_LABELS_25 IAM_LABELS_25 IAM_LABELS_25

// 'self' is parameter 125.
int IAMSelfIndexLast(IAM_INTS_125, IAMSelfIndex s)
    __attribute__((swift_name("IAMSelfIndex.lastSelfIndex(" IAM_LABELS_125
                              "self:)")));

// 'self' is parameter 126.
// expected-warning@+1 {{imported as 'IAMSelfIndexBeyondLimit' instead}}
int IAMSelfIndexBeyondLimit(IAM_INTS_125, int, IAMSelfIndex s)
    __attribute__((swift_name("IAMSelfIndex.beyondLimit(" IAM_LABELS_125
                              "_:self:)")));
