#import <Foundation/Foundation.h>

struct OptionsStruct {
  int intOption;
  float floatOption;
};

@interface OptionsConsumerObjC : NSObject

- (nonnull instancetype)initWithOptions:(const OptionsStruct &)options;
+ (nonnull instancetype)consumerWithOptions:(const OptionsStruct &)options;
+ (int)doThingWithOptions:(const OptionsStruct &)options;
- (float)doOtherThingWithOptions:(const OptionsStruct &)options;
- (void)consumeOptions:(OptionsStruct &&)options;

@end

@protocol OptionsProtocolObjC
- (float)doProtocolThingWithOptions:(const OptionsStruct &)options;
@optional
- (void)doAsyncThingWithOptions:(const OptionsStruct &)options
              completionHandler:(void (^_Nonnull)(void))completionHandler;
@end

struct OptionsConsumerCxx {
  OptionsConsumerCxx(const OptionsStruct &options);
  static OptionsConsumerCxx build(const OptionsStruct &options);
  static int doThing(const OptionsStruct &options);
  float doOtherThing(const OptionsStruct &options);
  void consumeOptions(OptionsStruct &&options);
};
