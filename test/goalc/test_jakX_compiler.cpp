#include "gtest/gtest.h"
#include "test/goalc/framework/test_runner.h"

// Tests for Jak X's compiler/runtime, without game-specific code (ENGINE/GAME)

struct JakXParam {
  // TODO - Not Needed Yet
};

class JakXGoalcTests : public testing::TestWithParam<JakXParam> {
 public:
  static void SetUpTestSuite() {
    runtime_thread = std::make_unique<std::thread>(std::thread(GoalTest::runtime_no_kernel_jakx));
    compiler = std::make_unique<Compiler>(GameVersion::JakX, emitter::kNativeInstructionSet);
    runner = std::make_unique<GoalTest::CompilerTestRunner>();
    runner->c = compiler.get();
  }

  static void TearDownTestSuite() {
    compiler->shutdown_target();
    runtime_thread->join();

    runtime_thread.reset();
    compiler.reset();
    runner.reset();
  }

  void SetUp() {
    GoalTest::createDirIfAbsent(GoalTest::getTemplateDir(testCategory));
    GoalTest::createDirIfAbsent(GoalTest::getGeneratedDir(testCategory));
  }

  void TearDown() {}

  static std::unique_ptr<std::thread> runtime_thread;
  static std::unique_ptr<Compiler> compiler;
  static std::unique_ptr<GoalTest::CompilerTestRunner> runner;

  std::string testCategory = "jakx";
};

std::unique_ptr<std::thread> JakXGoalcTests::runtime_thread;
std::unique_ptr<Compiler> JakXGoalcTests::compiler;
std::unique_ptr<GoalTest::CompilerTestRunner> JakXGoalcTests::runner;

TEST_F(JakXGoalcTests, All) {
  runner->run_static_test(testCategory, "jakx-mega-test.gc",
                          {"empty pair: () () () #t #f\n"
                           "empty pair type: pair\n"
                           "non-empty pair: (a b -12) a pair (a . b)\n"
                           "basic types: type symbol string function\n"
                           "bools: #t #f #t #f #f #t\n"
                           "zero: 0\n"
                           "parent of type: basic structure object object\n"
                           "array: asdf #f\n0\n"});
}
