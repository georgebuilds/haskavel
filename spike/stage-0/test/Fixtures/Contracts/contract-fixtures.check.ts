// Emitted by test/Feature/ContractFixturesSpec.hs from real Haskell Aeson bytes.
import type { WireShape } from "../../../resources/js/generated/scalars";
import type { ExternalPermalink, PostDto, UpdatePostInput } from "../../../resources/js/generated/types";

export const patchKeepFixture: WireShape<UpdatePostInput> = {"status":{"tag":"Draft"},"title":"Stage 0 architecture proof","wordBudget":"9007199254740993"};

export const patchClearFixture: WireShape<UpdatePostInput> = {"embargoDate":null,"status":{"scheduledFor":"2026-12-10T14:00:00Z","tag":"Scheduled"},"subtitle":null,"title":"Stage 0 architecture proof","wordBudget":"9007199254740993"};

export const publishedPostFixture: WireShape<PostDto> = {"authorId":"42","body":"Verified body","embargoDate":"2026-12-03","id":"9007199254740993","status":{"publishedAt":"2026-12-03T19:30:00Z","reviewerId":"7","tag":"Published"},"subtitle":"Verified contracts","title":"Stage 0 architecture proof","updatedAt":"2026-12-03T19:30:00Z","wordBudget":"9007199254740993"};

export const manualOverrideFixture: ExternalPermalink = "https://example.test/posts/stage-0";

