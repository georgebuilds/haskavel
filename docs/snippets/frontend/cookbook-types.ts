import type { DecimalIntString } from "../../../starter/resources/js/generated/scalars";
import type { PostId, PostStatus } from "../../../starter/resources/js/generated/types";

export * from "../../../starter/resources/js/generated/types";

export interface PostSummaryDto {
  readonly id: PostId;
  readonly title: string;
  readonly status: PostStatus;
  readonly hasSubtitle: boolean;
  readonly wordBudget: DecimalIntString;
}
