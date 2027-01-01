// What r8 answers to the page of a table, in every host of the page.

import type { Condition, FromPage, Page, RoleStyles, ToPage } from "./messages.ts";

/** Asks r8, by `ask`, for what the page of the table `output` asks for by `message`, and tells
 * it, or `ended` where r8 cannot arrange the rows since it has ended. */
export async function answer(
  tell: (told: ToPage) => void,
  message: FromPage,
  output: number,
  ended: string,
  ask: <T>(method: string, params: object) => Promise<T | undefined>,
): Promise<void> {
  if ("arrange" in message) {
    // The rows come later, by a notification.
    if ((await ask("r8/arrange", { output, ...message.arrange })) === undefined) {
      const arranged = { ...message.arrange, rows: null, total: 0, undecided: 0, message: ended, statement: null };
      tell({ arranged });
    }
  } else if ("styles" in message) {
    const styles = await ask<RoleStyles>("r8/role_styles", {});
    if (styles !== undefined) {
      tell({ styles });
    }
  } else if ("condition" in message) {
    const condition = (await ask<Condition>("r8/condition", { output, ...message.condition })) ?? null;
    tell({ condition, number: message.number });
  } else if ("ask" in message) {
    const found = (await ask<Page>("r8/page", message.ask)) ?? null;
    tell({ page: found, id: message.id });
  }
}
