import { eveChannel } from "eve/channels/eve";

/** The test is this deployment's operator, whoever asks: eve's eval runner
 *  needs one. */
export default eveChannel({
  auth: [
    () => ({
      attributes: {},
      authenticator: "test",
      principalId: "test",
      principalType: "service",
    }),
  ],
});
