import { Linking, Platform } from "react-native";

export async function openExternalHttps(url) {
  if (typeof url !== "string" || !url.startsWith("https://")) {
    throw new Error("Only https:// external approval links are allowed");
  }
  if (Platform.OS === "web" && typeof globalThis.window !== "undefined") {
    globalThis.window.open(url, "_blank", "noopener,noreferrer");
    return;
  }
  await Linking.openURL(url);
}
