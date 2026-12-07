import "../css/app.css";
import { createApp, createSSRApp, h, type DefineComponent } from "vue";
import { createInertiaApp } from "@inertiajs/vue3";
import AppLayout from "./layouts/AppLayout.vue";

type InertiaPageModule = { default: DefineComponent };

const pages = import.meta.glob<InertiaPageModule>("./pages/**/*.vue", { eager: true });

if (document.getElementById("app")) {
  void createInertiaApp({
    title: (title) => (title ? `${title} - Haskavel` : "Haskavel"),
    resolve: (name) => {
      const mod = pages[`./pages/${name}.vue`];
      if (!mod) {
        throw new Error(`Missing Inertia page component: ${name}`);
      }
      const pageComponent = mod.default as DefineComponent & { layout?: unknown };
      pageComponent.layout ??= AppLayout;
      return mod.default;
    },
    setup({ el, App, props, plugin }) {
      const createVueApp = el.hasAttribute("data-server-rendered") ? createSSRApp : createApp;
      createVueApp({ render: () => h(App, props) })
        .use(plugin)
        .mount(el);
    },
  });
}
