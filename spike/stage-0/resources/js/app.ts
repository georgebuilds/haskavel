import { createApp, h, type DefineComponent } from "vue";
import { createInertiaApp } from "@inertiajs/vue3";

const pages = import.meta.glob<DefineComponent>("./pages/**/*.vue", { eager: true });

if (document.getElementById("app")) {
  void createInertiaApp({
    resolve: (name) => {
      const target = pages[`./pages/${name}.vue`];
      if (!target) {
        throw new Error(`Missing Inertia page component: ${name}`);
      }
      return target;
    },
    setup({ el, App, props, plugin }) {
      createApp({ render: () => h(App, props) })
        .use(plugin)
        .mount(el);
    },
  });
}
