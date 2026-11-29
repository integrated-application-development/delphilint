import tsParser from "@typescript-eslint/parser";
import tsPlugin from "@typescript-eslint/eslint-plugin";

// The default @typescript-eslint/naming-convention options
const defaultNamingConvention = [
  { selector: "default", format: ["camelCase"], leadingUnderscore: "allow", trailingUnderscore: "allow" },
  { selector: "import", format: ["camelCase", "PascalCase"] },
  { selector: "variable", format: ["camelCase", "UPPER_CASE"], leadingUnderscore: "allow", trailingUnderscore: "allow" },
  { selector: "typeLike", format: ["PascalCase"] }
];

export default [
  {
    ignores: ["out", "dist", "**/*.d.ts"]
  },
  {
    files: ["**/*.ts"],
    languageOptions: {
      parser: tsParser,
      ecmaVersion: 6,
      sourceType: "module"
    },
    plugins: {
      "@typescript-eslint": tsPlugin
    },
    rules: {
      "@typescript-eslint/naming-convention": "warn",
      "curly": "warn",
      "eqeqeq": "warn",
      "no-throw-literal": "warn",
      "semi": "warn"
    }
  },
  {
    // Type properties in these files mirror the section and key names of INI files
    files: ["src/settings.ts", "src/projectOptions.ts"],
    rules: {
      "@typescript-eslint/naming-convention": [
        "warn",
        ...defaultNamingConvention,
        { selector: "typeProperty", format: ["camelCase", "PascalCase"] }
      ]
    }
  }
];
