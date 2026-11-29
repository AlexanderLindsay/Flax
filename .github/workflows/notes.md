# How To Publish the NuGet Packages

Add a tag for the package you need to create, push it to github, and the action will run to build/test/pack/push the correct nuget package.

Base structure of ci-cd from this [blog post](https://www.jamescroft.co.uk/how-to-build-publish-nuget-packages-with-github-actions/#Set_up_your_CICD_workflow).

## Examples

> using 1.0.0 as the example version

### Flax

```bash
git tag flax-v1.0.0
git push origin flax-v1.0.0
```

### Linen

```bash
git tag linen-v1.0.0
git push origin linen-v1.0.0
```

### BRUTAL renderer

```bash
git tag brutal-v1.0.0
git push origin brutal-v1.0.0
```

### Raylib renderer

```bash
git tag raylib-v1.0.0
git push origin raylib-v1.0.0
```

### Monogame renderer

```bash
git tag monogame-v1.0.0
git push origin monogame-v1.0.0
```