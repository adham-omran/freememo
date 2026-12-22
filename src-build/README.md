# How to build for prod

## Uberjar

```shell
clojure -X:prod:build uberjar :version '"'$(git rev-parse HEAD)'"' :build/jar-name '"freememo.jar"'
java -cp target/freememo.jar clojure.main -m prod
```

## Docker

```shell
docker build --build-arg VERSION=$(git rev-parse HEAD) -t freememo:latest .
docker run --rm -it -p 8080:8080 freememo:latest
```

## Fly

```shell
fly deploy --remote-only --build-arg VERSION=$(git rev-parse HEAD)
```
