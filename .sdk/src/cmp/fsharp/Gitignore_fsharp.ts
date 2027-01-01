
import {
  Content,
  File,
  cmp,
} from '@voxgig/sdkgen'


const Gitignore = cmp(async function Gitignore(_props: any) {
  File({ name: '.gitignore' }, () => {
    Content(`# Build output
bin/
obj/

# NuGet
*.nupkg
*.snupkg

# Editors and systems
.vs/
.idea/
.vscode/
.ionide/
*.user
.DS_Store
`)
  })
})


export {
  Gitignore
}
