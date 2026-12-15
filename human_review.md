# Human Review

## What maybe changed in the future

- Use American English instead of beautiful British English (since it's more common in software engineering)
- The features are ordered: Files, Network, Processes, REST. I think Files, Processes, Network, Rest may be the more natural order.
- Think about it: postpone deletion with 'd', so that the delete script is written when cli is closed, allow unmark of deletions. 
- Think about it: maybe also support macOS
- Remove notes like: Ctrl+1…Ctrl+4 are not used, because most terminals send no distinct code for Ctrl+digit. 
  The note is there only, because the initial spec wanted to use the keys above.
- Update Scala and Scala Native versions and libraries 
- PlaceholderFeature is not needed, should we keep it? It may be helpful, when extending the app.
- Change command line option parsing either to FastParse or MainArgs from https://github.com/com-lihaoyi?
- Are the Posix complaint methods like 'createFile', 'appendFile' really required? Are the standard scala methods not enough?
- Is AppUpdateSuite not only testing test classes?
- The rest client should be more reliable, give some other examples as the pet shop.
- The rest client should react faster to the 'h' key.
