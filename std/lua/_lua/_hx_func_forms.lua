-- Functions are called with dot syntax, or with colon syntax ("method form") when stored in fields.
-- Both conversions remember their results, so that converting back gives the original function.
do
  local to_method = _G.setmetatable({}, {__mode = 'kv'})
  local to_func = _G.setmetatable({}, {__mode = 'kv'})
  _hx_funcToField = function(f)
    if type(f) ~= 'function' then return f end
    local method = to_method[f]
    if method == nil then
      method = function(self, ...)
        return f(...)
      end
      to_method[f] = method
      to_func[method] = f
    end
    return method
  end
  _hx_anonToField = function(f)
    if type(f) ~= 'function' then return f end
    local func = to_func[f]
    if func == nil then
      func = function(...)
        return f(nil, ...)
      end
      to_func[f] = func
      to_method[func] = f
    end
    return func
  end
end
