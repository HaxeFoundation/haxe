-- A function that an object has itself is a plain function. One that it inherits is a method of its
-- class and takes the object as first argument.
_hx_field = function(o, k)
  local t = _G.type(o)
  if t == 'string' then
    if k == 'length' then return _G.string.len(o) end
    return _hx_bind(o, String.prototype[k])
  end
  local v = o[k]
  if _G.type(v) == 'function' and (t ~= 'table' or _G.rawget(o, k) == nil) then
    return _hx_bind(o, v)
  end
  return v
end
_hx_call = function(o, k, ...)
  local t = _G.type(o)
  if t == 'table' then
    local f = _G.rawget(o, k)
    if f ~= nil then return f(...) end
  elseif t == 'string' then
    return String.prototype[k](o, ...)
  end
  return o[k](o, ...)
end
