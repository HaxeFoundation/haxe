-- A function that an object has itself is a plain function. One that it inherits is a method of its
-- class and takes the object as first argument.
do
  local type, rawget = _G.type, _G.rawget
  _hx_field = function(o, k)
    local t = type(o)
    if t == 'string' then
      if k == 'length' then return _G.string.len(o) end
      return _hx_bind(o, String.prototype[k])
    end
    local v = o[k]
    if type(v) == 'function' and (t ~= 'table' or rawget(o, k) == nil) then
      return _hx_bind(o, v)
    end
    return v
  end
  local function method(o, k)
    if type(o) == 'string' then return String.prototype[k] end
    return o[k]
  end
  _hx_call0 = function(o, k)
    local f = type(o) == 'table' and rawget(o, k)
    if f then return f() end
    return method(o, k)(o)
  end
  _hx_call1 = function(o, k, a)
    local f = type(o) == 'table' and rawget(o, k)
    if f then return f(a) end
    return method(o, k)(o, a)
  end
  _hx_call = function(o, k, ...)
    local f = type(o) == 'table' and rawget(o, k)
    if f then return f(...) end
    return method(o, k)(o, ...)
  end
end
