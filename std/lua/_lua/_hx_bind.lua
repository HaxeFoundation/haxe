-- Bound methods of strings, by method and string. A string can't hold them itself like an object does.
local _hx_string_closures = _G.setmetatable({}, {__mode = 'k'});
_hx_bind = function(o,m)
  if m == nil then return nil end;
  if _G.type(o) == 'string' then
    local closures = _hx_string_closures[m];
    if closures == nil then
      closures = _G.setmetatable({}, {__mode = 'v'});
      _hx_string_closures[m] = closures;
    end
    local f = closures[o];
    if f == nil then
      f = function(...) return m(o, ...) end;
      closures[o] = f;
    end
    return f;
  end
  if _G.type(o) ~= 'table' then
    return function(...) return m(o, ...) end;
  end
  local f;
  if o._hx__closures == nil then
    _G.rawset(o, '_hx__closures', {});
  else
    f = o._hx__closures[m];
  end
  if (f == nil) then
    f = function(...) return m(o, ...) end;
    o._hx__closures[m] = f;
  end
  return f;
end
